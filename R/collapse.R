# -------------------------------------------------------------------------------------->
# Script: collapse.R
# Description:
#   Population reductions use bounded source blocks and temporary HDF5 output, with overlap and
#   applicability guards before aggregation.
#
#   Implements the collapse_dim() generic and poparray method, plus collapse_all(). Helpers normalize group
#   mappings, validate semantic safety, and plan block traversal.
#
# -------------------------------------------------------------------------------------->
# Author: Russ Jones
# Created: January 11, 2026
# -------------------------------------------------------------------------------------->

#' Collapse a dimension of a poparray cube
#'
#' Groups labels along one dimension and sums population counts within groups.
#' The reduction is executed blockwise against the delayed backend and written to
#' a temporary HDF5-backed result. This avoids realizing the full source cube in
#' memory and does not persist the result as a saved package cube.
#'
#' @param x A poparray object
#' @param dim Dimension name (character) or index (integer)
#' @param groups Mapping from old labels -> new group labels.
#'   See Details.
#' @param keep_empty Logical; keep groups with zero members?
#' @param name Optional new name for the dimension (defaults to original)
#' @param strict Logical; when `TRUE` (default), unsafe grouped reductions are
#'   blocked. When `FALSE`, a warning is emitted and the collapse proceeds.
#' @param allow_overlap Logical; default `FALSE`. Set `TRUE` to explicitly allow
#'   collapsing overlapping categories within a group.
#' @param drop Logical; default `FALSE`. When `TRUE`, remove only the collapsed
#'   dimension if it has one output level. Required time/area dimensions and
#'   dimensions controlling another dimension's applicability cannot be dropped.
#'
#' @details
#' `groups` can be:
#' - named character vector: names are old labels, values are new labels
#' - list: names are new labels, elements are character vectors of old labels
#' - factor: length == number of old labels; levels are new labels
#' - on age dimensions: numeric cut points, unnamed character interval labels,
#'   agecraft interval vectors or age schemes, using the exact coverage checks
#'   of [group_ages()]. Named character mappings retain their existing meaning.
#'
#' Old labels not present in `groups` are dropped.
#' With applicability metadata, each schema uses only mapped source labels
#' applicable in its controller periods. Structurally inapplicable cells are
#' excluded before summation; missing values in applicable contributors propagate
#' normally. An output with no applicable contributors is `NA`, with one summary
#' warning for non-derivable outputs. Result applicability describes derived
#' groups; source schema history is recorded in the dimension's notes.
#' Overlap guards apply within each schema. Changing labels of a dimension that
#' controls another dimension's applicability remains unsupported. Without
#' applicability metadata, grouping retains its existing behavior.
#'
#' @return A new HDF5-backed `poparray` with the chosen dimension collapsed by
#'   sum, optionally removed when it has one output level and `drop = TRUE`.
#' @examples
#' \dontrun{
#' collapse_dim(x, dim = "sex", groups = list(Total = c("female", "male")),
#'   drop = TRUE)
#' }
#' @export
setGeneric("collapse_dim", function(x,
                                    dim,
                                    groups,
                                    keep_empty = FALSE,
                                    name = NULL,
                                    strict = TRUE,
                                    allow_overlap = FALSE,
                                    drop = FALSE) {
  standardGeneric("collapse_dim")
})


#' Collapse all levels of one or more dimensions
#'
#' Convenience wrapper around [collapse_dim()] that collapses all levels of
#' each selected dimension into a single level. Dimensions are collapsed
#' sequentially in the supplied order using blockwise, HDF5-backed reductions.
#'
#' @param x A `poparray` object.
#' @param dim Non-empty character vector of dimension names or numeric vector
#'   of whole-number indices into the original dimensions. Duplicates, missing
#'   values and unknown dimensions are rejected.
#' @param label Label for the resulting collapsed level. Defaults to `"all"`.
#' @param strict Passed to [collapse_dim()].
#' @param allow_overlap Passed to [collapse_dim()].
#' @param drop Logical; default `FALSE`. Passed to [collapse_dim()] for each
#'   selected dimension. Required time/area dimensions and applicability
#'   controllers cannot be dropped.
#'
#' @return A new HDF5-backed `poparray` with all levels of the selected
#'   dimensions collapsed into one level each. Dimensions and their roles are
#'   retained by default; with `drop = TRUE`, selected dimensions are removed.
#'   Overlap and applicability guards from [collapse_dim()] apply
#'   to every reduction. The full source cube is not realized in memory.
#' @examples
#' \dontrun{
#' collapse_all(x, dim = c("sex", "race"))
#' collapse_all(x, dim = c(3L, 5L), label = "Total")
#' collapse_all(x, dim = c("sex", "race"), drop = TRUE)
#' }
#' @export
collapse_all <- function(x, dim, label = "all", strict = TRUE,
                         allow_overlap = FALSE, drop = FALSE) {
  checkmate::assert_flag(drop)
  dim_names <- names(dimnames(x))
  checkmate::assert_string(label, min.chars = 1L)
  if (is.character(dim)) {
    checkmate::assert_character(dim, min.len = 1L, any.missing = FALSE)
    k <- match(dim, dim_names)
    if (anyNA(k)) {
      cli::cli_abort("collapse_all(): unknown dim {.val {dim[is.na(k)]}}.")
    }
  } else if (is.numeric(dim)) {
    checkmate::assert_integerish(dim, lower = 1L, upper = length(dim_names),
      min.len = 1L, any.missing = FALSE)
    k <- as.integer(dim)
  } else {
    cli::cli_abort("{.arg dim} must be a character or numeric vector.")
  }
  if (anyDuplicated(k)) cli::cli_abort("{.arg dim} must not contain duplicate dimensions.")

  collapse_one <- function(current, dim_name) {
    old_labels <- dimnames(current)[[dim_name]]
    groups <- stats::setNames(rep(label, length(old_labels)), old_labels)
    collapse_dim(current, dim = dim_name, groups = groups,
      strict = strict, allow_overlap = allow_overlap, drop = drop)
  }
  purrr::reduce(dim_names[k], collapse_one, .init = x)
}

collapse_dim_poparray_impl <- function(x,
                                       dim,
                                       groups,
                                       keep_empty = FALSE,
                                       name = NULL,
                                       strict = TRUE,
                                       allow_overlap = FALSE,
                                       drop = FALSE,
                                       na.rm = FALSE,
                                       reducer = pa_measure_reducers$sum,
                                       plan = NULL, prepare_only = FALSE) {
  checkmate::assert_flag(drop)
  checkmate::assert_flag(na.rm)
  
  if (is.null(plan)) {
  # ---- 1) Resolve dimension + labels ----
  dn <- dimnames(x)
  dim_names <- names(dn)
  
  k <- if (is.character(dim)) match(dim, dim_names) else as.integer(dim)
  if (is.na(k) || k < 1L || k > length(dim_names)) {
    stop("collapse_dim(): unknown dim '", dim, "'.")
  }
  dim_nm <- dim_names[[k]]
  old_labels <- dn[[dim_nm]]
  
  # ---- 2) Normalize groups -> mapping old -> new ----
  # normalize_groups() should return a character vector same length as old_labels:
  # each element is the new group name, or NA if unmapped.
  if (pa_is_age_definition(groups)) {
    groups <- pa_age_group_mapping(x, dim_nm, groups, keep_empty)
  }
  age_scheme_note <- attr(groups, "pa_age_scheme_note", exact = TRUE)
  schema_groups <- attr(groups, "pa_schema_groups", exact = TRUE)
  map_old_to_new <- if (is.null(schema_groups)) normalize_groups(groups, old_labels) else
    stats::setNames(rep(schema_groups$new_levels[[1L]], length(old_labels)), old_labels)
  
  unmapped <- is.na(map_old_to_new)
  if (any(unmapped)) {
    dropped <- old_labels[unmapped]
    preview <- utils::head(dropped, 20L)
    warning(
      "collapse_dim(): dropping ", length(dropped),
      " unmapped label(s) in dim '", dim_nm, "'. Examples: ",
      paste(preview, collapse = ", "),
      if (length(dropped) > 20L) " ..." else "",
      call. = FALSE
    )
    
    rm(dropped, preview)
  }
  
  keep <- !unmapped
  if (!any(keep) && is.null(schema_groups)) {
    cli::cli_abort(c(
      "collapse_dim(): no labels mapped for dim {.val {dim_nm}}.",
      "i" = "Inspect {.code dimnames(x)[[{encodeString(dim_nm, quote = '\"')}]]} and ensure the source labels in {.arg groups} match the current dimension labels."
    ))
  }
  
  
  new_for_old_keep <- map_old_to_new[keep]
  
  # stable new levels (in appearance order)
  new_levels <- unique(new_for_old_keep)
  age_target_levels <- attr(groups, "pa_age_target_levels", exact = TRUE)
  if (!is.null(age_target_levels)) new_levels <- age_target_levels
  if (keep_empty) {
    # keep declared levels even when no old label maps to them.
    all_levels <- defined_group_levels(groups)
    all_levels <- all_levels[!is.na(all_levels)]
    new_levels <- union(new_levels, all_levels)
  }
  
  # group index (1..n_new) for each kept old label
  g <- match(new_for_old_keep, new_levels)

  if (!is.null(schema_groups)) new_levels <- schema_groups$new_levels

  dsem <- dim_semantics(x)
  controls_other <- any(vapply(dsem, function(sem) {
    applicability <- pa_dim_applicability(sem)
    !is.null(applicability) && identical(applicability$by, dim_nm)
  }, logical(1)))
  drop_target <- drop && length(new_levels) == 1L
  if (drop_target) {
    role <- if (identical(dim_nm, time_role(x))) "time" else
      if (identical(dim_nm, area_role(x))) "area" else NULL
    if (!is.null(role)) {
      cli::cli_abort(c(
        "Cannot drop dimension {.val {dim_nm}} because it has the required {role} role.",
        "i" = "Use {.arg drop = FALSE} to retain it."
      ))
    }
    if (controls_other) {
      cli::cli_abort(c(
        "Cannot drop dimension {.val {dim_nm}} because it controls another dimension's applicability.",
        "i" = "Use {.arg drop = FALSE} to retain it."
      ))
    }
  }

  schema_plan <- pa_collapse_schema_plan(
    x, dim_nm, old_labels[keep], new_levels, g, schema_groups,
    strict = strict, allow_overlap = allow_overlap
  )

  if (is.null(schema_plan)) pa_check_collapse_semantics(
    x = x,
    dim_nm = dim_nm,
    old_labels_keep = old_labels[keep],
    new_levels = new_levels,
    group_index = g,
    strict = strict,
    allow_overlap = allow_overlap
  )

  if (controls_other && !identical(as.character(old_labels[keep]), as.character(new_levels))) {
    cli::cli_abort("Changing labels of an applicability controller is not supported by {.fn collapse_dim}.")
  }

  # first cleanup
  rm(dim_names, old_labels, map_old_to_new, unmapped, new_for_old_keep)
  
  # ---- 3) Build mapping matrix M (old_keep -> new) ----
  M <- Matrix::sparseMatrix(
    i = seq_along(g),
    j = g,
    x = 1,
    dims = c(length(g), length(new_levels))
  )
  
  plan <- list(dn = dn, k = k, dim_nm = dim_nm, keep = keep,
    new_levels = new_levels, g = g, schema_plan = schema_plan, M = M,
    drop_target = drop_target, age_scheme_note = age_scheme_note)
  }
  if (prepare_only) return(plan)
  dn <- plan$dn; k <- plan$k; dim_nm <- plan$dim_nm; keep <- plan$keep
  new_levels <- plan$new_levels; g <- plan$g; schema_plan <- plan$schema_plan
  M <- plan$M; drop_target <- plan$drop_target; age_scheme_note <- plan$age_scheme_note
  # ---- 4) Permute so target dim is last, and subset to kept labels ----
  a <- x
  nd <- length(dim(a))
  
  perm <- c(setdiff(seq_len(nd), k), k)
  invperm <- match(seq_len(nd), perm)
  
  a_perm <- DelayedArray::aperm(a, perm)
  
  # subset last dim to kept old labels
  idx <- rep(list(TRUE), nd)
  idx[[nd]] <- keep
  a_perm <- do.call(`[`, c(list(a_perm), idx, list(drop = FALSE)))
  
  # ---- 5) Blockwise reduction into a temporary HDF5-backed sink ----
  d_perm <- dim(a_perm)
  n_old_keep <- d_perm[[nd]]
  n_new <- length(new_levels)
  
  d_new_perm <- c(d_perm[-nd], n_new)
  type_in <- if (is.null(reducer$type)) DelayedArray::type(a_perm) else reducer$type
  bytes_per <- pa_bytes_per_cell(type_in)
  blockdim_perm <- pa_collapse_blockdim(
    dim = if (is.null(schema_plan)) d_perm else c(d_perm[-nd], max(n_old_keep, n_new)),
    bytes_per = bytes_per,
    target_block_bytes = getOption("poparray.collapse_block_bytes", 64e6)
  )
  block_ranges <- lapply(seq_len(max(0L, nd - 1L)), function(i) {
    pa_make_block_ranges(d_perm[[i]], blockdim_perm[[i]])
  })

  sink <- HDF5Array::HDF5RealizationSink(
    dim = as.integer(d_new_perm),
    dimnames = NULL,
    type = type_in
  )

  for (block_idx in pa_iterate_block_ranges(block_ranges)) {
    src_idx <- c(block_idx, list(seq_len(n_old_keep)))
    block <- do.call(`[`, c(list(a_perm), src_idx, list(drop = FALSE)))
    block_arr <- as.array(block)
    block_dim <- dim(block_arr)
    n_row <- if (length(block_dim) == 1L) 1L else prod(block_dim[-nd])
    mat_old <- matrix(block_arr, nrow = n_row, ncol = n_old_keep)
    mat_old <- reducer$before(mat_old)
    if (na.rm) mat_old[is.na(mat_old)] <- 0
    mat_new <- if (is.null(schema_plan)) mat_old %*% M else
      pa_collapse_schema_block(mat_old, block_dim, block_idx, perm, schema_plan)
    mat_new <- reducer$after(mat_new)
    out_block <- array(mat_new, dim = c(block_dim[-nd], n_new))

    if (length(block_idx) == 0L) {
      starts <- integer()
      widths <- integer()
    } else {
      starts <- vapply(block_idx, function(idx) idx[[1L]], integer(1))
      widths <- vapply(block_idx, length, integer(1))
    }
    vp <- S4Arrays::ArrayViewport(
      as.integer(d_new_perm),
      IRanges::IRanges(start = c(starts, 1L), width = c(widths, n_new))
    )
    DelayedArray:::write_block(sink, vp, out_block)
  }

  arr_new_perm <- methods::as(sink, "DelayedArray")
  arr_new <- DelayedArray::aperm(arr_new_perm, invperm)
  
  # ---- 9) Update dimnames ----
  dn_new <- dn
  dn_new[[dim_nm]] <- new_levels
  if (!is.null(name) && is.character(name) && length(name) == 1L) {
    names(dn_new)[[k]] <- name
  }
  
  # Preserve time/area role metadata from the original object, adjusting for rename().
  time_dim_out <- time_role(x)
  area_dim_out <- area_role(x)
  if (!is.null(name) && is.character(name) && length(name) == 1L) {
    if (identical(time_role(x), dim_nm)) time_dim_out <- name
    if (identical(area_role(x), dim_nm)) area_dim_out <- name
  }

  dn_kept <- dn
  dn_kept[[dim_nm]] <- new_levels
  dsem <- dim_semantics(x)
  if (!is.null(schema_plan)) {
    dsem[[dim_nm]] <- pa_update_dim_semantics(
      dsem[[dim_nm]], applicability = schema_plan$result_applicability,
      notes = c(dsem[[dim_nm]]@notes,
        paste0("Schema-aware collapse of ", dim_nm, " to: ", paste(new_levels, collapse = ", ")))
    )
    # Target applicability already describes new labels; other entries still
    # require the normal subset handling.
    others <- setdiff(names(dsem), dim_nm)
    dsem[others] <- lapply(dsem[others], pa_subset_applicability,
      before_dimnames = dn, after_dimnames = dn_kept)
  } else {
    dsem <- subset_dim_semantics(dsem, dn, dn_kept)
  }
  if (!is.null(age_scheme_note)) {
    dsem[[dim_nm]] <- pa_update_dim_semantics(dsem[[dim_nm]],
      notes = c(dsem[[dim_nm]]@notes, age_scheme_note))
  }
  if (!is.null(name) && is.character(name) && length(name) == 1L && dim_nm %in% names(dsem)) {
    names(dsem)[names(dsem) == dim_nm] <- name
    dsem[[name]] <- pa_update_dim_semantics(dsem[[name]], dim_name = name)
    dsem <- lapply(dsem, function(sem) {
      applicability <- pa_dim_applicability(sem)
      if (!is.null(applicability) && identical(applicability$by, dim_nm)) {
        applicability$by <- name
        sem <- pa_update_dim_semantics(sem, applicability = applicability)
      }
      sem
    })
  }
  dsem <- dsem[names(dn_new)]
  source_out <- get_source(x)
  if (!is.null(schema_plan)) {
    source_out <- pa_normalize_source(source_out)
    source_out$note <- paste(c(source_out$note[nzchar(source_out$note)], paste0(
      "Schema-aware collapse of ", dim_nm, " to: ", paste(new_levels, collapse = ", "),
      "; source schemas ", if (schema_plan$source_schemas_differed) "differed" else "were uniform",
      "; source schema membership was resolved before reduction."
    )), collapse = "\n")
  }
  
  # ---- 10) Wrap into a new poparray ----
  if (drop_target) {
    dn_new <- dn_new[-k]
    dsem <- dsem[names(dn_new)]
    # Removing a singleton axis preserves cell order and remains delayed.
    dim(arr_new) <- unname(lengths(dn_new))
  }
  out <- new_poparray(
    x = arr_new,
    dimnames_list = dn_new,
    data_col = data_col(x),
    source = source_out,
    time_dim = time_dim_out,
    area_dim = area_dim_out,
    dim_semantics = dsem,
    group_vars = intersect(
      if (is.null(name)) x@group_vars else
        replace(x@group_vars, x@group_vars == dim_nm, name),
      names(dn_new))
  )
  
  # refresh age_iv if age.char changed (if you store it as attribute)
  if ("age.char" %in% names(dn_new) && !is.null(attr(out, "age_iv", exact = TRUE))) {
    attr(out, "age_iv") <- age_to_iv(dn_new[["age.char"]])
  }
  
  out
}  
# ---- helpers ----

normalize_groups <- function(groups, old_labels) {
  if (is.list(groups)) {
    if (is.null(names(groups)) || any(!nzchar(names(groups)))) {
      stop("If 'groups' is a list, it must be a named list of new group labels.", call. = FALSE)
    }
    olds <- unlist(groups, use.names = FALSE)
    if (anyDuplicated(olds)) {
      stop("An old label cannot be assigned to more than one output group.", call. = FALSE)
    }
    # list("0-4" = c("0","1","2","3","4"), ...)
    new <- rep(NA_character_, length(old_labels))
    for (nm in names(groups)) {
      hits <- old_labels %in% groups[[nm]]
      new[hits] <- nm
    }
    return(stats::setNames(new, old_labels))
  }
  
  if (is.factor(groups)) {
    if (length(groups) != length(old_labels)) {
      stop("If 'groups' is a factor, it must be same length as old labels.")
    }
    return(stats::setNames(as.character(groups), old_labels))
  }
  
  if (is.character(groups)) {
    if (is.null(names(groups))) {
      stop("If 'groups' is character, it must be a *named* vector old->new.")
    }
    new <- rep(NA_character_, length(old_labels))
    m <- match(old_labels, names(groups))
    new[!is.na(m)] <- unname(groups[m[!is.na(m)]])
    return(stats::setNames(new, old_labels))
  }
  
  stop("Unsupported 'groups' type: ", paste(class(groups), collapse = ", "))
}

defined_group_levels <- function(groups) {
  if (is.list(groups)) return(names(groups))
  if (is.factor(groups)) return(levels(groups))
  if (is.character(groups)) return(unique(unname(groups)))
  character()
}

pa_check_collapse_semantics <- function(x,
                                        dim_nm,
                                        old_labels_keep,
                                        new_levels,
                                        group_index,
                                        strict,
                                        allow_overlap) {
  if (isTRUE(allow_overlap)) {
    return(invisible(TRUE))
  }

  sem <- dim_semantics(x)[[dim_nm]]
  if (is.null(sem) || pa_is_partition(sem)) {
    return(invisible(TRUE))
  }

  unsafe_groups <- vapply(seq_along(new_levels), function(i) {
    labs <- old_labels_keep[group_index == i]
    length(labs) > 1L && pa_dim_has_overlap_risk(sem, labs, dimnames(x))
  }, logical(1))

  if (!any(unsafe_groups)) {
    return(invisible(TRUE))
  }

  msg <- c(
    "Unsafe collapse blocked for {.cls poparray}.",
    "i" = "Dimension {.val {dim_nm}} is not known to be a safe partition for grouped reduction.",
    "i" = "Unsafe output group(s): {.val {paste(new_levels[unsafe_groups], collapse = ', ')}}.",
    "i" = "Use {.code overlaps(x)} to inspect overlap risk and declared overlap levels.",
    "i" = "Use {.code drop_overlap_levels(x, dim = {encodeString(dim_nm, quote = '\"')})} to remove declared overlap levels, or filter to non-overlapping levels, then retry {.fn collapse_dim}.",
    "i" = "Set {.arg allow_overlap = TRUE} to bypass, or {.arg strict = FALSE} to warn and continue."
  )
  if (isTRUE(strict)) {
    cli::cli_abort(msg)
  }
  cli::cli_warn(msg)
  invisible(TRUE)
}

pa_collapse_blockdim <- function(dim, bytes_per, target_block_bytes = 64e6) {
  dim <- as.integer(dim)
  if (length(dim) == 1L) {
    return(dim)
  }

  target_cells <- max(1L, floor(as.numeric(target_block_bytes) / max(1, as.numeric(bytes_per))))
  out <- dim
  out[-length(out)] <- 1L
  if (prod(out) > target_cells) {
    stop(
      "collapse_dim(): target block size is too small to process the collapsed dimension safely. ",
      "Increase options(poparray.collapse_block_bytes = ...).",
      call. = FALSE
    )
  }

  grow_order <- seq_len(length(out) - 1L)
  grew <- TRUE
  while (isTRUE(grew)) {
    grew <- FALSE
    for (k in grow_order) {
      if (out[[k]] >= dim[[k]]) next
      cand <- out
      cand[[k]] <- min(dim[[k]], as.integer(cand[[k]] * 2L))
      if (prod(cand) <= target_cells) {
        out <- cand
        grew <- TRUE
      }
    }
  }
  out
}

pa_make_block_ranges <- function(n, block_size) {
  starts <- seq.int(1L, as.integer(n), by = max(1L, as.integer(block_size)))
  lapply(starts, function(start) {
    end <- min(as.integer(n), start + as.integer(block_size) - 1L)
    seq.int(start, end)
  })
}

pa_iterate_block_ranges <- function(block_ranges) {
  if (!length(block_ranges)) {
    return(list(list()))
  }
  idx_grid <- expand.grid(lapply(block_ranges, seq_along), KEEP.OUT.ATTRS = FALSE)
  lapply(seq_len(nrow(idx_grid)), function(i) {
    lapply(seq_along(block_ranges), function(k) {
      block_ranges[[k]][[idx_grid[[i, k]]]]
    })
  })
}


