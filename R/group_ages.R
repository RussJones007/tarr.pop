# -------------------------------------------------------------------------------------->
# Script: group_ages.R
# Description:
#   Age grouping uses interval semantics and the guarded blockwise collapse backend. Applicability-aware
#   grouping requires whole source intervals that exactly cover each target within a schema.
#
#   group_ages() builds age mappings; helpers resolve schema-specific contributors and route explicit level
#   mappings through collapse_dim(). Non-derivable schema targets remain missing rather than splitting
#   population counts.
#
# -------------------------------------------------------------------------------------->
# Author: Russ Jones
# Created: 2026-02-01 (first recorded Git commit)
# -------------------------------------------------------------------------------------->

#' Collapse age labels into coarser groups
#'
#' `group_ages()` is a specialization of [collapse_dim()] for age dimensions. It
#' maps existing age labels to `by`, then performs the grouped reduction
#' with the same semantic safety checks and blockwise backend processing used by
#' [collapse_dim()].
#'
#' With applicability metadata, each controller schema selects its own source
#' intervals. A target must have an exact applicable source interval or complete
#' coverage by whole source intervals, without gaps or unsafe overlap. An early
#' `85+` cannot be split to derive `90+`. Non-derivable target/schema combinations
#' produce `NA` with one summarized warning. Inapplicable cells are excluded
#' before summation; missing values in applicable contributors propagate normally.
#' Result applicability describes the derived groups. Uniform output domains
#' simplify to one full-span schema, preserving exact derivability for later
#' grouping of the result. Without applicability, partially covered targets error;
#' wholly unrepresented targets are omitted unless keep_empty is TRUE, when they error.
#' A missing denominator is never represented as zero.
#' Requested output intervals must not overlap, including when source overlap is
#' explicitly allowed. [agecraft::map_age_intervals()] identifies exact mappings.
#' When several mappings exist, a single directly matching applicable source
#' interval is preferred; other ambiguities error. Neither strict nor
#' allow_overlap permits an ambiguous or inexact interval mapping.
#'
#' @param pop A `poparray`.
#' @param by Numeric cut points, character age labels, an agecraft interval
#'   vector or an age scheme. Definitions are normalized by Agecraft. Numeric
#'   cut points are consecutive left-closed, right-open intervals; append Inf
#'   for an open-ended final interval. Fixed widths must be constructed in Agecraft.
#' @param age_groups Backward-compatible alias for by; do not supply both.
#' @param dimension_name Name of the age dimension. Defaults to `"age.char"`.
#' @param keep_empty Logical. Without applicability, unrepresented targets error
#'   when TRUE and are omitted otherwise. With applicability, requested targets
#'   are retained and non-derivable contexts receive NA.
#' @param strict Logical; when `TRUE` (default), unsafe grouped reductions are
#'   blocked. When `FALSE`, a warning is emitted and the grouping proceeds.
#' @param allow_overlap Logical; default `FALSE`. Set `TRUE` to explicitly allow
#'   grouping overlapping age categories.
#'
#' @returns A `poparray` with `dimension_name` collapsed to the requested age
#'   groups.
#' @export
#'
#' @examples
#' # Load a poparray, subset lazily, then group ages.
#' # census <- open_poparray(population$census.bureau$census)
#' # census <- dplyr::filter(census, year %in% c("2010", "2020"))
#' # census_age_grouped <- group_ages(census, agecraft::get_age_scheme("cdc_ilinet_2025"))
#' \dontrun{
#' values <- array(NA_real_, c(2, 1, 4), dimnames = list(
#'   year = c("2000", "2001"), area.name = "A",
#'   age.char = c("85+", "85-89", "90-94", "95+")))
#' values[1, 1, 1] <- 160
#' values[2, 1, 2:4] <- c(100, 40, 20)
#' pop <- as.poparray(values, filepath = tempfile(fileext = ".h5"))
#' semantics <- dim_semantics(pop)
#' semantics$age.char@applicability <- list(by = "year", schemas = list(
#'   list(from = NULL, through = "2000", levels = "85+"),
#'   list(from = "2001", through = NULL, levels = c("85-89", "90-94", "95+"))))
#' dim_semantics(pop) <- semantics
#' harmonized <- group_ages(pop, "85+")
#' }
group_ages <- function(pop,
                       by = NULL,
                       dimension_name = "age.char",
                       keep_empty = FALSE,
                       strict = TRUE,
                       allow_overlap = FALSE,
                       age_groups = NULL) {
  if (!is.null(age_groups)) {
    if (!is.null(by)) cli::cli_abort("Supply only one of {.arg by} and {.arg age_groups}.")
    by <- age_groups
  }
  validate_poparray(pop)
  groups <- pa_age_group_mapping(pop, dimension_name, by, keep_empty)
  collapse_dim(pop, dimension_name, groups, keep_empty = keep_empty,
    strict = strict, allow_overlap = allow_overlap)
}

# Normalize only definitions. Agecraft owns interval parsing and construction.
pa_normalize_age_intervals <- function(x) {
  if (agecraft::is_age_group(x)) {
    cli::cli_abort("Supply age interval definitions, not age_group assignments.")
  }
  if (is.null(x)) cli::cli_abort("Supply age interval definitions in {.arg by}.")
  if (agecraft::is_age_scheme(x) || agecraft::is_age_interval(x)) {
    x <- agecraft::interval_definitions(x)
  } else {
    if (is.numeric(x) && length(x) == 1L) {
      cli::cli_abort("A single numeric width must be expanded using agecraft before grouping.")
    }
    x <- agecraft::as_age_interval(x, unit = "year")
  }
  u <- units(x)
  if (!is.null(u) && !identical(as.character(u), "year")) {
    cli::cli_abort("Population age intervals must use years; no approximate unit conversion is performed.")
  }
  x <- agecraft::as_age_interval(x, unit = "year")
  if (!length(x) || anyNA(ivs::iv_start(x)) || anyNA(ivs::iv_end(x))) {
    cli::cli_abort("Requested age intervals must be nonempty and nonmissing.")
  }
  if (agecraft::has_overlaps(x)) {
    cli::cli_abort("Requested age groups must not overlap.")
  }
  # Canonical completed-age labels remain usable by the cube's semantic parser.
  agecraft::age_interval(start = ivs::iv_start(x), end = ivs::iv_end(x), unit = "year")
}

pa_is_age_definition <- function(x) {
  agecraft::is_age_group(x) || agecraft::is_age_interval(x) ||
    agecraft::is_age_scheme(x) || is.numeric(x) ||
    (is.character(x) && is.null(names(x)))
}

# A compact, human-readable snapshot, not a mutable reference to a registry.
pa_age_scheme_note <- function(x) {
  if (!agecraft::is_age_scheme(x)) return(NULL)
  fields <- c("id", "name", "version", "organization", "source", "reference")
  parts <- vapply(fields, function(field) {
    value <- x[[field]]
    if (is.null(value) || !length(value)) return("")
    paste0(field, "=", paste(value, collapse = ", "))
  }, character(1))
  paste0("Agecraft scheme: ", paste(parts[nzchar(parts)], collapse = "; "))
}

pa_age_group_mapping <- function(pop, dimension_name, by, keep_empty = FALSE) {
  dn <- dimnames(pop)
  if (!dimension_name %in% names(dn)) {
    cli::cli_abort("Dimension {.val {dimension_name}} was not found in {.cls poparray}.")
  }
  if (!tp_is_age_dimension(pop, dimension_name)) {
    cli::cli_abort("Interval grouping requires an age dimension with age semantics.")
  }
  scheme_note <- pa_age_scheme_note(by)
  target <- pa_normalize_age_intervals(by)
  targets <- as.character(target)
  if (anyDuplicated(targets)) cli::cli_abort("Requested age intervals must have unique labels.")
  # Source cube ages are completed years. Fractional numeric labels are not yet
  # supported by the cube metadata contract.
  if (any(ivs::iv_start(target) != floor(ivs::iv_start(target))) ||
      any(ivs::iv_end(target) != floor(ivs::iv_end(target)))) {
    cli::cli_abort("Population age targets must have whole-year boundaries.")
  }
  applicability <- pa_dim_applicability(dim_semantics(pop)[[dimension_name]])
  if (!is.null(applicability)) {
    contributors <- lapply(applicability$schemas, function(schema) {
      pa_age_interval_plan(schema$levels, target)$contributors
    })
    grouping <- stats::setNames(rep(list(character()), length(targets)), targets)
    attr(grouping, "pa_schema_groups") <- list(
      new_levels = targets, contributors = contributors
    )
    attr(grouping, "pa_age_scheme_note") <- scheme_note
    return(grouping)
  }

  levels <- dn[[dimension_name]]
  plan <- pa_age_interval_plan(levels, target)
  grouping <- stats::setNames(plan$contributors, targets)
  empty <- lengths(grouping) == 0L
  if (any(empty)) {
    partial <- targets[empty & plan$represented]
    if (length(partial)) {
      cli::cli_abort("Cannot derive exact population coverage for age groups: {.val {partial}}.")
    }
    if (keep_empty) {
      cli::cli_abort("Cannot retain unrepresented age groups as zero population: {.val {targets[empty]}}.")
    }
    grouping <- grouping[!empty]
  }
  if (!length(grouping)) cli::cli_abort("No requested age group has exact source coverage.")
  attr(grouping, "pa_age_target_levels") <- names(grouping)
  attr(grouping, "pa_age_scheme_note") <- scheme_note
  grouping
}

# Map all targets together using metadata only. Agecraft determines exact
# derivability and alternatives; tarr.pop selects a population mapping.
pa_age_interval_plan <- function(levels, target) {
  result <- agecraft::map_age_intervals(
    source = as.character(levels), target = target, unit = "year")
  mapping <- result$mapping
  indices <- mapping$source_indices

  # Retain the existing preference for a single applicable published aggregate
  # over recombining its subgroups. Never select the first of duplicate direct
  # matches or an arbitrary alternative tiling.
  ambiguous <- which(mapping$status == "ambiguous")
  if (length(ambiguous)) {
    direct <- lengths(mapping$exact_match_indices) == 1L
    unresolved <- ambiguous[!direct[ambiguous]]
    if (length(unresolved)) {
      labels <- as.character(result$target)[unresolved]
      cli::cli_abort(c(
        "Ambiguous population age mappings for: {.val {labels}}.",
        "i" = "Filter source age levels to one valid representation before grouping."
      ))
    }
    for (i in ambiguous) indices[[i]] <- mapping$exact_match_indices[[i]]
  }

  list(
    contributors = lapply(indices, function(i) levels[i]),
    represented = lengths(mapping$contained_indices) > 0L |
      lengths(mapping$partial_indices) > 0L
  )
}

# Retain the small single-target helper for internal callers and tests.
pa_age_contributors <- function(levels, target) {
  target <- pa_normalize_age_intervals(target)
  if (length(target) != 1L) cli::cli_abort("Expected exactly one target age interval.")
  pa_age_interval_plan(levels, target)$contributors[[1L]]
}

#' Group a poparray dimension by level mappings
#'
#' Internal wrapper around [collapse_dim()] that preserves the older helper API
#' while routing all grouped reductions through the current `poparray`
#' implementation.
#'
#' @param arr A `poparray`.
#' @param dim_name Name of the dimension to group.
#' @param groups Group specification accepted by [collapse_dim()].
#' @param keep_unmapped What to do with source levels not present in `groups`:
#'   `"error"`, `"drop"`, `"keep"`, or `"other"`.
#' @param other_label Label used when `keep_unmapped = "other"`.
#' @param strict Logical; when `TRUE` (default), unsafe grouped reductions are
#'   blocked. When `FALSE`, a warning is emitted and the grouping proceeds.
#' @param allow_overlap Logical; default `FALSE`. Set `TRUE` to explicitly allow
#'   grouping overlapping categories.
#'
#' @returns A `poparray`.
group_array_by_levels <- function(arr,
                                  dim_name,
                                  groups,
                                  keep_unmapped = c("error", "drop", "keep", "other"),
                                  other_label = "Other",
                                  strict = TRUE,
                                  allow_overlap = FALSE) {
  validate_poparray(arr)
  keep_unmapped <- match.arg(keep_unmapped)

  dn <- dimnames(arr)
  if (!dim_name %in% names(dn)) {
    cli::cli_abort("Dimension {.val {dim_name}} was not found in {.cls poparray}.")
  }
  old_levels <- dn[[dim_name]]
  mapped <- normalize_groups(groups, old_levels)
  unmapped <- is.na(mapped)

  if (any(unmapped)) {
    if (identical(keep_unmapped, "error")) {
      cli::cli_abort(c(
        "Unmapped levels remain in {.val {dim_name}}.",
        "i" = "Examples: {.val {paste(utils::head(old_levels[unmapped], 10L), collapse = ', ')}}.",
        "i" = "Add these levels to {.arg groups}, or choose {.code keep_unmapped = \"keep\"}, {.code keep_unmapped = \"other\"}, or {.code keep_unmapped = \"drop\"} to handle them explicitly."
      ))
    }
    if (identical(keep_unmapped, "keep")) {
      mapped[unmapped] <- old_levels[unmapped]
    }
    if (identical(keep_unmapped, "other")) {
      mapped[unmapped] <- other_label
    }
  }

  collapse_dim(
    x = arr,
    dim = dim_name,
    groups = mapped,
    strict = strict,
    allow_overlap = allow_overlap
  )
}
