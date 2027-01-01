# -------------------------------------------------------------------------------------->
# Script: open_pop_array.r
# Description:
#   Each HDF5 cube's embedded metadata is authoritative; registries and metadata caches support discovery
#   without replacing the stored contract.
#
#   open_poparray() opens a registered series or explicit file as a delayed cube, with optional checkout.
#   Registry APIs build or refresh discovery data; helpers read and validate labels, roles, semantics,
#   applicability, and provenance. open_tarr_pop() provides the compatibility entry point.
#
# -------------------------------------------------------------------------------------->
# Author: Russ Jones
# Created: 2026-02-01 (first recorded Git commit)
# -------------------------------------------------------------------------------------->

#' Resolve extdata directory for this package
#'
#' @param strict Logical; error if the directory cannot be located.
#'
#' @return Absolute path to extdata directory.
#' @keywords internal
resolve_extdata_dir <- function(strict = TRUE) {
  pkg <- utils::packageName()
  if (length(pkg) == 1L && !is.na(pkg) && nzchar(pkg)) {
    ext <- system.file("extdata", package = pkg)
    if (nzchar(ext) && dir.exists(ext)) {
      return(ext)
    }
  }

  local_ext <- file.path(getwd(), "inst", "extdata")
  if (dir.exists(local_ext)) {
    return(normalizePath(local_ext, winslash = "/", mustWork = TRUE))
  }

  if (isTRUE(strict)) {
    stop("Could not locate package extdata directory.")
  }

  NULL
}

#' Read a scalar metadata value from HDF5
#'
#' @param path HDF5 file path.
#' @param name HDF5 dataset path.
#'
#' @return Length-1 character scalar.
#' @keywords internal
h5_read_scalar_chr <- function(path, name) {
  val <- rhdf5::h5read(path, name)
  as.character(val[[1L]])
}

h5_inventory <- function(path) {
  checkmate::assert_string(path, min.chars = 1)
  args <- list(file = path)
  if ("datasetinfo" %in% names(formals(rhdf5::h5ls))) {
    args$datasetinfo <- FALSE
  }
  do.call(rhdf5::h5ls, args)
}

cube_info_has_entry <- function(info, dataset, otype = NULL) {
  if (!is.data.frame(info) || !all(c("group", "name") %in% names(info))) {
    cli::cli_abort("{.arg info} must be an HDF5 inventory data frame from {.fn h5_inventory}.")
  }
  checkmate::assert_string(dataset, min.chars = 1)
  ds <- if (startsWith(dataset, "/")) dataset else paste0("/", dataset)
  grp <- dirname(ds)
  if (identical(grp, ".")) grp <- "/"
  nm <- basename(ds)
  found <- info$group == grp & info$name == nm
  if (!is.null(otype) && "otype" %in% names(info)) {
    found <- found & info$otype == otype
  }
  any(found)
}

h5_dataset_exists <- function(info, dataset) {
  cube_info_has_entry(info, dataset, otype = "H5I_DATASET")
}

h5_group_exists <- function(info, group) {
  cube_info_has_entry(info, group, otype = "H5I_GROUP")
}

#' Read scalar metadata if present
#'
#' @param path HDF5 file path.
#' @param name HDF5 dataset path.
#'
#' @return Length-1 character scalar or NULL.
#' @keywords internal
h5_read_scalar_chr_if_present <- function(path, name, info = NULL) {
  if (is.null(info)) {
    info <- h5_inventory(path)
  }
  if (!h5_dataset_exists(info, name)) return(NULL)
  h5_read_scalar_chr(path, name)
}

#' Check if a file has the cube metadata schema
#'
#' @param path HDF5 file path.
#'
#' @return Logical scalar.
#' @keywords internal
h5_has_cube_schema <- function(path, info = NULL) {
  if (is.null(info)) {
    info <- tryCatch(h5_inventory(path), error = function(e) NULL)
  }
  if (is.null(info)) {
    return(FALSE)
  }
  has_pop <- h5_dataset_exists(info, "cube/population")
  has_dim_order <- h5_dataset_exists(info, "cube/metadata/dim_order")
  has_dimnames <- h5_group_exists(info, "cube/metadata/dimnames")
  has_time <- h5_dataset_exists(info, "cube/metadata/roles/time")
  has_area <- h5_dataset_exists(info, "cube/metadata/roles/area")
  has_pop && has_dim_order && has_dimnames && has_time && has_area
}

#' Read one series index row from canonical metadata
#'
#' @param path HDF5 file path.
#'
#' @return One-row data.frame.
#' @keywords internal
read_series_row <- function(path, info = NULL) {
  if (is.null(info)) {
    info <- h5_inventory(path)
  }

  series_id <- h5_read_scalar_chr_if_present(path, "cube/metadata/series_id", info = info)
  if (is.null(series_id) || !nzchar(series_id)) {
    series_id <- h5_read_scalar_chr_if_present(path, "cube/metadata/source/note", info = info)
  }
  if (is.null(series_id) || !nzchar(series_id)) {
    series_id <- h5_read_scalar_chr_if_present(path, "cube/metadata/registry/series_id", info = info)
  }
  if (is.null(series_id) || !nzchar(series_id)) {
    series_id <- tools::file_path_sans_ext(basename(path))
  }

  out <- data.frame(
    series_id = as.character(series_id),
    filepath = normalizePath(path, winslash = "/", mustWork = TRUE),
    filename = basename(path),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  geo <- h5_read_scalar_chr_if_present(path, "cube/metadata/geo", info = info)
  if (is.null(geo) || !nzchar(geo)) {
    geo <- h5_read_scalar_chr_if_present(path, "cube/metadata/registry/geo", info = info)
  }
  if (!is.null(geo) && nzchar(geo)) out$geo <- as.character(geo)

  ext_year <- h5_read_scalar_chr_if_present(path, "cube/metadata/extendable_year", info = info)
  if (is.null(ext_year) || !nzchar(ext_year)) {
    ext_year <- h5_read_scalar_chr_if_present(path, "cube/metadata/registry/extendable_year", info = info)
  }
  if (!is.null(ext_year) && nzchar(ext_year)) out$extendable_year <- as.character(ext_year)

  source <- h5_read_scalar_chr_if_present(path, "cube/metadata/source/source", info = info)
  if (!is.null(source) && nzchar(source)) out$source <- as.character(source)

  population_type <- h5_read_scalar_chr_if_present(path, "cube/metadata/source/population_type", info = info)
  if (!is.null(population_type) && nzchar(population_type)) out$population_type <- as.character(population_type)

  out
}

#' Backward-compatible alias for legacy registry row reader
#'
#' @param path HDF5 file path.
#'
#' @return One-row data.frame.
#' @keywords internal
read_registry_row <- function(path) {
  read_series_row(path)
}

cube_registry_inventory <- function(root = resolve_cube_dir()) {
  scan_dir <- resolve_cube_base_dir(root)
  files <- sort(list.files(
    scan_dir,
    pattern = "\\.(h5|hdf5)$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  ))

  if (length(files) == 0L) {
    return(data.frame(
      filepath = character(),
      filename = character(),
      file_created = as.POSIXct(character()),
      file_modified = as.POSIXct(character()),
      stringsAsFactors = FALSE,
      check.names = FALSE
    ))
  }

  files <- normalizePath(files, winslash = "/", mustWork = TRUE)
  info <- file.info(files)

  data.frame(
    filepath = files,
    filename = basename(files),
    file_created = as.POSIXct(info$ctime, origin = "1970-01-01", tz = "UTC"),
    file_modified = as.POSIXct(info$mtime, origin = "1970-01-01", tz = "UTC"),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

.cube_registry_inventory_memoised <- memoise::memoise(
  cube_registry_inventory,
  cache = memoise::cache_memory()
)

read_cube_registry_cache <- function(cache_file) {
  if (is.null(cache_file) || !file.exists(cache_file)) {
    return(NULL)
  }

  out <- tryCatch(suppressWarnings(readRDS(cache_file)), error = function(e) NULL)
  if (!is.data.frame(out)) {
    return(NULL)
  }

  req <- c("series_id", "filepath", "filename")
  if (!all(req %in% names(out))) {
    return(NULL)
  }

  out$series_id <- as.character(out$series_id)
  out$filepath <- as.character(out$filepath)
  out$filename <- as.character(out$filename)
  out
}

write_cube_registry_cache <- function(registry, cache_file) {
  if (is.null(cache_file)) {
    return(invisible(registry))
  }

  dir.create(dirname(cache_file), recursive = TRUE, showWarnings = FALSE)
  saveRDS(registry, cache_file)
  invisible(registry)
}

# Series registry lookup reads the lightweight persisted index only. Rebuilding
# the index is explicit through rebuild_poparray_registry().
.cube_metadata_cache <- new.env(parent = emptyenv())
.tarr_series_registry_cache <- memoise::cache_memory()

cube_metadata_path_cache_key <- function(path) {
  checkmate::assert_string(path, min.chars = 1)
  paste("path", enc2utf8(as.character(path)), sep = "::")
}

cube_metadata_cache_key <- function(path) {
  info <- file.info(path)
  if (!isTRUE(file.exists(path)) || is.na(info$mtime[[1L]])) {
    stop("HDF5 file not found for metadata cache: ", path)
  }

  paste(
    normalizePath(path, winslash = "/", mustWork = TRUE),
    format(info$mtime[[1L]], tz = "UTC", usetz = TRUE),
    sep = "::"
  )
}

get_cube_metadata <- function(path, info = NULL) {
  if (is.null(info)) {
    info <- h5_inventory(path)
  }
  dim_order <- as.character(rhdf5::h5read(path, "cube/metadata/dim_order"))

  dimnames <- lapply(dim_order, function(d) {
    as.character(rhdf5::h5read(path, paste0("cube/metadata/dimnames/", d)))
  })
  names(dimnames) <- dim_order

  meta <- list(
    path = normalizePath(path, winslash = "/", mustWork = TRUE),
    info = info,
    dim_order = dim_order,
    dimnames = dimnames,
    roles = list(
      time = h5_read_scalar_chr(path, "cube/metadata/roles/time"),
      area = h5_read_scalar_chr(path, "cube/metadata/roles/area"),
      strata = as.character(rhdf5::h5read(path, "cube/metadata/roles/strata"))
    ),
    source = c(
      note = h5_read_scalar_chr(path, "cube/metadata/source/note"),
      source = h5_read_scalar_chr(path, "cube/metadata/source/source"),
      updated = h5_read_scalar_chr(path, "cube/metadata/source/updated"),
      population_type = h5_read_scalar_chr(path, "cube/metadata/source/population_type")
    ),
    data_col = {
      val <- h5_read_scalar_chr_if_present(path, "cube/metadata/data_col", info = info)
      if (is.null(val) || !nzchar(val)) "population" else val
    }
  )

  meta$dim_semantics <- parse_dim_semantics_from_meta(
    meta = meta,
    dim_order = meta$dim_order,
    time_dim = meta$roles$time,
    area_dim = meta$roles$area
  )

  meta
}

assign_cube_metadata_cache <- function(meta, keys = character()) {
  keys <- unique(c(keys, cube_metadata_path_cache_key(meta$path)))
  for (key in keys) {
    assign(key, meta, envir = .cube_metadata_cache)
  }
  invisible(meta)
}

get_cube_metadata_cached <- function(path, refresh = FALSE, info = NULL) {
  path_key <- cube_metadata_path_cache_key(path)

  if (!isTRUE(refresh) && exists(path_key, envir = .cube_metadata_cache, inherits = FALSE)) {
    return(get(path_key, envir = .cube_metadata_cache, inherits = FALSE))
  }

  mtime_key <- cube_metadata_cache_key(path)
  if (exists(mtime_key, envir = .cube_metadata_cache, inherits = FALSE)) {
    meta <- get(mtime_key, envir = .cube_metadata_cache, inherits = FALSE)
    assign_cube_metadata_cache(meta, keys = c(path_key, mtime_key))
    return(meta)
  }

  meta <- get_cube_metadata(path, info = info)
  assign_cube_metadata_cache(meta, keys = c(path_key, mtime_key))
  meta
}

#' Read optional applicability using the already cached HDF5 inventory
#' @param meta Cached cube metadata including path and inventory.
#' @param base Dimension semantic metadata group.
#' @return Applicability list, or NULL for legacy cubes.
#' @keywords internal
#' @noRd
read_dim_applicability <- function(meta, base) {
  path <- paste0(base, "/applicability")
  if (!h5_group_exists(meta$info, path)) return(NULL)
  by <- h5_read_scalar_chr(meta$path, paste0(path, "/by"))
  n <- rhdf5::h5read(meta$path, paste0(path, "/n_schemas"))
  if (!is.numeric(n) || length(n) != 1L || !is.finite(n) || n < 0 || n > .Machine$integer.max || n != as.integer(n)) {
    cli::cli_abort("Invalid applicability schema count in {.val {path}}.")
  }
  schemas <- lapply(seq_len(n), function(i) {
    schema_path <- paste0(path, "/schemas/", i)
    read_boundary <- function(field) {
      value <- as.character(rhdf5::h5read(meta$path, paste0(schema_path, "/", field)))
      if (!length(value)) NULL else value
    }
    list(
      from = read_boundary("from"),
      through = read_boundary("through"),
      levels = as.character(rhdf5::h5read(meta$path, paste0(schema_path, "/levels")))
    )
  })
  list(by = by, schemas = schemas)
}

read_dim_semantics_entry <- function(meta, base, dim_name_fallback) {
  path <- meta$path
  info <- meta$info

  read_if_present <- function(field) {
    ds <- paste0(base, "/", field)
    if (h5_dataset_exists(info, ds)) {
      h5_read_scalar_chr(path, ds)
    } else {
      NULL
    }
  }

  list(
    dim_name = read_if_present("dim_name") %||% dim_name_fallback,
    domain = h5_read_scalar_chr(path, paste0(base, "/domain")),
    scale_type = h5_read_scalar_chr(path, paste0(base, "/scale_type")),
    partition_type = h5_read_scalar_chr(path, paste0(base, "/partition_type")),
    validated = tolower(h5_read_scalar_chr(path, paste0(base, "/validated"))) == "true",
    overlap_levels = if (h5_dataset_exists(info, paste0(base, "/overlap_levels"))) {
      as.character(rhdf5::h5read(path, paste0(base, "/overlap_levels")))
    } else {
      character()
    },
    applicability = read_dim_applicability(meta, base),
    notes = if (h5_dataset_exists(info, paste0(base, "/notes"))) {
      as.character(rhdf5::h5read(path, paste0(base, "/notes")))
    } else {
      character()
    }
  )
}

parse_dim_semantics_from_meta <- function(meta, dim_order = meta$dim_order, time_dim, area_dim) {
  has_group <- h5_group_exists(meta$info, "cube/metadata/dim_semantics")
  if (!isTRUE(has_group)) {
    cli::cli_abort(
      "Missing required metadata group {.val cube/metadata/dim_semantics}. This cube must be migrated before opening."
    )
  }

  out <- lapply(dim_order, function(d) {
    base <- paste0("cube/metadata/dim_semantics/", d)

    new_fields <- c("dim_name", "domain", "scale_type", "partition_type", "validated", "overlap_levels", "notes")
    has_new <- all(vapply(new_fields, function(fld) {
      h5_dataset_exists(meta$info, paste0(base, "/", fld))
    }, logical(1)))

    if (isTRUE(has_new)) {
      entry <- read_dim_semantics_entry(meta, base, d)

      return(new_dim_semantics(
        dim_name = entry$dim_name,
        domain = entry$domain,
        scale_type = entry$scale_type,
        partition_type = entry$partition_type,
        validated = entry$validated,
        overlap_levels = entry$overlap_levels,
        notes = entry$notes,
        applicability = entry$applicability
      ))
    }

    legacy_fields <- c("class", "validated")
    for (fld in legacy_fields) {
      ds <- paste0(base, "/", fld)
      if (!h5_dataset_exists(meta$info, ds)) {
        cli::cli_abort("Missing dim_semantics dataset {.val {ds}}.")
      }
    }

    cls <- h5_read_scalar_chr(meta$path, paste0(base, "/class"))
    pt <- switch(cls, partition = "partition", set = "set", "unknown")
    new_dim_semantics(
      dim_name = d,
      domain = pa_default_dim_domain(d, time_dim, area_dim),
      scale_type = pa_default_dim_scale_type(d, time_dim),
      partition_type = pt,
      validated = tolower(h5_read_scalar_chr(meta$path, paste0(base, "/validated"))) == "true",
      overlap_levels = character(),
      notes = character()
    )
  })
  names(out) <- dim_order
  out
}

reset_poparray_cache <- function() {
  rm(list = ls(envir = .cube_metadata_cache, all.names = TRUE), envir = .cube_metadata_cache)
  memoise::forget(.cube_registry_inventory_memoised)
  memoise::forget(.tarr_series_registry_memoised)
  invisible(TRUE)
}

.tarr_series_registry_impl <- function(cube_dir) {
  cache_file <- cube_registry_cache_file(cube_dir)
  reg <- read_cube_registry_cache(cache_file)
  if (is.null(reg)) {
    cli::cli_abort(c(
      "No poparray registry was found for cube storage.",
      "i" = "Call {.fn rebuild_poparray_registry} after adding, removing, or changing cubes.",
      "i" = "Call {.fn init_cubes} to initialize a new cube storage root."
    ))
  }

  if (anyNA(reg$series_id) || any(!nzchar(reg$series_id))) {
    cli::cli_abort("The poparray registry contains blank or missing {.field series_id} values.")
  }

  dup <- unique(reg$series_id[duplicated(reg$series_id)])
  if (length(dup) > 0L) {
    cli::cli_abort("Duplicate {.field series_id} values in poparray registry: {.val {dup}}.")
  }

  reg
}

build_poparray_registry <- function(cube_dir, inventory = cube_registry_inventory(cube_dir)) {
  checkmate::assert_string(cube_dir, min.chars = 1)
  if (nrow(inventory) == 0L) {
    return(data.frame(stringsAsFactors = FALSE))
  }

  scans <- lapply(inventory$filepath, function(path) {
    info <- tryCatch(h5_inventory(path), error = function(e) NULL)
    list(
      path = path,
      info = info,
      has_schema = h5_has_cube_schema(path, info = info)
    )
  })

  keep <- vapply(scans, `[[`, logical(1), "has_schema")
  inventory <- inventory[keep, , drop = FALSE]
  scans <- scans[keep]
  if (length(scans) == 0L) {
    cli::cli_abort("No migrated cubes with /cube/metadata were found in cube storage.")
  }

  rows <- lapply(scans, function(scan) read_series_row(scan$path, info = scan$info))
  reg <- dplyr::bind_rows(rows)
  reg <- dplyr::left_join(
    reg,
    inventory,
    by = c("filepath", "filename")
  )
  if ("series_id" %in% names(reg)) {
    reg <- reg[order(reg$series_id), , drop = FALSE]
  }
  rownames(reg) <- NULL
  reg
}

resolve_registry_filepath <- function(row, root = resolve_cube_dir()) {
  if (!is.data.frame(row) || nrow(row) != 1L) {
    cli::cli_abort("{.arg row} must be one registry row.")
  }

  candidates <- character()
  if ("filepath" %in% names(row) && nzchar(as.character(row$filepath[[1L]]))) {
    candidates <- c(candidates, as.character(row$filepath[[1L]]))
  }
  if ("filename" %in% names(row) && nzchar(as.character(row$filename[[1L]]))) {
    candidates <- c(candidates, file.path(resolve_cube_base_dir(root), as.character(row$filename[[1L]])))
  }

  candidates <- unique(candidates)
  found <- candidates[file.exists(candidates)]
  if (length(found) == 0L) {
    sid <- if ("series_id" %in% names(row)) as.character(row$series_id[[1L]]) else NA_character_
    cli::cli_abort(c(
      "The HDF5 file registered for series {.val {sid}} was not found.",
      "i" = "Call {.fn rebuild_poparray_registry} after moving, removing, or replacing cube files."
    ))
  }

  normalizePath(found[[1L]], winslash = "/", mustWork = TRUE)
}

.tarr_series_registry_memoised <- memoise::memoise(
  .tarr_series_registry_impl,
  cache = .tarr_series_registry_cache
)

tarr_series_registry <- function(root = resolve_cube_dir()) {
  cube_dir <- normalizePath(root, winslash = "/", mustWork = TRUE)
  .tarr_series_registry_memoised(cube_dir)
}

#' Ask before an expensive registry rebuild after a lookup failure
#' @return TRUE only after an explicit interactive yes.
#' @keywords internal
#' @noRd
confirm_registry_rebuild <- function() {
  if (!interactive()) return(FALSE)
  answer <- readline("Rebuild the registry now? [y/N]: ")
  tolower(trimws(answer)) %in% c("y", "yes")
}

#' Resolve a registered series, offering one explicit recovery attempt
#' @param series_id Registered series identifier.
#' @param root Cube storage root.
#' @param interactive_session Whether to offer interactive recovery.
#' @return Path to the selected cube. No population values are read.
#' @keywords internal
#' @noRd
resolve_series_filepath <- function(series_id, root, interactive_session = interactive()) {
  lookup <- function() {
    reg <- tarr_series_registry(root)
    row <- reg[reg$series_id == series_id, , drop = FALSE]
    if (nrow(row) == 0L) {
      cli::cli_abort("Unknown {.field series_id}: {.val {series_id}}.")
    }
    if (nrow(row) > 1L) {
      cli::cli_abort("Duplicate registry rows found for {.field series_id}: {.val {series_id}}.")
    }
    resolve_registry_filepath(row, root = root)
  }

  failure <- tryCatch(lookup(), error = identity)
  if (!inherits(failure, "error")) return(failure)

  recovery <- c(
    "Could not locate the requested population series using the registry.",
    "i" = conditionMessage(failure),
    "!" = "Rebuilding the registry may take several minutes over a VPN."
  )
  if (isTRUE(interactive_session)) {
    cli::cli_warn(recovery)
    if (confirm_registry_rebuild()) {
      rebuild_poparray_registry(root)
      # Retry once, outside the handler: persistent failures never prompt again.
      return(lookup())
    }
  }
  cli::cli_abort(c(
    recovery,
    "i" = "To rebuild explicitly, call {.code rebuild_poparray_registry(root = cube_path())}, then retry."
  ), parent = failure)
}

#' Rebuild the lightweight poparray registry
#'
#' Scans the active cube storage `base/` directory for HDF5 cubes, reads only
#' the metadata needed to identify and locate each series, and writes the
#' lightweight registry to `cache/cube_registry.rds`.
#'
#' The authoritative dimensional metadata and `DimSemantics` remain inside each
#' HDF5 cube and are not duplicated into the registry.
#'
#' @param root Cube storage root. Defaults to the active [cube_path()].
#'
#' @return A data.frame with one row per registered series.
#' @export
rebuild_poparray_registry <- function(root = resolve_cube_dir()) {
  cube_dir <- normalizePath(root, winslash = "/", mustWork = TRUE)
  inventory <- cube_registry_inventory(cube_dir)
  reg <- build_poparray_registry(cube_dir, inventory = inventory)
  write_cube_registry_cache(reg, cube_registry_cache_file(cube_dir, create = TRUE))
  memoise::forget(.cube_registry_inventory_memoised)
  memoise::forget(.tarr_series_registry_memoised)
  reg
}

#' Read dimnames metadata from migrated cube
#'
#' @param path HDF5 file path.
#' @param info Optional HDF5 inventory data frame from `h5_inventory()`.
#'
#' @return Named list of character vectors.
#' @keywords internal
read_dimnames_from_cube <- function(path, meta = NULL, info = NULL) {
  if (is.null(meta)) {
    meta <- get_cube_metadata_cached(path, info = info)
  }
  meta$dimnames
}

#' Read dimension roles metadata from migrated cube
#'
#' @param path HDF5 file path.
#' @param info Optional HDF5 inventory data frame from `h5_inventory()`.
#'
#' @return Named list with time, area, strata.
#' @keywords internal
read_roles_from_cube <- function(path, meta = NULL, info = NULL) {
  if (is.null(meta)) {
    meta <- get_cube_metadata_cached(path, info = info)
  }
  meta$roles
}

#' Read source metadata from migrated cube
#'
#' @param path HDF5 file path.
#' @param info Optional HDF5 inventory data frame from `h5_inventory()`.
#'
#' @return Named character vector with source fields.
#' @keywords internal
read_source_from_cube <- function(path, meta = NULL, info = NULL) {
  if (is.null(meta)) {
    meta <- get_cube_metadata_cached(path, info = info)
  }
  meta$source
}

#' Read data column metadata from migrated cube
#'
#' @param path HDF5 file path.
#' @param info Optional HDF5 inventory data frame from `h5_inventory()`.
#'
#' @return Length-1 character scalar.
#' @keywords internal
read_data_col_from_cube <- function(path, meta = NULL, info = NULL) {
  if (is.null(meta)) {
    meta <- get_cube_metadata_cached(path, info = info)
  }
  meta$data_col
}

#' Read dim_semantics metadata from migrated cube
#'
#' @param path HDF5 file path.
#' @param dim_order Character dimension order vector.
#' @param time_dim Time role dimension name.
#' @param area_dim Area role dimension name.
#' @param info Optional HDF5 inventory data frame from `h5_inventory()`.
#'
#' @return Named list with one semantic entry per dimension.
#' @keywords internal
read_dim_semantics_from_cube <- function(path, dim_order, time_dim, area_dim, meta = NULL, info = NULL) {
  if (is.null(meta)) {
    if (is.null(info)) {
      info <- h5_inventory(path)
    }
    meta <- list(
      path = normalizePath(path, winslash = "/", mustWork = TRUE),
      info = info,
      dim_semantics = NULL
    )
  }
  if (!is.null(meta$dim_semantics)) {
    return(meta$dim_semantics)
  }

  parse_dim_semantics_from_meta(meta = meta, dim_order = dim_order, time_dim = time_dim, area_dim = area_dim)
}

#' Validate migrated dimnames against cube dimensions
#'
#' @param h5_handle Delayed HDF5Array handle.
#' @param dimn Named dimnames list.
#' @param series_id Series identifier.
#'
#' @return Invisibly TRUE.
#' @keywords internal
validate_labels_against_cube <- function(h5_handle, dimn, series_id) {
  d <- dim(h5_handle)
  if (length(d) != length(dimn)) {
    stop(
      "Dimension count mismatch for series '", series_id,
      "': cube=", length(d), ", metadata=", length(dimn), "."
    )
  }
  lens <- vapply(dimn, length, integer(1))
  if (!all(as.integer(d) == as.integer(lens))) {
    stop(
      "Dimension length mismatch for series '", series_id, "': cube dim() ",
      paste(d, collapse = " x "), " vs metadata ",
      paste(lens, collapse = " x "), "."
    )
  }
  invisible(TRUE)
}

#' Backward-compatible alias for open_poparray()
#'
#' @inheritParams open_poparray
#' @rdname open_poparray
#' @export
open_tarr_pop <- function(...) {
  open_poparray(...)
}

#' Open a migrated population cube
#'
#' Opens a population series from HDF5 and constructs a `poparray` using
#' metadata stored in the same file under `cube/metadata`.
#'
#' @param series_id Name of a registered population series. Supply exactly one
#'   of `series_id` and `filepath`.
#' @param filepath Path to an HDF5 population cube. Opens the file directly
#'   without consulting the series registry.
#' @param dataset HDF5 dataset path for numeric cube data.
#'   Defaults to `"cube/population"` for the migrated cube schema.
#' @param data_col Name of the value column when coercing to a data frame.
#' @param checkout Logical; copy the HDF5 file locally before opening it.
#' @param checkout_dir Local destination directory, used when `checkout = TRUE`.
#'
#' @details
#' The function reads all semantic metadata from the same HDF5 file:
#' - dimension order and labels from `cube/metadata/dim_order` and
#'   `cube/metadata/dimnames/*`,
#' - dimension roles from `cube/metadata/roles/*`,
#' - source/provenance fields from `cube/metadata/source/*`.
#' - per-dimension semantics from `cube/metadata/dim_semantics/*/*`.
#' Optional applicability is restored from each dimension's nested semantic
#' metadata. Older cubes without it retain `applicability = NULL` and legacy
#' overlap behavior. Metadata inspection does not extract population values.
#'
#' The existing registry is preloaded at package startup and reused in memory.
#' A registry lookup failure offers an interactive rebuild, with a warning that
#' it may take several minutes over a VPN. Rebuilding requires an explicit yes
#' and retries lookup once. Noninteractive callers receive an error with an
#' explicit rebuild command. Errors reading the selected cube's HDF5 metadata
#' or population handle do not trigger a registry rebuild.
#'
#' @returns An HDF5-backed poparray with delayed population data.
#' @seealso For the call-sequence and support-function walkthrough, see
#'   `vignette("open_poparray_internals", package = "tarr.pop")`.
#' @examples
#' path <- system.file("extdata", "tdc_example.h5", package = "tarr.pop")
#' if (nzchar(path)) {
#'   example_cube <- open_poparray(filepath = path)
#' }
#' @export
open_poparray <- function(series_id = NULL,
                          dataset = "cube/population",
                          data_col = NULL,
                          checkout = FALSE,
                          checkout_dir = tempdir(),
                          filepath = NULL) {
  if (is.null(series_id) == is.null(filepath)) {
    cli::cli_abort("Supply exactly one of {.arg series_id} and {.arg filepath}.")
  }
  checkmate::assert_flag(checkout)
  if (checkout) checkmate::assert_string(checkout_dir, min.chars = 1)

  if (!is.null(filepath)) {
    checkmate::assert_string(filepath, min.chars = 1)
    checkmate::assert_file_exists(filepath)
    path <- normalizePath(filepath, winslash = "/", mustWork = TRUE)
    cube_label <- path
  } else {
    checkmate::assert_string(series_id, min.chars = 1)
    root <- resolve_cube_dir()
    path <- resolve_series_filepath(series_id, root)
    cube_label <- series_id
  }

  # If the user wants to check out the data cube, this next statement handles that
  if(checkout) {
    backing_file <- path
    path = checkout_poparray(filepath = path, checkout_dir = checkout_dir)
  }

  meta <- get_cube_metadata_cached(path)
  h5    <- HDF5Array::HDF5Array(filepath = path, name = dataset)
  dimn  <- read_dimnames_from_cube(path, meta = meta)
  roles <- read_roles_from_cube(path, meta = meta)
  dsem  <- read_dim_semantics_from_cube(path, names(dimn), roles$time, roles$area, meta = meta)
  src   <- read_source_from_cube(path, meta = meta)
  dc    <- if (is.null(data_col)) read_data_col_from_cube(path, meta = meta) else data_col

  validate_labels_against_cube(h5, dimn, cube_label)
  dimnames(h5) <- dimn

  pa <- new_poparray(
    x             = h5,
    dimnames_list = dimn,
    data_col      = dc,
    source        = src,
    time_dim      = roles$time,
    area_dim      = roles$area,
    dim_semantics = dsem)
  
  if(checkout) {attr(pa, "backing_file") <- backing_file}
  pa
  
}

# Helper to copy a cube to a local folder when opening a poparray -------------------------------------------------
#' Copy a poparray HDF5 file to local storage
#'
#' Copies an HDF5 backing file to a local directory so subsequent HDF5
#' access does not incur network filesystem latency.
#'
#' This function copies the backing file only. It does not realize the
#' HDF5Array or DelayedArray into memory.
#'
#' @param filepath Character scalar giving the source HDF5 file.
#' @param checkout_dir Character scalar giving the local destination directory.
#'
#' @return The normalized path to the local HDF5 file.
#'
#' @keywords internal
checkout_poparray <- function(filepath, checkout_dir = tempdir()) {
  checkmate::assert_string(filepath)
  checkmate::assert_string(checkout_dir)
  
  if (!file.exists(filepath)) {
    cli::cli_abort("Cannot check out {.file {filepath}} because the file does not exist.")
  }
  
  if (!dir.exists(checkout_dir)) {
    ok <- dir.create(checkout_dir, recursive = TRUE, showWarnings = FALSE)
    
    if (!ok && !dir.exists(checkout_dir)) {
      cli::cli_abort("Could not create checkout directory {.file {checkout_dir}}.")
    }
  }
  
  checkout_dir <- normalizePath(checkout_dir, mustWork = TRUE)
  destination <- file.path( checkout_dir,basename(filepath))
  ok <- file.copy( from = filepath, to = destination, overwrite = TRUE, copy.mode = TRUE, copy.date = TRUE)
  if (!ok) {
    cli::cli_abort(c("Could not check out the poparray HDF5 file.",
                     "x" = "Source: {.file {filepath}}",
                     "x" = "Destination: {.file {destination}}"))
  }
  
  normalizePath(destination, mustWork = TRUE)
}
