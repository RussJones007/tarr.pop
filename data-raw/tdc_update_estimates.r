# TDC 2025 vintage replacement. Source this file to define functions only.
# Run from this checkout with its required dependencies:
#   devtools::load_all()
#   source("data-raw/tdc_update_estimates.r")
#   update_tdc_estimates()
#
# Replaces July 2021-2024 and adds July 2025; retains 2011-2020 exactly.
# April 2020 census rows, statewide rows and demographic totals are not stored.
# CSV parsing, the long incoming table and incoming array are EAGER (about
# 10 MB for the double array, plus parser/table overhead). Historical data
# remain delayed and are copied by the package's blockwise HDF5 writer.
# This uses an internal tarr.pop writer: run against this repository version.

#' Read and validate the 2025 TDC ASRE vintage
#' @param file Downloaded 2025_ASRE_Estimate_alldata.csv.
#' @param county_reference Named county FIPS vector, including Texas.
#' @return Canonical county-only long table for July 2021-2025.
read_tdc_2025_vintage <- function(file, county_reference = tarr.pop::county_fips) {
  checkmate::assert_file_exists(file)
  raw <- utils::read.csv(file, colClasses = "character", check.names = FALSE)
  races <- c("white", "black", "asian", "other", "hispanic")
  prefixes <- c("NH_White", "NH_Black", "NH_Asian", "NH_Other", "Hispanic")
  components <- as.vector(outer(prefixes, c("Female", "Male"), paste, sep = "_"))
  needed <- c("Areaname", "FIPS", "Year", "Age", "Total", components)
  if (!all(needed %in% names(raw))) cli::cli_abort("Unexpected TDC source columns.")
  if (!setequal(unique(raw$Year), c("202004", paste0(2021:2025, "07")))) {
    cli::cli_abort("Expected April 2020 census and July 2021-2025 codes only.")
  }
  if (anyDuplicated(raw[c("FIPS", "Year", "Age")])) cli::cli_abort("Duplicate TDC source keys.")
  numeric_cols <- c("Total", components)
  raw[numeric_cols] <- lapply(raw[numeric_cols], function(x) {
    x <- gsub(",", "", x, fixed = TRUE)
    if (anyNA(x) || any(!grepl("^[0-9]+$", x))) cli::cli_abort("Invalid population count.")
    value <- as.integer(x)
    if (anyNA(value)) cli::cli_abort("Population count exceeds integer range.")
    value
  })
  raw <- raw[raw$Year != "202004", , drop = FALSE]
  reference <- county_reference[names(county_reference) != "Texas"]
  codes <- substr(as.character(reference), 3L, 5L)
  if (!setequal(unique(raw$FIPS), c("000", codes))) cli::cli_abort("County coverage differs from reference.")
  ages <- c("< 1 Year", paste(1:94, "Years"), "95 Years +")
  groups <- split(raw$Age, interaction(raw$FIPS, raw$Year, drop = TRUE))
  if (!all(vapply(groups, function(x) length(x) == 97L &&
      setequal(x, c("All Ages", ages)), logical(1))) || length(groups) != (length(codes) + 1L) * 5L) {
    cli::cli_abort("Incomplete county/year/age coverage.")
  }
  if (any(rowSums(raw[components]) != raw$Total)) cli::cli_abort("Race/sex cells do not sum to source totals.")
  detail <- raw[raw$Age != "All Ages", , drop = FALSE]
  sums <- stats::aggregate(detail$Total, detail[c("FIPS", "Year")], sum)
  totals <- raw[raw$Age == "All Ages", c("FIPS", "Year", "Total")]
  comparison <- merge(sums, totals, by = c("FIPS", "Year"))
  if (any(comparison$x != comparison$Total)) cli::cli_abort("Age cells do not sum to source totals.")
  county_totals <- stats::aggregate(Total ~ Year, totals[totals$FIPS != "000", ], sum)
  state_totals <- totals[totals$FIPS == "000", c("Year", "Total")]
  comparison <- merge(county_totals, state_totals, by = "Year")
  if (any(comparison$Total.x != comparison$Total.y)) cli::cli_abort("County totals do not sum to Texas totals.")
  detail <- detail[detail$FIPS != "000", , drop = FALSE]
  age_labels <- c("< 1", as.character(1:94), "95 +") |>
    agecraft::as_age_interval() |> as.character()
  rows <- lapply(seq_along(components), function(i) {
    race <- races[(i - 1L) %% length(races) + 1L]
    sex <- if (i <= length(races)) "female" else "male"
    data.frame(year = substr(detail$Year, 1L, 4L),
      area.name = names(reference)[match(detail$FIPS, codes)], sex = sex,
      age.char = age_labels[match(detail$Age, ages)], race.eth = race,
      population = detail[[components[i]]], check.names = FALSE)
  })
  do.call(rbind, rows)
}

#' Align incoming records to the existing county cube axes
#' @param df Canonical incoming long table.
#' @param labels Named dimension labels, with incoming years only.
#' @return Double array with structural NAs outside incoming support (EAGER).
tdc_vintage_array <- function(df, labels) {
  # The block writer creates a double HDF5 dataset. Use double NA so HDF5
  # does not cast integer NA to the finite sentinel -2147483648.
  incoming <- array(NA_real_, dim = unname(lengths(labels)), dimnames = labels)
  index <- do.call(cbind, lapply(names(labels), function(nm) match(df[[nm]], labels[[nm]])))
  if (anyNA(index) || anyDuplicated(as.data.frame(index))) cli::cli_abort("Invalid incoming keys.")
  incoming[index] <- df$population
  incoming
}

#' Build, verify and install the TDC 2025 vintage
#' @param source_file Downloaded source CSV.
#' @param cube_root Existing cube directory.
#' @return Invisible list with installed path, backup and validation report.
#' @details Makes a numeric backup before replacing the original. Metadata
#'   history is retained but does not itself back up numeric values. Validation
#'   realizes one year at a time (about 2 MB), never the entire historical cube.
update_tdc_estimates <- function(
    source_file = "/home/russ/R/Projects/Population/Estimates/Texas Demographic Center/asre/2025_ASRE_Estimate_alldata.csv",
    cube_root = tarr.pop::init_cubes()) {
  path <- file.path(cube_root, "base", "tdc_estimates_county.h5")
  target <- tarr.pop:::pa_resolve_cube_update_target(path)
  old <- target$object
  dn <- dimnames(old)
  dims <- c("year", "area.name", "sex", "age.char", "race.eth")
  if (!identical(names(dn), dims) || tarr.pop::time_role(old) != "year" ||
      tarr.pop::area_role(old) != "area.name" || tarr.pop::data_col(old) != "population" ||
      !identical(dn$year, as.character(seq.int(2011L, max(as.integer(dn$year))))) ||
      !max(as.integer(dn$year)) %in% c(2024L, 2025L)) {
    cli::cli_abort("Expected the canonical 2011-2024 (or 2025) TDC county estimate cube.")
  }
  df <- read_tdc_2025_vintage(source_file)
  for (nm in c("area.name", "sex", "race.eth")) {
    if (!setequal(unique(df[[nm]]), dn[[nm]])) cli::cli_abort("Source and cube differ in {.val {nm}}.")
  }
  if (!setequal(unique(df$age.char), setdiff(dn$age.char, "85 +"))) {
    cli::cli_abort("Source and cube age schema differ.")
  }
  semantics <- tarr.pop::dim_semantics(old)
  new_dn <- dn
  new_dn$year <- as.character(2021:2025)
  # Retain the historical 85+ coordinate as structural NA, never zero. The
  # existing age applicability declares it unavailable after 2016.
  incoming <- tdc_vintage_array(df, new_dn)
  combined_dn <- dn
  combined_dn$year <- as.character(2011:2025)
  tarr.pop:::validate_dim_semantics(semantics, dims, "year", "area.name", combined_dn)
  historical <- old[as.character(2011:2020), , , , , drop = FALSE]
  source <- as.list(tarr.pop::get_source(old))
  reason <- paste("TDC 2025 vintage: replaced July 2021-2024, added July 2025;",
    "2011-2020 unchanged; April 2020 census and Texas statewide rows excluded.")
  source$note <- paste(source$note, reason)
  source$updated <- as.character(Sys.Date())
  source$population_type <- "Estimate"
  stage_dir <- file.path(cube_root, "staging")
  dir.create(stage_dir, recursive = TRUE, showWarnings = FALSE)
  candidate <- tempfile("tdc-2025-", tmpdir = stage_dir, fileext = ".h5")
  on.exit(unlink(candidate), add = TRUE)
  field <- function(nm) tarr.pop:::h5_read_scalar_chr_if_present(path,
    paste0("cube/metadata/", nm), info = target$meta$info)
  tarr.pop:::pa_write_poparray_cube_append(
    old_x = methods::as(historical, "DelayedArray"),
    new_x = DelayedArray::DelayedArray(incoming), add_dim = "year",
    filepath = candidate, dimnames_list = combined_dn, dim_semantics = semantics,
    time_dim = "year", area_dim = "area.name", source = source,
    data_col = "population", series_id = field("series_id"), geo = field("geo"),
    extendable_year = field("extendable_year"), history_source = path,
    revision_reason = reason)
  new <- tarr.pop:::pa_resolve_cube_update_target(candidate)$object
  methods::validObject(new)
  stopifnot(identical(dimnames(new), combined_dn),
    isTRUE(all.equal(tarr.pop::dim_semantics(new), semantics)),
    identical(tarr.pop::cube_version(path)$cube_id, tarr.pop::cube_version(candidate)$cube_id),
    tarr.pop::cube_version(candidate)$metadata_revision > tarr.pop::cube_version(path)$metadata_revision,
    methods::is(methods::as(new, "DelayedArray"), "DelayedArray"))
  # EAGER bounded validation: compare every value, including structural NAs.
  report <- lapply(as.character(2011:2025), function(yr) {
    actual <- as.array(new[yr, , , , , drop = FALSE])
    expected <- if (as.integer(yr) <= 2020L) as.array(old[yr, , , , , drop = FALSE]) else
      incoming[yr, , , , , drop = FALSE]
    comparison <- all.equal(actual, expected, check.attributes = FALSE)
    if (!isTRUE(comparison)) cli::cli_abort("Year {yr} failed numeric validation: {comparison}.")
    changed <- if (yr %in% dn$year) sum(actual != as.array(old[yr, , , , , drop = FALSE]), na.rm = TRUE) else NA_integer_
    data.frame(year = yr, changed_cells = changed, population = sum(actual, na.rm = TRUE))
  }) |> do.call(what = rbind)
  backup_dir <- file.path(cube_root, "backups")
  dir.create(backup_dir, recursive = TRUE, showWarnings = FALSE)
  backup <- file.path(backup_dir, paste0("tdc_estimates_county-before-2025-vintage-",
    format(Sys.time(), "%Y%m%d-%H%M%S"), ".h5"))
  if (file.exists(backup) || !file.copy(path, backup, overwrite = FALSE) ||
      !identical(unname(tools::md5sum(path)), unname(tools::md5sum(backup)))) {
    cli::cli_abort("Could not verify the numeric backup; original remains unchanged.")
  }
  rm(old, new, historical, target)
  tarr.pop:::reset_poparray_cache()
  gc()
  # Rename over the original only after validation and verified backup. If this
  # is unsupported by the OS, fail with original and backup both preserved.
  if (!file.rename(candidate, path)) cli::cli_abort("Could not install candidate; original preserved.")
  tarr.pop:::reset_poparray_cache()
  tarr.pop::rebuild_poparray_registry(cube_root)
  report_file <- sub("\\.h5$", "-validation.csv", backup)
  utils::write.csv(report, report_file, row.names = FALSE)
  print(report)
  message("Installed: ", path, "\nBackup: ", backup, "\nValidation: ", report_file)
  invisible(list(path = path, backup = backup, report = report))
}
