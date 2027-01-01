# -------------------------------------------------------------------------------------->
# Script: tarr.pop-package.R
# Description:
#   Package startup registers S7 methods and preloads the existing external cube registry;
#   it never scans, seeds, or rebuilds cube storage.
#
#   Provides package-level documentation and the .onLoad() hook. Helpers interpret the setup-skip
#   environment flag and resolve interactive storage initialization.
#
# -------------------------------------------------------------------------------------->
# Author: Russ Jones
# Created: 2026-02-01 (first recorded Git commit)
# -------------------------------------------------------------------------------------->

#' tarr.pop-package.R
#'
#' @description
#' 
#' The package provides a flexible framework for storing, managing, and analyzing population data using multidimensional
#' arrays. It is designed to support demographic and epidemiologic workflows where population counts are organized
#' across dimensions like time, geography, age, sex, race, ethnicity, or other descriptors like income groups, home
#' values, household size, et cetera.
#'
#' The package enables users to work with population data from multiple sources in a consistent structure, preserving
#' important semantic information about each dimension (e.g., whether categories are mutually exclusive or overlapping).
#' This allows for safe aggregation, filtering, and transformation of population data while maintaining reproducibility
#' and interpretability.
#'
#' Population data are stored using  [DelayedArray] and [HDF5Array] disk-backed arrays, allowing users to work with
#' large data sets that exceed available memory. Operations such as filtering, sub-setting, and projection are performed
#' lazily, minimizing memory usage and improving performance by avoiding unnecessary data realization.
#'
#' The package also provides tools for extending population cubes, including time-series projection methods and a
#' standardized HDF5-based storage format with embedded metadata. Refer to the [population] help topic for available
#' example data sets and their formats.
#'
#' At startup, the existing `cache/cube_registry.rds` is read into memory for
#' series selection. No cubes are scanned or copied and no registry is rebuilt.
#' Missing or invalid registries do not prevent package loading; recovery is
#' offered when a series is opened. Initial storage setup remains explicit via
#' [init_cubes()]. Set `TARR_POP_SKIP_CUBE_SETUP=true` to skip registry preloading.
#'
#'
#' @author Russ Jones <RussJones007@gmail.com>
#' @references Population figure sources are:
#' * Decennial censuses and Estimates [U.S. Census Bureau](https://www.census.gov/)
#' * [Texas Demographic Center Estimates program](https://demographics.texas.gov/Data/TPEPP/Estimates/)
#' * [Texas Demographic Center Projections program](https://demographics.texas.gov/Data/TPEPP/Projections/)
#' * [National Cancer Institute SEER Program](https://seer.cancer.gov/data-software/uspopulations.html)
#' @keywords package
#' @name tarr.pop
"_PACKAGE"

tarr_pop_skip_cube_setup <- function() {
  flag <- tolower(Sys.getenv("TARR_POP_SKIP_CUBE_SETUP", unset = ""))
  flag %in% c("1", "true", "yes")
}

tarr_pop_startup_setup <- function(interactive_session = interactive()) {
  if (tarr_pop_skip_cube_setup()) {
    return(invisible(FALSE))
  }

  path <- configured_cube_path()
  if (is.null(path) || !nzchar(path)) {
    if (!isTRUE(interactive_session)) {
      return(invisible(FALSE))
    }

    path <- prompt_for_cube_path()
    if (is.null(path) || !nzchar(path)) {
      return(invisible(FALSE))
    }
    set_cube_path(path, create = FALSE, persist = TRUE)
  }

  options(tarr.pop.cube_path = path)
  # Defer registry failures to use, so an unavailable share cannot prevent load.
  tryCatch({
    tarr_series_registry(path)
    invisible(TRUE)
  }, error = function(e) invisible(FALSE))
}

.onLoad <- function(libname, pkgname) {
  S7::methods_register()
  tarr_pop_startup_setup(interactive_session = interactive())
}
