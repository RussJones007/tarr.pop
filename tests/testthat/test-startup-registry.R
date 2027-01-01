registry_test_root <- function() {
  root <- tempfile("startup-registry-")
  dir.create(file.path(root, "cache"), recursive = TRUE)
  root
}

registry_test_rows <- function(root) {
  data.frame(series_id = c("one", "two"),
             filepath = file.path(root, "base", c("one.h5", "two.h5")),
             filename = c("one.h5", "two.h5"))
}

test_that("startup preloads the registry once without scanning or writing storage", {
  root <- registry_test_root()
  withr::defer(unlink(root, recursive = TRUE))
  withr::local_options(list(tarr.pop.cube_path = root))
  withr::local_envvar(TARR_POP_SKIP_CUBE_SETUP = "false")
  reset_poparray_cache()
  withr::defer(reset_poparray_cache())
  reg <- registry_test_rows(root)
  cache <- file.path(root, "cache", "cube_registry.rds")
  saveRDS(reg, cache)
  original <- readBin(cache, "raw", n = file.size(cache))
  reads <- 0L
  reader <- tarr.pop:::read_cube_registry_cache
  forbidden <- function(...) stop("Startup must not scan or write storage")
  testthat::local_mocked_bindings(
    init_cubes = forbidden, cube_registry_inventory = forbidden,
    rebuild_poparray_registry = forbidden, h5_inventory = forbidden,
    h5_read_scalar_chr = forbidden, copy_bundled_cubes_to_base = forbidden,
    write_cube_registry_cache = forbidden, write_cube_path_config = forbidden,
    read_cube_registry_cache = function(cache_file) {
      reads <<- reads + 1L
      reader(cache_file)
    }, .package = "tarr.pop"
  )

  expect_true(tarr.pop:::tarr_pop_startup_setup(FALSE))
  # Delete the RDS to prove subsequent selection uses the preloaded cache.
  expect_identical(readBin(cache, "raw", n = file.size(cache)), original)
  unlink(cache)
  expect_identical(tarr.pop:::tarr_series_registry(root), reg)
  expect_identical(tarr.pop:::tarr_series_registry(root)$series_id[[2L]], "two")
  expect_equal(reads, 1L)
  expect_false(dir.exists(file.path(root, "base")))
})

test_that("missing and invalid registries do not prevent startup or rebuild", {
  root <- registry_test_root()
  withr::defer(unlink(root, recursive = TRUE))
  withr::local_options(list(tarr.pop.cube_path = root))
  withr::local_envvar(TARR_POP_SKIP_CUBE_SETUP = "false")
  reset_poparray_cache()
  withr::defer(reset_poparray_cache())
  testthat::local_mocked_bindings(
    rebuild_poparray_registry = function(...) stop("Must not rebuild"),
    confirm_registry_rebuild = function(...) stop("Must not prompt"),
    .package = "tarr.pop"
  )
  cache <- file.path(root, "cache", "cube_registry.rds")
  expect_false(tarr.pop:::tarr_pop_startup_setup(FALSE))
  writeLines("not an RDS", cache)
  expect_warning(expect_false(tarr.pop:::tarr_pop_startup_setup(FALSE)), NA)
  saveRDS(list(series_id = "invalid"), cache)
  expect_false(tarr.pop:::tarr_pop_startup_setup(FALSE))
  reg <- registry_test_rows(root)
  reg$series_id <- c("one", "one")
  saveRDS(reg, cache)
  expect_false(tarr.pop:::tarr_pop_startup_setup(FALSE))
  reg$series_id <- c("one", NA_character_)
  saveRDS(reg, cache)
  expect_false(tarr.pop:::tarr_pop_startup_setup(FALSE))
})

test_that("startup skips registry access when disabled or unconfigured", {
  withr::local_envvar(TARR_POP_SKIP_CUBE_SETUP = "true")
  testthat::local_mocked_bindings(
    tarr_series_registry = function(...) stop("Must not read registry"),
    configured_cube_path = function() stop("Must not resolve path"),
    .package = "tarr.pop"
  )
  expect_false(tarr.pop:::tarr_pop_startup_setup(FALSE))
  withr::local_envvar(TARR_POP_SKIP_CUBE_SETUP = "false")
  testthat::local_mocked_bindings(configured_cube_path = function() NULL,
                                .package = "tarr.pop")
  expect_false(tarr.pop:::tarr_pop_startup_setup(FALSE))
})

test_that("startup tolerates unavailable storage", {
  withr::local_envvar(TARR_POP_SKIP_CUBE_SETUP = "false")
  root <- tempfile("unavailable-registry-")
  withr::local_options(list(tarr.pop.cube_path = root))
  expect_false(tarr.pop:::tarr_pop_startup_setup(FALSE))
  expect_false(dir.exists(root))
})

test_that("registry failures in scripts explain the cost and never rebuild", {
  root <- registry_test_root()
  withr::defer(unlink(root, recursive = TRUE))
  testthat::local_mocked_bindings(
    confirm_registry_rebuild = function(...) stop("Must not prompt"),
    rebuild_poparray_registry = function(...) stop("Must not rebuild"),
    .package = "tarr.pop"
  )
  expect_error(tarr.pop:::resolve_series_filepath("missing", root, FALSE),
               "several minutes.*|rebuild_poparray_registry")
})

test_that("declining interactive recovery preserves the registry error", {
  root <- registry_test_root()
  withr::defer(unlink(root, recursive = TRUE))
  testthat::local_mocked_bindings(
    confirm_registry_rebuild = function() FALSE,
    rebuild_poparray_registry = function(...) stop("Must not rebuild"),
    .package = "tarr.pop"
  )
  expect_warning(
    expect_error(tarr.pop:::resolve_series_filepath("missing", root, TRUE),
                 "No poparray registry"),
    "several minutes"
  )
})

test_that("approved recovery rebuilds once and retries once", {
  calls <- 0L
  lookups <- 0L
  testthat::local_mocked_bindings(
    tarr_series_registry = function(root) {
      lookups <<- lookups + 1L
      if (calls == 0L) stop("Registry is missing")
      data.frame(series_id = "selected")
    },
    resolve_registry_filepath = function(row, root) "selected.h5",
    confirm_registry_rebuild = function() TRUE,
    rebuild_poparray_registry = function(root) { calls <<- calls + 1L },
    .package = "tarr.pop"
  )
  expect_warning(
    expect_identical(tarr.pop:::resolve_series_filepath("selected", "root", TRUE),
                     "selected.h5"), "several minutes"
  )
  expect_equal(calls, 1L)
  expect_equal(lookups, 2L)
})

test_that("persistent lookup failures cannot cause repeated rebuilds", {
  calls <- 0L
  prompts <- 0L
  testthat::local_mocked_bindings(
    tarr_series_registry = function(root) data.frame(series_id = "other"),
    confirm_registry_rebuild = function() { prompts <<- prompts + 1L; TRUE },
    rebuild_poparray_registry = function(root) { calls <<- calls + 1L },
    .package = "tarr.pop"
  )
  expect_warning(
    expect_error(tarr.pop:::resolve_series_filepath("missing", "root", TRUE),
                 "Unknown"), "several minutes"
  )
  expect_equal(calls, 1L)
  expect_equal(prompts, 1L)
})

test_that("missing cube files offer registry recovery", {
  root <- registry_test_root()
  withr::defer(unlink(root, recursive = TRUE))
  saveRDS(registry_test_rows(root), file.path(root, "cache", "cube_registry.rds"))
  reset_poparray_cache()
  withr::defer(reset_poparray_cache())
  testthat::local_mocked_bindings(confirm_registry_rebuild = function() FALSE,
                                .package = "tarr.pop")
  expect_warning(
    expect_error(tarr.pop:::resolve_series_filepath("one", root, TRUE),
                 "was not found"), "several minutes"
  )
})
