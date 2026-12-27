make_group_ages_fixture <- function() {
  dn <- list(
    year = c("2020", "2021"),
    area.name = c("A", "B"),
    age.char = c("0-4", "5-9", "10-14")
  )
  arr <- array(
    as.numeric(seq_len(prod(unname(lengths(dn))))),
    dim = unname(lengths(dn)),
    dimnames = dn
  )

  fp <- tempfile("group_ages_fixture_", fileext = ".h5")
  pa_write_poparray_cube(
    x = arr,
    filepath = fp,
    dimnames_list = dn,
    overwrite = TRUE,
    time_dim = "year",
    area_dim = "area.name",
    dim_semantics = default_dim_semantics(names(dn), "year", "area.name")
  )
  dx <- HDF5Array::HDF5Array(filepath = fp, name = "cube/population")
  dimnames(dx) <- dn
  new_poparray(
    dx,
    dimnames_list = dn,
    time_dim = "year",
    area_dim = "area.name",
    dim_semantics = default_dim_semantics(names(dn), "year", "area.name")
  )
}

test_that("group_ages returns a valid poparray and preserves metadata", {
  pa <- make_group_ages_fixture()

  out <- group_ages(pa, c("0-9", "10-14"))

  expect_s4_class(out, "poparray")
  expect_true(tarr.pop:::is_hdf5_backed_delayed(out))
  expect_silent(validate_poparray(out))
  expect_equal(time_role(out), time_role(pa))
  expect_equal(area_role(out), area_role(pa))
  expect_identical(names(dim_semantics(out)), names(dim_semantics(pa)))
  expect_equal(dimnames(out)$age.char, c("0-9", "10-14"))
})

test_that("group_ages matches collapse_dim age specialization", {
  pa <- make_group_ages_fixture()

  grouped <- group_ages(pa, c("0-9", "10-14"))
  collapsed <- collapse_dim(
    pa,
    "age.char",
    list("0-9" = c("0-4", "5-9"), "10-14" = "10-14")
  )

  expect_equal(as.array(grouped), as.array(collapsed))
  expect_equal(dimnames(grouped), dimnames(collapsed))
})

test_that("agecraft schemes use exact source coverage", {
  pa <- make_group_ages_fixture()
  scheme <- agecraft::age_scheme(
    stats::setNames(agecraft::as_age_interval(c(0, 10, 15), unit = "year"),
      c("child", "older child")), id = "example", name = "Example")
  expected <- group_ages(pa, by = c(0, 10, 15))
  expect_equal(as.array(group_ages(pa, by = scheme)), as.array(expected))
  expect_equal(as.array(collapse_dim(pa, "age.char", scheme)), as.array(expected))
  expect_equal(as.array(collapse_dim(pa, "age.char", c(0, 10, 15))), as.array(expected))
  expect_equal(as.array(collapse_dim(pa, "age.char", c("0-9", "10-14"))), as.array(expected))
  expect_error(group_ages(pa, by = c(0, 5, 25)), "exact population coverage")
  expect_error(group_ages(pa, by = c(0, 8, 15)), "exact population coverage")
  expect_error(group_ages(pa, by = c("0-9", "5-14")), "must not overlap")
  expect_error(group_ages(pa, by = 5), "single numeric width")
  expect_error(group_ages(pa, by = agecraft::as_age_interval(c(0, 10), unit = "day")), "must use years")
  expect_error(collapse_dim(pa, "area.name", c(0, 10)), "age dimension")
  expect_equal(as.array(group_ages(pa, age_groups = c(0, 10, 15))), as.array(expected))
})

test_that("agecraft canonical labels retain interval safety", {
  expect_false(pa_has_interval_overlap(c("< 1", "1-4", "5-9", "85 +")))
  expect_true(pa_has_interval_overlap(c("< 1", "0-4")))
  expect_true(pa_has_interval_overlap(c("85 +", "90-94")))
  expect_identical(pa_age_contributors(c("85-89", "90-94", "95 +"), "85+"),
    c("85-89", "90-94", "95 +"))
  expect_identical(pa_age_contributors("85 +", "90+"), character())
  expect_true(pa_has_interval_overlap(c("unknown", "1-4")))
  expect_false(pa_has_interval_overlap(c("85-89", "90-94", "95 +")))
})

test_that("interval definitions give equivalent age groupings", {
  pa <- make_group_ages_fixture()
  labels <- c("0-9", "10-14")
  expected <- group_ages(pa, labels)
  inputs <- list(agecraft::as_age_interval(labels), c(0, 10, 15))
  for (input in inputs) {
    out <- group_ages(pa, input)
    expect_equal(as.array(out), as.array(expected))
    expect_identical(dimnames(out), dimnames(expected))
    expect_equal(roles(out), roles(pa))
    expect_equal(dim_semantics(out), dim_semantics(expected))
    expect_true(is_hdf5_backed_delayed(out))
  }
})

test_that("categorical assignments cannot stand in for interval definitions", {
  pa <- make_group_ages_fixture()
  definitions <- agecraft::as_age_interval(c("0-9", "10-14"))
  assignments <- agecraft::categorize_age(c(3, 12), by = definitions)
  expect_true(agecraft::is_age_group(assignments))
  expect_false(agecraft::is_age_interval(assignments))
  expect_error(group_ages(pa, assignments), "interval definitions.*assignments")
})

test_that("Agecraft selects exact contributors without summing unused overlaps", {
  expect_identical(pa_age_contributors(c("0-4", "5-9", "3-6"), "0-9"),
    c("0-4", "5-9"))
  expect_identical(pa_age_contributors(c("0-5", "5-9"), "0-9"), character())
  expect_identical(pa_age_contributors(c("0-4", "5-9", "0-9"), "0-9"), "0-9")
  expect_error(pa_age_contributors(c("0-4", "5-9", "0-2", "3-9"), "0-9"),
    "Ambiguous population age mappings")
  expect_error(pa_age_contributors(c("0-9", "0-9"), "0-9"),
    "Ambiguous population age mappings")
})

test_that("batched source mappings distinguish gaps and unrepresented targets", {
  source <- c("0-4", "5-9", "10-14", "15-19")
  target <- pa_normalize_age_intervals(c("0-9", "10-17", "65+"))
  plan <- pa_age_interval_plan(source, target)
  expect_identical(plan$contributors, list(source[1:2], character(), character()))
  expect_identical(plan$represented, c(TRUE, TRUE, FALSE))
  expect_identical(
    pa_age_interval_plan("85+", pa_normalize_age_intervals("85+"))$contributors,
    list("85+"))
  expect_identical(
    pa_age_interval_plan(c("85-89", "90-94", "95 +"),
      pa_normalize_age_intervals("85+"))$contributors,
    list(c("85-89", "90-94", "95 +")))
})

test_that("Agecraft-constructed widths can be used without a tarr.pop width API", {
  pa <- make_group_ages_fixture()
  widths <- agecraft::age_interval(by = 5, lower = 0, upper = 15, unit = "year")
  expect_equal(as.array(group_ages(pa, by = widths)), as.array(pa))
  expect_equal(dimnames(group_ages(pa, by = widths)), dimnames(pa))
})

test_that("refactored interval accessor preserves bounds and rejects non-year schemes", {
  definitions <- agecraft::age_interval(start = c(0, 10), end = c(10, Inf),
    unit = "year")
  scheme <- agecraft::age_scheme(
    stats::setNames(definitions, c("younger", "older")),
    id = "api-regression", name = "API regression")
  for (input in list(definitions, scheme)) {
    normalized <- pa_normalize_age_intervals(input)
    expect_identical(ivs::iv_start(normalized), c(0, 10))
    expect_identical(ivs::iv_end(normalized), c(10, Inf))
    expect_identical(as.character(units(normalized)), "year")
  }
  day_scheme <- agecraft::age_scheme(
    stats::setNames(agecraft::age_interval(start = 0, end = 10, unit = "day"), "early"),
    id = "days", name = "Days")
  expect_error(pa_normalize_age_intervals(day_scheme), "must use years")
})
