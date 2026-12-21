load_tdc_vintage_helpers <- function() {
  script <- test_path("../../data-raw/tdc_update_estimates.r")
  if (!file.exists(script)) skip("Source-only TDC update script unavailable")
  env <- new.env(parent = asNamespace("tarr.pop"))
  sys.source(script, env)
  env
}

tdc_vintage_fixture <- function() {
  raw <- expand.grid(FIPS = c("000", "001"),
    Year = paste0(2021:2025, "07"),
    Age = c("All Ages", "< 1 Year", paste(1:94, "Years"), "95 Years +"),
    stringsAsFactors = FALSE)
  raw$Areaname <- ifelse(raw$FIPS == "000", "STATE OF TEXAS", "Anderson")
  columns <- as.vector(outer(c("NH_White", "NH_Black", "NH_Asian", "NH_Other", "Hispanic"),
    c("Female", "Male"), paste, sep = "_"))
  for (i in seq_along(columns)) raw[[columns[i]]] <- ifelse(raw$Age == "All Ages", 96L * i, i)
  raw$Total <- rowSums(raw[columns])
  census <- raw[1L, ]
  census$Year <- "202004"
  rbind(raw, census)
}

write_tdc_fixture <- function(raw) {
  file <- tempfile(fileext = ".csv")
  utils::write.csv(raw, file, row.names = FALSE)
  file
}

test_that("TDC vintage separates census dates and excludes state and totals", {
  helpers <- load_tdc_vintage_helpers()
  file <- write_tdc_fixture(tdc_vintage_fixture())
  on.exit(unlink(file))
  out <- helpers$read_tdc_2025_vintage(file, c(Texas = "48000", Anderson = "48001"))
  expect_equal(nrow(out), 5L * 96L * 10L)
  expect_setequal(out$year, as.character(2021:2025))
  expect_identical(unique(out$area.name), "Anderson")
  expect_setequal(out$age.char, c("< 1", as.character(1:94), "95 +"))
  expect_equal(anyDuplicated(out[1:5]), 0L)
  expect_equal(unique(out$population[out$race.eth == "white" & out$sex == "female"]), 1L)
  expect_equal(unique(out$population[out$race.eth == "hispanic" & out$sex == "male"]), 10L)
})

test_that("TDC vintage rejects incomplete, duplicated and invalid source data", {
  helpers <- load_tdc_vintage_helpers()
  reference <- c(Texas = "48000", Anderson = "48001")
  raw <- tdc_vintage_fixture()
  check_error <- function(df, message) {
    file <- write_tdc_fixture(df)
    on.exit(unlink(file))
    expect_error(helpers$read_tdc_2025_vintage(file, reference), message)
  }
  check_error(rbind(raw, raw[1L, ]), "Duplicate")
  check_error(raw[-1L, ], "Incomplete")
  bad <- raw; bad$Year[1L] <- "202601"
  check_error(bad, "codes only")
  bad <- raw; bad$NH_White_Female[1L] <- NA
  check_error(bad, "Invalid population")
  bad <- raw; bad$Total[1L] <- bad$Total[1L] + 1L
  check_error(bad, "Race/sex")
  bad <- raw; bad$FIPS[1L] <- "999"
  check_error(bad, "coverage")
})

test_that("TDC incoming arrays preserve label alignment and delayed compatibility", {
  helpers <- load_tdc_vintage_helpers()
  labels <- list(year = "2025", area.name = "Anderson", sex = c("female", "male"),
    age.char = c("85", "85 +", "95 +"), race.eth = "white")
  df <- data.frame(year = "2025", area.name = "Anderson", sex = c("male", "female"),
    age.char = c("95 +", "85"), race.eth = "white", population = c(10L, 0L))
  incoming <- helpers$tdc_vintage_array(df, labels)
  expect_null(names(dim(incoming)))
  expect_identical(dimnames(incoming), labels)
  expect_s4_class(DelayedArray::DelayedArray(incoming), "DelayedArray")
  expect_identical(incoming[1, 1, "female", "85", 1], 0)
  expect_identical(incoming[1, 1, "male", "95 +", 1], 10)
  expect_true(all(is.na(incoming[, , , "85 +", ])))
  expect_error(helpers$tdc_vintage_array(rbind(df, df), labels), "Invalid incoming keys")
})


test_that("structural NAs survive the package block writer", {
  helpers <- load_tdc_vintage_helpers()
  labels <- list(year = "2025", area.name = "Anderson", sex = "female",
    age.char = c("85 +", "95 +"), race.eth = "white")
  df <- data.frame(year = "2025", area.name = "Anderson", sex = "female",
    age.char = "95 +", race.eth = "white", population = 0L)
  incoming <- helpers$tdc_vintage_array(df, labels)
  file <- tempfile(fileext = ".h5")
  on.exit(unlink(file))
  rhdf5::h5createFile(file)
  rhdf5::h5createDataset(file, "population", dims = dim(incoming), chunk = dim(incoming))
  tarr.pop:::pa_write_delayed_blocks(DelayedArray::DelayedArray(incoming), file,
    "population", chunkdim = dim(incoming))
  roundtrip <- rhdf5::h5read(file, "population")
  expect_equal(as.vector(roundtrip), c(NA_real_, 0))
})
