# Tests for the 0.7.0 upgrades:
#  - inCompilationBeta -> inCompilation on-load migration
#  - standardized time metadata + resolution in extractTs
#  - column number carried through collapseTs
#  - filterByCompilation
#  - print/summary with no measurement table

context("0.7.0 upgrades")

test_that("migrate_incompilation_keys renames legacy inCompilationBeta keys", {
  d <- list(paleoData = list(list(measurementTable = list(list(columns = list(
    list(variableName = "d18O",
         inCompilationBeta1_compilationName = "Temp12k",
         inCompilationBeta = list(list(compilationName = "Temp12k"))))))))
  )
  d2 <- migrate_incompilation_keys(d)
  col <- d2$paleoData[[1]]$measurementTable[[1]]$columns[[1]]
  expect_true("inCompilation1_compilationName" %in% names(col))
  expect_true("inCompilation" %in% names(col))
  expect_false(any(grepl("Beta", names(col))))
})

test_that("extractTs adds standardized time metadata (BP)", {
  L <- readLipd(test_path("ODP1098B13.lpd"))
  ts <- extractTs(L)
  e <- ts[[1]]
  expect_false(is.null(e$time))
  expect_equal(e$timeUnits, "yr BP")
  expect_equal(e$timeDatum, 1950)
  expect_equal(e$timeDirection, "retrograde")
  expect_equal(e$timeExponent, 0)
  expect_true(is.numeric(e$timeMin) && is.numeric(e$timeMax))
  expect_lt(e$timeMin, e$timeMax)
})

test_that("extractTs recognises a calendar-year (CE/AD) time axis", {
  L <- readLipd(test_path("Carre.Saloum.2018.lpd"))
  ts <- extractTs(L)
  e <- ts[[1]]
  expect_equal(e$timeDatum, 0)
  expect_equal(e$timeDirection, "prograde")
})

test_that("calculateResolution flag is off by default and computes when TRUE", {
  L <- readLipd(test_path("ODP1098B13.lpd"))
  ts_on <- extractTs(L, calculateResolution = TRUE)
  e <- ts_on[[1]]
  expect_true(is.numeric(e$hasResolution_hasMedianValue))
  expect_gt(e$hasResolution_hasMedianValue, 0)
})

test_that("time_metadata_from_units handles common unit magnitudes", {
  expect_equal(time_metadata_from_units("age", "ka")$timeExponent, 3)
  expect_equal(time_metadata_from_units("age", "Ma")$timeExponent, 6)
  expect_equal(time_metadata_from_units("age", "Ga")$timeExponent, 9)
  expect_equal(time_metadata_from_units("age", "yr b2k")$timeDatum, 2000)
  expect_equal(time_metadata_from_units("year", "yr AD")$timeDirection, "prograde")
})

test_that("primary column detection prefers isPrimary over age/year", {
  table_data <- list(
    tableName = "t",
    age = list(variableName = "age", units = "yr BP", values = c(1, 2, 3)),
    calAge = list(variableName = "calAge", units = "yr BP", values = c(10, 20, 30),
                  isPrimary = TRUE)
  )
  tc <- identify_time_column(table_data)
  expect_equal(tc$variableName, "calAge")
})

test_that("a depth or proxy column flagged isPrimary is not used as time", {
  table_data <- list(
    tableName = "t",
    depth = list(variableName = "depth", units = "cm", values = c(0.02, 0.04, 0.06),
                 isPrimary = TRUE),
    d18O = list(variableName = "d18O", units = "permil", values = c(-5, -6, -7),
                isPrimary = TRUE),
    age = list(variableName = "age", units = "yr BP", values = c(100, 200, 300),
               isPrimary = TRUE)
  )
  tc <- identify_time_column(table_data)
  expect_equal(tc$variableName, "age")

  table_data$age$isPrimary <- NULL
  expect_equal(identify_time_column(table_data)$variableName, "age")

  table_data$age <- NULL
  expect_null(identify_time_column(table_data))
})

test_that("primaryAgeColumn wins among time columns, and is ignored on other columns", {
  table_data <- list(
    tableName = "t",
    grayscale = list(variableName = "grayscale", units = "unitless", values = c(1, 2, 3),
                     primaryAgeColumn = TRUE),
    year = list(variableName = "year", units = "CE", values = c(1990, 1991, 1992),
                isPrimary = TRUE),
    calAge = list(variableName = "calAge", units = "yr BP", values = c(60, 59, 58),
                  primaryAgeColumn = TRUE)
  )
  expect_equal(identify_time_column(table_data)$variableName, "calAge")
  table_data$calAge <- NULL
  expect_equal(identify_time_column(table_data)$variableName, "year")
})

test_that("extractTs puts the age column, not depth, in time", {
  L <- readLipd(test_path("ODP1098B13.lpd"))
  mt <- L$paleoData[[1]]$measurementTable[[1]]
  for(i in which(vapply(mt, is.list, logical(1)))){
    mt[[i]]$isPrimary <- NULL
  }
  mt$depth$isPrimary <- TRUE
  L$paleoData[[1]]$measurementTable[[1]] <- mt
  TS <- extractTs(L)
  expect_equal(TS[[1]]$time, TS[[1]]$age)
})

test_that("is_time_column recognises time axes", {
  expect_true(is_time_column("age", "yr BP"))
  expect_true(is_time_column("year", "count/yr"))
  expect_true(is_time_column("calage", "cal yr BP"))
  expect_true(is_time_column("agema", "Ma"))
  expect_true(is_time_column("t", "ka"))
  expect_true(is_time_column("t", "a"))
  expect_true(is_time_column("yearb2k", "yr b2k"))
  expect_false(is_time_column("depth", "cm"))
  expect_false(is_time_column("d18o", "permil"))
  expect_false(is_time_column("intensity", "a.u."))
  expect_false(is_time_column("ageuncertainty", "yr"))
  expect_false(is_time_column("agemax", "yr BP"))
  expect_false(is_time_column("age14c", "yr 14C BP"))
  expect_false(is_time_column("age", "yr 14C BP"))
  expect_false(is_time_column("grayscale", NULL))
  expect_false(is_time_column("mar", "g/cm2/yr"))
})

test_that("collapseTs preserves column number", {
  L <- readLipd(test_path("ODP1098B13.lpd"))
  ts <- extractTs(L)
  L2 <- collapseTs(ts)
  mt <- L2$paleoData[[1]]$measurementTable[[1]]
  cols <- mt[sapply(mt, is.list)]
  nums <- sapply(cols, function(x) x$number)
  expect_true(all(!is.na(nums)))
  expect_equal(sort(unname(unlist(nums))), seq_along(cols))
})

test_that("filterByCompilation filters by name and version", {
  mk <- function(vn, comp = NULL, ver = NULL){
    e <- list(paleoData_variableName = vn, paleoData_values = 1:3,
              paleoData_TSid = paste0("T", vn), mode = "paleo")
    if(!is.null(comp)){
      e[["inCompilation1_compilationName"]] <- comp
      e[["inCompilation1_compilationVersion"]] <- ver
    }
    e
  }
  ts <- structure(list(
    mk("d18O", "Temp12k", "1.0.0"),
    mk("SST", "Temp12k", "2.1.0"),
    mk("Mg", "Pages2k", "1.0.0"),
    mk("depth")
  ), class = c("lipd_ts", "list"))

  expect_length(filterByCompilation(ts, "Temp12k"), 2)
  expect_length(filterByCompilation(ts, "Temp12k", version = "2.0", version.op = ">="), 1)
  expect_length(filterByCompilation(ts, "Temp12k", version = "1.0.0", version.op = "=="), 1)
  expect_length(filterByCompilation(ts, "pages2k"), 1) # case-insensitive
  expect_length(filterByCompilation(ts, "none"), 0)
})

test_that("filterByCompilation compares LiPDverse underscore versions", {
  expect_true(lipdR:::compilation_version_matches("0_10_1", "0_10_0", `>=`))
  expect_true(lipdR:::compilation_version_matches("0_10_1", "0_9_0", `>`))
  expect_true(lipdR:::compilation_version_matches("0_10_1", "0.10.1", `==`))
  expect_false(lipdR:::compilation_version_matches("0_9_5", "0_10_0", `>=`))
  expect_true(lipdR:::compilation_version_matches(c("0_8_0", "0_10_1"), "0_10_0", `>=`))
  # not a version: falls back to an exact match
  expect_true(lipdR:::compilation_version_matches("beta", "beta", `>=`))
  expect_false(lipdR:::compilation_version_matches("beta", "0_1_0", `>=`))
})

test_that("filterByCompilation whole.dataset keeps a member dataset's other columns", {
  mk <- function(vn, ds, id = NULL, ver = NULL){
    e <- list(dataSetName = ds, paleoData_variableName = vn, paleoData_values = 1:3,
              paleoData_TSid = paste0(ds, vn), mode = "paleo")
    if(!is.null(id)) e$datasetId <- id
    if(!is.null(ver)){
      e[["inCompilation1_compilationName"]] <- "Temp12k"
      e[["inCompilation1_compilationVersion"]] <- ver
    }
    e
  }
  ts <- structure(list(
    mk("d18O", "A", "idA", "1_0_1"), mk("depth", "A", "idA"), mk("age", "A", "idA"),
    mk("SST", "B", "idB", "0_9_0"), mk("depth", "B", "idB"),
    mk("Mg", "C", NULL, "1_0_1"), mk("depth", "C"),
    mk("depth", "D")
  ), class = c("lipd_ts", "list"))
  tsid <- function(x) vapply(x, function(e) e$paleoData_TSid, character(1))

  expect_equal(tsid(filterByCompilation(ts, "Temp12k", version = "1_0_0")), c("Ad18O", "CMg"))
  expect_equal(tsid(filterByCompilation(ts, "Temp12k", version = "1_0_0", whole.dataset = TRUE)),
               c("Ad18O", "Adepth", "Aage", "CMg", "Cdepth"))
  expect_length(filterByCompilation(ts, "Temp12k", whole.dataset = TRUE), 7)
  tib <- filterByCompilation(as.lipdTsTibble(ts), "Temp12k", version = "1_0_0", whole.dataset = TRUE)
  expect_true(is.lipdTsTibble(tib))
  expect_equal(nrow(tib), 5)
})

test_that("whole.dataset matches by name when only one of the entries has an id", {
  mk <- function(vn, ds, id = NULL, ver = NULL){
    e <- list(dataSetName = ds, paleoData_variableName = vn, paleoData_values = 1:3,
              paleoData_TSid = paste0(ds, vn, if(is.null(id)) "" else id), mode = "paleo")
    if(!is.null(id)) e$datasetId <- id
    if(!is.null(ver)){
      e[["inCompilation1_compilationName"]] <- "Temp12k"
      e[["inCompilation1_compilationVersion"]] <- ver
    }
    e
  }
  ts <- structure(list(
    mk("d18O", "A", "idA", "1_0_1"), mk("depth", "A"),      # member has an id, depth doesn't
    mk("Mg", "B", NULL, "1_0_1"), mk("depth", "B", "idB"),  # member has no id, depth does
    mk("depth", "A", "idOther")                             # same name, different known id
  ), class = c("lipd_ts", "list"))
  tsid <- function(x) vapply(x, function(e) e$paleoData_TSid, character(1))
  expect_equal(tsid(filterByCompilation(ts, "Temp12k", whole.dataset = TRUE)),
               c("Ad18OidA", "Adepth", "BMg", "BdepthidB"))
})

test_that("print/summary work when a paleoData object has no measurement table", {
  L <- readLipd(test_path("ODP1098B13.lpd"))
  L$paleoData[[1]]$measurementTable <- NULL
  expect_error(suppressWarnings(capture.output(print(L))), NA)
  expect_error(suppressWarnings(capture.output(summary(L))), NA)
})
