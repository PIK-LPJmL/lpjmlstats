# copy a test data directory to a temporary directory
copy_testdata <- function(path = "path2") {
  dir <- tempfile("testdata_")
  dir.create(dir)
  file.copy(list.files(test_path("../testdata", path), full.names = TRUE), dir)
  dir
}

# change entries of the json meta file of an output
edit_meta <- function(dir, var, ...) {
  file <- file.path(dir, paste0(var, ".bin.json"))
  meta <- jsonlite::read_json(file)
  changes <- list(...)
  meta[names(changes)] <- changes
  jsonlite::write_json(meta, file, auto_unbox = TRUE, pretty = TRUE, digits = NA)
}

baseline_dir <- test_path("../testdata/path1")
test_settings <- list(soiln = c(GlobSumTimeAvgTable), soiln_layer = c(GlobSumTimeseries))
test_options <- test_m_options[c("GlobSumTimeAvgTable", "GlobSumTimeseries")]

run_check <- function(under_test_dir,
                      settings = test_settings,
                      metric_options = test_options,
                      ...) {
  check_settings(baseline_dir, under_test_dir, settings, metric_options,
                 pdf_report = FALSE, ...)
}

test_that("check_settings passes for valid settings and data", {
  expect_no_error(run_check(test_path("../testdata/path2")))
})

test_that("check_settings finds structural differences between setups (P7)", {
  dir <- copy_testdata()
  edit_meta(dir, "soiln_layer", band_names = list(250, 500, 1000, 2000, 3000))
  expect_error(run_check(dir), "soiln_layer: band_names differs")
})

test_that("check_settings finds years not covered by an output", {
  dir <- copy_testdata()
  edit_meta(dir, "soiln", firstyear = 2010, lastyear = 2019)
  expect_error(run_check(dir), "years 2009-2018 are needed")
})

test_that("check_settings finds missing auxiliary files and bands", {
  dir <- copy_testdata()
  file.remove(file.path(dir, c("terr_area.bin.json", "terr_area.bin")))
  expect_error(run_check(dir), "no terr_area file found")

  settings <- list(`soiln_layer$999` = c(GlobSumTimeseries))
  expect_error(run_check(test_path("../testdata/path2"), settings, test_options[2]),
               "band\\(s\\) 999 not found")
})

test_that("check_settings finds invalid metric options", {
  ut_dir <- test_path("../testdata/path2")
  options <- test_options
  options$GlobSumTimeAvgTable$no_such_option <- 1
  expect_error(run_check(ut_dir, metric_options = options), "does not exist")

  options <- test_options
  options$GlobSumTimeAvgTable$font_size <- "large"
  expect_error(run_check(ut_dir, metric_options = options), "font_size of GlobSumTimeAvgTable")
})

test_that("check_settings uses the check_input hook of metrics", {
  settings <- list(soiln = c(GlobSumTimeAvgTableFPC))
  options <- list(GlobSumTimeAvgTableFPC = m_option)
  expect_error(run_check(test_path("../testdata/path2"), settings, options),
               "natural stand fraction")
})

test_that("check_settings finds a missing report directory", {
  expect_error(
    check_settings(baseline_dir, test_path("../testdata/path2"), test_settings,
                   test_options, pdf_report = TRUE,
                   output_file = file.path(tempdir(), "no_such_dir", "report.pdf")),
    "directory of output_file does not exist"
  )
})

test_that("check_settings lists all problems at once", {
  dir <- copy_testdata()
  edit_meta(dir, "soiln_layer", nbands = 4)
  file.remove(file.path(dir, c("terr_area.bin.json", "terr_area.bin")))
  expect_error(run_check(dir), "2 problem\\(s\\) found")
})

test_that("output files with time step prefix of LPJmL < 6.2.4 are found", {
  rlang::local_options(rlib_warning_verbosity = "verbose")
  dir <- copy_testdata()
  file.rename(file.path(dir, "soiln.bin.json"), file.path(dir, "msoiln.bin.json"))
  expect_warning(file <- find_output_file(dir, "soiln", ".bin.json"), "deprecated")
  expect_equal(basename(file), "msoiln.bin.json")
  expect_warning(run_check(dir), "deprecated")
  expect_warning(out <- benchmark(baseline_dir, dir, list(soiln = c(GlobSumTimeAvgTable)),
                                  metric_options = test_options[1], pdf_report = FALSE,
                                  check = FALSE),
                 "deprecated")
  expect_equal(out$GlobSumTimeAvgTable$var_grp_list$soiln$under_test[[1]]$data, 196.5053,
               ignore_attr = TRUE, tolerance = 1e-6)

  # a prefixed file with a different name in its metadata is not used
  edit_meta(dir, "msoiln", variable = "msoiln")
  expect_equal(find_output_file(dir, "soiln", ".bin.json"), file.path(dir, "soiln.bin.json"))
})
