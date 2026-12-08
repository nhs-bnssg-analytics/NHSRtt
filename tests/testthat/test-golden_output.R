# Golden output tests
#
# Compare tidy_file() and get_rtt_data() against outputs saved from a trusted
# implementation (see data-raw/golden_rtt_output.R). The source files are
# downloaded from NHS England; the tests are skipped when offline or when the
# downloaded file no longer matches the md5 recorded when the golden output was
# created.

golden_sources <- function() {
  utils::read.csv(
    testthat::test_path("golden", "sources.csv"),
    colClasses = "character"
  )
}

# Download and unzip the source file for a golden output, returning the path
# to the csv file and the golden output. The test calling this is skipped if
# the file can't be downloaded or has changed since the golden output was
# created. Downloaded files are removed when the calling test finishes.
golden_source <- function(label, env = parent.frame()) {
  testthat::skip_on_cran()
  testthat::skip_if_offline("www.england.nhs.uk")

  sources <- golden_sources()
  src <- sources[sources$label == label, ]
  stopifnot(nrow(src) == 1)

  dir <- tempfile("golden_")
  dir.create(dir)
  # remove the downloaded files when the calling test finishes
  do.call(
    on.exit,
    list(substitute(unlink(dir, recursive = TRUE), list(dir = dir)), add = TRUE),
    envir = env
  )

  zip_path <- file.path(dir, "source.zip")
  downloaded <- tryCatch(
    utils::download.file(src$url, zip_path, mode = "wb", quiet = TRUE) == 0,
    error = function(e) FALSE,
    warning = function(w) FALSE
  )
  if (!isTRUE(downloaded)) {
    testthat::skip(paste("could not download", src$url))
  }

  md5 <- unname(tools::md5sum(zip_path))
  if (!identical(md5, src$md5)) {
    testthat::skip(
      paste0(
        "source file for '", label, "' has changed since the golden output ",
        "was recorded (md5 ", md5, ", expected ", src$md5, ")"
      )
    )
  }

  csv_path <- utils::unzip(zip_path, exdir = dir)
  stopifnot(length(csv_path) == 1)

  list(
    csv = csv_path,
    trust_codes = src$trust_codes,
    period = as.Date(src$period),
    golden = readRDS(testthat::test_path("golden", paste0(label, ".rds")))
  )
}

# Row order is not part of the contract, so sort by the key columns (which
# uniquely identify each row) before comparing
canonical <- function(df) {
  df |>
    dplyr::arrange(dplyr::across(!"value"))
}

expect_matches_golden <- function(object, golden) {
  expect_identical(names(object), names(golden))
  expect_identical(lapply(object, class), lapply(golden, class))
  expect_identical(levels(object$months_waited), levels(golden$months_waited))
  expect_equal(canonical(object), canonical(golden))
}

test_that("tidy_file matches golden output (current format, Jan 2023)", {
  src <- golden_source("jan23_RVJ")

  result <- tidy_file(
    csv_filepath = src$csv,
    trust_codes = src$trust_codes
  )

  expect_matches_golden(result, src$golden)
})

test_that("tidy_file matches golden output (older format, Feb 2017)", {
  src <- golden_source("feb17_RVJ")

  result <- tidy_file(
    csv_filepath = src$csv,
    trust_codes = src$trust_codes
  )

  expect_matches_golden(result, src$golden)
})

test_that("get_rtt_data matches golden output (Jan 2023)", {
  # also checks that the source file is unchanged, so that get_rtt_data
  # (which locates and downloads the file itself) is reading the same data
  src <- golden_source("jan23_RVJ")

  result <- get_rtt_data(
    date_start = src$period,
    date_end = lubridate::ceiling_date(src$period, unit = "month") - 1,
    trust_codes = src$trust_codes
  )

  expect_matches_golden(result, src$golden)
})
