# Generate the golden outputs used by tests/testthat/test-golden_output.R
#
# The golden outputs are the result of running tidy_file() on fixed monthly
# RTT "Full CSV" zip files from NHS England. They are compared against the
# current implementation in the tests so that refactoring of tidy_file() and
# get_rtt_data() can be checked to give the same values.
#
# Only regenerate these from a commit whose implementation is trusted to be
# correct: regenerating from a broken implementation will make the tests pass
# against the broken output. The outputs in the repository were generated from
# the implementation on main at commit 6a5657e.
#
# The md5 of each zip file is recorded so that the tests are skipped (rather
# than failing) if NHS England replace the file at the same url.
#
# Run from the package root with:
#   Rscript data-raw/golden_rtt_output.R

pkgload::load_all()

golden_dir <- file.path("tests", "testthat", "golden")
dir.create(golden_dir, showWarnings = FALSE, recursive = TRUE)

sources <- data.frame(
  label = c("jan23_RVJ", "feb17_RVJ"),
  url = c(
    # current file layout
    "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2023/08/Full-CSV-data-file-Jan23-revised-ZIP-3609K.zip",
    # older file layout: title rows above the header, a Year column and a
    # "Period Name" month rather than a "Period" field
    "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2016/06/Full-CSV-data-file-Feb17-revised-ZIP-2815K.zip"
  ),
  period = c("2023-01-01", "2017-02-01"),
  trust_codes = c("RVJ", "RVJ")
)

sources$md5 <- NA_character_

for (i in seq_len(nrow(sources))) {
  zip_path <- tempfile(fileext = ".zip")
  utils::download.file(sources$url[i], zip_path, mode = "wb", quiet = TRUE)
  sources$md5[i] <- unname(tools::md5sum(zip_path))

  exdir <- tempfile("golden_")
  dir.create(exdir)
  csv_path <- utils::unzip(zip_path, exdir = exdir)
  stopifnot(length(csv_path) == 1)

  golden <- tidy_file(
    csv_filepath = csv_path,
    trust_codes = sources$trust_codes[i]
  )

  saveRDS(
    golden,
    file.path(golden_dir, paste0(sources$label[i], ".rds")),
    compress = "xz"
  )

  unlink(c(zip_path, exdir), recursive = TRUE)
}

utils::write.csv(
  sources,
  file.path(golden_dir, "sources.csv"),
  row.names = FALSE
)
