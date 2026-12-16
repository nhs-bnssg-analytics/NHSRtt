# download_files ----------------------------------------------------------

test_that("download_files returns an empty vector for no urls", {
  expect_identical(download_files(character(0)), character(0))
})

test_that("download_files downloads each url to its own file, in order", {
  src <- c(
    withr::local_tempfile(lines = "first", fileext = ".txt"),
    withr::local_tempfile(lines = "second", fileext = ".txt")
  )
  urls <- paste0("file://", normalizePath(src))

  result <- download_files(urls)
  withr::defer(unlink(result))

  expect_type(result, "character")
  expect_length(result, 2)
  expect_false(anyDuplicated(result) > 0)
  expect_true(all(grepl("\\.zip$", result)))
  expect_true(all(file.exists(result)))
  expect_identical(readLines(result[1]), "first")
  expect_identical(readLines(result[2]), "second")
})

test_that("download_files drops names from urls", {
  src <- withr::local_tempfile(lines = "x")
  result <- download_files(c(a = paste0("file://", normalizePath(src))))
  withr::defer(unlink(result))

  expect_null(names(result))
})


# unzip_file --------------------------------------------------------------

test_that("unzip_file extracts all files and returns their paths", {
  skip_if(Sys.which("zip") == "", "zip utility not available")

  src_dir <- withr::local_tempdir()
  writeLines("a", file.path(src_dir, "unzip_test_a.csv"))
  writeLines("b", file.path(src_dir, "unzip_test_b.csv"))

  zip_path <- withr::local_tempfile(fileext = ".zip")
  withr::with_dir(
    src_dir,
    utils::zip(
      zip_path,
      files = c("unzip_test_a.csv", "unzip_test_b.csv"),
      flags = "-q"
    )
  )

  result <- unzip_file(zip_path)
  withr::defer(unlink(result))

  expect_length(result, 2)
  expect_setequal(basename(result), c("unzip_test_a.csv", "unzip_test_b.csv"))
  expect_true(all(normalizePath(dirname(result)) == normalizePath(tempdir())))
  expect_identical(readLines(result[basename(result) == "unzip_test_a.csv"]), "a")
  expect_identical(readLines(result[basename(result) == "unzip_test_b.csv"]), "b")
})
