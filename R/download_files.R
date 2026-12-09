# Download and unzip files whose urls have already been located (see
# locate_files.R)

#' Download a zip file and extract its contents into the temporary directory
#'
#' @param zip_url string; url of zip file for downloading and unzipping
#' @importFrom dplyr pull
#' @importFrom rlang .data
#' @return file path location of the csv file stored in the zip file
#' @noRd
download_unzip_files <- function(zip_url) {
  # if (!isTRUE(file.info(directory)$isdir))
  #   dir.create(directory, recursive = TRUE)
  temporary_directory <- tempdir()
  temp <- tempfile()

  utils::download.file(
    zip_url,
    temp,
    quiet = TRUE
  )

  zipped_files <- utils::unzip(
    zipfile = temp,
    list = TRUE
  ) |>
    dplyr::pull(.data$Name)

  extracted_files <- utils::unzip(
    zipfile = temp,
    files = zipped_files,
    exdir = temporary_directory
  )

  unlink(temp)

  return(extracted_files)
}

#' Download several files concurrently
#'
#' @param urls character; urls of files to download
#' @return character vector of temporary file paths, in the same order as
#'   `urls`
#' @noRd
download_files <- function(urls) {
  destfiles <- vapply(
    urls,
    function(x) tempfile(fileext = ".zip"),
    character(1),
    USE.NAMES = FALSE
  )

  if (length(urls) > 0) {
    # with libcurl, a vector of urls is downloaded simultaneously
    utils::download.file(
      url = unname(urls),
      destfile = destfiles,
      method = "libcurl",
      quiet = TRUE,
      mode = "wb"
    )
  }

  return(destfiles)
}

#' Extract the contents of a zip file into the temporary directory
#'
#' @param zip_path string; path to a local zip file
#' @return file path(s) of the extracted files
#' @noRd
unzip_file <- function(zip_path) {
  zipped_files <- utils::unzip(
    zipfile = zip_path,
    list = TRUE
  )[["Name"]]

  extracted_files <- utils::unzip(
    zipfile = zip_path,
    files = zipped_files,
    exdir = tempdir()
  )

  return(extracted_files)
}
