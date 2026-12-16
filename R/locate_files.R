# Locate the urls of the RTT zip files ------------------------------------
#
# The zip files are linked to from one page per financial year, which are in
# turn linked to from the RTT landing page. They are located by:
#
#   1. scraping the web pages with rvest (the default), or, if that fails,
#   2. querying the NHS England WordPress REST API for the uploaded files.
#
# Scraping can fail when the website challenges automated traffic (for example
# on GitHub Actions runners, where the site returns HTTP 202 with a challenge
# page instead of the requested page). The WordPress API is not challenged.
#
# Both methods return a named character vector of zip file urls, where the
# names contain the month of the data in "mmmyy" format (eg "Jul25").

#' Default url of the RTT landing page
#' @noRd
rtt_landing_url <- "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/"

#' Base url of the NHS England statistics WordPress REST API
#' @noRd
wp_api_url <- "https://www.england.nhs.uk/statistics/wp-json/wp/v2"

#' User agent sent with every request
#' @noRd
nhsrtt_user_agent <- "NHSRtt R package (https://github.com/nhs-bnssg-analytics/NHSRtt)"


# locating with fallback --------------------------------------------------

#' Locate the RTT zip files for a range of financial years
#'
#' Scrapes the RTT web pages first. If the website can't be scraped (eg it
#' returns a bot challenge or no links), the WordPress API is used instead.
#'
#' @param url string; url of the RTT landing page
#' @param year_start numeric; first calendar year of the earliest financial
#'   year required (eg 2023 for 2023-24). `NULL` selects the latest financial
#'   year only
#' @param year_end numeric; two digit final year of the latest financial year
#'   required (eg 25 for 2024-25). `NULL` selects the latest financial year only
#' @param method string; "auto" scrapes and falls back to the API, "scrape" and
#'   "api" use one method only
#' @return named character vector of zip file urls, with names containing the
#'   month of the data in "mmmyy" format
#' @noRd
rtt_zip_links <- function(
  url = rtt_landing_url,
  year_start = NULL,
  year_end = NULL,
  method = c("auto", "scrape", "api")
) {
  method <- match.arg(method)

  if (method == "scrape") {
    return(scrape_rtt_zip_links(url, year_start, year_end))
  }

  if (method == "api") {
    return(wp_rtt_zip_links(url, year_start, year_end))
  }

  use_api_instead <- function(cnd) {
    message(
      "Couldn't scrape the RTT web pages (",
      conditionMessage(cnd),
      "); locating files with the WordPress API instead."
    )
    wp_rtt_zip_links(url, year_start, year_end)
  }

  tryCatch(
    scrape_rtt_zip_links(url, year_start, year_end),
    nhsrtt_scrape_failed = use_api_instead,
    httr2_error = use_api_instead
  )
}

#' Returns the url for the latest available file
#'
#' @inheritParams rtt_zip_links
#' @return named character vector of length 1; the url of the zip file for
#'   the latest month of data
#' @noRd
latest_rtt_file <- function(url = rtt_landing_url) {
  zip_files <- rtt_zip_links(url)

  zip_files[which.max(monyr_to_date(names(zip_files)))]
}

#' Select the financial years of interest
#'
#' @param financial_years character; financial years in the format "yyyy-yy"
#'   (extra text after this is ignored)
#' @inheritParams rtt_zip_links
#' @return logical vector, TRUE for the financial years to keep
#' @noRd
select_financial_years <- function(financial_years, year_start, year_end) {
  first_year <- as.numeric(substr(financial_years, 1, 4))
  last_year <- as.numeric(substr(financial_years, 6, 7))

  if (is.null(year_start) || is.null(year_end)) {
    return(first_year == max(first_year))
  }

  first_year >= year_start & last_year <= year_end
}


# scraping ----------------------------------------------------------------

#' Build a request to an NHS England url
#'
#' @param url string; the url to request
#' @return an httr2 request
#' @noRd
nhs_request <- function(url) {
  httr2::request(url) |>
    httr2::req_user_agent(nhsrtt_user_agent) |>
    # retries rate limiting (429) and service unavailable (503) responses
    httr2::req_retry(max_tries = 3)
}

#' Read the html of an NHS England web page
#'
#' httr2 treats any 2xx status as a success, but the website returns HTTP 202
#' with a bot challenge page (that has none of the expected links) when it
#' blocks a request, so anything other than 200 is treated as a failure.
#'
#' @param url string; url of the web page
#' @return an xml document
#' @noRd
read_nhs_page <- function(url) {
  response <- nhs_request(url) |>
    httr2::req_perform()

  status <- httr2::resp_status(response)
  if (status != 200) {
    rlang::abort(
      paste0("HTTP ", status, " from ", url),
      class = "nhsrtt_scrape_failed"
    )
  }

  httr2::resp_body_html(response)
}

#' Identify links within a given url
#'
#' @param url string; url of interest to identify the urls within
#' @return named character vector of the urls linked to within the provided
#'   url, named by the link text
#' @importFrom stats setNames
#' @noRd
obtain_links <- function(url) {
  links <- read_nhs_page(url) |>
    rvest::html_elements("a")

  stats::setNames(
    rvest::html_attr(links, "href"),
    nm = trimws(rvest::html_text(links))
  )
}

#' Locate the RTT zip files by scraping the RTT web pages
#'
#' @inheritParams rtt_zip_links
#' @inherit rtt_zip_links return
#' @noRd
scrape_rtt_zip_links <- function(url, year_start, year_end) {
  annual_pages <- obtain_links(url) |>
    (\(x) x[grepl("^[0-9]{4}-[0-9]{2}", names(x))])() |>
    (\(x) x[!grepl("xls$", x)])()

  if (length(annual_pages) == 0) {
    rlang::abort(
      paste("no links to financial year pages found on", url),
      class = "nhsrtt_scrape_failed"
    )
  }

  zip_files <- annual_pages[
    select_financial_years(names(annual_pages), year_start, year_end)
  ] |>
    purrr::map(obtain_links) |>
    unname() |>
    unlist() |>
    (\(x) x[grepl("zip$", x)])() |>
    # the latest month is linked to twice on the latest financial year page
    (\(x) x[!duplicated(x)])()

  if (length(zip_files) == 0) {
    rlang::abort(
      "no zip files found on the financial year pages",
      class = "nhsrtt_scrape_failed"
    )
  }

  zip_files
}


# WordPress API -----------------------------------------------------------

#' Query a WordPress API endpoint, combining all pages of results
#'
#' @param endpoint string; the endpoint, eg "pages" or "media"
#' @param ... query parameters, eg `parent = 39788`
#' @return list with one element per item returned
#' @noRd
wp_get <- function(endpoint, ...) {
  httr2::request(wp_api_url) |>
    httr2::req_url_path_append(endpoint) |>
    httr2::req_url_query(..., per_page = 100) |>
    httr2::req_user_agent(nhsrtt_user_agent) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform_iterative(
      next_req = httr2::iterate_with_offset(
        "page",
        # the total is 0 when there are no results, but one page is returned
        resp_pages = \(resp) {
          max(1, as.numeric(httr2::resp_header(resp, "X-WP-TotalPages")))
        }
      ),
      max_reqs = Inf
    ) |>
    httr2::resps_data(\(resp) httr2::resp_body_json(resp))
}

#' Find the financial year pages below the RTT landing page
#'
#' @inheritParams rtt_zip_links
#' @return tibble with the `id` and `financial_year` ("yyyy-yy") of each page
#' @noRd
wp_rtt_annual_pages <- function(url) {
  landing_page <- wp_get("pages", slug = basename(url), `_fields` = "id,link") |>
    purrr::keep(\(page) sub("/$", "", page$link) == sub("/$", "", url))

  if (length(landing_page) != 1) {
    stop("Couldn't find the page ", url, " in the WordPress API")
  }

  annual_pages <- wp_get(
    "pages",
    parent = landing_page[[1]]$id,
    `_fields` = "id,slug"
  )

  dplyr::tibble(
    id = purrr::map_dbl(annual_pages, "id"),
    slug = purrr::map_chr(annual_pages, "slug")
  ) |>
    dplyr::filter(grepl("^rtt-data-[0-9]{4}-[0-9]{2}$", .data$slug)) |>
    dplyr::mutate(financial_year = sub("rtt-data-", "", .data$slug))
}

#' List the zip files uploaded to a WordPress page
#'
#' @param parent numeric; id of the page the files are attached to (0 for
#'   files that aren't attached to a page)
#' @return tibble with the upload `date`, `title` and `source_url` of each zip
#'   file
#' @noRd
wp_zip_media <- function(parent) {
  media <- wp_get(
    "media",
    parent = parent,
    mime_type = "application/zip",
    `_fields` = "date,title,source_url"
  )

  dplyr::tibble(
    date = purrr::map_chr(media, "date"),
    title = purrr::map_chr(media, \(file) file$title$rendered),
    source_url = purrr::map_chr(media, "source_url")
  )
}

#' Locate the RTT zip files using the WordPress API
#'
#' The media library keeps the original file when a month of data is revised,
#' some revised files aren't attached to any page, and some files are attached
#' to the page for a different financial year. So all the full csv data files
#' attached to the selected financial year pages, plus those that are
#' unattached, are combined and the most recently uploaded file for each month
#' is kept.
#'
#' @inheritParams rtt_zip_links
#' @inherit rtt_zip_links return
#' @noRd
wp_rtt_zip_links <- function(url, year_start, year_end) {
  annual_pages <- wp_rtt_annual_pages(url) |>
    dplyr::filter(
      select_financial_years(.data$financial_year, year_start, year_end)
    )

  if (nrow(annual_pages) == 0) {
    stop("No RTT financial year pages found in the WordPress API")
  }

  first_year <- as.numeric(substr(annual_pages$financial_year, 1, 4))
  first_month <- as.Date(paste0(min(first_year), "-04-01"))
  last_month <- as.Date(paste0(max(first_year) + 1, "-03-01"))

  zip_files <- c(annual_pages$id, unattached = 0) |>
    purrr::map(wp_zip_media) |>
    purrr::list_rbind() |>
    dplyr::filter(
      grepl("Full-CSV-data-file-[A-Za-z]{3}[0-9]{2}", .data$source_url)
    ) |>
    dplyr::mutate(month = monyr_to_date(basename(.data$source_url))) |>
    dplyr::filter(dplyr::between(.data$month, first_month, last_month)) |>
    # keep the most recently uploaded file for each month
    dplyr::arrange(dplyr::desc(.data$date)) |>
    dplyr::filter(!duplicated(.data$month)) |>
    dplyr::arrange(dplyr::desc(.data$month))

  stats::setNames(zip_files$source_url, nm = zip_files$title)
}


# months ------------------------------------------------------------------

#' Subset mmmyy from a string
#'
#' @param x the string
#'
#' @return subsetted string in the format "mmmyy"
#' @noRd
extract_monyr <- function(x) {
  start_character <- regexpr(
    pattern = "[[:alpha:]]{3}[[:digit:]]{2}",
    text = x
  ) |>
    as.numeric()

  monyr <- substr(
    x,
    start_character,
    start_character + 4
  )

  return(monyr)
}

#' Convert strings containing "mmmyy" to the first day of that month
#'
#' @param x character; strings containing a month in "mmmyy" format
#' @return date vector
#' @noRd
monyr_to_date <- function(x) {
  as.Date(paste0("01", extract_monyr(x)), format = "%d%b%y")
}
