#' Refresh the Bundled CDR Datasets
#'
#' Re-downloads the indicator panel from the live sources (World Bank
#' WDI/WGI and V-Dem) in the paper format of [indicators], and returns it
#' with the (static) [countries] metadata.  Intended for package
#' maintenance and sensitivity work -- the bundled [indicators] is built
#' from the yearly CDR workbooks by `data-raw/cdr_workbooks.R`, and a live
#' panel substitutes modern constructs for some inputs (see
#' [get_country_indicators()]).
#'
#' @param codes ISO-2 codes.  `NULL` (default) uses the CDR country set.
#' @param start_year,end_year Year window for the indicator panel.  `NULL`
#'   uses [get_country_indicators()]'s default (the last five years).
#' @param path If given, a directory into which `indicators.rda` and
#'   `countries.rda` are written (xz-compressed).
#'
#' @return A list with `indicators` and `countries` data frames.
#'
#' @seealso [get_country_indicators()], [cdr_historical_panel()]
#'
#' @examples
#' if (interactive()) {
#'   fresh <- cdr_update_data()
#'   str(fresh$indicators)
#' }
#'
#' @export
cdr_update_data <- function(codes = NULL, start_year = NULL, end_year = NULL,
                            path = NULL) {
  if (!requireNamespace("wbstats", quietly = TRUE))
    stop("Package 'wbstats' is required.", call. = FALSE)

  codes <- .cdr_codes(codes)
  countries <- CDREGM::countries

  indicators <- if (is.null(start_year) && is.null(end_year)) {
    get_country_indicators(countries = codes)
  } else {
    cdr_historical_panel(
      start_year = start_year %||% 2000,
      end_year   = end_year,
      codes      = codes, refresh = TRUE)
  }

  if (!is.null(path)) {
    dir.create(path, showWarnings = FALSE, recursive = TRUE)
    e <- new.env()
    assign("indicators", indicators, e)
    assign("countries", countries, e)
    save(list = "indicators", envir = e,
         file = file.path(path, "indicators.rda"), compress = "xz")
    save(list = "countries", envir = e,
         file = file.path(path, "countries.rda"), compress = "xz")
  }

  list(indicators = indicators, countries = countries)
}
