#' Fetch a Long Historical CDR Indicator Panel
#'
#' Downloads annual GDP, market capitalization, democracy, corruption,
#' natural-resource rents and population for the CDR countries over a
#' multi-year window from the live sources used by
#' [get_country_indicators()], in the same paper format as [indicators],
#' and caches the result locally.
#'
#' @param start_year First year to fetch.  Default `2000`.
#' @param end_year Last year.  `NULL` (default) uses the current year.
#' @param codes ISO-2 codes.  `NULL` (default) uses the CDR country set.
#' @param cache_dir Directory for the cache file.  Default a per-session
#'   temporary directory.
#' @param refresh If `TRUE`, ignore any cache and re-download.
#'
#' @return A data frame with the same columns as [indicators] covering
#'   `start_year:end_year`, carrying a `sources` attribute.  The cache
#'   file path is in `attr(, "cache")`.
#'
#' @seealso [get_country_indicators()], [cdr_update_data()]
#'
#' @examples
#' if (interactive()) {
#'   hp <- cdr_historical_panel(1995)
#'   table(hp$year)
#' }
#'
#' @export
cdr_historical_panel <- function(start_year = 2000, end_year = NULL,
                                 codes = NULL, cache_dir = tempdir(),
                                 refresh = FALSE) {
  if (!requireNamespace("wbstats", quietly = TRUE))
    stop("Package 'wbstats' is required.", call. = FALSE)
  start_year <- as.integer(start_year)
  end_year   <- as.integer(end_year %||% format(Sys.Date(), "%Y"))
  codes <- .cdr_codes(codes)

  cache <- file.path(cache_dir,
                     sprintf("cdr_historical_%d_%d.rds", start_year, end_year))
  if (!refresh && file.exists(cache)) {
    out <- readRDS(cache)
    attr(out, "cache") <- cache
    return(out)
  }

  out <- .fetch_cdr_panel(codes, start_year, end_year)

  dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
  saveRDS(out, cache)
  attr(out, "cache") <- cache
  out
}
