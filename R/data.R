#' CDR Country Indicator Panel, 1995-2024
#'
#' Annual inputs for 79 countries. The single source file
#' `data-raw/indicator_inputs.csv` combines reconstructed 1995-2015
#' observations with the previously audited 2016-2024 panel.
#' [cdr_build_panel()] standardizes each year's cross-section.
#'
#' The 2014 rows are the exception: they hold the original 2014 CDR
#' workbook inputs used in the published model, so
#' `cdr_build_panel(year = 2014)` reproduces the published coefficients.
#' Because 2013 and 2015 come from the reconstructed series, growth into
#' and out of 2014 mixes sources.
#'
#' Historical democracy uses EIU in 2006, 2008, and 2010-2015, and V-Dem
#' electoral democracy in other years. Historical corruption uses TI CPI.
#' Each measure is ranked within year among available observations, with
#' rank 1 best and ties receiving the minimum rank. Missing scores stay
#' missing. CPI coverage varies and its methodology changed in 2012.
#'
#' Historical GDP uses constant 2021 international dollars. Workbook GDP
#' begins in 2016 and its vintage changes in 2017. Growth across these
#' boundaries mixes vintages. The 2016 non-GDP inputs repeat the original
#' 2014 workbook baseline. Resource rents retain that baseline in 2016-2024.
#'
#' @format A data frame with 2370 rows (79 countries x 30 years) and 13
#'   variables:
#' \describe{
#'   \item{iso2c}{ISO 2-letter country code (character)}
#'   \item{year}{Reference year (integer)}
#'   \item{gdp_pc}{Real GDP per capita, PPP international dollars (numeric)}
#'   \item{gdp}{Total PPP GDP, `gdp_pc * population` (numeric)}
#'   \item{capitalization}{Market capitalization of listed domestic
#'     companies, current US dollars; `NA` when unavailable (numeric)}
#'   \item{capitalization_pc}{`capitalization / population` -- the C input
#'     (numeric)}
#'   \item{democracy_rank}{Democracy rank among the 79 countries in that
#'     year, 1 = most democratic -- the D input (integer)}
#'   \item{corruption_rank}{Corruption rank among the 79 countries in that
#'     year, 1 = least corrupt -- the R input (integer)}
#'   \item{natural_resources}{Total natural resource rents, \% of GDP
#'     (numeric)}
#'   \item{natural_resources_pc}{`natural_resources * gdp_pc / 100` -- the
#'     N input (numeric)}
#'   \item{population}{Total population (numeric)}
#'   \item{capitalization_source}{`"workbook"`, `"wdi"` (World Bank series) or
#'     `"supplement"` (exchange or other supplement); `NA` when missing (character)}
#'   \item{carried_from_2014}{`TRUE` when the non-GDP inputs are copies of
#'     the 2014 values (logical)}
#' }
#' @source
#' World Bank WDI and archive releases, Nasdaq Baltic, Vietnam STC and IMF,
#' EIU, V-Dem, Transparency International, and the CDR workbooks with
#' audited supplements. See `attr(indicators, "sources")` and
#' `attr(indicators, "notes")`. The repository source guide is
#' `data-raw/historical_sources.csv`.
"indicators"

#' Country Reference Dataset
#'
#' ISO-2 country codes, names, and latitude (in decimal degrees) for the 79
#' countries in the CDR research dataset.  Latitudes are sourced from
#' \url{https://worldpopulationreview.com/country-rankings/latitude-by-country}.
#'
#' @format A data frame with 79 rows and 3 variables:
#' \describe{
#'   \item{code}{ISO 2-letter country code (character)}
#'   \item{country}{Country name (character)}
#'   \item{latitude}{Latitude in decimal degrees; negative values indicate the
#'     Southern Hemisphere (numeric)}
#' }
#' @source
#' Latitudes: \url{https://worldpopulationreview.com/country-rankings/latitude-by-country}
"countries"

#' Get the file path to a country flag image
#'
#' Returns the absolute path to the PNG flag bundled with the package for the
#' given ISO 2-letter country code.  Flags are available for all 79 CDR
#' countries (see `CDR$code`).
#'
#' @param code Character. ISO 2-letter country code (e.g. `"US"`, `"DE"`).
#'   See `countries$code` for the full list of available codes.
#' @return A character string with the full path to the PNG file, or `NA` if
#'   no flag is available for the requested code.
#' @examples
#' flag_path("US")
#' flag_path("DE")
#' @export
flag_path <- function(code) {
  stopifnot(is.character(code), length(code) == 1L)
  p <- system.file("flags", paste0(code, ".png"), package = "CDREGM")
  if (nzchar(p)) p else NA_character_
}
