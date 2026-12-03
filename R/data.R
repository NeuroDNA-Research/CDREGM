#' CDR Country Indicator Panel, 1995-2024
#'
#' Annual panel of the raw CDR model inputs for the 79 CDR countries,
#' 1995-2024, in the format of the published 2014 CDR model (Ridley & Khan,
#' 2018; Ridley & Llaugel, 2018).  Built by `data-raw/cdr_workbooks.R` from
#' the yearly CDR workbooks (1995-2016 historic files and the 2017-2024
#' files in `sources/`), harmonised so that every year uses the same data
#' types and calculations as the 2014 model.  [cdr_build_panel()] turns it
#' into the standardized C, D, R, N variables, year by year.
#'
#' **Harmonisation.**  The 2017-2024 workbooks store governance *scores*
#' (EIU Democracy Index, TI CPI) where the paper uses *ranks*; these are
#' converted to within-year ranks among the 79 countries (1 = best), so
#' D and R are computed exactly as in the paper.  Audited corrections and
#' gap fills are listed in `data-raw/cdr_corrections.csv` (South Korea's
#' 2017-2024 population and capitalization; 2021-2024 capitalization gaps
#' filled from exchange / CEIC sources, see `capitalization_source`).
#'
#' **Caveats** (also in `attr(indicators, "notes")`):
#' * In the 1995-2016 workbooks only GDP varies; every other input is the
#'   2014 value (`carried_from_2014`).
#' * GDP for 2003 equals 2004, and 2011 equals 2012, in the source files.
#' * The GDP vintage changes between the 2016 and 2017 workbooks.
#' * Natural-resource rents (% of GDP) are the 2014 values in every year.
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
#'   \item{capitalization_source}{`"workbook"`, `"wdi"` (World Bank fill) or
#'     `"supplement"` (exchange / CEIC fill); `NA` when missing (character)}
#'   \item{carried_from_2014}{`TRUE` when the non-GDP inputs are copies of
#'     the 2014 values (logical)}
#' }
#' @source
#' Yearly CDR workbooks (IMF WEO PPP GDP; World Bank WDI market
#' capitalization and population; Democracy Ranking / EIU Democracy Index;
#' Transparency International CPI; World Bank natural resource rents).
#' See `attr(indicators, "sources")`.
#'
#' World Bank WDI: \url{https://databank.worldbank.org/source/world-development-indicators}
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
