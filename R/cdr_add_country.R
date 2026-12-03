#' Add a Country to the CDR Panel
#'
#' Appends a new country's indicator observations (and, if it is not
#' already in [countries], its name and latitude) to the bundled data,
#' rebuilds the standardized panel, and warns when any of the new
#' country's inputs fall outside the range of the original sample --
#' standardized scores for that country are then extrapolations.
#'
#' Inputs use the paper format of [indicators].  `democracy_rank` and
#' `corruption_rank` must be ranks on the same scale as the bundled data
#' (1 = best); ranks of the existing countries are not recomputed.
#'
#' @param code ISO-2 code of the new country.
#' @param indicators_row A data frame of indicator rows for the new
#'   country with columns `iso2c`, `year`, `gdp_pc`, `capitalization`
#'   (current US$), `democracy_rank`, `corruption_rank`,
#'   `natural_resources` (\% of GDP) and `population`.  The derived columns
#'   (`gdp`, `capitalization_pc`, `natural_resources_pc`) are computed.
#' @param country_row A one-row data frame with `code`, `country`,
#'   `latitude`.  Required only when `code` is not already in [countries].
#' @param indicators,countries Base datasets to extend.  Default the
#'   bundled [indicators] and [countries].
#'
#' @return A list with `indicators`, `countries` (the extended data
#'   frames), `panel` (the rebuilt standardized panel), and
#'   `extrapolation` (named logical: which inputs are outside the
#'   original sample range).
#'
#' @examples
#' new_rows <- data.frame(
#'   iso2c = "QA", year = 2023:2024,
#'   gdp_pc = c(120000, 121000), capitalization = c(1.6e11, 1.5e11),
#'   democracy_rank = c(70L, 70L), corruption_rank = c(25L, 25L),
#'   natural_resources = c(20, 20), population = c(2.7e6, 2.7e6))
#' out <- cdr_add_country("QA", new_rows,
#'   country_row = data.frame(code = "QA", country = "Qatar",
#'                            latitude = 25.3))
#' out$extrapolation
#'
#' @export
cdr_add_country <- function(code, indicators_row, country_row = NULL,
                            indicators = CDREGM::indicators,
                            countries  = CDREGM::countries) {
  stopifnot(is.data.frame(indicators_row))
  code <- toupper(code)
  inputs <- c("iso2c", "year", "gdp_pc", "capitalization", "democracy_rank",
              "corruption_rank", "natural_resources", "population")
  if (!all(inputs %in% names(indicators_row)))
    stop("`indicators_row` is missing columns: ",
         paste(setdiff(inputs, names(indicators_row)), collapse = ", "),
         call. = FALSE)

  cty <- countries
  cty$code[is.na(cty$code)] <- "NA"
  if (!code %in% cty$code) {
    if (is.null(country_row))
      stop("`code` is new; supply `country_row` with country and latitude.",
           call. = FALSE)
    cty <- rbind(cty, country_row[names(cty)])
  }

  new <- .cdr_derive(indicators_row[inputs])
  for (nm in setdiff(names(indicators), names(new)))
    new[[nm]] <- if (nm == "capitalization_source")
      ifelse(is.na(new$capitalization), NA_character_, "user") else
      rep(indicators[[nm]][NA_integer_], nrow(new))
  ind <- rbind(indicators, new[names(indicators)])
  ind <- ind[!duplicated(ind[c("iso2c", "year")], fromLast = TRUE), ]

  # Extrapolation check against the ORIGINAL sample
  check <- c("capitalization_pc", "democracy_rank", "corruption_rank",
             "natural_resources_pc")
  extra <- vapply(check, function(nm) {
    rng <- range(indicators[[nm]], na.rm = TRUE)
    v   <- new[[nm]]
    any(v < rng[1] | v > rng[2], na.rm = TRUE)
  }, logical(1))
  new_lat <- abs(cty$latitude[match(code, cty$code)])
  extra["latitude"] <- new_lat < min(abs(countries$latitude), na.rm = TRUE) ||
    new_lat > max(abs(countries$latitude), na.rm = TRUE)

  if (any(extra))
    warning("Country ", code, " is outside the original sample range for: ",
            paste(names(extra)[extra], collapse = ", "),
            " -- its standardized scores are extrapolations.", call. = FALSE)

  panel <- .cdr_standardize_panel(ind, cty)

  list(indicators = ind, countries = cty, panel = panel,
       extrapolation = extra)
}
