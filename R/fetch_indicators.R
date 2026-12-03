#' Fetch Country-Level CDR Indicators in the Paper Format
#'
#' Retrieves real GDP per capita (PPP), stock market capitalisation,
#' democracy, corruption, natural-resource rents and population from live
#' web sources (World Bank WDI/WGI and V-Dem) and returns them in the same
#' format as the bundled [indicators] dataset: US-dollar capitalization and
#' per-capita derivatives, and democracy / corruption as within-year ranks
#' (1 = best) among the requested countries.  Missing values are left as
#' `NA`; no back-filling is performed.
#'
#' The live sources are modern substitutes for the constructs used in the
#' published CDR workbooks (V-Dem for the Democracy Ranking / EIU index,
#' WGI Control of Corruption for the TI CPI), so a live panel is comparable
#' in *type and calculation* to [indicators] but not identical in values.
#'
#' @param countries Character vector of ISO 2-letter country codes.
#'   `NULL` (default) uses the 79 countries in the built-in [countries] dataset.
#'   Ranks are computed within this set.
#' @param year Integer.  Reference year to retrieve.  `NULL` (default) returns
#'   a panel covering the five most recently available years.
#' @param indicators Character vector selecting which indicators to fetch.
#'   Any subset of `c("gdp", "capitalization", "democracy", "corruption",
#'   "natural_resources", "population")`.  Defaults to all six.  Population
#'   and GDP are fetched automatically when a requested per-capita column
#'   needs them.
#'
#' @return A `data.frame` with columns `iso2c`, `year` and the paper-format
#'   columns for the requested indicators (`gdp_pc`, `gdp`, `capitalization`,
#'   `capitalization_pc`, `democracy_rank`, `corruption_rank`,
#'   `natural_resources`, `natural_resources_pc`, `population`).  It carries a
#'   `sources` attribute documenting the origin of each column.
#'
#' @section Data sources:
#' \describe{
#'   \item{gdp_pc}{World Bank WDI \code{NY.GDP.PCAP.PP.KD} -- GDP per capita,
#'     PPP, constant international dollars.}
#'   \item{capitalization}{World Bank WDI \code{CM.MKT.LCAP.CD} -- market
#'     capitalisation of listed domestic companies, current US dollars.}
#'   \item{democracy_rank}{Rank of the V-Dem electoral democracy index
#'     \code{v2x_polyarchy} (requires \pkg{vdemdata}).}
#'   \item{corruption_rank}{Rank of the World Bank WGI Control of Corruption
#'     estimate \code{GOV_WGI_CC.EST}.}
#'   \item{natural_resources}{World Bank WDI \code{NY.GDP.TOTL.RT.ZS} -- total
#'     natural resource rents, percent of GDP.}
#'   \item{population}{World Bank WDI \code{SP.POP.TOTL}.}
#' }
#'
#' @references
#' World Bank (2024). *World Development Indicators*.
#' \url{https://databank.worldbank.org/source/world-development-indicators}
#'
#' World Bank (2024). *Worldwide Governance Indicators*.
#' \url{https://info.worldbank.org/governance/wgi/}
#'
#' Coppedge, M. et al. (2024). *V-Dem Dataset v14*.
#' Varieties of Democracy (V-Dem) Project.
#' \url{https://www.v-dem.net/}
#'
#' @examples
#' if (interactive()) {
#'   # Single year, three countries (ranks are 1..3 within this set)
#'   d <- get_country_indicators(countries = c("US", "DE", "BR"), year = 2022)
#'   str(d)
#'   attr(d, "sources")
#'
#'   # Last-5-years panel for the default CDR country set
#'   panel <- get_country_indicators()
#'   table(panel$year)
#' }
#'
#' @export
get_country_indicators <- function(
    countries  = NULL,
    year       = NULL,
    indicators = c("gdp", "capitalization", "democracy", "corruption",
                   "natural_resources", "population")
) {
  indicators <- match.arg(
    indicators,
    choices    = c("gdp", "capitalization", "democracy", "corruption",
                   "natural_resources", "population"),
    several.ok = TRUE
  )
  countries <- .cdr_codes(countries)

  current_yr <- as.integer(format(Sys.Date(), "%Y"))
  if (is.null(year)) {
    start_yr <- current_yr - 6L   # extra buffer for lag-prone indicators
    end_yr   <- current_yr
  } else {
    year     <- as.integer(year)
    start_yr <- year
    end_yr   <- year
  }

  result <- .fetch_cdr_panel(countries, start_yr, end_yr, indicators)

  if (is.null(year)) {
    # Keep the five most recent years with any observed data
    vals <- result[setdiff(names(result), c("iso2c", "year"))]
    yrs  <- sort(unique(result$year[rowSums(!is.na(vals)) > 0]),
                 decreasing = TRUE)
    result <- result[result$year %in% utils::head(yrs, 5L), , drop = FALSE]
    rownames(result) <- NULL
  }
  result
}

# Resolve a country-code argument (NULL = the CDR set; Namibia is "NA").
.cdr_codes <- function(codes) {
  if (is.null(codes)) codes <- CDREGM::countries$code
  codes <- as.character(codes)
  codes[is.na(codes)] <- "NA"
  unique(codes)
}

# Fetch the live sources for `countries` x `start_yr:end_yr` and return the
# paper-format columns implied by `indicators`.
.fetch_cdr_panel <- function(countries, start_yr, end_yr,
                             indicators = c("gdp", "capitalization",
                                            "democracy", "corruption",
                                            "natural_resources",
                                            "population")) {
  out_cols <- list(
    gdp               = c("gdp_pc", "gdp"),
    capitalization    = c("capitalization", "capitalization_pc"),
    democracy         = "democracy_rank",
    corruption        = "corruption_rank",
    natural_resources = c("natural_resources", "natural_resources_pc"),
    population        = "population"
  )
  need_wb <- unique(c(
    if (any(c("gdp", "natural_resources") %in% indicators)) "gdp_pc",
    if ("capitalization" %in% indicators) "capitalization",
    if ("corruption" %in% indicators) "corruption_score",
    if ("natural_resources" %in% indicators) "natural_resources",
    if (any(c("gdp", "capitalization", "population") %in% indicators))
      "population"
  ))
  wb_map <- c(
    gdp_pc            = "NY.GDP.PCAP.PP.KD",
    capitalization    = "CM.MKT.LCAP.CD",
    corruption_score  = "GOV_WGI_CC.EST",
    natural_resources = "NY.GDP.TOTL.RT.ZS",
    population        = "SP.POP.TOTL"
  )[need_wb]

  res <- NULL
  if (length(wb_map) > 0L) {
    res <- .fetch_wb_indicators(countries, wb_map, start_yr, end_yr)
    res <- res[, intersect(c("iso2c", "year", names(wb_map)), names(res)),
               drop = FALSE]
  }
  if ("democracy" %in% indicators) {
    vd <- .fetch_vdem_democracy(countries, start_yr, end_yr)
    if (!is.null(vd)) {
      names(vd)[names(vd) == "democracy"] <- "democracy_score"
      res <- if (is.null(res)) vd else
        merge(res, vd, by = c("iso2c", "year"), all = TRUE)
    }
  }
  res <- res[res$iso2c %in% countries & res$year >= start_yr &
               res$year <= end_yr, , drop = FALSE]

  for (nm in c("gdp_pc", "capitalization", "natural_resources", "population"))
    if (!nm %in% names(res)) res[[nm]] <- NA_real_
  res <- .cdr_derive(res)
  if ("democracy_score" %in% names(res))
    res$democracy_rank <- .rank_by_year(res$democracy_score, res$year)
  if ("corruption_score" %in% names(res))
    res$corruption_rank <- .rank_by_year(res$corruption_score, res$year)

  cols <- intersect(unlist(out_cols[indicators]), names(res))
  res  <- res[order(res$iso2c, res$year), c("iso2c", "year", cols),
              drop = FALSE]
  rownames(res) <- NULL
  attr(res, "sources") <- .indicator_sources()[cols]
  res
}

# ---------------------------------------------------------------------------
# Private helpers
# ---------------------------------------------------------------------------

.fetch_wb_indicators <- function(countries, codes, start_yr, end_yr,
                                 batch_size = 40L) {
  # Split into batches to avoid URL-length timeouts on large country lists
  batches <- split(countries, ceiling(seq_along(countries) / batch_size))
  raw <- do.call(rbind, lapply(batches, function(batch) {
    wbstats::wb_data(
      indicator   = codes,
      country     = batch,
      start_date  = start_yr,
      end_date    = end_yr,
      return_wide = TRUE
    )
  }))

  # wb_data returns iso3c + iso2c + country + date + indicator columns
  raw$year  <- as.integer(raw$date)
  raw$date  <- NULL

  # wbstats returns Namibia's iso2c as logical NA rather than the string "NA"
  if ("iso3c" %in% names(raw))
    raw$iso2c[is.na(raw$iso2c) & raw$iso3c == "NAM"] <- "NA"

  # Rename WB indicator codes to friendly names
  for (nm in names(codes)) {
    code <- codes[[nm]]
    if (code %in% names(raw) && nm != code) {
      names(raw)[names(raw) == code] <- nm
    }
  }

  # Drop WB metadata columns we don't need
  drop <- intersect(c("iso3c", "unit", "obs_status", "footnote",
                      "last_updated"), names(raw))
  raw[, setdiff(names(raw), drop), drop = FALSE]
}

.fetch_vdem_democracy <- function(countries, start_yr, end_yr) {
  if (!requireNamespace("vdemdata", quietly = TRUE)) {
    message(
      "Package 'vdemdata' is needed for democracy data but is not installed.\n",
      "Install with: remotes::install_github(\"vdeminstitute/vdemdata\")\n",
      "Returning data without the 'democracy' column."
    )
    return(NULL)
  }

  vdem <- vdemdata::vdem  # the full V-Dem data object

  # V-Dem uses ISO country_text_id (3-letter) and country_id; we need iso2c.
  # The dataset contains a 'country_text_id' column (ISO3) which we map via
  # an internal lookup derived from the World Bank country list.
  wb_meta <- wbstats::wb_countries()
  iso_map  <- stats::setNames(wb_meta$iso2c, wb_meta$iso3c)

  sub <- vdem[
    vdem$year >= start_yr & vdem$year <= end_yr,
    c("country_text_id", "year", "v2x_polyarchy"),
    drop = FALSE
  ]

  sub$iso2c     <- iso_map[sub$country_text_id]
  sub$democracy <- sub$v2x_polyarchy
  sub           <- sub[!is.na(sub$iso2c) & sub$iso2c %in% countries, ]
  sub[, c("iso2c", "year", "democracy"), drop = FALSE]
}

.indicator_sources <- function() {
  c(
    gdp_pc =
      "World Bank WDI NY.GDP.PCAP.PP.KD (GDP per capita, PPP, constant intl $) via wbstats",
    gdp = "Derived: gdp_pc x population",
    capitalization =
      "World Bank WDI CM.MKT.LCAP.CD (market cap of listed domestic companies, current US$) via wbstats; missing values are NA",
    capitalization_pc = "Derived: capitalization / population",
    democracy_rank =
      "Within-year rank (1 = most democratic) of V-Dem v2x_polyarchy via vdemdata",
    corruption_rank =
      "Within-year rank (1 = least corrupt) of World Bank WGI GOV_WGI_CC.EST via wbstats",
    natural_resources =
      "World Bank WDI NY.GDP.TOTL.RT.ZS (total natural resource rents, % of GDP) via wbstats",
    natural_resources_pc = "Derived: natural_resources x gdp_pc / 100",
    population =
      "World Bank WDI SP.POP.TOTL (total population) via wbstats"
  )
}
