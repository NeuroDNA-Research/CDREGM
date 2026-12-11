# Run from the repository root. Only independently sourced inputs enter the site.
source("R/cdr_core.R")
source("R/cdr_tier6_utils.R")
load("data/countries.rda")
inputs <- read.csv("data-raw/indicator_inputs.csv", na.strings = "")
historical <- subset(inputs, year >= 1995 & year <= 2015)
recent <- read.csv("web/data/indicators-2016.csv", na.strings = "")
raw <- rbind(historical, recent)
stopifnot(!any(raw$carried_from_2014), all(table(raw$year) == 79),
          !anyDuplicated(raw[c("year", "iso2c")]), nrow(raw) == 79 * 22)
# Two legacy archive entries conflict with the Dominican first public offering.
raw$capitalization[raw$iso2c == "DO" & raw$year %in% c(1997, 1999)] <- NA_real_
raw$democracy_rank <- .rank_by_year(raw$democracy_score, raw$year)
raw$corruption_rank <- .rank_by_year(raw$corruption_score, raw$year)
panel <- .cdr_standardize_panel(.cdr_derive(raw), countries)
rows <- data.frame(name = panel$country, code = panel$iso2c, gdp = panel$gdp_pc,
                   capPC = panel$capitalization_pc, demRank = panel$democracy_rank,
                   corrRank = panel$corruption_rank, C = panel$C_std,
                   D = panel$D_std, R = panel$R_std, N = panel$N_std)
years <- split(rows, panel$year)
stopifnot(all(vapply(years, function(x) length(unique(x$code)) == 79 && !anyNA(x$gdp),
                     logical(1))))
# One descriptive cross-sectional fit per year, on available complete observations.
series <- lapply(years, function(x) {
  x$g <- cdr_standardize(x$gdp)
  fit <- lm(g ~ C + D + R + I(C * D * R) + N, data = x)
  list(countries = x[order(x$name), setdiff(names(x), "g")],
       fit = as.list(setNames(c(unname(coef(fit))[-1], summary(fit)$adj.r.squared,
                                nobs(fit)), c("C", "D", "R", "CDR", "N", "R2", "n"))))
})
writeLines(paste0("const HISTORICAL_PANEL = ", jsonlite::toJSON(
  series, auto_unbox = TRUE, na = "null", digits = 12), ";"),
  "web/webapp/assets/js/historical-panel.js")
