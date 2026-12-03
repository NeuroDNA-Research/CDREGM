# ---- Tier 6 (data infrastructure) internal helpers ---------------------

# Min-max standardize `x` separately within each year, as the yearly CDR
# workbooks do (each year is its own cross-section).  `invert = TRUE`
# applies the paper's rank formula (max - x) / (max - min), so rank 1
# (best) maps to 1.
.std_by_year <- function(x, year, invert = FALSE) {
  if (invert) x <- -x
  out <- rep(NA_real_, length(x))
  for (yr in unique(year)) {
    i <- which(year == yr)
    out[i] <- cdr_standardize(x[i])
  }
  out
}

# Add the derived paper-format columns (gdp, capitalization_pc,
# natural_resources_pc) to an indicator frame that carries the raw inputs.
.cdr_derive <- function(ind) {
  ind$gdp <- ind$gdp_pc * ind$population
  ind$capitalization_pc <- ind$capitalization / ind$population
  ind$natural_resources_pc <- ind$natural_resources * ind$gdp_pc / 100
  ind
}

# Within-year rank (1 = best) of a higher-is-better score.
.rank_by_year <- function(score, year) {
  out <- rep(NA_integer_, length(score))
  for (yr in unique(year)) {
    i <- which(year == yr)
    out[i] <- as.integer(rank(-score[i], ties.method = "min",
                              na.last = "keep"))
  }
  out
}

# Standardize an indicator panel + country metadata into the modelling
# panel.  Follows the published CDR workbooks: within each year,
#   C = minmax(capitalization_pc)
#   D = (max - democracy_rank)  / (max - min)
#   R = (max - corruption_rank) / (max - min)
#   N = minmax(natural_resources_pc)
# L is the min-max of absolute latitude (static).
.cdr_standardize_panel <- function(indicators, countries) {
  ind <- indicators
  cty <- countries
  ind$iso2c[is.na(ind$iso2c)] <- "NA"
  cty$code[is.na(cty$code)]   <- "NA"

  p <- merge(ind, cty[, c("code", "country", "latitude")],
             by.x = "iso2c", by.y = "code", all.x = TRUE)
  p <- p[order(p$iso2c, p$year), , drop = FALSE]
  rownames(p) <- NULL
  p$C_std <- .std_by_year(p$capitalization_pc,    p$year)
  p$D_std <- .std_by_year(p$democracy_rank,       p$year, invert = TRUE)
  p$R_std <- .std_by_year(p$corruption_rank,      p$year, invert = TRUE)
  p$N_std <- .std_by_year(p$natural_resources_pc, p$year)
  p$L_std <- cdr_standardize(abs(p$latitude))
  p$CDR   <- p$C_std * p$D_std * p$R_std
  p
}
