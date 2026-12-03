# CDREGM

Tools for estimating, extending, and visualising the **Capitalism, Democracy,
and Rule of Law (CDR)** economic growth model of Ridley and co-authors, in which
three standardised institutional variables and their interaction explain
cross-country differences in real per-capita income.

The package ships the published structural coefficients, reproduces the
published 79-country estimates from bundled data, and adds downstream
analyses: OLS and 2SLS estimation, the composite CDR index, the endogenous
growth rate, bootstrap and robustness checks, panel and dynamic-panel models,
quantile and Bayesian regression, spatial-dependence tests, counterfactual
policy simulation, reform-path optimisation, country reports, and an
interactive Shiny explorer.

## Installation

```r
# Released version (once on CRAN)
install.packages("CDREGM")

# Development version
# install.packages("remotes")
remotes::install_github("NeuroDNA-Research/CDREGM")
```

Live V-Dem democracy data (used only by `get_country_indicators()`) needs the
optional `vdemdata` package, which is distributed on GitHub only
(`remotes::install_github("vdeminstitute/vdemdata")`). The bundled
`indicators` dataset already includes it.

## Quick start

```r
library(CDREGM)

panel <- cdr_build_panel()          # bundled 79-country panel, standardised
m     <- cdr_ols(panel)             # estimate the CDR model
head(cdr_index(panel))              # rank countries by the CDR index
cdr_endogenous_rate(coefficients = "published")
```

See `vignette("CDREGM")` for a full walkthrough.

## Citation

```r
citation("CDREGM")
```

## License

MIT © Cesar Garcia and Felipe Llaugel
