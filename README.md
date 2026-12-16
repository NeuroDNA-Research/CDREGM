# CDREGM

Tools for estimating, extending, and visualising the **Capitalism, Democracy,
and Rule of Law (CDR)** economic growth model of Ridley and co-authors, in which
three standardised institutional variables and their interaction explain
cross-country differences in real per-capita income.

The package ships the published structural coefficients, includes a
79-country annual indicator panel, and adds downstream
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

The package does not download data. All analyses use the bundled
`indicators` and `countries` datasets; new observations are published in
package releases once they have been obtained and cleansed.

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

If you use CDREGM, please cite the accompanying working paper:

> Garcia, C., Llaugel, F. and Ridley, D. (2026). *CDREGM: Estimating and
> Extending the Capitalism–Democracy–Rule-of-Law Growth Model in R*.
> Working paper, Zenodo. <https://doi.org/10.5281/zenodo.24655473>

Both the paper and the package citation are available from R:

```r
citation("CDREGM")
```

## License

MIT © Cesar Garcia and Felipe Llaugel
