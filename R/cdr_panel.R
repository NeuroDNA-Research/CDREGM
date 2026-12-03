#' Build the CDR Analysis Panel
#'
#' Merges the [indicators] and [countries] datasets on ISO-2 country code
#' and adds the standardized CDR variables exactly as in the published
#' CDR workbooks: each year is standardized as its own cross-section.
#'
#' @param year Integer vector. Filter to these years. `NULL` returns all years.
#'
#' @return A data frame extending [indicators] with additional columns:
#'   \describe{
#'     \item{country}{Country name (from [countries])}
#'     \item{latitude}{Decimal-degree latitude (from [countries])}
#'     \item{C_std}{Capitalism: within-year min-max of
#'       `capitalization_pc`, \[0, 1\]}
#'     \item{D_std}{Democracy: within-year
#'       `(max - democracy_rank) / (max - min)`, \[0, 1\]}
#'     \item{R_std}{Rule of law: within-year
#'       `(max - corruption_rank) / (max - min)`, \[0, 1\]}
#'     \item{N_std}{Natural resources: within-year min-max of
#'       `natural_resources_pc`, \[0, 1\]}
#'     \item{L_std}{Min-max of absolute latitude, \[0, 1\]}
#'     \item{CDR}{Interaction term C_std * D_std * R_std}
#'   }
#'
#' @examples
#' panel <- cdr_build_panel()
#' head(panel[, c("iso2c", "year", "C_std", "D_std", "R_std", "CDR")])
#'
#' panel_2014 <- cdr_build_panel(year = 2014)   # the published model's year
#'
#' @export
cdr_build_panel <- function(year = NULL) {
  panel <- .cdr_standardize_panel(CDREGM::indicators, CDREGM::countries)
  if (!is.null(year)) {
    panel <- panel[panel$year %in% year, , drop = FALSE]
    rownames(panel) <- NULL
  }
  panel
}
