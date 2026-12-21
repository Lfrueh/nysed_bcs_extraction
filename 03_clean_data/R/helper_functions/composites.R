#' Composite "any item is Y" variables with a record of the items used
#' Used by 02_harmonize_variables.R. No dependencies to run beforehand.
#' ================================================

## ===============================================
#' Functions ----
## ===============================================

#' Y if any item asked that year is Y, N if some item is answered and none
#' is Y, NA only when no item has a valid answer
#'
#' Revised rule (user, after PLAN.md): items that are X, U or flagged are
#' ignored instead of making the composite NA. `n_missing` still shows how
#' many items were NA so that analyses can restrict to complete cases.
#'
#' @param data Data frame with a `year` column and logical item columns.
#' @param items_by_year Named list: survey year -> character vector of items.
#' @return Tibble: value (logical), basis (items used), n_missing (integer).
composite_any <- function(data, items_by_year) {
  n <- nrow(data)
  out <- tibble::tibble(
    value = rep(NA, n),
    basis = rep(NA_character_, n),
    n_missing = rep(NA_integer_, n)
  )
  for (yr in names(items_by_year)) {
    rows <- which(data$year == yr)
    items <- items_by_year[[yr]]
    mat <- as.matrix(data[rows, items, drop = FALSE])
    any_yes <- rowSums(mat, na.rm = TRUE) > 0
    n_na <- rowSums(is.na(mat))
    out$value[rows] <- dplyr::case_when(
      any_yes ~ TRUE,
      n_na < length(items) ~ FALSE,
      .default = NA
    )
    out$basis[rows] <- paste(items, collapse = " + ")
    out$n_missing[rows] <- as.integer(n_na)
  }
  out
}
