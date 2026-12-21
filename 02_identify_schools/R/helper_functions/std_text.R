#' Text standardizers: ascii cleaning and abbreviation expansion
#' Helper for std_names.R; no dependencies to run beforehand.
#' ================================================

## ===============================================
#' Text cleaning ----
## ===============================================

#' Lower case, ASCII-only text with one space between words
#'
#' Apostrophes are dropped (not turned into spaces) so that "Mary's" and
#' "Marys" compare equal; every other symbol becomes a space.
#'
#' @param x Character vector.
#' @return Character vector, same length as `x`.
std_ascii <- function(x) {
  x <- stringi::stri_trans_general(x, "Latin-ASCII") |>
    tolower() |>
    stringr::str_replace_all("&", " and ") |>
    stringr::str_replace_all("([a-z])'s\\b", "\\1s") |>
    stringr::str_replace_all("'", "") |>
    stringr::str_replace_all("[^a-z0-9 ]", " ")

  stringr::str_squish(x)
}

#' Apply a table of regex rules in order
#'
#' @param x Character vector.
#' @param tbl Table with columns `pattern` (regex) and `to` (replacement).
#' @return Character vector, same length as `x`.
expand_abbrev <- function(x, tbl) {
  for (i in seq_len(nrow(tbl))) {
    x <- stringr::str_replace_all(x, tbl$pattern[i], tbl$to[i])
  }

  stringr::str_squish(x)
}
