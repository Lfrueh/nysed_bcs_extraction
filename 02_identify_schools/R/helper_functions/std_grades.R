#' Parse BCS grade lists into grade codes
#' No dependencies to run beforehand.
#' ================================================

## ===============================================
#' Grade codes ----
## ===============================================

# Codes follow the Education Data Portal (PreK = -1, kindergarten = 0) so
# they line up with the CCD grades
GRADE_CODE <- c(
  prek = -1, pk = -1, k = 0, kg = 0,
  `1` = 1, `2` = 2, `3` = 3, `4` = 4, `5` = 5, `6` = 6,
  `7` = 7, `8` = 8, `9` = 9, `10` = 10, `11` = 11, `12` = 12
)

## ===============================================
#' Parsing ----
## ===============================================

#' Parse one grade string
#'
#' The 2005 BCS form shows no grade 3 for many buildings (box broken or never
#' ticked). When grades 2 AND 4 are present and 3 is not, grade 3 is added
#' and flagged, because an elementary school cannot skip grade 3.
#'
#' @param grades One string like "PreK; K; 1; 2".
#' @param year Survey year of the record.
#' @return List: raw set, corrected set, lowest, highest, count, ungraded
#'   flag, imputed flag.
parse_one_grade_set <- function(grades, year) {
  empty <- is.na(grades) || !nzchar(trimws(grades))
  if (empty) {
    return(list(NA_character_, NA_character_, NA_real_, NA_real_, 0L, FALSE, FALSE))
  }

  tokens <- tolower(trimws(unlist(strsplit(grades, "[;,]"))))
  ungraded <- any(tokens %in% c("ungraded", "other", "ug", "ungrd"))
  code <- sort(unique(unname(GRADE_CODE[tokens[tokens %in% names(GRADE_CODE)]])))

  collapse_set <- function(x) {
    if (length(x)) paste(x, collapse = ",") else NA_character_
  }
  raw_set <- collapse_set(code)

  imputed <- FALSE
  if (as.character(year) == "2005" && length(code) &&
        all(c(2, 4) %in% code) && !(3 %in% code)) {
    code <- sort(c(code, 3))
    imputed <- TRUE
  }

  list(
    raw_set,
    collapse_set(code),
    if (length(code)) min(code) else NA_real_,
    if (length(code)) max(code) else NA_real_,
    length(code),
    ungraded,
    imputed
  )
}

#' Parse grade strings into codes
#'
#' @param grades Character vector of grade lists ("PreK; K; 1; 2").
#' @param year Survey year (character or numeric), same length as `grades`.
#' @return Tibble with `grade_set_raw`, `grade_set` ("-1,0,1,2", with the
#'   2005 grade-3 correction), `grade_lo`, `grade_hi`, `n_grades`,
#'   `grade_ungraded` (Ungraded / Other listed) and `grade3_imputed`.
parse_grades <- function(grades, year) {
  parsed <- purrr::map2(grades, year, parse_one_grade_set)

  tibble::tibble(
    grade_set_raw = purrr::map_chr(parsed, 1),
    grade_set = purrr::map_chr(parsed, 2),
    grade_lo = purrr::map_dbl(parsed, 3),
    grade_hi = purrr::map_dbl(parsed, 4),
    n_grades = purrr::map_int(parsed, 5),
    grade_ungraded = purrr::map_lgl(parsed, 6),
    grade3_imputed = purrr::map_lgl(parsed, 7)
  )
}
