#' Parse BCS grade lists into grade_min, grade_max and school level
#' Used by 02_harmonize_variables.R. No dependencies to run beforehand.
#' Idea (not code) taken from 02_identify_schools/R/helper_functions/std_grades.R
#' ================================================

## ===============================================
#' Grade codes ----
## ===============================================

# Education Data Portal codes (PreK = -1, kindergarten = 0) so that the values
# line up with the CCD grades used in 02_identify_schools
GRADE_CODE <- c(
  prek = -1, pk = -1, k = 0,
  `1` = 1, `2` = 2, `3` = 3, `4` = 4, `5` = 5, `6` = 6,
  `7` = 7, `8` = 8, `9` = 9, `10` = 10, `11` = 11, `12` = 12
)

## ===============================================
#' Functions ----
## ===============================================

#' Parse one checkbox grade string ("PreK; K; 1; 2")
#'
#' The 2005 PDFs show almost no grade 3 (box not read), so grade 3 is added
#' when 2 and 4 are both present, as in step 02. A K-3 school in 2005 will
#' still look one grade short; that cannot be told from the PDF.
#'
#' @return List with `codes` (integer vector) and `ungraded` (logical).
parse_grade_checkbox <- function(text, year) {
  tokens <- tolower(trimws(unlist(strsplit(text, "[;,]"))))
  codes <- sort(unique(unname(GRADE_CODE[tokens[tokens %in% names(GRADE_CODE)]])))
  if (year == "2005" && all(c(2, 4) %in% codes) && !(3 %in% codes)) {
    codes <- sort(c(codes, 3))
  }
  list(codes = codes, ungraded = any(tokens %in% c("ungraded", "other")))
}

#' Rescue free text such as "Pre-K to 6th Grade" or "PK-K-5"
#'
#' Used only where the extraction flagged the checkbox value as off list.
#' Two or more grade tokens with a range word or dash become a range. A lone
#' number ("0", "1") is not rescued: it could be a count or a stray entry.
#'
#' @return List with `codes` and `ungraded` (same shape as above).
parse_grade_text <- function(text) {
  lower <- tolower(text)
  ungraded <- stringr::str_detect(lower, "un-?graded")
  norm <- stringr::str_replace_all(lower, "pre-?k(indergarten)?|\\bpk\\b", "p")
  norm <- stringr::str_replace_all(norm, "kindergarten", "k")
  tokens <- unlist(stringr::str_extract_all(norm, "\\bp\\b|\\bk\\b|\\d{1,2}"))
  codes <- unname(dplyr::case_when(
    tokens == "p" ~ -1, tokens == "k" ~ 0, .default = suppressWarnings(as.numeric(tokens))
  ))
  if (anyNA(codes) || any(codes > 12) || length(codes) < 2) {
    return(list(codes = integer(), ungraded = ungraded))
  }
  is_range <- length(codes) >= 2 &&
    stringr::str_detect(norm, "-|–|\\bto\\b|through|thru")
  if (is_range) codes <- seq(codes[1], codes[length(codes)])
  list(codes = as.integer(sort(unique(codes))), ungraded = ungraded)
}

#' Parse grades for all buildings
#'
#' @param grades Checkbox string (NA when missing or flagged).
#' @param raw Raw text of the same cell, used only when `grades` is NA
#'   (the cell was flagged off list).
#' @param year Survey year (character).
#' @return Tibble: grades_list (list column), grade_min, grade_max,
#'   grade_ungraded, grade_source ("checkbox", "raw_text", NA).
parse_grades_all <- function(grades, raw, year) {
  parsed <- purrr::pmap(list(grades, raw, year), \(g, r, y) {
    if (!is.na(g)) {
      # "" means nothing was ticked; the raw text is not consulted then
      if (nzchar(g)) {
        c(parse_grade_checkbox(g, y), source = "checkbox")
      } else {
        list(codes = integer(), ungraded = NA, source = NA_character_)
      }
    } else if (!is.na(r) && nzchar(r)) {
      c(parse_grade_text(r), source = "raw_text")
    } else {
      list(codes = integer(), ungraded = NA, source = NA_character_)
    }
  })
  codes <- purrr::map(parsed, "codes")
  tibble::tibble(
    grades_list = codes,
    grade_min = purrr::map_dbl(codes, \(x) if (length(x)) min(x) else NA_real_),
    grade_max = purrr::map_dbl(codes, \(x) if (length(x)) max(x) else NA_real_),
    grade_ungraded = purrr::map_lgl(parsed, "ungraded"),
    # a source only counts when it produced at least one grade
    grade_source = dplyr::if_else(
      lengths(codes) > 0, purrr::map_chr(parsed, "source"), NA_character_
    )
  )
}

#' School level from the grade range
#'
#' Cutoffs, applied in this order (PreK = -1, K = 0):
#'   elementary: grade_max <= 6
#'   middle:     grade_min >= 5 and grade_max <= 9
#'   high:       grade_min >= 9
#'   K-8:        grade_min <= 1 and grade_max == 8
#'   K-12:       grade_min <= 1 and grade_max == 12
#'   7-12:       grade_min 6 or 7 and grade_max == 12
#'   other:      any other range, or only Ungraded / Other listed
#' K-8, K-12 and 7-12 are kept apart because they are common in rural NY
#' and cannot be put in one level without guessing; grade_min and grade_max
#' keep the detail.
grade_level <- function(grade_min, grade_max, grade_ungraded) {
  dplyr::case_when(
    !is.na(grade_min) & grade_max <= 6 ~ "elementary",
    !is.na(grade_min) & grade_min >= 5 & grade_max <= 9 ~ "middle",
    !is.na(grade_min) & grade_min >= 9 ~ "high",
    !is.na(grade_min) & grade_min <= 1 & grade_max == 8 ~ "K-8",
    !is.na(grade_min) & grade_min <= 1 & grade_max == 12 ~ "K-12",
    !is.na(grade_min) & grade_min %in% 6:7 & grade_max == 12 ~ "7-12",
    !is.na(grade_min) ~ "other",
    grade_ungraded %in% TRUE ~ "other",
    .default = NA_character_
  )
}
