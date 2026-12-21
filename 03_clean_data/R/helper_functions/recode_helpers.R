#' Recode helpers for coded BCS items (yes/no, condition, ratings, numbers)
#' Used by 02_harmonize_variables.R. Source cell_flags.R first (code lists).
#' ================================================

## ===============================================
#' Code scales ----
## ===============================================

# Ordered low to high so that "greater than" reads as "better"
COND_LEVELS <- c("N", "U", "S", "E")       # E > S > U > N
GFP_LEVELS <- c("P", "F", "G")             # G > F > P
OVERALL_LEVELS <- c("F", "U", "S", "E")    # E > S > U > F (failing)

## ===============================================
#' Functions ----
## ===============================================

#' Yes/no codes to logical
#'
#' X (not applicable), U (unable to determine) and anything else become NA;
#' U is kept as a separate flag by the caller.
recode_yn <- function(x) {
  dplyr::case_when(x %in% "Y" ~ TRUE, x %in% "N" ~ FALSE, .default = NA)
}

#' Condition codes to an ordered factor E > S > U > N
#'
#' NF and the critical-failure spellings count as N; X (not applicable) is NA.
recode_cond <- function(x) {
  x <- dplyr::if_else(x %in% NONFUNCTIONING_CODES, "N", x)
  factor(
    dplyr::if_else(x %in% COND_LEVELS, x, NA_character_),
    levels = COND_LEVELS, ordered = TRUE
  )
}

#' TRUE for the critical-failure spellings, NA where the cell is NA
is_critical_code <- function(x) {
  dplyr::if_else(is.na(x), NA, x %in% CRITICAL_CODES)
}

#' Good / fair / poor to an ordered factor; U and X become NA
recode_gfp <- function(x) {
  factor(
    dplyr::if_else(x %in% GFP_LEVELS, x, NA_character_),
    levels = GFP_LEVELS, ordered = TRUE
  )
}

#' Overall rating to an ordered factor; anything off the scale becomes NA
recode_overall <- function(x) {
  factor(
    dplyr::if_else(x %in% OVERALL_LEVELS, x, NA_character_),
    levels = OVERALL_LEVELS, ordered = TRUE
  )
}

#' Strings to numbers; anything that is not a plain number becomes NA
parse_number_strict <- function(x) {
  suppressWarnings(as.numeric(x))
}

#' Plausible-year check
#'
#' @param x Numeric years.
#' @param upper Latest believable year for each row.
#' @return Logical: TRUE when x is present and outside 1800..upper.
is_implausible_year <- function(x, upper) {
  dplyr::if_else(is.na(x), NA, x < 1800 | x > upper)
}

#' Derive an "item present" answer from its condition rating
#'
#' The 2005 form has no present question for the HVAC systems and windows, but
#' a system that was rated (anything except X, not applicable) exists.
#'
#' @param present Character Y/N, NA where not asked.
#' @param condition Character condition code (X, S, E, U, N, ...).
#' @param year Survey year (character); only 2005 is derived.
#' @return Character Y/N vector with 2005 gaps filled where the condition is
#'   known; the caller keeps a logical "derived" flag.
derive_present <- function(present, condition, year) {
  can_derive <- year == "2005" & is.na(present) & !is.na(condition)
  dplyr::case_when(
    can_derive & condition == "X" ~ "N",
    can_derive ~ "Y",
    .default = present
  )
}

#' Add a flag label to an existing flag column
add_flag <- function(existing, label, where) {
  dplyr::case_when(
    !where ~ existing,
    is.na(existing) ~ label,
    .default = paste(existing, label, sep = ";")
  )
}
