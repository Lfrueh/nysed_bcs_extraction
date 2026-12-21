#' Cell-level flag helpers for the long BCS table
#' Used by 01_pivot_and_flag.R. No dependencies to run beforehand.
#' ================================================

## ===============================================
#' Known recodes ----
## ===============================================

# Off-list values from step 01_extract_pdfs that are legitimate answers
# (recoded by rule in 02, or kept as printed). They must not become NA.
CRITICAL_CODES <- c("CF", "Critical Failure", "C - Critical Failure")
NONFUNCTIONING_CODES <- c("NF", CRITICAL_CODES)

# Ownership codes are kept as printed (A-D on the 2005/2015 forms, LSD_DIST,
# LSD_NDE and PART in 2010); they are real answers, so they are not flagged
OWNERSHIP_CODES_KEPT <- c("LSD_DIST", "LSD_NDE", "PART")

## ===============================================
#' Functions ----
## ===============================================

#' Is an off-list value one that we recode by rule later?
#'
#' @param kind Item kind from merged_long ("cond", "ownership", ...).
#' @param value The cleaned value (character).
#' @return Logical vector.
is_resolved_off_list <- function(kind, value) {
  (kind == "cond" & value %in% NONFUNCTIONING_CODES) |
    (kind == "ownership" & value %in% OWNERSHIP_CODES_KEPT)
}

#' Collapse the four cell flags into one label
#'
#' @param conflict,blank_yn,off_list,key_missing Logical vectors.
#' @return Character vector like "conflict;off_list", NA when nothing is set.
combine_flags <- function(conflict, blank_yn, off_list, key_missing) {
  labels <- cbind(
    ifelse(conflict, "conflict", NA_character_),
    ifelse(blank_yn, "blank_yn", NA_character_),
    ifelse(off_list, "off_list", NA_character_),
    ifelse(key_missing, "key_missing", NA_character_)
  )
  out <- apply(labels, 1, \(row) paste(row[!is.na(row)], collapse = ";"))
  dplyr::if_else(nzchar(out), out, NA_character_)
}
