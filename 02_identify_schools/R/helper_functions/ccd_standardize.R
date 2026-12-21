#' Standardize one year of the CCD directory for matching
#' Needs std_text.R, std_names.R and std_address.R sourced first.
#' ================================================

## ===============================================
#' Standardizing ----
## ===============================================

#' Add standardized matching columns to one CCD year
#'
#' Grades: the portal gives the lowest and highest grade offered, so every
#' grade in between is assumed to be offered. Codes 13-15 (grade 13, adult
#' education, ungraded) are not K-12 grades and only set `grade_ungraded`.
#' Charter and BOCES schools are flagged, not removed, because they stay in
#' the files and only leave the matching.
#'
#' @param d One year of `ccd_educationdata_nested.rds`.
#' @param year Portal year.
#' @return `d` with name, address, ZIP, grade and exclusion columns added.
standardize_ccd_year <- function(d, year) {
  mailing <- std_street(d$street_mailing)
  names(mailing) <- sub("^street_", "street_mail_", names(mailing))

  d <- dplyr::bind_cols(
    d,
    std_district_name(d$lea_name),
    std_school_name(d$school_name),
    std_street(d$street_location),
    mailing
  )

  grade_lo <- dplyr::if_else(d$lowest_grade_offered %in% -1:12, d$lowest_grade_offered, NA)
  grade_hi <- dplyr::if_else(d$highest_grade_offered %in% -1:12, d$highest_grade_offered, NA)
  # Named apart from the `lea_name` column: inside mutate() the column would
  # win over this variable
  lea_name_ascii <- std_ascii(d$lea_name)

  d |>
    dplyr::mutate(
      zip5 = std_zip5(zip_location),
      zip5_mail = std_zip5(zip_mailing),
      ccd_year = year,
      enrollment_clean = enrollment,
      grade_lo = grade_lo,
      grade_hi = grade_hi,
      grade_ungraded = lowest_grade_offered %in% 13:15 |
        highest_grade_offered %in% 13:15,
      grade_set = purrr::map2_chr(grade_lo, grade_hi, \(lo, hi) {
        if (is.na(lo) || is.na(hi) || lo > hi) {
          NA_character_
        } else {
          paste(lo:hi, collapse = ",")
        }
      }),
      is_special_ed = stringr::str_detect(
        tolower(school_type_label), "special education"
      ),
      exclude_reason = dplyr::case_when(
        district_type %in% "boces" |
          stringr::str_detect(lea_name_ascii, "\\bboces\\b") ~ "boces",
        charter_label %in% "Yes" |
          stringr::str_detect(lea_name_ascii, "\\bcharter\\b") ~ "charter",
        .default = NA_character_
      ),
      in_universe = is.na(exclude_reason)
    )
}
