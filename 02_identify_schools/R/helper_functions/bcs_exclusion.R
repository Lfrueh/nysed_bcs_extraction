#' Exclusion rules for BCS records that are not school buildings
#' Needs the ID columns of bcs_ids.rds and std_text.R / std_names.R sourced first.
#' Every BCS exclusion is decided here and written to bcs_dropped.csv by
#' 03_standardize.R, so this is the one place to look.
#' ================================================

## ===============================================
#' BOCES ----
## ===============================================

#' Is the district a BOCES, judged from its name?
#'
#' Uses the district-name standardizer (`std_district_name()`), which reads
#' "BOCES", "Board of Cooperative Educational Services" and "Educational
#' Service" as type boces.
#'
#' @param district_name Character vector of BCS district names.
#' @return Logical vector; `FALSE` where the name is missing.
is_boces_district <- function(district_name) {
  std_district_name(district_name)$district_type %in% "boces"
}

## ===============================================
#' Rules ----
## ===============================================

# Grade entries that are not K-12 grades
NON_GRADES <- c("prek", "pre-k", "pre k", "other", "ungraded")

#' Is a grade list made only of PreK / Other / Ungraded?
#'
#' @param grades Character vector of grade lists ("PreK; Other").
#' @return Logical vector; `FALSE` for blank lists.
only_non_grades <- function(grades) {
  grades |>
    tidyr::replace_na("") |>
    tolower() |>
    strsplit(";\\s*") |>
    purrr::map_lgl(\(g) {
      g <- trimws(g)
      g <- g[nzchar(g)]
      length(g) > 0 && all(g %in% NON_GRADES)
    })
}

#' Is a record an exact repeat of an earlier one?
#'
#' The 2015 spreadsheet has rows whose file name carries "[row N]" because the
#' same district and building ID were submitted more than once. Only rows that
#' match on every listed field count as repeats, so two buildings that share an
#' ID are both kept. Compared on the whole table, before other rules, so a
#' repeat of a dropped row is also flagged (it would be dropped anyway).
#'
#' @param bcs Data frame as in `classify_bcs_exclusion()`.
#' @return Logical vector; `TRUE` for the second and later copies.
is_repeated_form <- function(bcs) {
  form_key <- sub(" \\[row [0-9]+\\]$", "", bcs$file_name)
  duplicated(data.frame(
    bcs$year, form_key, bcs$building_name, bcs$street,
    bcs$students_permanent, bcs$classroom_gsf, bcs$gsf, bcs$grades_housed,
    stringsAsFactors = FALSE
  )) & grepl("[row", bcs$file_name, fixed = TRUE)
}

#' Say why a BCS record is excluded (or `NA` if it is kept)
#'
#' Rules, in order of priority. A building marked as used for instruction
#' is not dropped by rule 1, but rules 0 and 2 apply to every building:
#' with no K-12 grade, or with no students and no grades, there is nothing
#' to match on and nobody to assign.
#'   0. The only grades listed are PreK / Other / Ungraded.
#'   1. Not marked instructional AND (0 permanent students OR (permanent
#'      students missing AND classroom square feet 0 or missing)).
#'   2. 0 or missing permanent students AND no grades listed.
#'   4. An exact repeat of a 2015 form submitted twice (same form key without
#'      its "[row N]" suffix and identical name, address, enrollment, areas and
#'      grades); the first is kept. Different buildings that share an ID are
#'      not repeats and stay. Checked last, like rule 3.
#'   3. The building belongs to a BOCES (a regional shared-service agency whose
#'      students are enrolled in and counted by their home districts), judged
#'      from the district name. Checked last, so the counts of rules 0 to 2 do
#'      not change.
#'
#' @param bcs Data frame with `year`, `file_name`, `building_name`, `street`,
#'   `use_instructional`, `students_permanent`, `classroom_gsf`, `gsf`,
#'   `grades_housed` and `district_name`.
#' @return Character vector of reasons, `NA` for kept records.
classify_bcs_exclusion <- function(bcs) {
  instructional <- bcs$use_instructional %in% "Y"
  zero_students <- !is.na(bcs$students_permanent) & bcs$students_permanent == 0
  missing_students <- is.na(bcs$students_permanent)
  no_classroom_area <- is.na(bcs$classroom_gsf) | bcs$classroom_gsf == 0
  no_grades <- is.na(bcs$grades_housed) | trimws(bcs$grades_housed) == ""

  dplyr::case_when(
    !no_grades & only_non_grades(bcs$grades_housed) ~
      "only PreK / Other / Ungraded grades",
    !instructional & zero_students ~
      "not instructional, 0 permanent students",
    !instructional & missing_students & no_classroom_area ~
      "not instructional, permanent students missing and no classroom sq ft",
    (zero_students | missing_students) & no_grades ~
      "0 or missing permanent students and no grades listed",
    is_boces_district(bcs$district_name) ~ "BOCES district",
    is_repeated_form(bcs) ~ "exact repeat of another form row",
    .default = NA_character_
  )
}
