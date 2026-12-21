#' Category counts for each building-school score component
#' Needs the pairs table written by 06_match_buildings.R
#' (data_csv/building_school_candidates.csv) plus `geo_tier`; used by
#' 07_scoring_supplement.R.
#' ================================================

#' Label every candidate pair with the category it fell into for each component
#'
#' The categories mirror the rules in `score_building_school_pairs()`
#' (building_candidates.R), rebuilt from the saved points so no scoring is
#' redone. The address points are split back into the street part (30 / 10 / 0)
#' and the ZIP part (+5 / -3 / 0); the combinations are all distinct.
#'
#' @param pairs Candidate pairs with the `s_*` columns, `dist_mi`,
#'   `grade_jacc` and `geo_tier`.
#' @return Long tibble: one row per pair x component, with `component`,
#'   `category` and `points`.
label_score_categories <- function(pairs) {
  street_pts <- dplyr::case_when(
    pairs$s_addr %in% c(35, 30, 27) ~ 30,
    pairs$s_addr %in% c(15, 10, 7) ~ 10,
    .default = 0
  )
  zip_pts <- pairs$s_addr - street_pts
  reliable <- pairs$geo_tier %in% c("poi", "address")

  labelled <- tibble::tibble(
    pair_row = seq_len(nrow(pairs)),
    name = dplyr::case_when(
      pairs$s_name == 30 ~ "same cleaned name",
      pairs$s_name == 25 ~ "same core name",
      pairs$s_name == 22 ~ "one core name inside the other (2+ words)",
      pairs$s_name > 0 ~ "similar core name (Jaro-Winkler 0.75 to <1)",
      .default = "no name evidence"
    ),
    school_number = dplyr::case_when(
      pairs$s_num == 10 ~ "same school number",
      pairs$s_num == -20 ~ "different school number",
      .default = "not compared (a number is missing)"
    ),
    level = dplyr::case_when(
      pairs$s_level == 3 ~ "compatible level",
      pairs$s_level == -5 ~ "different level",
      .default = "not compared (a level is missing)"
    ),
    address_street = dplyr::case_when(
      street_pts == 30 ~ "same house number and street",
      street_pts == 10 ~ "same street, different house number",
      .default = "different street, or street missing"
    ),
    address_zip = dplyr::case_when(
      zip_pts == 5 ~ "same 5-digit ZIP",
      zip_pts == -3 ~ "different 5-digit ZIP",
      .default = "not compared (a ZIP is missing)"
    ),
    grades = dplyr::case_when(
      is.na(pairs$grade_jacc) ~ "not compared (a grade set is missing)",
      pairs$grade_jacc == 0 ~ "no grades in common",
      pairs$grade_jacc < 0.5 ~ "overlap above 0 and below 0.5",
      pairs$grade_jacc < 1 ~ "overlap 0.5 to below 1",
      .default = "identical grade sets"
    ),
    distance = dplyr::case_when(
      is.na(pairs$dist_mi) ~ "no distance (no coordinates)",
      reliable & pairs$dist_mi <= 0.1 ~ "precise geocode: 0.1 mi or less",
      reliable & pairs$dist_mi <= 0.25 ~ "precise geocode: over 0.1 to 0.25 mi",
      reliable & pairs$dist_mi <= 0.5 ~ "precise geocode: over 0.25 to 0.5 mi",
      reliable & pairs$dist_mi <= 1 ~ "precise geocode: over 0.5 to 1 mi",
      reliable & pairs$dist_mi <= 3 ~ "precise geocode: over 1 to 3 mi",
      reliable ~ "precise geocode: over 3 mi",
      pairs$dist_mi <= 1 ~ "coarse geocode (street only, ZIP or town): 1 mi or less",
      pairs$dist_mi > 5 ~ "coarse geocode (street only, ZIP or town): over 5 mi",
      .default = "coarse geocode (street only, ZIP or town): over 1 to 5 mi"
    ),
    enrollment = dplyr::case_when(
      pairs$s_enr == 4 ~ "smaller / larger enrollment 0.5 or more",
      pairs$s_enr == -2 ~ "smaller / larger enrollment below 0.2",
      .default = "ratio 0.2 to below 0.5, or not compared"
    ),
    school_closed_or_inactive = dplyr::if_else(
      pairs$s_closed < 0, "CCD school closed or inactive", "open"
    ),
    school_from_other_year = dplyr::if_else(
      pairs$s_other_year < 0, "school taken from another CCD year", "school in the matched CCD year"
    )
  )

  points <- tibble::tibble(
    pair_row = seq_len(nrow(pairs)),
    name = pairs$s_name, school_number = pairs$s_num, level = pairs$s_level,
    address_street = street_pts, address_zip = zip_pts, grades = pairs$s_grade,
    distance = pairs$s_dist, enrollment = pairs$s_enr,
    school_closed_or_inactive = pairs$s_closed,
    school_from_other_year = pairs$s_other_year
  )

  dplyr::left_join(
    tidyr::pivot_longer(labelled, -pair_row, names_to = "component", values_to = "category"),
    tidyr::pivot_longer(points, -pair_row, names_to = "component", values_to = "points"),
    by = dplyr::join_by(pair_row, component)
  )
}
