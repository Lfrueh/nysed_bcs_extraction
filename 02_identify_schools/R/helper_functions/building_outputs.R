#' Output tables of the building-to-school matching
#' Needs building_candidates.R sourced first; used by 06_match_buildings.R.
#' ================================================

## ===============================================
#' Final match table ----
## ===============================================

#' One row per BCS building with its school, confidence and status
#'
#' @param bcs Standardized BCS.
#' @param matches Match table from the matching rules.
#' @return Tibble with the building key, the matched school,
#'   `match_status` (matched / unmatched) and `unmatched_reason`.
build_match_output <- function(bcs, matches) {
  bcs |>
    dplyr::select(
      bcs_id, year, file_name, building_id, building_name, district_name,
      beds_district_12, street, city, zip5
    ) |>
    dplyr::left_join(
      dplyr::select(
        matches, bcs_id, ncessch, beds_school_12, ccd_school_name, ccd_year,
        confidence, method, score, margin, n_cand, ncessch_alt, id_agree,
        dist_mi, grade_jacc, n_buildings_same_school, main_building,
        match_status, rejected_ncessch, rejected_beds_school_12,
        rejected_ccd_school_name, rejected_score, rejected_margin,
        rejected_dist_mi
      ),
      by = dplyr::join_by(bcs_id), relationship = "one-to-one"
    ) |>
    dplyr::mutate(
      match_status = dplyr::case_when(
        !is.na(match_status) ~ match_status,
        .default = "unmatched"
      ),
      unmatched_reason = dplyr::case_when(
        match_status != "unmatched" ~ NA_character_,
        .default = method
      )
    ) |>
    check_match_output()
}

#' Consistency checks on the final match table
#'
#' A school identifier or pair statistic must exist exactly when the building
#' is matched; the table must never carry fields of a school it did not get.
#'
#' @param output Output of `build_match_output()` before the checks.
#' @return `output`, invisibly unchanged; stops on any inconsistency.
check_match_output <- function(output) {
  matched <- output$match_status == "matched"
  stopifnot(
    # school identity present iff matched
    !is.na(output$ncessch) == matched,
    is.na(output$beds_school_12) | matched,
    is.na(output$ccd_school_name) | matched,
    # no pair statistic of a rejected or absent school on unmatched rows
    is.na(output$score) | matched,
    is.na(output$margin) | matched,
    is.na(output$dist_mi) | matched,
    # rejected candidates only on rows that are not matched by scoring itself
    is.na(output$rejected_ncessch) | output$method != "scored"
  )
  output
}

## ===============================================
#' Hand-review list ----
## ===============================================

#' Unmatched buildings with the facts needed to review them by hand
#'
#' Besides the building facts and the best-scoring candidate, each row
#' lists where the same (district, building ID) was matched in another
#' survey year. That is only a lead (building IDs are sometimes reused for a
#' different building), so it is not used to assign.
#'
#' @param output Output of `build_match_output()`.
#' @param bcs Standardized BCS.
#' @param best Output of `pick_best_candidates()`.
#' @return Tibble, largest buildings first.
build_unmatched_review <- function(output, bcs, best) {
  review <- output |>
    dplyr::filter(match_status == "unmatched") |>
    dplyr::select(
      bcs_id, year, district_name, building_name, building_id, street, city,
      zip5, unmatched_reason
    ) |>
    dplyr::left_join(
      dplyr::select(
        bcs, bcs_id, use_instructional, students_permanent, classroom_gsf,
        grades_housed, name_nonschool
      ),
      by = dplyr::join_by(bcs_id), relationship = "one-to-one"
    ) |>
    dplyr::left_join(
      dplyr::select(
        best, bcs_id,
        best_candidate = ccd_school_name, best_candidate_ncessch = ncessch,
        best_score = score, best_s_name = s_name, best_s_addr = s_addr,
        best_s_grade = s_grade, best_s_dist = s_dist
      ),
      by = dplyr::join_by(bcs_id), relationship = "one-to-one"
    ) |>
    dplyr::arrange(dplyr::desc(students_permanent))

  other_years <- output |>
    dplyr::filter(match_status == "matched") |>
    dplyr::transmute(
      beds_district_12, building_id,
      o_year = year, o_name = building_name, o_ncessch = ncessch,
      o_school = ccd_school_name, o_conf = confidence
    )

  hints <- review |>
    dplyr::select(bcs_id, year) |>
    dplyr::left_join(
      dplyr::select(output, bcs_id, beds_district_12, building_id),
      by = dplyr::join_by(bcs_id), relationship = "one-to-one"
    ) |>
    dplyr::inner_join(
      other_years,
      by = dplyr::join_by(beds_district_12, building_id),
      relationship = "many-to-many"
    ) |>
    dplyr::filter(o_year != year) |>
    dplyr::mutate(
      o_rank = match(
        o_conf, c("high", "medium", "propagated", "elimination", "low")
      ),
      o_gap = abs(as.numeric(o_year) - as.numeric(year))
    ) |>
    dplyr::arrange(bcs_id, o_rank, o_gap) |>
    dplyr::summarise(
      other_years_matched = paste0(
        o_year, ": ", o_school, " [", o_ncessch, "] (", o_conf, "; '",
        o_name, "')",
        collapse = " | "
      ),
      hint_ncessch = dplyr::first(o_ncessch),
      hint_school = dplyr::first(o_school),
      hint_from_year = dplyr::first(o_year),
      hint_confidence = dplyr::first(o_conf),
      hint_n_distinct_schools = dplyr::n_distinct(o_ncessch),
      .by = bcs_id
    )

  dplyr::left_join(
    review, hints, by = dplyr::join_by(bcs_id), relationship = "one-to-one"
  )
}

## ===============================================
#' Grade-level links ----
## ===============================================

#' One row per building x school on the same campus, with shared grades
#'
#' A Middle / High building next to a separate middle school and high
#' school gets one row per school with the grades each covers there: a
#' student of grade g belongs to the school whose `grades_shared` contains
#' g. `link_type` is "primary" (the matched school) or "campus" (other
#' schools of the campus). A grade claimed by two schools of the same
#' building is flagged in `grade_ambiguous` / `grades_contested`.
#'
#' @param final_pairs Output of `final_school_pairs()` (the assigned school's
#'   pair row for each matched building).
#' @param campus Output of `find_campus_candidates()` run on the final schools.
#' @param output Output of `build_match_output()`.
#' @return Tibble of links.
build_grade_links <- function(final_pairs, campus, output) {
  matched <- output |>
    dplyr::filter(!is.na(ncessch)) |>
    dplyr::select(bcs_id, ncessch_final = ncessch, confidence_final = confidence)

  links <- dplyr::bind_rows(
    final_pairs |>
      dplyr::filter(bcs_id %in% matched$bcs_id) |>
      dplyr::mutate(link_type = "primary"),
    dplyr::mutate(campus, link_type = "campus")
  ) |>
    dplyr::inner_join(
      matched, by = dplyr::join_by(bcs_id), relationship = "many-to-one"
    ) |>
    dplyr::filter(link_type == "campus" | ncessch == ncessch_final) |>
    dplyr::mutate(
      grades_shared = purrr::map2_chr(
        grade_codes(b_grades), grade_codes(c_grades),
        \(u, v) paste(intersect(u, v), collapse = ",")
      ),
      link_row = dplyr::row_number()
    )

  contested <- links |>
    dplyr::select(bcs_id, link_row, grades_shared) |>
    dplyr::mutate(grade = grade_codes(grades_shared)) |>
    tidyr::unnest(grade) |>
    dplyr::filter(dplyr::n() > 1, .by = c(bcs_id, grade)) |>
    dplyr::summarise(
      grades_contested = paste(sort(as.numeric(grade)), collapse = ","),
      .by = link_row
    )

  links |>
    dplyr::left_join(
      contested, by = dplyr::join_by(link_row), relationship = "one-to-one"
    ) |>
    dplyr::mutate(
      grade_ambiguous = !is.na(grades_contested),
      grades_contested = dplyr::coalesce(grades_contested, ""),
      n_schools_in_building = dplyr::n(),
      .by = bcs_id
    ) |>
    dplyr::select(
      bcs_id, year, ncessch, beds_school_12, ccd_school_name, link_type, score,
      confidence = confidence_final, building_grades = b_grades,
      school_grades = c_grades, grades_shared, grade_ambiguous,
      grades_contested, n_schools_in_building
    )
}
