#' Rules that turn scored pairs into a school per building
#' Needs building_candidates.R and geo_helpers.R sourced first; used by
#' 06_match_buildings.R. Rules run from strongest evidence to weakest, and a
#' weaker rule only ever fills buildings that stronger rules left unmatched.
#' ================================================

## ===============================================
#' Best candidate ----
## ===============================================

#' Best-scoring school per building, with a confidence level
#'
#' Confidence: high = score >= 60 and 10 points ahead of the runner-up (or
#' the only candidate with score >= 45); medium = score >= 40; low = score
#' >= 20; none below that. A non-school name (bus garage, offices) with no
#' permanent students stays "none" unless it scores >= 60; non-school names
#' with students (classes are held there) are scored like any building.
#'
#' @param pairs Output of `score_building_school_pairs()`.
#' @return The rank-1 rows of `pairs` plus `confidence`.
pick_best_candidates <- function(pairs) {
  pairs |>
    dplyr::filter(rank == 1) |>
    dplyr::mutate(
      confidence = dplyr::case_when(
        (score >= 60 & (is.na(margin) | margin >= 10)) |
          (n_cand == 1 & score >= 45) ~ "high",
        score >= 40 ~ "medium",
        score >= 20 ~ "low",
        .default = "none"
      ),
      confidence = dplyr::if_else(
        b_nonschool %in% TRUE & !(na_to_zero(b_perm) > 0) & score < 60,
        "none",
        confidence
      )
    )
}

#' Other schools on the same campus as each building's best match
#'
#' Same campus = same street address, or same street and ZIP, or within 0.2
#' miles of the best match (CCD coordinates). Candidates must also score
#' >= 20, be within 30 points of the best, and overlap in grades. A Middle /
#' High building next to a separate middle school and high school is the
#' typical case.
#'
#' @param pairs Output of `score_building_school_pairs()`.
#' @param best One pair row per building: its school (`pick_best_candidates()`
#'   output, or `final_school_pairs()` once the fallback rules have run).
#' @return Tibble of the campus candidates (rows of `pairs`).
find_campus_candidates <- function(pairs, best) {
  best_info <- best |>
    dplyr::select(
      bcs_id, best_ncessch = ncessch, best_street = c_street,
      best_sname = c_sname, best_zip = c_zip, best_lat = c_lat,
      best_long = c_long, best_score = score
    )

  # Compared on the school, not on rank, so it also works when a fallback rule
  # gave the building a school that did not score first
  pairs |>
    dplyr::inner_join(
      best_info, by = dplyr::join_by(bcs_id), relationship = "many-to-one"
    ) |>
    dplyr::filter(
      ncessch != best_ncessch,
      score >= 20,
      score >= best_score - 30,
      is.na(grade_jacc) | grade_jacc > 0
    ) |>
    dplyr::filter(
      (!is.na(c_street) & c_street == best_street) |
        (!is.na(c_sname) & c_sname == best_sname &
          !is.na(c_zip) & c_zip == best_zip) |
        (!is.na(c_lat) &
          haversine_miles(c_lat, c_long, best_lat, best_long) <= 0.2)
    )
}

#' Start the match table from the best candidates
#'
#' Where scoring finds no acceptable school (confidence "none") the best
#' candidate is moved into `rejected_*` columns and every school column is
#' left NA, so a rejected school is never mistaken for a match.
#'
#' @param buildings Buildings to match (`bcs_id`, `year`, `beds_district_12`,
#'   `building_id`).
#' @param best Output of `pick_best_candidates()`.
#' @return One row per building with the best school (`NA` where confidence
#'   is "none"), `confidence`, `method`, the score parts and, for "none",
#'   the `rejected_*` candidate.
start_match_table <- function(buildings, best) {
  matches <- buildings |>
    dplyr::select(bcs_id) |>
    dplyr::left_join(
      dplyr::select(
        best, bcs_id, ncessch, beds_school_12, ccd_school_name, ccd_year,
        score, margin, n_cand, confidence, id_agree, dist_mi, grade_jacc
      ),
      by = dplyr::join_by(bcs_id), relationship = "one-to-one"
    ) |>
    dplyr::mutate(
      method = dplyr::case_when(
        is.na(ncessch) ~ "no_candidates",
        confidence == "none" ~ "below_threshold",
        .default = "scored"
      ),
      # Kept for hand review of the unmatched list
      rejected_ncessch = dplyr::if_else(confidence %in% "none", ncessch, NA),
      rejected_beds_school_12 = dplyr::if_else(
        confidence %in% "none", beds_school_12, NA
      ),
      rejected_ccd_school_name = dplyr::if_else(
        confidence %in% "none", ccd_school_name, NA
      ),
      rejected_score = dplyr::if_else(confidence %in% "none", score, NA),
      rejected_margin = dplyr::if_else(confidence %in% "none", margin, NA),
      rejected_dist_mi = dplyr::if_else(confidence %in% "none", dist_mi, NA)
    ) |>
    dplyr::mutate(dplyr::across(
      dplyr::all_of(SCHOOL_COLUMNS),
      \(x) replace(x, confidence %in% "none", NA)
    ))

  matches |>
    dplyr::left_join(
      dplyr::select(buildings, bcs_id, year, beds_district_12, building_id),
      by = dplyr::join_by(bcs_id), relationship = "one-to-one"
    )
}

# Columns of the match table that describe the assigned school or the pair
# (building, assigned school); they are all refreshed together or all blanked
SCHOOL_COLUMNS <- c(
  "ncessch", "beds_school_12", "ccd_school_name", "ccd_year", "score",
  "margin", "n_cand", "id_agree", "dist_mi", "grade_jacc"
)

#' Fill chosen buildings of the match table
#'
#' @param matches Match table.
#' @param chosen Tibble with `bcs_id`, `ncessch`, `ccd_school_name`, `score`.
#' @param label Value for both `confidence` and `method`, unless `method`
#'   is given.
#' @param method Optional separate `method`.
#' @param pairs Scored pairs; every school column of the match table is
#'   refreshed from the pair of the assigned school.
#' @return The match table with those buildings filled.
assign_school <- function(matches, chosen, label, method = label, pairs) {
  rows <- match(chosen$bcs_id, matches$bcs_id)

  # Every school column is refreshed from the scored pair of the school
  # actually assigned, so the table never mixes two schools. All assigned
  # schools come from `pairs`, so a missing pair is a bug.
  pair_rows <- match(
    paste(chosen$bcs_id, chosen$ncessch), paste(pairs$bcs_id, pairs$ncessch)
  )
  stopifnot(!anyNA(pair_rows))
  assigned <- pairs[pair_rows, ]

  # Margin = lead over the best OTHER candidate (negative if the assigned
  # school did not score first), the same meaning as for a scored match
  top_other <- vapply(seq_along(rows), \(i) {
    others <- pairs$score[pairs$bcs_id == chosen$bcs_id[i] &
                            pairs$ncessch != chosen$ncessch[i]]
    if (length(others)) max(others) else NA_real_
  }, numeric(1))

  matches$ncessch[rows] <- chosen$ncessch
  matches$ccd_school_name[rows] <- chosen$ccd_school_name
  matches$beds_school_12[rows] <- assigned$beds_school_12
  matches$ccd_year[rows] <- assigned$ccd_year
  matches$score[rows] <- chosen$score
  matches$margin[rows] <- chosen$score - top_other
  matches$n_cand[rows] <- assigned$n_cand
  matches$id_agree[rows] <- assigned$id_agree
  matches$dist_mi[rows] <- assigned$dist_mi
  matches$grade_jacc[rows] <- assigned$grade_jacc
  matches$confidence[rows] <- label
  matches$method[rows] <- method

  matches
}

#' Pair row of the school each building finally got
#'
#' @param matches Match table.
#' @param pairs Scored pairs.
#' @return Rows of `pairs` for matched buildings, one per building; the input
#'   to `find_campus_candidates()` and `build_grade_links()` after the
#'   fallback rules have run.
final_school_pairs <- function(matches, pairs) {
  final <- matches |>
    dplyr::filter(!is.na(ncessch)) |>
    dplyr::select(bcs_id, ncessch)
  dplyr::inner_join(
    pairs, final, by = dplyr::join_by(bcs_id, ncessch),
    relationship = "one-to-one"
  )
}

#' Other schools on each building's campus
#'
#' @param matches Match table.
#' @param campus Output of `find_campus_candidates()` run on the final schools.
#' @return The match table with `ncessch_alt` (NA where none or unmatched).
add_campus_alternatives <- function(matches, campus) {
  alternatives <- campus |>
    dplyr::summarise(
      ncessch_alt = paste(ncessch, collapse = ";"),
      .by = bcs_id
    )
  matches |>
    dplyr::select(-dplyr::any_of("ncessch_alt")) |>
    dplyr::left_join(
      alternatives, by = dplyr::join_by(bcs_id), relationship = "one-to-one"
    )
}

## ===============================================
#' Cross-year and fallback rules ----
## ===============================================

#' Carry matches across survey years
#'
#' The same (district, building ID) matched with high or medium confidence
#' in another year, to a school that is also a candidate this year with a
#' score of at least 10, replaces a low or missing result. One pass is enough:
#' sources exclude propagated matches, so a second pass could never find new
#' ones.
#'
#' @param matches Match table.
#' @param pairs Scored pairs.
#' @param pool Candidate pool (for the school's name).
#' @return The match table.
propagate_across_years <- function(matches, pairs, pool) {
  sources <- matches |>
    dplyr::filter(
      confidence %in% c("high", "medium"), !is.na(ncessch),
      method != "propagated"
    ) |>
    dplyr::select(
      beds_district_12, building_id,
      src_year = year, src_ncessch = ncessch, src_conf = confidence
    )

  carried <- matches |>
    dplyr::filter(is.na(ncessch) | confidence == "low") |>
    dplyr::select(bcs_id, year, beds_district_12, building_id) |>
    dplyr::inner_join(
      sources,
      by = dplyr::join_by(beds_district_12, building_id),
      relationship = "many-to-many"
    ) |>
    dplyr::filter(year != src_year) |>
    dplyr::inner_join(
      dplyr::select(pairs, bcs_id, ncessch, p_score = score),
      by = dplyr::join_by(bcs_id, src_ncessch == ncessch),
      relationship = "many-to-many"
    ) |>
    # A stricter cutoff (20) for schools scoring did not rank first was tried
    # and dropped: the buildings it reverted were correct where checked
    # against the 2015 Ambali file (agreement fell 2,225 to 2,222 of 2,344)
    dplyr::filter(p_score >= 10) |>
    # Ties (a repeated key can have several sources) are broken by the
    # nearest survey year, then school code, so the choice is reproducible
    dplyr::arrange(
      bcs_id, dplyr::desc(src_conf == "high"), dplyr::desc(p_score),
      abs(as.numeric(year) - as.numeric(src_year)), src_ncessch
    ) |>
    dplyr::distinct(bcs_id, .keep_all = TRUE)
  if (!nrow(carried)) {
    return(matches)
  }

  ccd_year <- matches$ccd_year[match(carried$bcs_id, matches$bcs_id)]
  chosen <- tibble::tibble(
    bcs_id = carried$bcs_id,
    ncessch = carried$src_ncessch,
    ccd_school_name = pool$school_name[
      match(paste(carried$src_ncessch, ccd_year), paste(pool$ncessch, pool$ccd_year))
    ],
    score = carried$p_score
  )
  matches <- assign_school(matches, chosen, "propagated", pairs = pairs)

  matches
}

#' Default by elimination
#'
#' A still-unmatched building takes the district's only candidate school
#' with the same lowest AND highest grade. Needs the building's grades; a
#' non-school name without permanent students is skipped.
#'
#' @param matches Match table.
#' @param pairs Scored pairs.
#' @return The match table.
match_by_elimination <- function(matches, pairs) {
  chosen <- pairs |>
    dplyr::filter(
      bcs_id %in% matches$bcs_id[is.na(matches$ncessch)],
      !is.na(b_lo), !is.na(b_hi),
      !(b_nonschool %in% TRUE & !(na_to_zero(b_perm) > 0))
    ) |>
    dplyr::filter(
      sum(b_lo == c_lo & b_hi == c_hi, na.rm = TRUE) == 1,
      .by = bcs_id
    ) |>
    dplyr::filter(b_lo == c_lo & b_hi == c_hi) |>
    dplyr::select(bcs_id, ncessch, ccd_school_name, score)

  assign_school(matches, chosen, "elimination", pairs = pairs)
}

#' Other-year hint
#'
#' A still-unmatched building whose (district, building ID) was matched in
#' another year takes that school when it is one school across the other
#' years, is a candidate now, nothing contradicts it (school number, level,
#' no grade overlap) and something supports it (name score >= 15, or a
#' compatible level together with grade overlap >= 0.5). Non-school names
#' are skipped.
#'
#' @param matches Match table.
#' @param pairs Scored pairs.
#' @return The match table.
match_by_other_year_hint <- function(matches, pairs) {
  other_years <- matches |>
    dplyr::filter(!is.na(ncessch)) |>
    dplyr::transmute(
      beds_district_12, building_id,
      o_year = year, o_ncessch = ncessch, o_conf = confidence
    )

  chosen <- matches |>
    dplyr::filter(is.na(ncessch)) |>
    dplyr::select(bcs_id, year, beds_district_12, building_id) |>
    dplyr::inner_join(
      other_years,
      by = dplyr::join_by(beds_district_12, building_id),
      relationship = "many-to-many"
    ) |>
    dplyr::filter(o_year != year) |>
    dplyr::filter(dplyr::n_distinct(o_ncessch) == 1, .by = bcs_id) |>
    dplyr::slice(1, .by = bcs_id) |>
    dplyr::inner_join(
      dplyr::select(
        pairs, bcs_id, ncessch, ccd_school_name, h_score = score,
        s_name, s_num, s_level, grade_jacc, b_nonschool
      ),
      by = dplyr::join_by(bcs_id, o_ncessch == ncessch),
      relationship = "many-to-many"
    ) |>
    dplyr::filter(
      !(b_nonschool %in% TRUE),
      s_num >= 0,
      s_level >= 0,
      is.na(grade_jacc) | grade_jacc > 0,
      s_name >= 15 | (s_level > 0 & na_to_zero(grade_jacc) >= 0.5)
    ) |>
    dplyr::transmute(
      bcs_id, ncessch = o_ncessch, ccd_school_name, score = h_score
    )

  assign_school(matches, chosen, "hint", "hint_other_year", pairs = pairs)
}

#' Last resort: a school named like the district
#'
#' In a one-school K-12 district "Main Building" means the whole campus. A
#' still-unmatched building takes its best-scoring candidate when that
#' school's own name has no level word ("Prattsburgh Central School", not
#' "Herricks High School") and all its name words are in the district's
#' name (or the two are almost the same, Jaro-Winkler >= 0.90), with no
#' contradicting school number and no zero grade overlap.
#'
#' @param matches Match table.
#' @param best Output of `pick_best_candidates()`.
#' @param pairs Scored pairs.
#' @return The match table.
match_by_district_name <- function(matches, best, pairs) {
  chosen <- best |>
    dplyr::filter(
      bcs_id %in% matches$bcs_id[is.na(matches$ncessch)],
      !(b_nonschool %in% TRUE)
    ) |>
    dplyr::mutate(
      both_named = has_text(b_dcore) & has_text(c_core),
      sim = dplyr::if_else(
        both_named,
        stringdist::stringsim(b_dcore, c_core, method = "jw", p = 0.1),
        NA_real_
      ),
      inside = both_named & words_contained(b_dcore, c_core, both_ways = FALSE)
    ) |>
    dplyr::filter(
      is.na(c_level),
      inside | na_to_zero(sim) >= 0.90,
      is.na(grade_jacc) | grade_jacc > 0,
      s_num >= 0
    ) |>
    dplyr::select(bcs_id, ncessch, ccd_school_name, score)

  assign_school(matches, chosen, "district_name", "district_name_last_resort", pairs = pairs)
}

## ===============================================
#' Main building ----
## ===============================================

#' Mark the main building of each school
#'
#' Of the buildings that share a school in a year, the main one has the
#' most permanent students (ties: most classroom square feet).
#'
#' @param matches Match table with `year`, `ncessch`.
#' @param bcs Standardized BCS (`students_permanent`, `classroom_gsf`).
#' @return The match table with `n_buildings_same_school`, `main_building`.
flag_main_building <- function(matches, bcs) {
  matches |>
    dplyr::left_join(
      dplyr::select(bcs, bcs_id, students_permanent, classroom_gsf),
      by = dplyr::join_by(bcs_id), relationship = "one-to-one"
    ) |>
    dplyr::mutate(
      n_buildings_same_school = dplyr::if_else(is.na(ncessch), NA_integer_, dplyr::n()),
      main_building = dplyr::if_else(
        is.na(ncessch),
        NA,
        dplyr::row_number() == order(
          -na_to_zero(students_permanent), -na_to_zero(classroom_gsf)
        )[1]
      ),
      .by = c(year, ncessch)
    ) |>
    dplyr::select(-students_permanent, -classroom_gsf)
}
