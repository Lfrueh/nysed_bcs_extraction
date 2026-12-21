#' Candidate CCD schools for each BCS building, and the score of every pair
#' Needs geo_helpers.R sourced first; used by 06_match_buildings.R.
#' Weights are judgment calls, kept in one place so they are easy to change.
#' ================================================

## ===============================================
#' Small utilities ----
## ===============================================

na_to_zero <- function(x) {
  dplyr::if_else(is.na(x), 0, x)
}

# Is there any text (not NA, not empty)?
has_text <- function(x) {
  !is.na(x) & nzchar(x)
}

# "5,6,7" -> list(c("5", "6", "7"))
grade_codes <- function(x) {
  strsplit(dplyr::if_else(is.na(x), "", x), ",") |>
    purrr::map(\(z) z[nzchar(z)])
}

# "white plains east" -> c("white", "plains", "east")
split_words <- function(x) {
  strsplit(dplyr::if_else(is.na(x), "", x), " +")
}

# Share of grades the two sets have in common; NA if either is empty
jaccard_overlap <- function(a, b) {
  purrr::map2_dbl(a, b, \(u, v) {
    if (!length(u) || !length(v)) {
      return(NA_real_)
    }

    length(intersect(u, v)) / length(union(u, v))
  })
}

# Do all words of one name appear in the other (either direction)?
words_contained <- function(a, b, both_ways = TRUE) {
  purrr::map2_lgl(split_words(a), split_words(b), \(u, v) {
    if (!length(u) || !length(v)) {
      return(FALSE)
    }

    if (both_ways) all(u %in% v) || all(v %in% u) else all(v %in% u)
  })
}

# House numbers of an address: "191 & 145 CLINTON ST" -> c("191", "145")
house_numbers <- function(street_std) {
  street_std |>
    dplyr::coalesce("") |>
    stringr::str_extract("^[0-9]+( ?(&|AND|,|-) ?[0-9]+)*") |>
    stringr::str_extract_all("[0-9]+") |>
    # str_extract_all(NA) returns NA, and NA intersects NA, so two addresses
    # with no house number would count as the same number (+20 address points)
    purrr::map(\(x) x[!is.na(x)])
}

# "secondary" (Jr/Sr, Middle/High) is compatible with middle and high
levels_compatible <- function(a, b) {
  a == b |
    (a == "secondary" & b %in% c("middle", "high")) |
    (b == "secondary" & a %in% c("middle", "high"))
}

## ===============================================
#' Candidate pool ----
## ===============================================

#' All CCD schools in the matching universe, tagged with their CCD year
#'
#' @param ccd Standardized CCD, nested by year.
#' @return Tibble, one row per school-year; `ccd_year` is character.
ccd_schools_long <- function(ccd) {
  purrr::map2(ccd$data, ccd$year, \(d, y) {
    d |>
      dplyr::filter(in_universe) |>
      dplyr::mutate(ccd_year = as.character(y))
  }) |>
    purrr::list_rbind() |>
    dplyr::mutate(leaid = as.character(leaid))
}

#' Candidate schools for each CCD year the buildings are matched against
#'
#' The district's schools in the matched CCD year, plus schools seen in a
#' CCD year within `window` years that are missing from it (closed, renamed
#' or newly opened schools). Those carry `other_year = TRUE` and lose
#' points when scored.
#'
#' @param schools Output of `ccd_schools_long()`.
#' @param ccd_years CCD years used by the buildings (character).
#' @param window Years either side of a CCD year to look for missing schools.
#' @return Tibble of candidate schools, with `ccd_year` = the year they are
#'   candidates for, `src_year` = the year the row comes from, `other_year`.
build_candidate_pool <- function(schools, ccd_years, window = 5) {
  # The loop variable is not called `year`: inside dplyr verbs that would
  # pick the `year` column of the schools instead
  purrr::map(unique(ccd_years), \(target_year) {
    own <- schools |>
      dplyr::filter(ccd_year == target_year) |>
      dplyr::mutate(src_year = ccd_year, other_year = FALSE)

    gap <- abs(as.numeric(schools$ccd_year) - as.numeric(target_year))
    others <- schools[gap <= window & schools$ccd_year != target_year &
      !schools$ncessch %in% own$ncessch, ] |>
      # The nearest year's version of a school is the one kept
      dplyr::arrange(abs(as.numeric(ccd_year) - as.numeric(target_year))) |>
      dplyr::distinct(ncessch, .keep_all = TRUE) |>
      dplyr::mutate(src_year = ccd_year, ccd_year = target_year, other_year = TRUE)

    dplyr::bind_rows(own, others)
  }) |>
    purrr::list_rbind()
}

## ===============================================
#' Scoring ----
## ===============================================

#' Score every building x candidate school pair within the district
#'
#' Points (positive evidence adds, contradictions subtract):
#'   name        same cleaned name 30; same core name 25; else up to 25 by
#'               Jaro-Winkler of the core names (from 0.75); one core name
#'               inside the other (a campus or annex named after its
#'               school, >= 2 words) 22
#'   number      same school number +10, different -20
#'   level       compatible level +3, different -5
#'   address     same house number and street 30; same street 10; same ZIP
#'               +5, different -3
#'   grades      15 x Jaccard overlap of the grade sets; disjoint -15
#'   distance    reliable geocodes (poi / address): <= 0.1 mi 20,
#'               <= 0.25 15, <= 0.5 8, <= 1 3, <= 3 -5, further -15; coarse
#'               geocodes (street only, ZIP or town): <= 1 mi +2, > 5 mi -5
#'   enrollment  both known: ratio >= 0.5 +4, < 0.2 -2
#'   status      CCD school closed / inactive -5 (s_closed); found only in
#'               another CCD year, not the matched one -3 (s_other_year)
#'   A component is 0 when either side is missing, so missing data neither
#'   helps nor hurts a pair. `id_agree` (BCS building ID = last 4 digits of the
#'   BEDS school code; agrees in only 18-38% of cases) is kept as a column to
#'   look at but no longer adds points.
#'
#' @param buildings BCS buildings in the matching universe, with their
#'   `ccd_year`, `ccd_leaid` and geocode (`geo_lat`, `geo_long`, `geo_tier`).
#' @param pool Output of `build_candidate_pool()`.
#' @return Tibble of pairs with the score parts, `score`, `rank` (1 = best
#'   candidate of the building), `n_cand` and `margin` (lead over the next).
score_building_school_pairs <- function(buildings, pool) {
  bcs_side <- buildings |>
    dplyr::select(
      bcs_id, year, building_id, beds_district_12, ccd_year, ccd_leaid,
      b_name_clean = name_clean, b_core = name_core, b_num = name_num,
      b_level = name_level, b_nonschool = name_nonschool,
      b_snum = street_num, b_street = street_std, b_sname = street_name,
      b_vague = street_vague, b_zip = zip5, b_grades = grade_set,
      b_dcore = district_core, b_lo = grade_lo, b_hi = grade_hi,
      b_reg = students_registered, b_perm = students_permanent,
      geo_lat, geo_long, geo_tier
    )
  ccd_side <- pool |>
    dplyr::transmute(
      ccd_year, ccd_leaid = leaid, ncessch, beds_school_12,
      ccd_school_name = school_name, c_name_clean = name_clean,
      c_core = name_core, c_num = name_num, c_level = name_level,
      c_snum = street_num, c_sname = street_name, c_zip = zip5,
      c_grades = grade_set, c_lo = grade_lo, c_hi = grade_hi,
      c_enr = enrollment_clean, c_lat = latitude, c_long = longitude,
      c_status = school_status_label, c_street = street_std,
      other_year, src_year
    )

  pairs <- dplyr::inner_join(
    bcs_side, ccd_side,
    by = dplyr::join_by(ccd_year, ccd_leaid),
    relationship = "many-to-many"
  )

  core_sim <- dplyr::if_else(
    has_text(pairs$b_core) & has_text(pairs$c_core),
    stringdist::stringsim(pairs$b_core, pairs$c_core, method = "jw", p = 0.1),
    NA_real_
  )
  same_core <- !is.na(core_sim) & pairs$b_core == pairs$c_core
  campus_named <- has_text(pairs$b_core) & has_text(pairs$c_core) &
    purrr::map2_lgl(
      split_words(pairs$b_core), split_words(pairs$c_core),
      \(u, v) max(length(u), length(v)) >= 2 && (all(u %in% v) || all(v %in% u))
    )
  same_house_number <- purrr::map2_lgl(
    house_numbers(pairs$b_street), house_numbers(pairs$c_street),
    \(u, v) length(intersect(u, v)) > 0
  )
  same_street <- !is.na(pairs$b_sname) & !is.na(pairs$c_sname) &
    pairs$b_sname == pairs$c_sname
  # A street-only geocode (no house number) is as coarse as a ZIP centre: the
  # point lies somewhere along the street, so it must not earn the 0.1 mi bonus
  reliable_geocode <- pairs$geo_tier %in% c("poi", "address")
  dist_mi <- haversine_miles(
    pairs$geo_lat, pairs$geo_long, pairs$c_lat, pairs$c_long
  )
  enrollment_ratio <- pmin(pairs$b_reg, pairs$c_enr) /
    pmax(pairs$b_reg, pairs$c_enr)
  grade_jacc <- jaccard_overlap(
    grade_codes(pairs$b_grades), grade_codes(pairs$c_grades)
  )

  pairs <- pairs |>
    dplyr::mutate(
      s_name = dplyr::if_else(
        !is.na(b_name_clean) & b_name_clean == c_name_clean,
        30,
        dplyr::if_else(
          same_core, 25, 25 * pmax(0, (na_to_zero(core_sim) - 0.75) / 0.25)
        )
      ),
      s_name = pmax(s_name, dplyr::if_else(campus_named, 22, 0)),
      s_num = dplyr::case_when(
        is.na(b_num) | is.na(c_num) ~ 0,
        b_num == c_num ~ 10,
        .default = -20
      ),
      s_level = dplyr::case_when(
        is.na(b_level) | is.na(c_level) ~ 0,
        levels_compatible(b_level, c_level) ~ 3,
        .default = -5
      ),
      s_addr = dplyr::case_when(
        same_house_number & same_street ~ 30,
        same_street ~ 10,
        .default = 0
      ) + dplyr::case_when(
        is.na(b_zip) | is.na(c_zip) ~ 0,
        b_zip == c_zip ~ 5,
        .default = -3
      ),
      grade_jacc = grade_jacc,
      s_grade = dplyr::case_when(
        is.na(grade_jacc) ~ 0,
        grade_jacc == 0 ~ -15,
        .default = 15 * grade_jacc
      ),
      dist_mi = dist_mi,
      s_dist = dplyr::case_when(
        is.na(dist_mi) ~ 0,
        reliable_geocode & dist_mi <= 0.1 ~ 20,
        reliable_geocode & dist_mi <= 0.25 ~ 15,
        reliable_geocode & dist_mi <= 0.5 ~ 8,
        reliable_geocode & dist_mi <= 1 ~ 3,
        reliable_geocode & dist_mi <= 3 ~ -5,
        reliable_geocode ~ -15,
        dist_mi <= 1 ~ 2,
        dist_mi > 5 ~ -5,
        .default = 0
      ),
      s_enr = dplyr::case_when(
        is.na(enrollment_ratio) | !is.finite(enrollment_ratio) ~ 0,
        enrollment_ratio >= 0.5 ~ 4,
        enrollment_ratio < 0.2 ~ -2,
        .default = 0
      ),
      id_agree = !is.na(building_id) &
        building_id == substr(beds_school_12, 9, 12),
      s_closed = dplyr::if_else(c_status %in% c("Closed", "Inactive"), -5, 0),
      s_other_year = dplyr::if_else(other_year, -3, 0),
      score = s_name + s_num + s_level + s_addr + s_grade + s_dist + s_enr +
        s_closed + s_other_year
    )

  pairs |>
    # ncessch breaks exact score ties so rank 1 is reproducible
    dplyr::arrange(bcs_id, dplyr::desc(score), ncessch) |>
    dplyr::mutate(
      rank = dplyr::row_number(),
      n_cand = dplyr::n(),
      margin = score - dplyr::lead(score),
      .by = bcs_id
    )
}
