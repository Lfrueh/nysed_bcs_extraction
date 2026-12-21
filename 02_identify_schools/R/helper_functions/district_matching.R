#' Helpers to link each BCS district to its CCD district
#' Needs std_text.R / std_names.R sourced first; used by 04_match_districts.R.
#' ================================================

## ===============================================
#' Small utilities ----
## ===============================================

#' Most common non-missing value (first alphabetically on ties)
#'
#' @param x Character vector.
#' @return One string, or `NA` if `x` is all missing.
mode_chr <- function(x) {
  x <- x[!is.na(x)]
  if (!length(x)) {
    return(NA_character_)
  }

  names(sort(table(x), decreasing = TRUE))[1]
}

#' Similarity of two core names, in [0, 1]
#'
#' Jaro-Winkler, except that a truncated name ("bridgewater west winfield mt
#' m") that is a prefix of the other counts as at least 0.95: the BCS cuts
#' long district names short.
#'
#' @param a,b Character vectors of core names, same length.
#' @return Numeric vector.
name_sim <- function(a, b) {
  sim <- stringdist::stringsim(a, b, method = "jw", p = 0.1)
  shorter <- dplyr::if_else(nchar(a) <= nchar(b), a, b)
  longer <- dplyr::if_else(nchar(a) <= nchar(b), b, a)
  is_prefix <- !is.na(shorter) & nchar(shorter) >= 5 &
    startsWith(longer, shorter)

  dplyr::if_else(is_prefix, pmax(sim, 0.95), sim)
}

#' Share of one district's ZIPs that appear among the other's
#'
#' @param zips_bcs,zips_ccd Character vectors of ZIP codes.
#' @return A number in [0, 1], or `NA` if `zips_bcs` is empty.
zip_overlap <- function(zips_bcs, zips_ccd) {
  if (!length(zips_bcs)) {
    return(NA_real_)
  }

  mean(zips_bcs %in% zips_ccd)
}

## ===============================================
#' District tables ----
## ===============================================

#' One row per BCS district-year
#'
#' @param bcs Standardized BCS buildings (`bcs_std.rds`).
#' @return Tibble with the district's most common spelling, its building
#'   count, its building ZIPs, and the standardized name.
bcs_district_table <- function(bcs) {
  districts <- bcs |>
    dplyr::summarise(
      bcs_district_name = mode_chr(district_name),
      n_buildings = dplyr::n(),
      zips = list(unique(stats::na.omit(zip5))),
      .by = c(year, beds_district_12)
    ) |>
    dplyr::arrange(year, beds_district_12)

  dplyr::bind_cols(districts, std_district_name(districts$bcs_district_name))
}

#' One row per CCD district-year (LEAID)
#'
#' @param ccd Standardized CCD (`ccd_std.rds`, nested by year).
#' @return Tibble with name, type, school count, ZIPs and exclusion info.
ccd_district_table <- function(ccd) {
  purrr::map2(ccd$data, ccd$year, \(d, y) dplyr::mutate(d, year = as.character(y))) |>
    purrr::list_rbind() |>
    dplyr::summarise(
      ccd_lea_name = lea_name[1],
      c_core = district_core[1],
      c_type = district_type[1],
      n_schools = dplyr::n(),
      zips = list(unique(stats::na.omit(zip5))),
      all_excluded = all(!in_universe),
      excl_reason = mode_chr(exclude_reason),
      .by = c(year, beds_district_12, leaid)
    ) |>
    dplyr::arrange(year, beds_district_12, leaid) |>
    dplyr::filter(!is.na(beds_district_12))
}

## ===============================================
#' Matching ----
## ===============================================

#' One crosswalk row: a BCS district and the CCD district chosen for it
#'
#' @param r One row of `bcs_district_table()`.
#' @param method How it was matched.
#' @param candidates CCD districts that qualified, best first (or `NULL`).
#' @param note Free text.
#' @return One-row tibble.
district_match_row <- function(r, method, candidates = NULL, note = NA_character_) {
  best <- if (is.null(candidates)) NULL else candidates[1, ]
  from_best <- function(column, empty) {
    if (is.null(best)) empty else best[[column]]
  }

  tibble::tibble(
    year = r$year,
    beds_district_12 = r$beds_district_12,
    bcs_district_name = r$bcs_district_name,
    n_buildings = r$n_buildings,
    method = method,
    ccd_year = from_best("year", NA_character_),
    ccd_beds_district_12 = from_best("beds_district_12", NA_character_),
    ccd_leaid = from_best("leaid", NA_character_),
    ccd_lea_name = from_best("ccd_lea_name", NA_character_),
    name_sim = if (is.null(best)) {
      NA_real_
    } else {
      round(name_sim(r$district_core, best$c_core), 3)
    },
    zip_overlap = if (is.null(best)) {
      NA_real_
    } else {
      round(zip_overlap(r$zips[[1]], best$zips[[1]]), 2)
    },
    n_ccd_matches = if (is.null(candidates)) 0L else nrow(candidates),
    ccd_all_schools_excluded = from_best("all_excluded", NA),
    ccd_exclude_reason = from_best("excl_reason", NA_character_),
    note = note
  )
}

#' Match one BCS district to a CCD district
#'
#' Takes the first rule that applies: BEDS code in the same CCD year, BEDS
#' code in another CCD year (nearest), exact standardized name, fuzzy name
#' with a shared ZIP and a clear lead over the runner-up, else none. (BOCES
#' buildings are dropped before this step, in 03_standardize.R.) Names are
#' tried only when there is no code
#' match, so a code match is never overridden by a name.
#'
#' @param r One row of `bcs_district_table()`.
#' @param ccd_districts `ccd_district_table()`.
#' @return One-row tibble (see `district_match_row()`).
match_one_district <- function(r, ccd_districts) {
  has_code <- !is.na(r$beds_district_12) && r$beds_district_12 != "NA0000"
  by_code <- if (has_code) {
    dplyr::filter(ccd_districts, beds_district_12 == r$beds_district_12)
  } else {
    ccd_districts[0, ]
  }

  same_year <- dplyr::filter(by_code, year == r$year)
  if (nrow(same_year)) {
    return(district_match_row(r, "beds_same_year", same_year))
  }

  other_year <- by_code |>
    dplyr::mutate(year_gap = abs(as.numeric(year) - as.numeric(r$year))) |>
    dplyr::arrange(year_gap)
  if (nrow(other_year)) {
    return(district_match_row(r, "beds_other_year", other_year))
  }

  pool <- dplyr::filter(ccd_districts, year == r$year, !all_excluded)
  exact <- dplyr::filter(pool, c_core == r$district_core, nzchar(r$district_core))
  if (nrow(exact)) {
    exact <- exact |>
      dplyr::mutate(
        same_type = c_type %in% r$district_type,
        zip_share = purrr::map_dbl(zips, \(z) zip_overlap(r$zips[[1]], z))
      ) |>
      dplyr::arrange(dplyr::desc(same_type), dplyr::desc(zip_share))
    note <- if (nrow(exact) > 1) {
      "several CCD districts share the core name"
    } else {
      NA_character_
    }
    return(district_match_row(r, "name_exact", exact, note))
  }

  sim <- name_sim(r$district_core, pool$c_core)
  ranked <- order(sim, decreasing = TRUE)
  best <- pool[ranked[1], ]
  clear_lead <- sim[ranked[1]] - sim[ranked[2]] >= 0.02
  shares_zip <- isTRUE(zip_overlap(r$zips[[1]], best$zips[[1]]) > 0)
  if (sim[ranked[1]] >= 0.90 && clear_lead && shares_zip) {
    return(district_match_row(r, "name_fuzzy", pool[ranked, ][1, ]))
  }

  top <- ranked[1:3]
  note <- paste0(
    "best name candidates: ",
    paste(
      sprintf(
        "%s [%s] (%.2f)",
        pool$ccd_lea_name[top], pool$beds_district_12[top], sim[top]
      ),
      collapse = "; "
    )
  )
  district_match_row(r, "none", note = note)
}
