#' Validate the 2015 matches against another author's cleaned file
#' Needs std_text.R and std_names.R sourced first; used by
#' 06_match_buildings.R. The file is used for validation only, never for
#' matching.
#' ================================================

## ===============================================
#' Validation ----
## ===============================================

#' Compare matched 2015 buildings with Ambali's school codes
#'
#' His file lists BCS buildings with a BEDS school code and an NCES ID. His
#' NCES IDs have errors (his Pine Bush Elementary carries a Guilderland
#' school's ID: a lookup went wrong), so the check uses his BEDS school
#' code, with NCES as a second check. Buildings are paired by district
#' BEDS code and cleaned building name; a hit counts if our school, or one
#' of our same-campus alternatives, has his BEDS code.
#'
#' @param output Output of `build_match_output()`.
#' @param pool Candidate pool (to turn alternatives into BEDS codes).
#' @param path Path to the Ambali workbook (sheet "Cleaned").
#' @return Tibble with one row per paired 2015 building: `exact`, `hit`,
#'   `nces_agree` and his school codes in `truth`.
validate_against_ambali <- function(output, pool, path) {
  theirs <- suppressWarnings(readxl::read_excel(
    path,
    sheet = "Cleaned",
    col_types = "text",
    .name_repair = "minimal"
  ))[, 1:10] |>
    dplyr::filter(!is.na(NYSRC_Entity_CD)) |>
    dplyr::mutate(
      # A leading zero was dropped from some 11-digit codes
      beds_school_12 = stringr::str_pad(NYSRC_Entity_CD, 12, pad = "0"),
      beds_district_12 = paste0(stringr::str_sub(beds_school_12, 1, 8), "0000"),
      nces = dplyr::if_else(
        is.na(NCES_School_ID), NA_character_,
        stringr::str_pad(NCES_School_ID, 12, pad = "0")
      ),
      building_key = std_school_name(`Skul_ Dist_Buildg_Name`)$name_clean
    )

  truth <- theirs |>
    dplyr::summarise(
      truth = list(unique(beds_school_12)),
      truth_nces = list(unique(stats::na.omit(nces))),
      .by = c(beds_district_12, building_key)
    )

  beds_of <- stats::setNames(
    pool$beds_school_12, paste(pool$ncessch, pool$ccd_year)
  )

  output |>
    dplyr::filter(year == "2015") |>
    dplyr::mutate(building_key = std_school_name(building_name)$name_clean) |>
    dplyr::inner_join(
      truth,
      by = dplyr::join_by(beds_district_12, building_key),
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      alt_beds = purrr::map_chr(ncessch_alt, \(x) {
        alternatives <- strsplit(dplyr::coalesce(x, ""), ";")[[1]]
        paste(beds_of[paste(alternatives, "2015")], collapse = ";")
      }),
      exact = purrr::map2_lgl(
        beds_school_12, truth, \(n, t) !is.na(n) && n %in% t
      ),
      hit = purrr::pmap_lgl(
        list(exact, alt_beds, truth),
        \(e, alt, t) e || any(strsplit(alt, ";")[[1]] %in% t)
      ),
      nces_agree = purrr::map2_lgl(
        ncessch, truth_nces, \(n, t) !is.na(n) && n %in% t
      )
    )
}
