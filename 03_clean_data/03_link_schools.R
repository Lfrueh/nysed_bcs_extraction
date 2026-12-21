#' STEP 3 of the BCS cleaning: attach the NCES school match from
#' 02_identify_schools and keep only buildings in the matching universe
#' (match_status "matched" or "unmatched"), so that missingness is
#' informative. Buildings dropped in 02_identify_schools/03_standardize.R
#' (non-school buildings and BOCES; bcs_dropped.rds) were never matched and are
#' removed; how many, by year and reason, is written to
#' data_csv/checks_dropped_buildings.csv.
#' Run after 02_harmonize_variables.R and 02_identify_schools/06_match_buildings.R.
#' Output: data_rds/bcs_building_year.rds and data_csv/bcs_building_year.csv.
#' ================================================

## ===============================================
#' Setup ----
## ===============================================

library(dplyr)
library(readr)
library(purrr)
library(here)

SCHOOLS_RDS <- here("02_identify_schools", "data_rds")

## ===============================================
#' Imports ----
## ===============================================

bcs <- readRDS(here("03_clean_data", "data_rds", "bcs_harmonized.rds"))
match_tbl <- readRDS(file.path(SCHOOLS_RDS, "building_school_match.rds"))
dropped <- readRDS(file.path(SCHOOLS_RDS, "bcs_dropped.rds"))

## ===============================================
#' Match table for all buildings ----
## ===============================================

# Matched and unmatched buildings ----
# Match columns get a match_ prefix where the name could be confused with a
# survey item (confidence, score)
matched <- match_tbl |>
  select(
    bcs_id, year, file_name, match_status, ncessch, ncessch_alt,
    beds_school_12, ccd_school_name, ccd_year, match_confidence = confidence,
    match_method = method, match_score = score, match_margin = margin,
    n_cand, id_agree, dist_mi, grade_jacc, n_buildings_same_school,
    main_building, unmatched_reason,
    beds_district_12, street, city, zip5
  )

# Audit of the buildings that leave the pipeline ----
# bcs_dropped.rds is read only to count what is removed (non-school buildings
# such as bus garages, admin offices and PreK-only sites, and BOCES)
dropped_audit <- dropped |>
  count(year, reason = drop_reason, name = "n_dropped") |>
  arrange(year, reason)

match_all <- matched |>
  filter(match_status %in% c("matched", "unmatched"))

## ===============================================
#' Join to the survey table ----
## ===============================================

# One row per building-year ----
stopifnot(!anyDuplicated(match_all$bcs_id))
# Every building is either kept (matched / unmatched) or in the audit table
n_expected_drop <- sum(dropped_audit$n_dropped)
bcs_kept <- semi_join(bcs, match_all, by = join_by(bcs_id))
if (nrow(bcs) - nrow(bcs_kept) != n_expected_drop) {
  cli::cli_abort("Dropped rows ({nrow(bcs) - nrow(bcs_kept)}) differ from the audit ({n_expected_drop}).")
}

linked <- bcs_kept |>
  left_join(
    select(match_all, -year, -file_name),
    by = join_by(bcs_id)
  ) |>
  relocate(
    match_status, unmatched_reason, ncessch,
    ncessch_alt, beds_school_12, ccd_school_name, match_confidence,
    .after = survey_date
  )

stopifnot(nrow(linked) == nrow(bcs_kept), !anyDuplicated(linked$bcs_id))

# BEDS codes ----
# beds_district_12 follows 02 step 03: 8-digit codes get "0000" appended.
# beds_school_12 comes from the CCD match only (never from BCS inspection
# records), so it stays NA for unmatched buildings.
linked <- linked |>
  mutate(
    beds_district_12 = case_when(
      !is.na(beds_district_12) ~ beds_district_12,
      nchar(beds_district_code) == 12 ~ beds_district_code,
      !is.na(beds_district_code) ~ paste0(beds_district_code, "0000"),
      .default = NA_character_
    )
  ) |>
  identity()

## ===============================================
#' Exports ----
## ===============================================

# List column (grades) collapses to text for the CSV; the RDS keeps the list
csv_ready <- linked |>
  mutate(grades_list = map_chr(grades_list, \(x) paste(x, collapse = ";")))

saveRDS(linked, here("03_clean_data", "data_rds", "bcs_building_year.rds"))
write_csv(dropped_audit, here("03_clean_data", "data_csv", "checks_dropped_buildings.csv"))
write_csv(csv_ready, here("03_clean_data", "data_csv", "bcs_building_year.csv"),
          na = "")

print(count(linked, year, match_status) |>
        tidyr::pivot_wider(names_from = year, values_from = n))
cli::cli_alert_success(
  "{nrow(linked)} building-years x {ncol(linked)} columns written."
)
