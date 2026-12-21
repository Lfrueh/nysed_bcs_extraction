#' STEP 2 of the BCS-to-CCD matching: link each BCS district to its CCD
#' district, year by year. A BCS district takes the first rule that applies:
#' BEDS code in the same CCD year, BEDS code in another CCD year, exact
#' standardized name, fuzzy name with a shared ZIP, none (BOCES districts
#' are excluded). A name match counts even when the BEDS codes differ,
#' because BEDS and LEAID update at different lags; both IDs and both names
#' are kept so the user can decide what to use later.
#' Run after 03_standardize.R.
#' Output: data_rds/district_crosswalk.rds, data_csv/district_crosswalk.csv,
#' data_csv/district_review.csv (weak or ambiguous matches and non-matches).
#' ================================================

## ===============================================
#' Setup ----
## ===============================================

library(dplyr)
library(purrr)
library(readr)
library(tidyr)
library(here)

for (file in c("match_log", "std_text", "std_names", "district_matching")) {
  source(here("02_identify_schools", "R", "helper_functions", paste0(file, ".R")))
}

for (folder in c("data", "data_rds", "data_csv")) {
  dir.create(here("02_identify_schools", folder), showWarnings = FALSE)
}
log_init(here("02_identify_schools"))
STEP <- "04 Districts"
log_start(STEP)

YEARS <- c("2005", "2010", "2015")
MATCHED_METHODS <- c(
  "beds_same_year", "beds_other_year", "name_exact", "name_fuzzy"
)

## ===============================================
#' Imports ----
## ===============================================

bcs <- readRDS(here("02_identify_schools", "data_rds", "bcs_std.rds"))
ccd <- readRDS(here("02_identify_schools", "data_rds", "ccd_std.rds"))

## ===============================================
#' Match districts ----
## ===============================================

bcs_districts <- bcs_district_table(bcs)
ccd_districts <- ccd_district_table(ccd)

cat(sprintf(
  "BCS district-years: %d | CCD district-years: %d (%d BEDS codes repeat across LEAIDs within a year)\n",
  nrow(bcs_districts),
  nrow(ccd_districts),
  sum(duplicated(ccd_districts[c("year", "beds_district_12")]))
))

crosswalk <- map(
  seq_len(nrow(bcs_districts)),
  \(i) match_one_district(bcs_districts[i, ], ccd_districts)
) |>
  list_rbind() |>
  mutate(
    matched = method %in% MATCHED_METHODS,
    beds_agree = if_else(matched, beds_district_12 == ccd_beds_district_12, NA),
    # A district matched to a CCD district whose schools are all excluded
    # (BOCES or charter) cannot be matched to a school
    exclude_reason = case_when(
      ccd_all_schools_excluded %in% TRUE ~ ccd_exclude_reason,
      .default = NA_character_
    ),
    # A code match is accepted even when the names differ (renamed
    # districts, e.g. SUFFERN CSD vs RAMAPO CENTRAL SCHOOL DISTRICT
    # (SUFFERN)); name_differs only marks them
    name_differs = matched &
      method %in% c("beds_same_year", "beds_other_year") &
      (name_sim < 0.80 | is.na(name_sim)),
    flag_review = (method == "name_exact" &
      (name_sim < 0.90 | n_ccd_matches > 1)) |
      method %in% c("name_fuzzy", "none")
  )

district_review <- crosswalk |>
  filter(flag_review) |>
  arrange(year, method, beds_district_12)

## ===============================================
#' Exports ----
## ===============================================

saveRDS(crosswalk, here("02_identify_schools", "data_rds", "district_crosswalk.rds"))
write_csv(crosswalk, here("02_identify_schools", "data_csv", "district_crosswalk.csv"), na = "")
write_csv(district_review, here("02_identify_schools", "data_csv", "district_review.csv"), na = "")

cat("\nMethod by year (BCS districts):\n")
crosswalk |>
  count(year, method) |>
  pivot_wider(names_from = method, values_from = n, values_fill = 0) |>
  print()

# Buildings covered by a matched district
building_districts <- bcs |>
  left_join(
    crosswalk |>
      select(year, beds_district_12, method, district_exclude = exclude_reason),
    by = join_by(year, beds_district_12),
    relationship = "many-to-one"
  )

cat("\nBuildings covered by a matched district:\n")
building_districts |>
  summarise(
    buildings = n(),
    in_excluded_ccd_district = sum(!is.na(district_exclude)),
    matched_district = sum(
      method %in% MATCHED_METHODS & is.na(district_exclude)
    ),
    no_district_match = sum(method %in% "none" | is.na(method)),
    .by = year
  ) |>
  arrange(year) |>
  print()

cat(sprintf(
  "\nrows to review: %d (code matches with differing names, accepted: %d)\n",
  nrow(district_review), sum(crosswalk$name_differs, na.rm = TRUE)
))
district_review |>
  select(
    year, beds_district_12, bcs_district_name, method, ccd_year,
    ccd_lea_name, name_sim, zip_overlap
  ) |>
  print()

## ===============================================
#' Log ----
## ===============================================

for (y in YEARS) {
  x <- filter(crosswalk, year == y)
  in_year <- filter(building_districts, year == y)

  log_add(STEP, "BCS districts (with buildings kept in step 03)", nrow(x), y)
  log_add(STEP, "matched districts (code or name)", sum(x$matched), y)
  log_add(
    STEP, "  of which BEDS codes differ (name match)",
    sum(x$matched & !x$beds_agree, na.rm = TRUE), y
  )
  for (m in c(MATCHED_METHODS, "none")) {
    log_add(STEP, paste("method:", m), sum(x$method == m), y)
  }
  log_add(
    STEP, "  of which names differ, code match accepted",
    sum(x$name_differs, na.rm = TRUE), y, "both names kept"
  )
  log_add(
    STEP, "district rows to review", sum(x$flag_review), y,
    "data_csv/district_review.csv"
  )
  log_add(
    STEP, "buildings in a matched, non-excluded district",
    sum(in_year$method %in% MATCHED_METHODS & is.na(in_year$district_exclude)), y
  )
  log_add(
    STEP, "buildings in a district matched to excluded CCD schools",
    sum(!is.na(in_year$district_exclude)), y
  )
  log_add(
    STEP, "buildings with no district match",
    sum(in_year$method %in% "none" | is.na(in_year$method)), y
  )
}
log_render()
