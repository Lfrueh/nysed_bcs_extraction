#' STEP 3 of the BCS-to-CCD matching: link each BCS building to a CCD school
#' inside its matched district, year by year. Every building is scored
#' against every candidate school of its district (name, address, grades,
#' distance, enrollment, building number; see
#' R/helper_functions/building_candidates.R), the best-scoring school wins
#' if the score is high enough, and weaker rules then fill what is left
#' (cross-year propagation, elimination by grade range, other-year hint,
#' school named like the district). Several buildings may map to one school
#' (annexes), and a building on a campus with several CCD schools lists the
#' others in `ncessch_alt` and in the grade-level links table.
#' Run after 05_geocode_bcs.R. The Ambali file is used for validation only.
#' Output: data_rds/building_school_match.rds (the final table),
#' data_rds/building_school_links.rds, and in data_csv/: the same two tables,
#' building_school_candidates.csv, unmatched_review.csv (for hand review) and
#' validation_ambali_2015.csv.
#' ================================================

## ===============================================
#' Setup ----
## ===============================================

library(dplyr)
library(purrr)
library(readr)
library(here)

for (file in c(
  "match_log", "std_text", "std_names", "geo_helpers", "building_candidates",
  "building_matching", "building_outputs", "ambali_validation"
)) {
  source(here("02_identify_schools", "R", "helper_functions", paste0(file, ".R")))
}

for (folder in c("data", "data_rds", "data_csv")) {
  dir.create(here("02_identify_schools", folder), showWarnings = FALSE)
}
log_init(here("02_identify_schools"))
STEP <- "06 Buildings to schools"
log_start(STEP)

YEARS <- c("2005", "2010", "2015")
# Schools missing from a CCD year (closed, renamed, new) are looked up in the
# CCD years this far either side
OTHER_YEAR_WINDOW <- 5

## ===============================================
#' Imports ----
## ===============================================

bcs <- readRDS(here("02_identify_schools", "data_rds", "bcs_std.rds"))
ccd <- readRDS(here("02_identify_schools", "data_rds", "ccd_std.rds"))
crosswalk <- readRDS(here("02_identify_schools", "data_rds", "district_crosswalk.rds"))
geocodes <- readRDS(here("02_identify_schools", "data_rds", "bcs_geocodes_arcgis.rds"))

## ===============================================
#' Candidates and scores ----
## ===============================================

# Only buildings in a matched district can be matched (BOCES buildings were
# dropped in 03_standardize.R)
matched_districts <- crosswalk |>
  filter(matched, is.na(exclude_reason)) |>
  select(year, beds_district_12, ccd_year, ccd_leaid)

buildings <- bcs |>
  inner_join(
    matched_districts,
    by = join_by(year, beds_district_12),
    relationship = "many-to-one"
  ) |>
  left_join(
    select(geocodes, bcs_id, geo_lat, geo_long, geo_tier, geo_source),
    by = join_by(bcs_id),
    relationship = "one-to-one"
  )
cat("buildings to match:", nrow(buildings), "\n")

pool <- build_candidate_pool(
  ccd_schools_long(ccd), buildings$ccd_year, OTHER_YEAR_WINDOW
)
pairs <- score_building_school_pairs(buildings, pool)

pairs |>
  select(
    bcs_id, year, ncessch, ccd_school_name, score, rank, s_name, s_num,
    s_level, s_addr, s_grade, s_dist, s_enr, s_closed, s_other_year, id_agree,
    dist_mi, grade_jacc
  ) |>
  write_csv(here("02_identify_schools", "data_csv", "building_school_candidates.csv"), na = "")

## ===============================================
#' Pick schools ----
## ===============================================

best <- pick_best_candidates(pairs)

# Confidence after scoring alone, before the weaker rules below fill or replace
# matches; kept so the supplement can report unmatched after scoring vs after
# all steps
buildings |>
  select(bcs_id, year) |>
  left_join(select(best, bcs_id, confidence), by = join_by(bcs_id),
            relationship = "one-to-one") |>
  mutate(confidence_scored = coalesce(confidence, "none")) |>
  select(bcs_id, year, confidence_scored) |>
  write_csv(here("02_identify_schools", "data_csv", "scoring_stage_confidence.csv"))

# Strongest evidence first; each later rule only fills what is still empty
matches <- start_match_table(buildings, best) |>
  propagate_across_years(pairs, pool) |>
  match_by_elimination(pairs) |>
  match_by_other_year_hint(pairs) |>
  match_by_district_name(best, pairs) |>
  mutate(
    confidence = coalesce(confidence, "none"),
    match_status = if_else(is.na(ncessch), "unmatched", "matched")
  ) |>
  flag_main_building(bcs)

# Other schools on the campus are found for the school each building finally
# got (not for the first-scoring one), so they stay consistent with it
final_pairs <- final_school_pairs(matches, pairs)
campus <- find_campus_candidates(pairs, final_pairs)
matches <- add_campus_alternatives(matches, campus)

## ===============================================
#' Outputs ----
## ===============================================

output <- build_match_output(bcs, matches)
saveRDS(output, here("02_identify_schools", "data_rds", "building_school_match.rds"))
write_csv(output, here("02_identify_schools", "data_csv", "building_school_match.csv"), na = "")

unmatched_review <- build_unmatched_review(output, bcs, best)
write_csv(unmatched_review, here("02_identify_schools", "data_csv", "unmatched_review.csv"), na = "")

links <- build_grade_links(final_pairs, campus, output)
saveRDS(links, here("02_identify_schools", "data_rds", "building_school_links.rds"))
write_csv(links, here("02_identify_schools", "data_csv", "building_school_links.csv"), na = "")

## ===============================================
#' Validation ----
## ===============================================

# The Ambali file is another author's data and is not shared with the repository
# (see README), so this check is skipped when it is missing
AMBALI_PATH <- here("02_identify_schools", "from_Ambali_paper_2015.xlsx")
validation <- NULL
if (file.exists(AMBALI_PATH)) {
  validation <- validate_against_ambali(output, pool, AMBALI_PATH)
  validation |>
    mutate(truth = map_chr(truth, \(t) paste(t, collapse = ";"))) |>
    select(
      bcs_id, building_name, ncessch, beds_school_12, ccd_school_name,
      confidence, method, score, hit, exact, nces_agree, truth
    ) |>
    write_csv(here("02_identify_schools", "data_csv", "validation_ambali_2015.csv"), na = "")

  cat(
    "\nValidation vs Ambali (2015 buildings with a name+district counterpart:",
    nrow(validation), ")\n"
  )
  validation |>
    summarise(
      n = n(),
      agree = sum(exact),
      agree_incl_campus_alt = sum(hit),
      nces_agree = sum(nces_agree),
      pct = round(100 * mean(hit), 1),
      .by = confidence
    ) |>
    arrange(confidence) |>
    print()
  cat(
    "overall agree:", sum(validation$exact), "/", nrow(validation),
    "| incl. campus alternatives:", sum(validation$hit), "\n"
  )
} else {
  message("Ambali file not found: skipping the 2015 validation")
}

## ===============================================
#' Log ----
## ===============================================

log_add(
  STEP, "still unmatched, but district + building ID matched in another year",
  sum(!is.na(unmatched_review$hint_ncessch)), "all",
  paste(
    "not assigned (unreasonable or conflicting); see other_years_matched,",
    "hint_* in data_csv/unmatched_review.csv"
  )
)

for (y in YEARS) {
  in_year <- filter(output, year == y)
  universe <- in_year
  links_year <- filter(links, year == y)

  log_add(STEP, "buildings kept in step 03", nrow(in_year), y)
  log_add(STEP, "buildings in the matching universe", nrow(universe), y)
  for (confidence in c(
    "high", "medium", "low", "propagated", "elimination", "hint",
    "district_name"
  )) {
    log_add(
      STEP, paste("matched:", confidence, "confidence"),
      sum(universe$confidence %in% confidence), y
    )
  }
  log_add(STEP, "matched, total", sum(universe$match_status == "matched"), y)
  log_add(STEP, "unmatched, total", sum(universe$match_status == "unmatched"), y)
  log_add(
    STEP, "  unmatched: best score below 20",
    sum(universe$unmatched_reason %in% "below_threshold"), y
  )
  log_add(
    STEP, "  unmatched: no CCD school in the district",
    sum(universe$unmatched_reason %in% "no_candidates"), y
  )
  log_add(
    STEP, "matched buildings that are the main building of their school",
    sum(universe$main_building %in% TRUE), y
  )
  log_add(
    STEP, "matched buildings sharing a school with another building",
    sum(universe$n_buildings_same_school > 1, na.rm = TRUE), y
  )
  log_add(
    STEP, "matched buildings with campus alternatives (several schools at the address)",
    sum(!is.na(universe$ncessch_alt) & universe$match_status == "matched"), y
  )
  log_add(
    STEP, "grade-level links (building x school rows)", nrow(links_year), y
  )
  log_add(
    STEP, "links with a grade claimed by two schools of the same building",
    sum(links_year$grade_ambiguous), y
  )
  log_add(
    STEP, "buildings with 2+ schools at the address",
    n_distinct(links_year$bcs_id[links_year$n_schools_in_building > 1]), y
  )
  log_add(
    STEP, "CCD schools in the districts matched",
    n_distinct(pool$ncessch[
      pool$ccd_year == y &
        pool$leaid %in% matched_districts$ccd_leaid[matched_districts$year == y]
    ]),
    y
  )
  log_add(
    STEP, "CCD schools with at least one building",
    n_distinct(universe$ncessch[!is.na(universe$ncessch)]), y
  )
}

if (!is.null(validation)) {
  log_add(
    STEP, "validation: 2015 buildings with an Ambali counterpart",
    nrow(validation), "2015"
  )
  log_add(
    STEP, "validation: same BEDS school code as Ambali", sum(validation$exact),
    "2015", "his NCES IDs have errors, so BEDS is the check"
  )
  log_add(
    STEP, "validation: same school or a campus alternative", sum(validation$hit),
    "2015"
  )
}
log_render()
