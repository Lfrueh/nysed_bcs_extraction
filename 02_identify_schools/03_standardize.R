#' STEP 1 of the BCS-to-CCD matching: drop BCS records that cannot be matched
#' to a school (all BCS exclusions are decided here: non-school buildings and
#' BOCES), then standardize names, addresses, ZIPs and grades on both sides
#' so they can be compared. Standardizers live in R/helper_functions/ and can
#' be extended; rerun this script after changing them.
#' Run after 01_bcs_ids.R and 02_pull_ccd_educationdata.R.
#' Output: data_rds/bcs_std.rds, data_rds/ccd_std.rds, data_rds/bcs_dropped.rds
#' ================================================

## ===============================================
#' Setup ----
## ===============================================

library(dplyr)
library(purrr)
library(readr)
library(stringr)
library(here)

for (file in c(
  "match_log", "std_text", "std_names", "std_address", "std_grades",
  "bcs_exclusion", "ccd_standardize"
)) {
  source(here("02_identify_schools", "R", "helper_functions", paste0(file, ".R")))
}

for (folder in c("data", "data_rds", "data_csv")) {
  dir.create(here("02_identify_schools", folder), showWarnings = FALSE)
}
log_init(here("02_identify_schools"))
STEP <- "03 Standardize"
log_start(STEP)

## ===============================================
#' Imports ----
## ===============================================

bcs_ids <- readRDS(here("02_identify_schools", "data_rds", "bcs_ids.rds"))
ccd <- readRDS(here("02_identify_schools", "data_rds", "ccd_educationdata_nested.rds"))

## ===============================================
#' BCS: exclusion rules ----
## ===============================================

# Applied before any matching so no effort goes into buildings that cannot
# be a school. Dropped rows are saved for audit with their reason.
bcs_ids <- bcs_ids |>
  mutate(drop_reason = classify_bcs_exclusion(pick(everything())))

drop_reasons <- c(
  "only PreK / Other / Ungraded grades",
  "not instructional, 0 permanent students",
  "not instructional, permanent students missing and no classroom sq ft",
  "0 or missing permanent students and no grades listed",
  "BOCES district",
  "exact repeat of another form row"
)
drop_labels <- c(
  "dropped: only PreK / Other / Ungraded grades listed (first filter)",
  "dropped: not instructional and 0 permanent students",
  "dropped: not instructional, permanent students missing, no classroom sq ft",
  "dropped: 0 or missing permanent students and no grades listed",
  "dropped: BOCES district (regional shared-service agency)",
  "dropped: exact repeat of another 2015 form row"
)
drop_notes <- c(
  "user rule, applied before the others",
  "user rule; see data_csv/bcs_dropped.csv",
  "",
  "second rule",
  "students are enrolled in and counted by their component districts; judged from the district name",
  "same form submitted twice with identical answers; first row kept"
)

log_add_years(STEP, "BCS building records in", sum_by_year(bcs_ids$year, TRUE))
for (i in seq_along(drop_reasons)) {
  log_add_years(
    STEP, drop_labels[i],
    sum_by_year(bcs_ids$year, bcs_ids$drop_reason %in% drop_reasons[i]),
    drop_notes[i]
  )
}
log_add_years(
  STEP, "dropped, total",
  sum_by_year(bcs_ids$year, !is.na(bcs_ids$drop_reason))
)
log_add_years(
  STEP,
  "kept although not marked instructional (permanent students > 0, or missing with classroom sq ft)",
  sum_by_year(
    bcs_ids$year,
    is.na(bcs_ids$drop_reason) & !(bcs_ids$use_instructional %in% "Y")
  ),
  "left to the name / enrollment rules in step 3"
)

bcs_dropped <- filter(bcs_ids, !is.na(drop_reason))
saveRDS(bcs_dropped, here("02_identify_schools", "data_rds", "bcs_dropped.rds"))
write_csv(bcs_dropped, here("02_identify_schools", "data_csv", "bcs_dropped.csv"), na = "")

bcs <- bcs_ids |>
  filter(is.na(drop_reason)) |>
  select(-drop_reason)
# Every record that is kept is in the matching universe
log_add_years(
  STEP, "BCS building records kept (the matching universe)",
  sum_by_year(bcs$year, TRUE)
)

## ===============================================
#' BCS: standardize ----
## ===============================================

# Charters are not in the BCS; BOCES buildings were dropped above
bcs <- bcs |>
  mutate(
    bcs_id = paste(year, file_name, sep = "|"),
    # 2005/2010 codes have 8 digits; the 12-digit form adds "0000"
    beds_district_12 = case_when(
      nchar(beds_district_code) == 12 ~ beds_district_code,
      !is.na(beds_district_code) ~ paste0(beds_district_code, "0000"),
      .default = NA_character_
    )
  ) |>
  bind_cols(
    std_district_name(bcs$district_name),
    std_school_name(bcs$building_name),
    std_street(bcs$street),
    parse_grades(bcs$grades_housed, bcs$year)
  ) |>
  mutate(
    name_nonschool = coalesce(name_nonschool, FALSE),
    name_generic = coalesce(name_generic, TRUE),
    zip5 = std_zip5(zip),
    no_students = !is.na(students_registered) & students_registered == 0
  )

saveRDS(bcs, here("02_identify_schools", "data_rds", "bcs_std.rds"))
cat("bcs_std:", nrow(bcs), "rows x", ncol(bcs), "columns\n")

bcs |>
  summarise(
    buildings = n(),
    vague_address = sum(street_vague),
    no_zip = sum(is.na(zip5)),
    generic_name = sum(name_generic),
    nonschool_name = sum(name_nonschool),
    no_students = sum(no_students),
    with_grades = sum(!is.na(grade_set)),
    grade3_imputed = sum(grade3_imputed),
    .by = year
  ) |>
  print()

## ===============================================
#' CCD: standardize ----
## ===============================================

ccd <- ccd |>
  mutate(data = map2(data, year, standardize_ccd_year))

saveRDS(ccd, here("02_identify_schools", "data_rds", "ccd_std.rds"))

cat("\nccd_std:\n")
ccd |>
  transmute(
    year,
    schools = map_int(data, nrow),
    in_universe = map_int(data, \(d) sum(d$in_universe)),
    boces = map_int(data, \(d) sum(d$exclude_reason %in% "boces")),
    charter = map_int(data, \(d) sum(d$exclude_reason %in% "charter")),
    special_ed_kept_in = map_int(data, \(d) sum(d$is_special_ed)),
    with_grades = map_int(data, \(d) sum(!is.na(d$grade_set))),
    vague_address = map_int(data, \(d) sum(d$street_vague))
  ) |>
  print()

## ===============================================
#' Log ----
## ===============================================

universe <- bcs
log_add_years(
  STEP, "in universe: vague address (no house number or PO box)",
  sum_by_year(universe$year, universe$street_vague)
)
log_add_years(
  STEP, "in universe: generic name (Main Building ...)",
  sum_by_year(universe$year, universe$name_generic)
)
log_add_years(
  STEP, "in universe: 2005 grade 3 imputed",
  sum_by_year(universe$year, universe$grade3_imputed)
)
log_add_years(
  STEP, "in universe: grades known",
  sum_by_year(universe$year, !is.na(universe$grade_set))
)

ccd_counts <- list(
  "CCD schools" = \(d) nrow(d),
  "CCD excluded: BOCES" = \(d) sum(d$exclude_reason %in% "boces"),
  "CCD excluded: charter" = \(d) sum(d$exclude_reason %in% "charter"),
  "CCD in the matching universe" = \(d) sum(d$in_universe),
  "CCD in universe: special education (kept in)" =
    \(d) sum(d$in_universe & d$is_special_ed)
)
for (i in seq_len(nrow(ccd))) {
  for (metric in names(ccd_counts)) {
    log_add(
      STEP, metric, ccd_counts[[metric]](ccd$data[[i]]), ccd$year[i]
    )
  }
}
log_render()
