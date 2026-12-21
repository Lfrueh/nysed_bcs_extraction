#' Keep only the identifying variables of the BCS (2005, 2010, 2015) so the
#' buildings can be matched to CCD schools in the next scripts.
#' Run after 01_extract_pdfs/10_merge_sources.R and 12_load_2015.R.
#' Output: data_rds/bcs_ids.rds (+ data_csv/bcs_ids.csv), one row per
#' building-year (2005: 4,339; 2010: 4,377; 2015: 4,272).
#' ================================================

## ===============================================
#' Setup ----
## ===============================================

library(dplyr)
library(readr)
library(readxl)
library(here)

EXTRACT_DIR <- here("01_extract_pdfs")

source(here("02_identify_schools", "R", "helper_functions", "match_log.R"))

for (folder in c("data", "data_rds", "data_csv")) {
  dir.create(here("02_identify_schools", folder), showWarnings = FALSE)
}
log_init(here("02_identify_schools"))

## ===============================================
#' Imports ----
## ===============================================

# merged_wide.csv column -> name used here
ID_COLUMNS <- c(
  year = "year",
  file_name = "file_name",
  district_name = "identification.district_name",
  beds_district_code = "identification.beds_district_code",
  building_name = "identification.building_name",
  building_id = "identification.building_id",
  street = "identification.street",
  city = "identification.city",
  zip = "identification.zip",
  survey_date = "identification.survey_date",
  students_registered = "occupancy_and_use.students_registered",
  students_permanent = "occupancy_and_use.students_permanent",
  use_instructional = "occupancy_and_use.use_instructional",
  classroom_gsf = "occupancy_and_use.classroom_gsf",
  grades_housed = "occupancy_and_use.grades_housed",
  gsf = "identification.gsf"
)

bcs_wide <- read_csv(
  file.path(EXTRACT_DIR, "runs", "tables", "merged_wide.csv"),
  col_types = cols(.default = col_character()),
  na = "",
  col_select = all_of(unname(ID_COLUMNS))
)
# Rename by position, so first check the columns came back in ID_COLUMNS order
stopifnot(identical(names(bcs_wide), unname(ID_COLUMNS)))
names(bcs_wide) <- names(ID_COLUMNS)

# merged_wide.csv writes "(none ticked)" for a usable list cell with no box
# ticked. Here a blank grade list must stay NA, or the "no grades listed" and
# "only PreK / Other" exclusion rules stop seeing it
bcs_wide <- mutate(bcs_wide, across(everything(), \(x) na_if(x, "(none ticked)")))

# Which model (or the NYSED spreadsheet) each building's values came from
bcs_source <- read_csv(
  file.path(EXTRACT_DIR, "runs", "tables", "merged_long.csv"),
  col_types = cols(
    .default = col_skip(),
    year = col_character(),
    file_name = col_character(),
    path = col_character(),
    source = col_character()
  ),
  na = ""
) |>
  filter(path == "identification.building_name") |>
  select(year, file_name, source)

# The loader parsed the 2015 grades text; keep the original string too
grades_2015 <- read_csv(
  file.path(EXTRACT_DIR, "runs", "tables", "nysed_excel_2015_long.csv"),
  col_types = cols(
    .default = col_skip(),
    year = col_character(),
    file_name = col_character(),
    source_row = col_character(),
    path = col_character(),
    value_raw = col_character()
  ),
  na = ""
) |>
  filter(path == "occupancy_and_use.grades_housed") |>
  select(year, file_name, source_row, grades_housed_raw = value_raw)

# 2015 ID numbers are only in the spreadsheet; row number is the join key
# because the sheet has no unique building ID
ids_2015 <- read_excel(
  file.path(EXTRACT_DIR, "BCS_2015", "BCS_2015.xlsx"),
  sheet = "Data",
  col_types = "text"
) |>
  transmute(
    source_row = as.character(seq_len(n()) + 1),
    ent_id = ENT_ID,
    inst_id = INST_ID,
    vendor_id = VENDOR_ID,
    county_code = COUNTY_CODE,
    county_name = COUNTY_DESC,
    boces_code = BOCES_CODE
  )

## ===============================================
#' Combine ----
## ===============================================

bcs_ids <- bcs_wide |>
  left_join(
    bcs_source,
    by = join_by(year, file_name),
    relationship = "many-to-one"
  ) |>
  left_join(
    grades_2015,
    by = join_by(year, file_name),
    relationship = "many-to-one"
  ) |>
  mutate(
    grades_housed_raw = if_else(
      year == "2015", grades_housed_raw, grades_housed
    )
  ) |>
  left_join(
    ids_2015,
    by = join_by(source_row),
    relationship = "many-to-one"
  ) |>
  # 2005/2010 codes have 8 digits, the 2015 spreadsheet has 12
  mutate(
    beds_district_8 = substr(beds_district_code, 1, 8),
    across(
      c(students_registered, students_permanent, classroom_gsf, gsf),
      as.numeric
    )
  ) |>
  select(
    year, file_name, source_row, district_name, beds_district_code,
    beds_district_8, building_name, building_id, street, city, zip,
    survey_date, students_registered, students_permanent,
    use_instructional, classroom_gsf, grades_housed, grades_housed_raw,
    gsf, ent_id, inst_id, vendor_id, county_code, county_name, boces_code,
    source
  ) |>
  arrange(year, district_name, building_id)

stopifnot(!anyDuplicated(bcs_ids[c("year", "file_name")]))

## ===============================================
#' Exports ----
## ===============================================

saveRDS(bcs_ids, here("02_identify_schools", "data_rds", "bcs_ids.rds"))
write_csv(bcs_ids, here("02_identify_schools", "data_csv", "bcs_ids.csv"), na = "")

cat("bcs_ids:", nrow(bcs_ids), "rows x", ncol(bcs_ids), "columns\n")

bcs_ids |>
  summarise(
    buildings = n(),
    with_address = sum(!is.na(street)),
    with_zip = sum(!is.na(zip)),
    with_students = sum(!is.na(students_registered)),
    with_grades = sum(!is.na(grades_housed) & grades_housed != ""),
    with_gsf = sum(!is.na(gsf)),
    .by = year
  ) |>
  print()

log_start("01 BCS ID file")
for (y in c("2005", "2010", "2015")) {
  log_add(
    "01 BCS ID file", "BCS building records (all)",
    sum(bcs_ids$year == y), y,
    "2005/2010: PDF extraction, 2015: NYSED spreadsheet (4,272 submitted)"
  )
}
log_render()
