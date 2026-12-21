#' Pull the CCD school directory for New York, school years 2005-06 to
#' 2020-21, from the Urban Institute Education Data Portal. Only the
#' variables that identify and locate a school are kept (IDs, names,
#' addresses, coordinates, total enrollment, a few matching aids).
#' Needs internet (about a minute); no scripts to run beforehand.
#' Output: data_rds/ccd_educationdata_nested.rds, one data frame per year,
#' and data_csv/ccd_educationdata_codebook.xlsx.
#' ================================================

## ===============================================
#' Setup ----
## ===============================================

library(dplyr)
library(purrr)
library(here)


source(here("02_identify_schools", "R", "helper_functions", "match_log.R"))
source(here("02_identify_schools", "R", "helper_functions", "ccd_pull.R"))
source(here("02_identify_schools", "R", "helper_functions", "ccd_codebook.R"))

for (folder in c("data", "data_rds", "data_csv")) {
  dir.create(here("02_identify_schools", folder), showWarnings = FALSE)
}
log_init(here("02_identify_schools"))

# The portal's `year` is the FALL year of the school year (2015 = 2015-16)
YEARS <- 2005:2020
FIPS <- 36
METADATA_URL <- paste0(
  "https://educationdata.urban.org/api/v1/api-endpoint-varlist/",
  "?endpoint_id=24"
)

# Variables kept, by group. Race / ethnicity, lunch and Title I are not
# pulled; the same call gets them later if needed.
VARIABLE_GROUPS <- list(
  "IDs" = c(
    "year", "ncessch", "ncessch_num", "school_id", "leaid", "state_leaid",
    "seasch"
  ),
  "Names" = c("school_name", "lea_name"),
  "Address (physical)" = c(
    "street_location", "city_location", "state_location", "zip_location"
  ),
  "Address (mailing)" = c(
    "street_mailing", "city_mailing", "state_mailing", "zip_mailing", "phone"
  ),
  "Geography" = c(
    "fips", "county_code", "latitude", "longitude", "cbsa", "csa",
    "urban_centric_locale", "congress_district_id",
    "state_leg_district_lower", "state_leg_district_upper"
  ),
  "Enrollment" = "enrollment",
  "Matching aids" = c(
    "school_status", "school_level", "school_type", "charter", "magnet",
    "lowest_grade_offered", "highest_grade_offered"
  )
)
keep <- unlist(VARIABLE_GROUPS, use.names = FALSE)
group_of <- setNames(rep(names(VARIABLE_GROUPS), lengths(VARIABLE_GROUPS)), keep)

# Coded categories keep their numeric code and get a `_label` column.
# Grade codes: -1 = Pre-K, 0 = K, 1-12, 13, 14 = adult education, 15 = ungraded
CODED <- c(
  "school_status", "school_level", "school_type", "charter", "magnet",
  "urban_centric_locale", "lowest_grade_offered", "highest_grade_offered"
)
SPECIAL_CODES <- c("-1", "-2", "-3")

## ===============================================
#' Imports ----
## ===============================================

# The portal's own variable metadata is the source of the codebook text
meta <- jsonlite::fromJSON(METADATA_URL)$results |>
  mutate(
    label = clean_portal_text(label),
    description = clean_portal_text(description)
  )
value_labels <- map(keep, portal_value_labels, meta = meta) |> list_rbind()

raw <- map(YEARS, \(y) {
  cat("pulling", y, "... ")
  pulled <- pull_ccd_year(y, FIPS)
  cat(nrow(pulled), "schools\n")
  pulled
}) |>
  set_names(YEARS)

## ===============================================
#' Clean ----
## ===============================================

cleaned <- map2(
  raw, YEARS,
  \(r, y) clean_ccd_year(r, y, keep, CODED, SPECIAL_CODES, value_labels)
)

ccd <- tibble(
  year = YEARS,
  school_year = sprintf("%d-%02d", YEARS, (YEARS + 1) %% 100),
  data = map(cleaned, "data")
)
recoded <- map(cleaned, "recoded") |> list_rbind()

stopifnot(
  all(map_lgl(ccd$data, \(d) !anyDuplicated(d$ncessch))),
  all(map_lgl(ccd$data, \(d) all(d$fips == FIPS, na.rm = TRUE)))
)

## ===============================================
#' Exports ----
## ===============================================

saveRDS(ccd, here("02_identify_schools", "data_rds", "ccd_educationdata_nested.rds"))
cat("\nsaved data_rds/ccd_educationdata_nested.rds\n")
ccd |>
  transmute(school_year, schools = map_int(data, nrow), variables = map_int(data, ncol)) |>
  print()

## ===============================================
#' Codebook ----
## ===============================================

all_years <- ccd |>
  mutate(data = map(data, \(d) select(d, -year))) |>
  tidyr::unnest(data)

variables <- bind_rows(
  codebook_variables(all_years, meta, keep, group_of, recoded),
  codebook_derived(all_years),
  codebook_label_columns(all_years, meta, CODED)
) |>
  mutate(
    year_note = if_else(
      variable == "year",
      "portal year = fall year of the school year (2015 = 2015-16)",
      NA_character_
    )
  )

years_tab <- codebook_years(ccd)
not_pulled <- meta |>
  filter(!variable %in% keep) |>
  select(variable, label, description, format, data_type)
recoded_tab <- if (nrow(recoded)) {
  recoded |>
    count(variable, code, name = "n_cells") |>
    arrange(variable, code)
} else {
  tibble(note = "no special codes found")
}

write_codebook_workbook(
  sheets = list(
    README = codebook_readme(years_tab, YEARS, FIPS),
    variables = variables,
    value_labels = value_labels,
    years = years_tab,
    recoded_codes = recoded_tab,
    not_pulled = not_pulled
  ),
  widths = list(
    README = c(18, 130),
    variables = c(26, 20, 34, 80, 16, 14, 10, 10, 11, 9, 14, 40, 40),
    value_labels = c(24, 8, 50),
    years = c(8, 12, 9, 14, 14, 14, 14, 12, 12, 10, 14, 14, 14),
    recoded_codes = c(28, 8, 10),
    not_pulled = c(28, 36, 90, 18, 12)
  ),
  path = here("02_identify_schools", "data_csv", "ccd_educationdata_codebook.xlsx")
)
cat("saved data_csv/ccd_educationdata_codebook.xlsx\n")

log_start("02 CCD pull")
for (i in seq_len(nrow(ccd))) {
  log_add(
    "02 CCD pull", "CCD schools (New York, all types)",
    nrow(ccd$data[[i]]), ccd$year[i],
    "Education Data Portal; years 2005-2020 = school years 2005-06 ... 2020-21"
  )
}
log_render()
