#' STEP 5 of the BCS cleaning: write data_dictionary.csv, one row per column
#' of the final table. Type and years available are read from the data; labels
#' and source items come from the item catalog (01) and from the table of
#' derived variables below.
#' Run after 04_checks.R (or any time after 03_link_schools.R).
#' Output: data_dictionary.csv (in this folder).
#' ================================================

## ===============================================
#' Setup ----
## ===============================================

library(dplyr)
library(readr)
library(stringr)
library(purrr)
library(tibble)
library(here)


## ===============================================
#' Imports ----
## ===============================================

bld <- readRDS(here("03_clean_data", "data_rds", "bcs_building_year.rds"))
catalog <- read_csv(here("03_clean_data", "data_csv", "var_catalog.csv"),
                    col_types = cols(.default = col_character()),
                    progress = FALSE)

## ===============================================
#' Hand-written entries (derived and linked columns) ----
## ===============================================

# Everything that is not a straight survey item. Suffix families
# (_flag, _unknown, ...) are handled by rules further down.
derived <- tribble(
  ~variable, ~label, ~source_items, ~notes,
  "bcs_id", "Building-year key (year|file_name)", "year, file_name", "Same key as 02_identify_schools",
  "year", "Survey year", "", "2005, 2010, 2015",
  "file_name", "PDF file name (2015: carries the spreadsheet row number)", "", "",
  "data_source", "Where the values come from", "", "pdf_extraction (2005, 2010) or nysed_excel (2015)",
  "n_cells_flagged", "Cells set to NA because of a flag", "", "Counted before the recode",
  "n_cells_from_sonnet", "Cells taken from the Sonnet re-read", "", "",
  "grades_housed_raw", "Grades housed, text as extracted", "occupancy_and_use.grades_housed", "Used to rescue flagged 2015 grade lists",
  "grades_list", "Grades housed as a list of grade codes", "occupancy_and_use.grades_housed", "PreK = -1, K = 0; list column (text in the CSV); 2005 grade 3 added when 2 and 4 are ticked",
  "grade_min", "Lowest grade housed", "occupancy_and_use.grades_housed", "PreK = -1, K = 0",
  "grade_max", "Highest grade housed", "occupancy_and_use.grades_housed", "2005 K-3 schools may look one grade short (grade 3 box rarely read)",
  "grade_ungraded", "Ungraded / Other listed", "occupancy_and_use.grades_housed", "",
  "grade_source", "Where the grade range came from", "occupancy_and_use.grades_housed", "checkbox, or raw_text when the checkbox value was flagged",
  "grade_level", "School level from the grade range", "occupancy_and_use.grades_housed", "Applied in order: elementary (max <= 6), middle (min >= 5, max <= 9), high (min >= 9), K-8 (min <= 1, max 8), K-12 (min <= 1, max 12), 7-12 (min 6-7, max 12), other",
  "cooling_central", "Central cooling system present and rated", "hvac.cooling.present, hvac.cooling.condition", "FALSE when present is N; NA when present but not rated",
  "cooling_window_units_text", "Cooling comment mentions window units", "hvac.cooling.comments", "Text-derived: TRUE if comment contains 'window', FALSE if a comment exists without it, NA if no comment",
  "iaq_mold_where_any", "Any mold location listed", "indoor_air_quality.mold_where", "Derived helper for mold_any; blank list = FALSE",
  "mold_any", "Mold (visible or odors) reported, any location", "see mold_any_basis", "Y if any item asked that year is Y, N if some item has a valid answer and none is Y, NA if no item has a valid answer (X, U and flagged items are ignored). NOT strictly comparable across years: 2005 asks four location items, 2010 two (mold location list, moldy odors; the stains item is excluded, but the list is only filled when stains is ticked), 2015 one",
  "water_leak_any", "Roof or plumbing leak or condensation, classrooms or other spaces", "iaq_class_/other_ roof_leaks, plumbing_leaks, condensation", "Same six items every year: the comparable moisture set.",
  "mold_damage_odor_any", "Visible stains, mold, water damage or moldy odors reported", "see mold_damage_odor_any_basis", "Best cross-year match to the 2010 stains/mold/water-damage question. 2005: 4 mold + 2 water-damage items (no odor question); 2010: stains item, mold-location list, moldy odors; 2015: mold visible-or-odors + 2 water-damage items (odors cannot be split out). Same any-Y rule as the other composites. Unanswered items count as not-yes (2005 can leave items blank; the 2015 spreadsheet reads an unticked box as N), see README",
  "water_damage_any", "Water damage reported", "see water_damage_any_basis", "2005 and 2015 class + other water damage; 2010 stains_mold_water_damage only. Not strictly comparable",
  "intake_hazard", "Air intake near bus, garbage or trucks", "see intake_hazard_basis", "2005/2010 any of three items; 2015 the single fresh-air-intake location item. Not strictly comparable",
  "classroom_gsf_per_student", "Classroom square feet per registered student (main measure)", "classroom_gsf, students_registered", "NA when either is 0 or missing",
  "gsf_per_student", "Whole-building gross square feet per registered student (secondary)", "gsf, students_registered", "NA when either is 0 or missing",
  "building_age", "Survey year minus year built", "year, year_built", "",
  "iaq_moisture_signs_n", "Number of other moisture signs reported (0 to 3)", "water_leak_any, mold_damage_odor_any, foundation_water_penetration", "Counts the signs that are TRUE; a sign that is NA counts as 0",
  "iaq_ventilation_signs_n", "Number of ventilation problem signs reported (0 to 5)", "iaq_dampers_working, iaq_outside_air_adequate, iaq_intakes_unblocked, iaq_duct_debris, iaq_intake_debris", "Counts dampers not working, outside air inadequate, intakes blocked, duct debris and intake debris that are TRUE; a sign that is NA counts as 0",
  "iaq_ventilation_rating_derived", "Ventilation rating with Fair downgraded to Poor", "iaq_ventilation_rating, iaq_ventilation_signs_n", "G / F / P; Fair becomes Poor when two or more ventilation signs are reported. The original rating stays in iaq_ventilation_rating. The filter rating is not downgraded",
  "heating_summary", "Heating system level, lowest of heat generation and fuel", "hvac_heat_generation_condition_derived, hvac_heating_fuel_condition_derived", "Numeric 1 to 4 = N, U, S, E (derived conditions: E/S with <= 3 years of life counted as U); NA if neither was rated",
  "cooling_summary", "Cooling system level", "hvac_cooling_present, hvac_cooling_condition_derived", "0 = no central cooling, then 1 to 4 = N, U, S, E (E/S with <= 3 years of life counted as U); NA if present but not rated",
  "shared_summary", "Shared heating and cooling systems level, lowest of piped distribution, ducted distribution, air handling and controls", "hvac_piped_distribution, hvac_ducted_distribution, hvac_air_handling, hvac_controls (derived conditions)", "Numeric 1 to 4 = N, U, S, E (E/S with <= 5 years of life counted as U); the form says these systems serve both heating and cooling, so they are kept apart from the other two summaries",
  "heating_poor", "Flag: heating level is U or N", "heating_summary", "0/1; NA when the summary is NA",
  "cooling_none_or_poor", "Flag: no central cooling, or cooling unit rated N or U", "cooling_summary", "0/1; NA when the summary is NA. No cooling counts as the lowest level",
  "hvac_shared_poor", "Flag: shared systems level is U or N", "shared_summary", "0/1; NA when the summary is NA. Flags about 60% of building-years because it takes the lowest of four systems",
  "moisture_poor", "Flag: moisture rating Poor, after Fair with 2+ other signs is downgraded", "iaq_moisture_rating_derived", "0/1; NA when the rating is NA. Fair is not treated as a problem",
  "ventilation_poor_adj", "Flag: ventilation rating Poor, after Fair with 2+ signs is downgraded", "iaq_ventilation_rating_derived", "0/1; NA when the rating is NA",
  "leaks_any", "Flag: roof or plumbing leak or condensation reported", "water_leak_any", "0/1 version of water_leak_any. Unanswered items count as not-yes (2005 can leave items blank; the 2015 spreadsheet reads an unticked box as N), see README",
  "leaks_classroom", "Flag: leak or condensation reported in classrooms", "iaq_class_roof_leaks, iaq_class_plumbing_leaks, iaq_class_condensation", "0/1; yes if any of the three is yes; NA if none was answered. Overlaps leaks_other",
  "leaks_other", "Flag: leak or condensation reported in other spaces", "iaq_other_roof_leaks, iaq_other_plumbing_leaks, iaq_other_condensation", "0/1; yes if any of the three is yes; NA if none was answered. Overlaps leaks_classroom",
  "leaks_roof_active", "Flag: roof section reports water penetration / active leaks", "roof.roofing_concerns.water_penetration_active_leaks", "0/1. Higher in 2005 than later, as are all roof concern items in 2005",
  "leaks_foundation", "Flag: foundation water penetration reported", "moisture_envelope.foundation.water_penetration", "0/1 version of foundation_water_penetration",
  "water_intrusion_any", "Flag: any active water intrusion (classroom leaks, other-space leaks, active roof leaks or foundation water)", "leaks_classroom, leaks_other, leaks_roof_active, leaks_foundation", "0/1; yes if any is yes, no if at least one was answered and none is yes, NA if none answered. Same four items asked in all three surveys. Mold, stains, damage and odors are not included. Unanswered items count as not-yes (2005 can leave items blank; the 2015 spreadsheet reads an unticked box as N), see README",
  "count_ventilation_faults", "Number of ventilation faults reported (0 to 4)", "iaq_dampers_working, iaq_intakes_unblocked, iaq_duct_debris, iaq_intake_debris", "Counts dampers not working, intakes blocked, duct debris and intake debris that are TRUE. Outside air inadequate is left out (missing for 36% of 2005). A fault that is NA counts as not reported; NA when fewer than 3 of the 4 were answered, so 2005 counts are slightly low. Same questions in all surveys",
  "mold_water_damage", "Flag: visible mold or water damage reported", "2005: 4 mold-location items + water damage (classrooms, other areas); 2010: combined stains / mold / water damage question; 2015: mold-or-odors item + water damage (classrooms, other areas)", "0/1; yes if any item asked that year is yes; NA if none answered. Evidence of moisture damage, not active intrusion. Level differs by survey because the number of items does (6, 1, 3): 32.5% / 18.3% / 28.2%. 2010 mold cannot be separated from damage; 2015 includes odors; 2005 has no odor question",
  "mold_water_damage_matched", "Flag: mold or water damage, matched to the 2010 level", "same items as mold_water_damage", "0/1; 2005 and 2015: two or more of the items are yes; 2010: the combined question as asked. Prevalence 17.9% / 18.3% / 15.8%. The match by prevalence is an assumption (the 2010 single question behaves like a threshold on how much damage a building has)",
  "intake_hazard_bus_truck", "Flag: air intake near a bus loading area or truck delivery areas (variant of intake_hazard_any without garbage)", "iaq_intake_near_bus, iaq_intake_near_trucks (2005, 2010); iaq_fresh_air_intake_location_2015 (2015)", "0/1; 2005 and 2010 yes if either item is yes; 2015 the single intake-location item. The garbage item is answered No on every 2010 form, so it is left out. Not strictly comparable across years: two items in 2005 and 2010, one different item in 2015",
  "count_water_intrusion", "Number of water intrusion issues reported (0 to 4)", "leaks_classroom, leaks_other, leaks_roof_active, leaks_foundation", "Counts the yes answers among the four; an unanswered item counts as not reported; NA only when none of the four was answered. The flags overlap, so a count of 2 does not mean two separate leaks",
  "intake_hazard_any", "Flag: air intake near a bus lane, garbage or trucks", "intake_hazard", "0/1 version of intake_hazard; not strictly comparable across years. Unanswered items count as not-yes (2005 can leave items blank; the 2015 spreadsheet reads an unticked box as N), see README",
  "iaq_moisture_rating_derived", "Moisture rating with Fair downgraded to Poor", "iaq_moisture_rating, iaq_moisture_signs_n", "G / F / P; Fair becomes Poor when two or more other moisture signs are reported. The original rating stays in iaq_moisture_rating",
  "match_status", "Link to the NCES school", "02_identify_schools", "matched or unmatched; BOCES and non-school buildings were dropped in 02 and are not in this table (see checks_dropped_buildings.csv)",
  "unmatched_reason", "Why an in-universe building has no school", "02_identify_schools", "",
  "ncessch", "NCES school ID", "02_identify_schools", "Text, 12 digits",
  "ncessch_alt", "Other NCES schools on the same campus", "02_identify_schools", "",
  "beds_school_12", "BEDS school code (12 digits)", "02_identify_schools", "From the CCD match only; NA for unmatched buildings",
  "ccd_school_name", "Matched CCD school name", "02_identify_schools", "",
  "ccd_year", "CCD year used for the match", "02_identify_schools", "",
  "match_confidence", "Match confidence", "02_identify_schools", "high / medium / low",
  "match_method", "Matching rule that assigned the school", "02_identify_schools", "",
  "match_score", "Match score", "02_identify_schools", "",
  "match_margin", "Score margin over the next candidate", "02_identify_schools", "",
  "n_cand", "Candidate schools considered", "02_identify_schools", "",
  "id_agree", "ID-based agreement", "02_identify_schools", "",
  "dist_mi", "Distance to matched school (miles)", "02_identify_schools", "",
  "grade_jacc", "Grade overlap with matched school (Jaccard)", "02_identify_schools", "",
  "n_buildings_same_school", "Buildings mapped to the same school", "02_identify_schools", "",
  "main_building", "Main building of the school", "02_identify_schools", "",
  "beds_district_12", "BEDS district code (12 digits)", "beds_district_code", "8-digit codes get 0000 appended, as in 02 step 03",
  "street", "Street address (from 02)", "02_identify_schools", "",
  "city", "City (from 02)", "02_identify_schools", "",
  "zip5", "ZIP code (from 02)", "02_identify_schools", ""
)

## ===============================================
#' Build the dictionary ----
## ===============================================

# Type and years available, read from the data ----
describe_col <- function(variable) {
  x <- bld[[variable]]
  type <- case_when(
    is.ordered(x) ~ paste0("ordered factor (", paste(levels(x), collapse = " < "), ")"),
    is.factor(x) ~ paste0("factor (", paste(levels(x), collapse = ", "), ")"),
    is.list(x) ~ "list",
    inherits(x, "Date") ~ "date",
    is.logical(x) ~ "logical",
    is.numeric(x) ~ "numeric",
    .default = "text"
  )
  has_value <- !is.na(x) & (if (is.character(x)) x != "" else TRUE)
  years <- sort(unique(bld$year[has_value]))
  tibble(variable, type,
         years_available = paste(years, collapse = "; "))
}

dictionary <- map(names(bld), describe_col) |>
  list_rbind()

# Labels, sources and notes ----
# Item columns: label from the path ("hvac.cooling.condition" becomes
# "hvac > cooling > condition"); suffix families explain themselves
kind_note <- c(
  yn = "Y = TRUE, N = FALSE; X (n/a) and U (unknown) = NA; flagged cells = NA",
  checkbox = "Y = TRUE, N = FALSE",
  cond = "Ordered E > S > U > N; NF and critical failure = N; X = NA; flagged cells = NA",
  gfp = "Ordered G > F > P; U and X = NA",
  overall = "Ordered E > S > U > F; values off the scale = NA",
  ownership = "Codes kept as printed: A-D (2005, 2015) and LSD_DIST, LSD_NDE, PART (2010); not harmonized. Other values = NA",
  number = "Numeric; 0 kept; flagged or unparseable = NA",
  comment = "Raw text, not parsed",
  text = "Raw text",
  list_text = "Semicolon-joined options as extracted; see the dummy columns",
  checkbox_list = "Semicolon-joined options as extracted"
)

items <- catalog |>
  transmute(
    variable = var,
    label = str_replace_all(path, c("\\." = " > ", "_" = " ")),
    source_items = path,
    notes = unname(kind_note[kind]),
    question_differs = question_differs == "TRUE"
  ) |>
  mutate(notes = if_else(
    question_differs,
    paste0(notes, ". 2015-only item that replaces several older questions; not comparable"),
    notes
  )) |>
  select(-question_differs)

# Suffix families built from an item column
base_of <- \(v, suffix) str_remove(v, paste0(suffix, "$"))
label_of <- \(v) items$label[match(v, items$variable)]
source_of <- \(v) items$source_items[match(v, items$variable)]

suffix_rows <- tibble(variable = names(bld)) |>
  mutate(
    family = case_when(
      str_detect(variable, "_flag$") ~ "flag",
      str_detect(variable, "_unknown$") ~ "unknown",
      str_detect(variable, "_critical$") ~ "critical",
      str_detect(variable, "_present_derived$") ~ "derived",
      str_detect(variable, "_condition_derived$") ~ "cond_derived",
      str_detect(variable, "_implausible$") ~ "implausible",
      str_detect(variable, "_years_since_replaced$") ~ "since",
      str_detect(variable, "^heat_") ~ "heat",
      str_detect(variable, "^tech_") ~ "tech",
      str_detect(variable, "^carpet_loc_") ~ "carpet_loc",
      str_detect(variable, "^(mold_any|mold_damage_odor_any|water_leak_any|water_damage_any|intake_hazard)_(basis|n_missing)$") ~ "composite_part",
      .default = NA_character_
    )
  ) |>
  filter(!is.na(family)) |>
  mutate(
    base = case_when(
      family == "flag" ~ base_of(variable, "_flag"),
      family == "unknown" ~ base_of(variable, "_unknown"),
      family == "critical" ~ base_of(variable, "_critical"),
      family == "derived" ~ base_of(variable, "_derived"),
      family == "cond_derived" ~ base_of(variable, "_derived"),
      family == "implausible" ~ base_of(variable, "_implausible"),
      family == "since" ~ paste0(base_of(variable, "_years_since_replaced"),
                                 "_year_last_replaced"),
      .default = NA_character_
    ),
    label = case_when(
      family == "flag" ~ paste("Flag reason (cell set to NA):", label_of(base)),
      family == "unknown" ~ paste("Answered U (unable to determine):", label_of(base)),
      family == "critical" ~ paste("Critical failure (CF), counted as N:", label_of(base)),
      family == "derived" ~ paste("Present was derived from the condition rating:", label_of(base)),
      family == "cond_derived" ~ paste0(
        "Condition, E / S downgraded to U when remaining life <= ",
        if_else(str_detect(base, "^hvac_(heat_generation|heating_fuel|cooling)_condition$"), "3", "5"),
        " years: ", label_of(base)
      ),
      family == "implausible" ~ paste("Year implausible (set to NA):", label_of(base)),
      family == "since" ~ paste("Survey year minus", label_of(base)),
      family == "heat" ~ paste("Heat source includes:", str_remove(variable, "^heat_")),
      family == "tech" ~ paste("Ventilation technology includes:", str_remove(variable, "^tech_")),
      family == "carpet_loc" ~ paste("Carpet location includes:", str_remove(variable, "^carpet_loc_")),
      family == "composite_part" & str_detect(variable, "_basis$") ~ "Items used for the composite in that year",
      family == "composite_part" ~ "Number of those items that were NA"
    ),
    source_items = case_when(
      family == "heat" ~ "hvac.heat_generation.source",
      family == "tech" ~ "hvac.technology",
      family == "carpet_loc" ~ "interior_floors.carpet.location",
      family == "composite_part" ~ "see composite",
      .default = source_of(base)
    ),
    notes = case_when(
      family == "flag" ~ "conflict (Haiku vs Sonnet), blank_yn, off_list, key_missing or unparseable",
      family == "cond_derived" ~ "Original rating kept in the plain condition column; N and U unchanged; NA life = no change",
      family == "derived" ~ "TRUE for 2005 rows where present was filled from the condition (X = N, else Y)",
      family %in% c("heat", "tech", "carpet_loc") ~ "NA when the list is blank or the option is not on that year's form",
      .default = ""
    )
  ) |>
  select(variable, label, source_items, notes)

dictionary <- dictionary |>
  left_join(
    bind_rows(derived, suffix_rows, items) |>
      distinct(variable, .keep_all = TRUE),
    by = join_by(variable)
  ) |>
  mutate(
    label = coalesce(label, str_replace_all(variable, "_", " ")),
    # the 2005 roof rating is a known data problem; keep it next to the item
    notes = if_else(
      variable == "roof_condition",
      paste0(notes, ". CAUTION 2005: about 80% E (vs 10% in 2010/2015); the PDFs themselves print E (Haiku, Sonnet and the hand extraction agree), so re-extracting cannot fix it; probably the form default. Kept as extracted; treat as unreliable, see README"),
      notes
    )
  ) |>
  select(variable, label, type, years_available, source_items, notes)

## ===============================================
#' Exports ----
## ===============================================

stopifnot(nrow(dictionary) == ncol(bld), !anyNA(dictionary$label))
write_csv(dictionary, here("03_clean_data", "data_dictionary.csv"), na = "")
cli::cli_alert_success("{nrow(dictionary)} variables described.")
