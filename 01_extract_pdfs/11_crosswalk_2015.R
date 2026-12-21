#' Crosswalk: which column(s) of the NYSED 2015 spreadsheet
#' (BCS_2015/BCS_2015.xlsx, sheet "Data") hold the same information as each field
#' of the extraction schema. Free: reads column names only.
#' Needs schema/field_list.csv (01_make_schema.R). Run: Rscript 11_crosswalk_2015.R
#' ================================================

#' Writes config/crosswalk_2015.csv (one row per schema field, plus the
#' 2015-only variables) and config/columns_2015_unmapped.csv (2015 columns that
#' no field uses). The `rule` is a regular expression matched against the 2015
#' column names, so a mapping can be changed by editing the rule below and
#' re-running. 12_load_2015.R reads the result.
#'
#' Decision (user): the two 2015 questions that merge older questions are kept
#' as their OWN variables, flagged as different
#' (indoor_air_quality.mold_visible_or_odors_2015,
#' indoor_air_quality.fresh_air_intake_location_2015); the fields they would
#' have filled (stains_mold_water_damage, intake_near_*) stay empty for 2015.
#' Everything else maps 1:1.
#'
#' `match`:
#'   one       a single 2015 column
#'   list      one column per checkbox option (non-empty = ticked)
#'   combined  the 2015 form merges several 2010/2005 questions into one
#'   none      the 2015 form has no such question

## ===============================================
#' Setup ----
## ===============================================

# Libraries ----
suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(readr)
  library(purrr)
  library(here)
})

# Paths and inputs ----
source(here("01_extract_pdfs", "R", "helper_functions", "csv_io.R"))
cols <- here("01_extract_pdfs", "BCS_2015", "BCS_2015.xlsx") |>
  read_excel(sheet = "Data", n_max = 0) |>
  names()
fl <- read_csv_chr(here("01_extract_pdfs", "schema", "field_list.csv"))

## ===============================================
#' Mapping rules ----
## ===============================================

# path -> list(rule, match, note)
RULES <- list()
add <- function(path, rule, match = "one", note = "") {
  RULES[[path]] <<- list(rule = rule, match = match, note = note)
}

# A building-system block that has: present (header column), condition, year,
# remaining life, cost, comments
block <- function(prefix, head, cond, yr, life, cost, comm, present = TRUE) {
  if (present) {
    add(
      paste0(prefix, ".present"), head,
      note = "2015 header column = 'does the facility have ...?' (check coding)"
    )
  }
  add(paste0(prefix, ".condition"), cond)
  add(paste0(prefix, ".year_last_replaced"), yr)
  add(paste0(prefix, ".remaining_life_years"), life)
  add(paste0(prefix, ".replacement_cost"), cost)
  add(paste0(prefix, ".comments"), comm)
}

# Identification, occupancy, classrooms ----
add("identification.district_name", "^ENTITY_NAME$")
add("identification.beds_district_code", "^BEDS_CODE$")
add("identification.building_name", "^3 School District Building Name$")
add("identification.building_id", "^4 School District Facility Control Number$")
add("identification.survey_date", "^5 Inspection Date$")
add("identification.street", "^6 Building 911 Address$")
add("identification.city", "^7 City$")
add("identification.zip", "^8 Zip Code$")
add("identification.year_built", "^11 Building original year$")
add("identification.gsf", "^12 Building gross square footage$")
add("identification.floors", "^13 Building number of floors$")
add(
  "identification.ownership", "^15 Building Ownership$",
  note = "check coding (words vs letters)"
)
add(
  "occupancy_and_use.use_instructional",
  "^16 Building current use: Used for student instructional",
  "list", "option text = ticked, empty = not ticked"
)
add(
  "occupancy_and_use.use_district_admin",
  "^16 Building current use: Used for district administration",
  "list"
)
add(
  "occupancy_and_use.use_other_district",
  "^16 Building current use: Used for other district purposes",
  "list"
)
add(
  "occupancy_and_use.use_other_org",
  "^16 Building current use: Used by other organization",
  "list"
)
add("occupancy_and_use.use_other_district_desc", "^16a Describe Building Use")
add("occupancy_and_use.custodians_full_time", "^14 Custodians: Full Time")
add("occupancy_and_use.custodians_part_time", "^14 Custodians: Part Time")
add("occupancy_and_use.students_registered", "^17 Count +Students Registered")
add("occupancy_and_use.students_permanent", "^18 Registered Students: Permanent")
add("occupancy_and_use.students_temporary", "^18 Registered Students: Temporary")
add(
  "occupancy_and_use.students_noninstructional",
  "^18 Registered Students: Non Instructional"
)
add(
  "occupancy_and_use.noninstructional_spaces_used",
  "^18c\\.1 Count +Answers Greater than Zero:",
  "list", "also has a 'None' column"
)
add(
  "occupancy_and_use.noninstructional_other_desc",
  "^18c\\.1a Describe other"
)
add("occupancy_and_use.noninstructional_spaces_comments", "^$", "none")
add(
  "occupancy_and_use.grades_housed", "^19 Count Grades Housed$", "one",
  paste0(
    "a text string such as 'K-5', '9-12', 'N/A', 'None': ",
    "needs parsing into the grade list"
  )
)
add("occupancy_and_use.closure_days", "^20 Count Instructional Days$")
add("occupancy_and_use.summer_instruction", "^21 Building summer usage$")
add("occupancy_and_use.renovations_past_12mo", "^22 Building Renovations")
add(
  "occupancy_and_use.classroom_count",
  "^24 Program Spaces instructional classrooms number"
)
add(
  "occupancy_and_use.classroom_gsf",
  "^25 Program Spaces instruct classrooms total gross sq"
)

# Reviewer ----
add("architect_engineer.firm_name", "^31 A/E Firm Name$")
add(
  "architect_engineer.firm_address", "^32 A/E firm address$",
  note = "one line, like the 2010 form"
)
for (k in c("firm_street", "firm_city", "firm_state", "firm_zip")) {
  add(paste0("architect_engineer.", k), "^$", "none", "2005 form only")
}
add("architect_engineer.phone", "^33 A/E Firm Phone")
add("architect_engineer.email", "^34 A/E Firm E-mail")
add("architect_engineer.ae_name", "^35 A/E Name$")
add("architect_engineer.ae_license", "^36 A/E License")

# Ratings ----
add("ratings.overall_rating", "^29 Overall Building Rating$")
add(
  "ratings.hs_committee_consulted",
  "^30 Overall Building Rating established"
)
add("ratings.space_adequacy", "^27 Space Adequacy rating$")
add("ratings.space_adequacy_comments", "^Space Adequacy Comments$")
add("ratings.capital_expenses_est", "^28 Overall Building Estimated Capital")

# Indoor air quality ----
for (k in c(
  "mold_classrooms", "mold_common_areas", "mold_grilles", "mold_other",
  "mold_other_specify"
)) {
  add(
    paste0("indoor_air_quality.", k), "^$", "none",
    paste0(
      "2005 form only (the 2015 form has 'mold location' options instead: ",
      "see mold_where)"
    )
  )
}
add(
  "indoor_air_quality.stains_mold_water_damage", "^$", "none",
  paste0(
    "2010 question; 2015 asks 'mold visible OR odors' as one question: ",
    "see mold_visible_or_odors_2015"
  )
)
add(
  "indoor_air_quality.mold_where", "^110b mold location:", "list",
  paste0(
    "options: classrooms, hallways, ventilation system, other places ",
    "(2010 options: classrooms, hallways, other)"
  )
)
add(
  "indoor_air_quality.mold_where_comments",
  "^110b\\.1 mold other places$"
)
add(
  "indoor_air_quality.moldy_odors", "^$", "none",
  "merged into 110a in 2015"
)
add("indoor_air_quality.moldy_odors_where", "^$", "none")
add("indoor_air_quality.moldy_odors_comments", "^$", "none")
add(
  "indoor_air_quality.paper_faced_surfaces",
  "^110c Mold interior surface construction: Paper",
  "list", "a checkbox in 2015 (2010: yes/no question)"
)
add(
  "indoor_air_quality.cellulose_surfaces",
  "^110c Mold interior surface construction: Cellulose",
  "list"
)
add("indoor_air_quality.mold_improvement_cost", "^110d Mold reconstruction cost$")
add("indoor_air_quality.mold_comments", "^110d Mold comments$")
add(
  "indoor_air_quality.class_water_damage",
  "^111b Humidity/Moisture classroom areas: Visible stains",
  "list",
  "'visible stains or water damage' (2005: 'visible water damage')"
)
add(
  "indoor_air_quality.class_roof_leaks",
  "^111b Humidity/Moisture classroom areas: Active leaks in roof",
  "list"
)
add(
  "indoor_air_quality.class_plumbing_leaks",
  "^111b Humidity/Moisture classroom areas: Active leaks in plumbing",
  "list"
)
add(
  "indoor_air_quality.class_condensation",
  "^111b Humidity/Moisture classroom areas: Moisture condensation",
  "list"
)
add(
  "indoor_air_quality.other_water_damage",
  "^111c Humidity/Moisture other areas: Visible stains",
  "list"
)
add(
  "indoor_air_quality.other_roof_leaks",
  "^111c Humidity/Moisture other areas: Active leaks in roof",
  "list"
)
add(
  "indoor_air_quality.other_plumbing_leaks",
  "^111c Humidity/Moisture other areas: Active leaks in plumbing",
  "list"
)
add(
  "indoor_air_quality.other_condensation",
  "^111c Humidity/Moisture other areas: Moisture condensation",
  "list"
)
add("indoor_air_quality.moisture_rating", "^111a Humidity/Moisture condition$")
for (k in c("intake_near_bus", "intake_near_trucks", "intake_near_garbage")) {
  add(
    paste0("indoor_air_quality.", k), "^$", "none",
    paste0(
      "2005/2010 asked bus, truck and garbage separately; 2015 has ONE ",
      "question: see fresh_air_intake_location_2015"
    )
  )
}
# The two 2015 questions that merge older ones are their own variables
EXTRA <- data.frame(
  path = c(
    "indoor_air_quality.mold_visible_or_odors_2015",
    "indoor_air_quality.fresh_air_intake_location_2015"
  ),
  kind = "yn",
  form_years = "2015",
  description = c(
    paste0(
      "2015 only: 'Mold visible or odors' (one question; 2010 asked ",
      "stains/mold/water damage and odors separately)."
    ),
    paste0(
      "2015 only: 'Ventilation fresh air intake location' (one question; ",
      "2005/2010 asked bus, truck and garbage separately)."
    )
  ),
  stringsAsFactors = FALSE
)
add(
  "indoor_air_quality.mold_visible_or_odors_2015",
  "^110a Mold visible or odors$", "one",
  "DIFFERENT question from 2005/2010: flagged in the loaded table"
)
add(
  "indoor_air_quality.fresh_air_intake_location_2015",
  "^112a Ventilation fresh air intake location$", "one",
  "DIFFERENT question from 2005/2010: flagged in the loaded table"
)
add("indoor_air_quality.intake_debris", "^112b ")
add("indoor_air_quality.intakes_unblocked", "^112c ")
add("indoor_air_quality.duct_debris", "^112d ")
add("indoor_air_quality.dampers_working", "^112e ")
add("indoor_air_quality.filter_condition", "^112f ")
add("indoor_air_quality.outside_air_adequate", "^112g ")
add("indoor_air_quality.ventilation_rating", "^112h ")
add("indoor_air_quality.ventilation_comments", "^112i ")
add("indoor_air_quality.epa_tools_for_schools", "^113a ")
add("indoor_air_quality.other_iaq_plan", "^113b ")
add(
  "indoor_air_quality.iaq_designated_person",
  "^113c Indoor Air Quality \\(IAQ\\) Plan designated individual$"
)
add("indoor_air_quality.iaq_plan_comments", "^$", "none")

# HVAC ----
add("hvac.central_hvac", "^88a HVAC Systems central system$")
add(
  "hvac.technology", "^88b HVAC Systems technology type:", "list",
  "options match 2005; 'N/A' option also exists"
)
add(
  "hvac.heat_generation.source",
  "^89a Heat Generating Systems \\(H\\) heat generation source:",
  "list", "2015 adds unit ventilation, geothermal, biomass, electric"
)
block(
  "hvac.heat_generation", "^89 Heat Generating Systems",
  "^89b ", "^89c ", "^89d ", "^89e ", "^89f "
)
block("hvac.heating_fuel", "^90 Heating Fuel", "^90a ", "^90b ", "^90c ", "^90d ", "^90e ")
block("hvac.cooling", "^91 cooling", "^91a ", "^91b ", "^91c ", "^91d ", "^91e ")
block("hvac.air_handling", "^92 Air handling", "^92a ", "^92b ", "^92c ", "^92d ", "^92e ")
block("hvac.piped_distribution", "^93 piped", "^93a ", "^93b ", "^93c ", "^93d ", "^93e ")
block("hvac.ducted_distribution", "^94 ducted", "^94a ", "^94b ", "^94c ", "^94d ", "^94e ")
block(
  "hvac.controls", "^95 HVAC Control Systems",
  "^95a ", "^95b ", "^95c ", "^95d ", "^95e "
)

# Moisture / envelope ----
add(
  "moisture_envelope.foundation.water_penetration",
  "^59b Foundation \\(S\\) evidence of structural concerns: Water Penetration",
  "list"
)
block(
  "moisture_envelope.foundation", "",
  "^59c ", "^59d ", "^59e ", "^59f ", "^59g ",
  present = FALSE
)
for (k in c(
  "cracks_gaps:Cracks/Gaps",
  "inadequate_flashing:Inadequate Flashing",
  "efflorescence:Efflorescence",
  "moisture_penetration:Moisture Penetration",
  "rot_decay_corrosion:Rot/Decay/Corrosion",
  "other:Other Problems"
)) {
  add(
    paste0(
      "moisture_envelope.exterior_walls.cladding_concerns.",
      sub(":.*", "", k)
    ),
    paste0(
      "^61c\\. Exterior Walls/Columns \\(S\\) exterior cladding concerns: ",
      sub(".*:", "", k)
    ),
    "list"
  )
}
block(
  "moisture_envelope.exterior_walls", "",
  "^61d\\. ", "^61e\\. ", "^61f\\. ", "^61g\\. ", "^61h\\. ",
  present = FALSE
)
block(
  "moisture_envelope.windows", "^67 Windows$",
  "^67b ", "^67d ", "^67e ", "^67f ", "^67g "
)
add("moisture_envelope.windows.rescue_windows_operable", "^67c ")
for (k in c(
  "failures_splits_cracks:Failures/Splits/Cracks",
  "rot_decay_corrosion:Rot/Decay/Corrosion",
  "inadequate_flashing:Inadequate flashing",
  "poor_roof_drains:Inadequate or poorly functioning roof drains",
  "water_penetration_active_leaks:Evidence of water penetration",
  "other:Other \\(specify\\)"
)) {
  add(
    paste0("moisture_envelope.roof.roofing_concerns.", sub(":.*", "", k)),
    paste0("^68h Roof and Skylights \\(S\\) concerns: ", sub(".*:", "", k)),
    "list",
    "2015 roof AND skylight concerns, like 2005"
  )
}
block(
  "moisture_envelope.roof", "",
  "^68i ", "^68j ", "^68k ", "^68l ", "^68m ",
  present = FALSE
)
add("moisture_envelope.skylights.present", "^68e ")
add("moisture_envelope.skylights.condition", "^68g ")
for (k in c("year_last_replaced", "remaining_life_years", "replacement_cost", "comments")) {
  add(
    paste0("moisture_envelope.skylights.", k), "^$", "none",
    "skylights share the roof's lines in 2015 (as in 2005)"
  )
}
block(
  "interior_floors.carpet", "^71 Carpet$",
  "^71b ", "^71c ", "^71d ", "^71e ", "^71f "
)
add("interior_floors.carpet.location", "^71a Carpet location:", "list")

# Appearance, cleanliness, vermin ----
add("environment.appearance", "^104a ")
add("environment.appearance_comments", "^104b ")
add("environment.cleanliness", "^105a ")
add("environment.cleanliness_comments", "^105b ")
add("environment.rodents", "^109a Evidence of Vermin: Rodents$", "list")
add("environment.wood_insects", "^109a Evidence of Vermin: Wood", "list")
add("environment.cockroaches", "^109a Evidence of Vermin: Cockroaches$", "list")
add("environment.other_vermin", "^109a Evidence of Vermin: Other Vermin$", "list")
add("environment.vermin_comments", "^$", "none")

## ===============================================
#' Build the crosswalk ----
## ===============================================

# Rule fields for a path; unmapped schema fields are flagged for review
rule_field <- function(path, field, default) {
  if (path %in% names(RULES)) RULES[[path]][[field]] else default
}

out <- bind_rows(fl |> select(path, kind, form_years, description), EXTRA) |>
  mutate(
    rule = map_chr(path, \(p) rule_field(p, "rule", "(not mapped yet)")),
    match = map_chr(path, \(p) rule_field(p, "match", "?")),
    note = map_chr(path, \(p) rule_field(p, "note", ""))
  )
# Base grep keeps the exact regex dialect the rules were written for
out$cols_2015 <- map_chr(
  out$rule,
  \(r) paste(grep(r, cols, value = TRUE), collapse = " | ")
)
out$n_cols <- map_int(out$rule, \(r) length(grep(r, cols)))
out$status <- case_when(
  out$match == "none" ~ "none (not in 2015)",
  out$n_cols == 0 ~ "NO MATCH: check rule",
  out$match == "one" & out$n_cols > 1 ~ "SEVERAL: check rule",
  .default = "ok"
)

## ===============================================
#' Exports ----
## ===============================================

out |>
  select(path, kind, form_years, match, status, n_cols, cols_2015, note, rule, description) |>
  write_csv(here("01_extract_pdfs", "config", "crosswalk_2015.csv"))
used <- out$rule[out$match != "none"] |>
  map(\(r) grep(r, cols, value = TRUE)) |>
  unlist() |>
  unique()
data.frame(column_2015 = setdiff(cols, used)) |>
  write_csv(here("01_extract_pdfs", "config", "columns_2015_unmapped.csv"))

cat("schema fields:", nrow(out), "\n")
print(table(out$status))
cat(
  "2015 columns:", length(cols),
  "| used by the draft:", length(used),
  "| not used:", length(cols) - length(used), "\n"
)
out |>
  filter(grepl("NO MATCH|SEVERAL", status)) |>
  select(path, n_cols, rule) |>
  as.data.frame() |>
  print(row.names = FALSE)
