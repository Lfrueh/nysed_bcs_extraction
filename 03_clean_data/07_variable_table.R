#' STEP 7: tables describing the final analysis variables for the supplement:
#' the definition of each variable, the items behind it in each survey year,
#' and the percent missing by year (HVAC variables and other variables in
#' separate tables), plus an item-level table of what was asked and how often it
#' is missing. The definitions are written here by hand; the percent missing is
#' computed from the data.
#' Run after 02_harmonize_variables.R and 03_link_schools.R.
#' The moisture and ventilation variables (including the "any" and 0 / 1 / 2+
#' variables) are derived here from columns already in the data.
#' Output: results/variables_hvac.csv, results/variables_other.csv,
#' results/variables_items_missing.csv
#' ================================================

## ===============================================
#' Setup ----
## ===============================================

library(dplyr)
library(readr)
library(purrr)
library(tidyr)
library(here)

YEARS <- c("2005", "2010", "2015")

bld <- readRDS(here("03_clean_data", "data_rds", "bcs_building_year.rds")) |>
  mutate(year = as.character(year))

# Percent of building-years in each year where the column is missing
pct_missing <- \(col) map_chr(YEARS, \(y) {
  x <- bld[[col]][bld$year == y]
  sprintf("%.1f", 100 * mean(is.na(x)))
}) |> set_names(YEARS)

## ===============================================
#' Variable definitions ----
## ===============================================

# One row per variable. `col` is the column in bcs_building_year; `items` are
# the survey items behind it in each year (same text when the question did not
# change).
v <- function(group, variable, col, definition, i05, i10 = i05, i15 = i05, notes = "", short = variable) {
  tibble(group, variable, short_name = short, column_in_data = col, definition,
         items_2005 = i05, items_2010 = i10, items_2015 = i15, notes)
}

hvac_adj3 <- "remaining life of 3 years or less counts a rating of E or S as U"
hvac_adj5 <- "remaining life of 5 years or less counts a rating of E or S as U"

hvac <- bind_rows(
  v("HVAC", "Heating poor", "heating_poor",
    "Heat generation or heating fuel condition is U or N, after the remaining-life adjustment (E or S with 3 or fewer years of remaining life counts as U).",
    "Heat generation condition (E/S/U/N) and remaining life; heating fuel/energy condition and remaining life.",
    notes = "Lowest rating of the two. Items asked the same way in all three surveys."),
  v("HVAC", "Cooling none or poor", "cooling_none_or_poor",
    "No central cooling, or the cooling unit condition is U or N, after the remaining-life adjustment (3 years). No cooling counts as the lowest level.",
    "Cooling/air conditioning condition and remaining life. Whether cooling is present was not asked: derived from the rating (X = none).",
    "Cooling present (yes/no); cooling/air conditioning condition and remaining life.",
    "Cooling present (yes/no); cooling/air conditioning condition and remaining life.",
    "2005 presence is derived from the condition rating."),
  v("HVAC", "Shared HVAC systems poor", "hvac_shared_poor",
    "Piped distribution, ducted distribution, air handling or HVAC controls condition is U or N, after the remaining-life adjustment (5 years). These serve both heating and cooling, so they are kept separate from the two scores above.",
    "Piped heating/cooling distribution, ducted distribution, air handling and ventilation equipment, and HVAC controls: condition and remaining life for each.",
    notes = "Lowest rating of the four. Items asked the same way in all three surveys.")
) |>
  mutate(
    pct_missing_2005 = map_chr(column_in_data, \(c) pct_missing(c)[["2005"]]),
    pct_missing_2010 = map_chr(column_in_data, \(c) pct_missing(c)[["2010"]]),
    pct_missing_2015 = map_chr(column_in_data, \(c) pct_missing(c)[["2015"]])
  )

## Derived columns used only for this table ----
# The "any" variables and the 0 / 1 / 2+ counts are built from variables already
# in bcs_building_year, so the table reports them without adding columns to the
# data. Same rule as the other composites: yes if any part is yes, no if at least
# one part was answered and none is yes, missing only if no part was answered.
any_rule <- \(...) {
  m <- cbind(...)
  dplyr::case_when(
    rowSums(m, na.rm = TRUE) > 0 ~ TRUE,
    rowSums(!is.na(m)) > 0 ~ FALSE,
    .default = NA
  )
}
count_2plus <- \(x) factor(pmin(x, 2), levels = 0:2, labels = c("0", "1", "2+"))

bld <- bld |>
  mutate(
    # The two ventilation fault columns hold TRUE = fine, so a fault is FALSE
    vent_defect_any = any_rule(
      !iaq_intakes_unblocked, !iaq_dampers_working, iaq_duct_debris, iaq_intake_debris
    ),
    water_intrusion_cat = count_2plus(count_water_intrusion),
    vent_defect_cat = count_2plus(count_ventilation_faults),
    moisture_any = any_rule(mold_water_damage, water_intrusion_any, moisture_poor),
    ventilation_any = any_rule(intake_hazard_any, vent_defect_any, ventilation_poor_adj)
  )

leaks_class <- "Classroom roof leaks, plumbing leaks and moisture condensation (each yes/no)."
leaks_other <- "Other-area roof leaks, plumbing leaks and moisture condensation (each yes/no)."
other <- bind_rows(
  v("Moisture", "Classroom leaks (Y/N)", "leaks_classroom",
    "Evidence of leaks or condensation in classrooms: yes if any of the three items is yes.", leaks_class,
    notes = "Same items in all three surveys."),
  v("Moisture", "Leaks in other areas (Y/N)", "leaks_other",
    "Evidence of leaks or condensation in non-classroom areas: yes if any of the three items is yes.", leaks_other,
    notes = "Same items in all three surveys."),
  v("Moisture", "Roof leaks (Y/N)", "leaks_roof_active",
    "Active water penetration or leaks in the roof.",
    "Roof section: roofing concerns, water penetration / active leaks (yes/no).",
    notes = "Same item in all three surveys. Higher in 2005, as were the other roof concern items."),
  v("Moisture", "Foundation leaks (Y/N)", "leaks_foundation",
    "Water penetration in the foundation.",
    "Foundation section: water penetration (yes/no).", notes = "Same item in all three surveys."),
  v("Moisture", "Mold or water damage", "mold_water_damage", "Evidence of visible mold or water damage.",
    "Visible mold in classrooms, common areas, supply/return grilles and other areas (4 items); visible water damage in classrooms and in other areas (2 items). Yes if any is yes.",
    "One combined question: visible stains, mold or water damage.",
    "One item: mold visible or moldy odors; visible water damage in classrooms and in other areas (2 items). Yes if any is yes.",
    "Not comparable across years: separate items in 2005 and 2015 (6 and 3), one combined item in 2010. Moldy odors are not included; 2005 has no odor question and 2015 pools odors with mold.",
    short = "Mold / water damage"),
  v("Moisture", "Poor moisture rating", "moisture_poor",
    "Moisture rating is P, or the rating is F and two or more of these signs are reported: leaks or condensation; mold, stains, water damage or moldy odors; foundation water penetration.",
    "Moisture rating (G/F/P). Signs: the six leak items; visible mold (4 items) and water damage (2 items); foundation water penetration.",
    "Moisture rating (G/F/P). Signs: the six leak items; the combined stains / mold / water damage question, the mold-location list and moldy odors; foundation water penetration.",
    "Moisture rating (G/F/P). Signs: the six leak items; the mold-or-odors item and water damage (2 items); foundation water penetration.",
    "A sign with a missing answer counts as no sign. Missing when the rating is missing. The mold sign differs by year (see mold or water damage).",
    short = "Poor moisture rating"),
  v("Moisture", "Any water intrusion", "water_intrusion_any",
    "Any of four leak variables is yes: classroom leaks, leaks in other areas, roof leaks, foundation leaks.",
    "Classroom roof leaks, plumbing leaks and condensation (3 items); other-area roof leaks, plumbing leaks and condensation (3 items); roof active leaks; foundation water penetration.",
    notes = "No if at least one was answered and none is yes; missing if none was answered. Same items in all three surveys.",
    short = "Any water intrusion"),
  v("Moisture", "Water intrusion issues (0, 1, 2+)", "water_intrusion_cat",
    "Number of the four leak variables that are yes, with 2 to 4 combined as 2+.",
    "The four leak variables above.",
    notes = "An unanswered item counts as not reported; missing only if none was answered.",
    short = "Water intrusion count"),
  v("Moisture", "Any moisture-related condition", "moisture_any",
    "Any of these is yes: mold or water damage, any water intrusion, poor moisture rating.",
    "The three variables above.",
    notes = "No if at least one was answered and none is yes; missing if none was answered. Inherits the year differences of the mold or water damage variable.",
    short = "Any moisture"),
  v("Ventilation", "Air intake hazard", "intake_hazard_any",
    "An air intake near a bus lane, garbage or trucks.",
    "Fresh-air intake near a bus lane; near garbage; near trucks (3 items). Yes if any is yes.",
    "Fresh-air intake near a bus lane; near garbage; near trucks (3 items). Yes if any is yes.",
    "One item: fresh-air intake location.",
    "Not strictly comparable across years: three items in 2005 and 2010, a single location item in 2015.",
    short = "Air intake hazard"),
  v("Ventilation", "Air intakes blocked (Y/N)", "iaq_intakes_unblocked",
    "Air intakes are blocked.", "Air intakes unblocked (yes/no); a fault is a no.",
    notes = "Same item in all three surveys. The column holds TRUE = unblocked, so a fault is FALSE."),
  v("Ventilation", "Air dampers not working (Y/N)", "iaq_dampers_working",
    "Air dampers are not working.", "Dampers working (yes/no); a fault is a no.",
    notes = "Same item in all three surveys. The column holds TRUE = working, so a fault is FALSE."),
  v("Ventilation", "Debris in air ducts (Y/N)", "iaq_duct_debris",
    "Debris in air ducts.", "Debris in air ducts (yes/no).", notes = "Same item in all three surveys."),
  v("Ventilation", "Debris in air intakes (Y/N)", "iaq_intake_debris",
    "Debris in air intakes.", "Debris in air intakes (yes/no).", notes = "Same item in all three surveys."),
  v("Ventilation", "Poor ventilation rating", "ventilation_poor_adj",
    "Ventilation rating is P, or the rating is F and two or more of these signs are reported: dampers not working, outside air inadequate, intakes blocked, duct debris, intake debris. A sign with a missing answer counts as no sign.",
    "Ventilation rating (G/F/P); the five signs.",
    notes = "Same items in all three surveys. The 2005 form allows an answer of U (unable to determine): 16.6% of 2005 buildings answered U for the rating (plus 1.1% left it blank), recoded to missing, so 17.7% of 2005 buildings are missing. 2010 and 2015 have no U answers.",
    short = "Poor ventilation rating"),
  v("Ventilation", "Any ventilation system defect", "vent_defect_any",
    "Any of four defects is reported: air intakes blocked, air dampers not working, debris in air ducts, debris in air intakes.",
    "Air intakes unblocked (yes/no, a fault is a no); dampers working (yes/no, a fault is a no); debris in air ducts; debris in air intakes.",
    notes = "No if at least one was answered and none is a fault; missing if none was answered. Same items in all three surveys. Outside air inadequate is left out because 34.7% of 2005 buildings answered U.",
    short = "Any ventilation defect"),
  v("Ventilation", "Ventilation system defects (0, 1, 2+)", "vent_defect_cat",
    "Number of the four ventilation defects reported, with 2 to 4 combined as 2+.",
    "The four defect items above.",
    notes = "A defect that is missing counts as not reported; missing when fewer than 3 of the 4 were answered, so this is missing more often than any ventilation defect.",
    short = "Ventilation defect count"),
  v("Ventilation", "Any ventilation-related condition", "ventilation_any",
    "Any of these is yes: air intake hazard, any ventilation system defect, poor ventilation rating.",
    "The three variables above.",
    notes = "No if at least one was answered and none is yes; missing if none was answered. Inherits the intake-hazard difference in 2015.",
    short = "Any ventilation")
) |>
  mutate(
    pct_missing_2005 = map_chr(column_in_data, \(c) pct_missing(c)[["2005"]]),
    pct_missing_2010 = map_chr(column_in_data, \(c) pct_missing(c)[["2010"]]),
    pct_missing_2015 = map_chr(column_in_data, \(c) pct_missing(c)[["2015"]])
  )

## ===============================================
#' Item-level missingness ----
## ===============================================

# Every survey item behind the variables: percent missing by year, or "not
# asked" where the item has no answers at all in that year
item_cols <- tribble(
  ~item, ~column,
  "Heat generation condition", "hvac_heat_generation_condition",
  "Heat generation remaining life (years)", "hvac_heat_generation_remaining_life_years",
  "Heating fuel condition", "hvac_heating_fuel_condition",
  "Heating fuel remaining life (years)", "hvac_heating_fuel_remaining_life_years",
  "Cooling present", "hvac_cooling_present",
  "Cooling condition", "hvac_cooling_condition",
  "Cooling remaining life (years)", "hvac_cooling_remaining_life_years",
  "Piped distribution condition", "hvac_piped_distribution_condition",
  "Piped distribution remaining life (years)", "hvac_piped_distribution_remaining_life_years",
  "Ducted distribution condition", "hvac_ducted_distribution_condition",
  "Ducted distribution remaining life (years)", "hvac_ducted_distribution_remaining_life_years",
  "Air handling condition", "hvac_air_handling_condition",
  "Air handling remaining life (years)", "hvac_air_handling_remaining_life_years",
  "HVAC controls condition", "hvac_controls_condition",
  "HVAC controls remaining life (years)", "hvac_controls_remaining_life_years",
  "Classroom roof leaks", "iaq_class_roof_leaks",
  "Classroom plumbing leaks", "iaq_class_plumbing_leaks",
  "Classroom condensation", "iaq_class_condensation",
  "Other-area roof leaks", "iaq_other_roof_leaks",
  "Other-area plumbing leaks", "iaq_other_plumbing_leaks",
  "Other-area condensation", "iaq_other_condensation",
  "Roof: water penetration / active leaks", "roof_roofing_concerns_water_penetration_active_leaks",
  "Foundation: water penetration", "foundation_water_penetration",
  "Visible mold: classrooms", "iaq_mold_classrooms",
  "Visible mold: common areas", "iaq_mold_common_areas",
  "Visible mold: supply/return grilles", "iaq_mold_grilles",
  "Visible mold: other areas", "iaq_mold_other",
  "Visible water damage: classrooms", "iaq_class_water_damage",
  "Visible water damage: other areas", "iaq_other_water_damage",
  "Visible stains, mold or water damage (combined)", "iaq_stains_mold_water_damage",
  "Moldy odors", "iaq_moldy_odors",
  "Mold visible or odors (single item)", "iaq_mold_visible_or_odors_2015",
  "Moisture rating", "iaq_moisture_rating",
  "Ventilation rating", "iaq_ventilation_rating",
  "Air intakes unblocked", "iaq_intakes_unblocked",
  "Air dampers working", "iaq_dampers_working",
  "Debris in air ducts", "iaq_duct_debris",
  "Debris in air intakes", "iaq_intake_debris",
  "Outside air adequate", "iaq_outside_air_adequate",
  "Fresh-air intake near bus lane", "iaq_intake_near_bus",
  "Fresh-air intake near garbage", "iaq_intake_near_garbage",
  "Fresh-air intake near trucks", "iaq_intake_near_trucks",
  "Fresh-air intake location (single item)", "iaq_fresh_air_intake_location_2015"
)
item_status <- \(col, y) {
  x <- bld[[col]][bld$year == y]
  if (all(is.na(x))) "not asked" else sprintf("%.1f", 100 * mean(is.na(x)))
}
items_missing <- item_cols |>
  mutate(
    pct_2005 = map_chr(column, \(c) item_status(c, "2005")),
    pct_2010 = map_chr(column, \(c) item_status(c, "2010")),
    pct_2015 = map_chr(column, \(c) item_status(c, "2015"))
  ) |>
  mutate(note = case_when(
    column == "hvac_cooling_present" ~ "2005: not asked; derived from the condition rating (X = none)",
    column == "iaq_ventilation_rating" ~ "2005 form allows U (unable to determine): 16.6% answered U, 1.1% blank, recoded to missing. No U answers in 2010 or 2015",
    column == "iaq_outside_air_adequate" ~ "2005 form allows U (unable to determine): 34.7% answered U, recoded to missing. No U answers in 2010 or 2015",
    .default = ""
  )) |>
  rename(item_name = item, column_in_data = column)

## ===============================================
#' Exports ----
## ===============================================

write_csv(hvac, here("03_clean_data", "results", "variables_hvac.csv"))
write_csv(other, here("03_clean_data", "results", "variables_other.csv"))
write_csv(items_missing, here("03_clean_data", "results", "variables_items_missing.csv"))
cat("written:", nrow(hvac), "HVAC rows,", nrow(other), "other rows,", nrow(items_missing), "item rows\n")
