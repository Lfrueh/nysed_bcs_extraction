#' STEP 2 of the BCS cleaning: recode every item to one scale that means the
#' same thing in 2005, 2010 and 2015 (logical yes/no, ordered condition and
#' rating factors, numbers, grade range, dummy columns for list items) and
#' build the composite and derived variables approved in PLAN.md.
#' Run after 01_pivot_and_flag.R.
#' Output: data_rds/bcs_harmonized.rds (list column kept).
#' ================================================

## ===============================================
#' Setup ----
## ===============================================

library(dplyr)
library(readr)
library(stringr)
library(here)

for (file in c(
  "cell_flags", "recode_helpers", "list_dummies", "grades", "composites"
)) {
  source(here("03_clean_data", "R", "helper_functions", paste0(file, ".R")))
}

## ===============================================
#' Imports ----
## ===============================================

wide <- readRDS(here("03_clean_data", "data_rds", "bcs_wide_raw.rds"))
catalog <- read_csv(
  here("03_clean_data", "data_csv", "var_catalog.csv"),
  col_types = cols(.default = col_character()),
  progress = FALSE
)

# Items of one kind (names in `wide`)
vars_of <- \(kinds) catalog$var[catalog$kind %in% kinds]
yn_vars <- vars_of(c("yn", "checkbox"))
cond_vars <- vars_of("cond")
gfp_vars <- vars_of("gfp")
number_vars <- vars_of("number")
year_vars <- c("year_built", grep("_year_last_replaced$", number_vars,
                                  value = TRUE))

## ===============================================
#' Present, unknown and critical flags (still raw codes) ----
## ===============================================

# 2005 "present" from the condition rating ----
# 2005 has no present question for HVAC systems and windows. A rated system
# exists, so present is derived and marked, never mixed in silently. Done
# before the recode because it needs the X (not applicable) code.
present_candidates <- str_subset(yn_vars, "_present$")
derive_for <- present_candidates[purrr::map_lgl(present_candidates, \(v) {
  cond_var <- str_replace(v, "_present$", "_condition")
  cond_var %in% names(wide) &&
    all(is.na(wide[[v]][wide$year == "2005"])) &&
    any(!is.na(wide[[cond_var]][wide$year == "2005"]))
})]

for (v in derive_for) {
  cond_var <- str_replace(v, "_present$", "_condition")
  derived <- derive_present(wide[[v]], wide[[cond_var]], wide$year)
  wide[[paste0(v, "_derived")]] <- is.na(wide[[v]]) & !is.na(derived)
  wide[[v]] <- derived
}

# Unknown and critical-failure flags ----
# U (unable to determine) becomes NA in the logical column; the flag keeps
# that it was a U and not an X. CF cases count as N but stay identifiable.
unknown_vars <- yn_vars[purrr::map_lgl(yn_vars, \(v) any(wide[[v]] %in% "U"))]
critical_vars <- cond_vars[
  purrr::map_lgl(cond_vars, \(v) any(wide[[v]] %in% CRITICAL_CODES))
]

wide <- wide |>
  mutate(
    across(all_of(unknown_vars),
           \(x) if_else(is.na(x), NA, x == "U"), .names = "{.col}_unknown"),
    across(all_of(critical_vars), is_critical_code,
           .names = "{.col}_critical")
  )

## ===============================================
#' Dates and numbers ----
## ===============================================

# Survey date and the latest believable year ----
# Some forms filed under 2005 were signed in early 2006, so the upper bound
# for "year last replaced" is the signing year when it is the survey year or
# the next one, otherwise the survey year.
wide <- wide |>
  mutate(
    survey_date = as.Date(survey_date, format = "%m/%d/%Y"),
    survey_year_date = as.integer(format(survey_date, "%Y")),
    year_upper = if_else(
      !is.na(survey_year_date) &
        survey_year_date >= as.integer(year) &
        survey_year_date <= as.integer(year) + 1L,
      survey_year_date,
      as.integer(year)
    )
  )

# Numbers ----
# Strings such as "0.00" parse fine; anything else (e.g. "20+") becomes NA
# and is flagged so it is not mistaken for a missing answer
for (v in number_vars) {
  bad <- !is.na(wide[[v]]) & is.na(parse_number_strict(wide[[v]]))
  if (any(bad)) {
    flag_var <- paste0(v, "_flag")
    existing <- if (flag_var %in% names(wide)) wide[[flag_var]] else NA_character_
    wide[[flag_var]] <- add_flag(existing, "unparseable", bad)
  }
}
wide <- wide |>
  mutate(across(all_of(number_vars), parse_number_strict))

# Implausible years ----
# 0, 3-digit values and years after the survey are entry errors; set to NA
# and flagged (the flag is NA where the year itself was missing)
wide <- wide |>
  mutate(across(all_of(year_vars), \(x) is_implausible_year(x, year_upper),
                .names = "{.col}_implausible")) |>
  mutate(across(all_of(year_vars), \(x) if_else(
    is_implausible_year(x, year_upper) %in% TRUE, NA_real_, x
  )))

## ===============================================
#' Recode coded items ----
## ===============================================

wide <- wide |>
  mutate(
    across(all_of(yn_vars), recode_yn),
    across(all_of(cond_vars), recode_cond),
    across(all_of(gfp_vars), recode_gfp),
    overall_rating = recode_overall(overall_rating)
  )

## ===============================================
#' Grades and school level ----
## ===============================================

grades <- parse_grades_all(
  wide$grades_housed, wide$grades_housed_raw, wide$year
)
wide <- wide |>
  bind_cols(grades) |>
  mutate(grade_level = grade_level(grade_min, grade_max, grade_ungraded))

## ===============================================
#' List items to dummy columns ----
## ===============================================

wide <- wide |>
  bind_cols(
    make_list_dummies(wide$hvac_heat_generation_source, wide$year,
                      HEAT_OPTIONS, "heat_"),
    make_list_dummies(wide$hvac_technology, wide$year,
                      TECH_OPTIONS, "tech_"),
    make_list_dummies(wide$carpet_location, wide$year,
                      CARPET_OPTIONS, "carpet_loc_")
  )

## ===============================================
#' Cooling ----
## ===============================================

# Central cooling = a rated, present system. Window units are only written
# in the comment, so that column is text-derived (TRUE/FALSE only where a
# comment exists) and is named accordingly.
wide <- wide |>
  mutate(
    cooling_central = case_when(
      hvac_cooling_present %in% FALSE ~ FALSE,
      hvac_cooling_present %in% TRUE & !is.na(hvac_cooling_condition) ~ TRUE,
      .default = NA
    ),
    cooling_window_units_text = case_when(
      is.na(hvac_cooling_comments) ~ NA,
      str_detect(hvac_cooling_comments, regex("window", ignore_case = TRUE)) ~
        TRUE,
      .default = FALSE
    )
  )

## ===============================================
#' Composites (approved in PLAN.md) ----
## ===============================================

# mold_where is a list of places; any place named means mold was reported
# there. A blank list (nothing ticked) counts as N.
wide <- wide |>
  mutate(iaq_mold_where_any = if_else(is.na(iaq_mold_where), NA,
                                      nzchar(trimws(iaq_mold_where))))

leak_items <- c(
  "iaq_class_roof_leaks", "iaq_class_plumbing_leaks", "iaq_class_condensation",
  "iaq_other_roof_leaks", "iaq_other_plumbing_leaks", "iaq_other_condensation"
)
mold_items <- list(
  `2005` = c("iaq_mold_classrooms", "iaq_mold_common_areas",
             "iaq_mold_grilles", "iaq_mold_other"),
  # the stains item is left out here (it still feeds water_damage_any), but the
  # 2010 form only asks WHERE when stains / mold / water damage is ticked, so
  # mold_where_any is that same answer; see PLAN.md for the open decision
  `2010` = c("iaq_mold_where_any", "iaq_moldy_odors"),
  `2015` = "iaq_mold_visible_or_odors_2015"
)
damage_items <- list(
  `2005` = c("iaq_class_water_damage", "iaq_other_water_damage"),
  `2010` = "iaq_stains_mold_water_damage",
  `2015` = c("iaq_class_water_damage", "iaq_other_water_damage")
)
# Closest cross-year match to the 2010 question ("visible stains, mold or water
# damage") plus odors, which 2015 folds into its one mold item. Odors were not
# asked in 2005 and cannot be split out of the 2015 item
mold_damage_odor_items <- list(
  `2005` = c(mold_items[["2005"]], damage_items[["2005"]]),
  `2010` = c("iaq_stains_mold_water_damage", "iaq_mold_where_any",
             "iaq_moldy_odors"),
  `2015` = c(mold_items[["2015"]], damage_items[["2015"]])
)
intake_items <- list(
  `2005` = c("iaq_intake_near_bus", "iaq_intake_near_garbage",
             "iaq_intake_near_trucks"),
  `2010` = c("iaq_intake_near_bus", "iaq_intake_near_garbage",
             "iaq_intake_near_trucks"),
  `2015` = "iaq_fresh_air_intake_location_2015"
)

add_composite <- function(data, name, items_by_year) {
  comp <- composite_any(data, items_by_year)
  data[[name]] <- comp$value
  data[[paste0(name, "_basis")]] <- comp$basis
  data[[paste0(name, "_n_missing")]] <- comp$n_missing
  data
}
wide <- wide |>
  add_composite("mold_any", mold_items) |>
  add_composite("water_leak_any", list(
    `2005` = leak_items, `2010` = leak_items, `2015` = leak_items
  )) |>
  add_composite("water_damage_any", damage_items) |>
  add_composite("mold_damage_odor_any", mold_damage_odor_items) |>
  add_composite("intake_hazard", intake_items)

## ===============================================
#' Derived variables ----
## ===============================================

# students_registered is used for density because it is filled in every year
# (students_permanent is missing for about a fifth of buildings). Classroom
# space per student is the main measure; the whole-building ratio is kept
# only as a clearly labelled secondary column.
wide <- wide |>
  mutate(
    classroom_gsf_per_student = if_else(
      students_registered > 0 & classroom_gsf > 0,
      classroom_gsf / students_registered, NA_real_
    ),
    gsf_per_student = if_else(
      students_registered > 0 & gsf > 0, gsf / students_registered, NA_real_
    ),
    building_age = as.integer(year) - year_built,
    across(ends_with("_year_last_replaced"),
           \(x) as.integer(year) - x,
           .names = "{str_remove(.col, '_year_last_replaced')}_years_since_replaced")
  )

## ===============================================
#' Derived condition (short remaining life) ----
## ===============================================

# A contractor can rate a system E or S yet report only a few years of life
# left (see 06_eda.Rmd). <system>_condition_derived downgrades those E / S
# ratings to U when remaining life is at or below the cutoff; the original
# rating is kept untouched. Exterior walls and foundation are left out because
# long-lived systems are often rated U / N with long remaining life, so the
# remaining-life years are not a good check on their rating.
# The heating components (heat generation, heating fuel) and the cooling unit
# use a shorter cutoff (3 years) than the rest (5 years): with 5 years, the
# heating summary flagged about 45% and the cooling flag about 60% of
# buildings as poor. Piped / ducted distribution, air handling and controls
# serve both heating and cooling (per the form), so they keep the 5-year cutoff.
LIFE_CUTOFF <- 5
LIFE_CUTOFF_HEATING <- 3
short_cutoff_systems <- c("hvac_heat_generation", "hvac_heating_fuel", "hvac_cooling")
derive_systems <- c(
  "hvac_air_handling", "hvac_controls", "hvac_cooling",
  "hvac_ducted_distribution", "hvac_heat_generation", "hvac_heating_fuel",
  "hvac_piped_distribution", "roof", "skylights", "windows", "carpet"
)
for (sys in derive_systems) {
  cond <- wide[[paste0(sys, "_condition")]]
  life <- wide[[paste0(sys, "_remaining_life_years")]]
  cutoff <- if (sys %in% short_cutoff_systems) LIFE_CUTOFF_HEATING else LIFE_CUTOFF
  short <- cond %in% c("E", "S") & !is.na(life) & life <= cutoff
  derived <- as.character(cond)
  derived[short] <- "U"
  wide[[paste0(sys, "_condition_derived")]] <-
    factor(derived, levels = levels(cond), ordered = TRUE)
}

## ===============================================
#' Derived moisture rating ----
## ===============================================

# Poor moisture ratings are rare (about 1%), but Fair buildings report leaks,
# mold and foundation water far more often than Good ones (see 06_eda.Rmd).
# iaq_moisture_rating_derived downgrades Fair to Poor when two or more of the
# three other moisture signs are reported: leaks or condensation, mold /
# stains / water damage / odors, and foundation water penetration. A sign
# that is NA does not count. The original rating is kept untouched.
moisture_signs <- cbind(
  wide$water_leak_any, wide$mold_damage_odor_any,
  wide$foundation_water_penetration
)
wide$iaq_moisture_signs_n <- rowSums(moisture_signs, na.rm = TRUE)

moisture_rating <- wide$iaq_moisture_rating
moisture_derived <- as.character(moisture_rating)
moisture_derived[moisture_rating %in% "F" & wide$iaq_moisture_signs_n >= 2] <- "P"
wide$iaq_moisture_rating_derived <-
  factor(moisture_derived, levels = levels(moisture_rating), ordered = TRUE)

## ===============================================
#' Derived ventilation rating ----
## ===============================================

# Same idea as the moisture rating: Fair ventilation ratings that come with
# other signs of a poorly working air system look like Poor ones (see
# 06_eda.Rmd). iaq_ventilation_rating_derived downgrades Fair to Poor when two
# or more signs are reported: dampers not working, outside air inadequate,
# intakes blocked, duct debris, intake debris. Only IAQ items are used, not
# the HVAC condition ratings, so this stays separate from the heating and
# cooling variables. A sign that is NA counts as 0 (outside air is missing for
# 36% of 2005 buildings, so 2005 has fewer chances to be downgraded). The
# original rating is kept untouched. The filter rating is not downgraded: its
# signs (dampers, ducts, intakes) say more about ventilation than about filters.
ventilation_signs <- cbind(
  !wide$iaq_dampers_working, !wide$iaq_outside_air_adequate,
  !wide$iaq_intakes_unblocked, wide$iaq_duct_debris, wide$iaq_intake_debris
)
wide$iaq_ventilation_signs_n <- rowSums(ventilation_signs, na.rm = TRUE)

ventilation_rating <- wide$iaq_ventilation_rating
ventilation_derived <- as.character(ventilation_rating)
ventilation_derived[ventilation_rating %in% "F" &
                      wide$iaq_ventilation_signs_n >= 2] <- "P"
wide$iaq_ventilation_rating_derived <-
  factor(ventilation_derived, levels = levels(ventilation_rating), ordered = TRUE)

## ===============================================
#' Quality flags (0 / 1) ----
## ===============================================

# One 0/1 flag per building-year for the school-level analysis (chosen in
# 06_eda.Rmd). Flags rather than 0-4 scores because most ratings are S
# (about 80%), so a mean of E/S/U/N codes would mostly separate E from S;
# the contrast that matters is U or N. Each flag is NA where the underlying
# rating or item is NA, so a missing answer is never counted as "fine".
# Heating, cooling and the shared systems are kept as three separate summaries
# because the form says piped / ducted distribution, air handling and controls
# serve both heating and cooling; assigning them to one side would be arbitrary.
# Summaries use the derived ratings (short remaining life counted as U) and take
# the lowest rating among the components that were rated.
level_num <- \(x) match(as.character(x), c("N", "U", "S", "E"))
flag01 <- \(is_flag, observed) if_else(observed, as.integer(is_flag), NA_integer_)

# Cooling: no central cooling is the lowest level (0), below N (1)
cooling_unit <- if_else(
  wide$hvac_cooling_present %in% FALSE, 0L,
  level_num(wide$hvac_cooling_condition_derived)
)
wide$heating_summary <- do.call(pmin, c(list(
  level_num(wide$hvac_heat_generation_condition_derived),
  level_num(wide$hvac_heating_fuel_condition_derived)
), na.rm = TRUE))
wide$cooling_summary <- cooling_unit
wide$shared_summary <- do.call(pmin, c(list(
  level_num(wide$hvac_piped_distribution_condition_derived),
  level_num(wide$hvac_ducted_distribution_condition_derived),
  level_num(wide$hvac_air_handling_condition_derived),
  level_num(wide$hvac_controls_condition_derived)
), na.rm = TRUE))
# pmin(NA, NA, na.rm = TRUE) is NA, as wanted when no component was rated

wide <- wide |>
  mutate(
    heating_poor = flag01(heating_summary <= 2, !is.na(heating_summary)),
    cooling_none_or_poor = flag01(cooling_summary <= 2, !is.na(cooling_summary)),
    hvac_shared_poor = flag01(shared_summary <= 2, !is.na(shared_summary)),
    moisture_poor = flag01(iaq_moisture_rating_derived == "P",
                           !is.na(iaq_moisture_rating_derived)),
    ventilation_poor_adj = flag01(iaq_ventilation_rating_derived == "P",
                                  !is.na(iaq_ventilation_rating_derived)),
    leaks_any = flag01(water_leak_any, !is.na(water_leak_any)),
    # not named *_flag: that suffix is reserved for the extraction flags
    intake_hazard_any = flag01(intake_hazard, !is.na(intake_hazard))
  )

## Ventilation faults count ----
# How many of four ventilation faults are reported (0 to 4): dampers not
# working, intakes blocked, duct debris, intake debris. The same questions are
# asked in all three surveys. Outside air inadequate is left out: it is missing
# for 36% of 2005 buildings (the other four for 5 to 13%; no item is missing in
# 2010 or 2015). A fault that is NA counts as not reported, and the count is NA
# when fewer than 3 of the 4 items were answered, so 2005 counts are slightly
# low. Intake location (intake_hazard_any) is separate: it is about outdoor
# sources near the intake, and its question differs by year.
ventilation_faults <- cbind(
  !wide$iaq_dampers_working, !wide$iaq_intakes_unblocked,
  wide$iaq_duct_debris, wide$iaq_intake_debris
)
wide$count_ventilation_faults <- if_else(
  rowSums(!is.na(ventilation_faults)) >= 3,
  as.integer(rowSums(ventilation_faults, na.rm = TRUE)),
  NA_integer_
)

## Mold and water damage flags ----
# Evidence of moisture damage (visible mold, water damage, stains), not active
# intrusion. The questions differ by survey: 2005 asks four mold locations and
# water damage in classrooms and other areas (6 items); 2010 asks one combined
# yes/no question (stains, mold or water damage); 2015 asks one mold-or-odors
# item and water damage in classrooms and other areas (3 items). Mold cannot be
# separated from damage in 2010 and moldy odors are only asked separately in
# 2010 (left out here, as 2005 has no odor question).
# mold_water_damage: yes if any item asked that year is yes.
# mold_water_damage_matched: "any of k items" rises with k (single items run
# 17 to 27%, the 2010 question is one item), so 2005 and 2015 need two or more
# items to reach about the 2010 level (17.9%, 18.3% and 15.8%); 2010 is the
# question as asked. The match is by prevalence, an assumption.
# Both are NA when no item was answered; an item that is NA counts as not yes.
mold_water_damage_items <- list(
  `2005` = c("iaq_mold_classrooms", "iaq_mold_common_areas", "iaq_mold_grilles",
             "iaq_mold_other", "iaq_class_water_damage", "iaq_other_water_damage"),
  `2010` = "iaq_stains_mold_water_damage",
  `2015` = c("iaq_mold_visible_or_odors_2015", "iaq_class_water_damage",
             "iaq_other_water_damage")
)
n_yes <- n_answered <- rep(NA_integer_, nrow(wide))
for (y in names(mold_water_damage_items)) {
  rows <- as.character(wide$year) == y
  items <- as.matrix(wide[rows, mold_water_damage_items[[y]]])
  n_yes[rows] <- rowSums(items, na.rm = TRUE)
  n_answered[rows] <- rowSums(!is.na(items))
}
min_items <- if_else(as.character(wide$year) == "2010", 1L, 2L)
wide <- wide |>
  mutate(
    mold_water_damage = if_else(n_answered > 0, as.integer(n_yes >= 1), NA_integer_),
    mold_water_damage_matched = if_else(
      n_answered > 0, as.integer(n_yes >= min_items), NA_integer_
    )
  )

## Water intrusion flags ----
# Separate flags for where water is getting in, because each can add to damp
# conditions in a school and they are not the same thing: leaks in classrooms,
# leaks in other spaces (each: roof leaks, plumbing leaks or condensation), the
# roof section's active leaks, and foundation water penetration. They overlap
# on purpose. water_intrusion_any is yes if any of the four is yes (any-yes
# rule: no if at least one item was answered and none is yes, NA if none was
# answered). All four items are asked the same way in 2005, 2010 and 2015.
# Mold, stains, water damage and odors are not part of this: they are evidence
# of damage, not active intrusion, and their questions differ by year.
any_yes <- \(d, cols) {
  m <- as.matrix(d[cols])
  out <- rowSums(m, na.rm = TRUE) > 0
  out[rowSums(!is.na(m)) == 0] <- NA
  as.integer(out)
}
wide <- wide |>
  mutate(
    leaks_classroom = any_yes(pick(everything()), c(
      "iaq_class_roof_leaks", "iaq_class_plumbing_leaks", "iaq_class_condensation"
    )),
    leaks_other = any_yes(pick(everything()), c(
      "iaq_other_roof_leaks", "iaq_other_plumbing_leaks", "iaq_other_condensation"
    )),
    leaks_roof_active = any_yes(
      pick(everything()), "roof_roofing_concerns_water_penetration_active_leaks"
    ),
    leaks_foundation = any_yes(pick(everything()), "foundation_water_penetration"),
    water_intrusion_any = any_yes(
      pick(everything()),
      c("leaks_classroom", "leaks_other", "leaks_roof_active", "leaks_foundation")
    ),
    # How many of the four are reported (0 to 4). An unanswered item counts as
    # not reported; the count is NA only when none of the four was answered, the
    # same rule as water_intrusion_any (about 0.3% of 2005 buildings)
    # Variant of intake_hazard_any without the garbage item: garbage is answered
    # No on all 4,375 2010 forms, so it adds nothing there. 2005 and 2010: yes
    # if the intake is near a bus loading area or truck delivery areas; 2015: the
    # single intake-location item (it cannot be split)
    intake_hazard_bus_truck = if_else(
      as.character(year) == "2015",
      as.integer(iaq_fresh_air_intake_location_2015),
      any_yes(pick(everything()), c("iaq_intake_near_bus", "iaq_intake_near_trucks"))
    ),
    count_water_intrusion = if_else(
      is.na(water_intrusion_any), NA_integer_,
      as.integer(rowSums(
        pick(leaks_classroom, leaks_other, leaks_roof_active, leaks_foundation),
        na.rm = TRUE
      ))
    )
  )

## ===============================================
#' Column order and exports ----
## ===============================================

# Flags go last so the analysis columns read first; street / city / zip are
# dropped because 03_link_schools.R brings in the cleaner matched address
wide <- wide |>
  select(-street, -city, -zip, -survey_year_date, -year_upper) |>
  relocate(
    bcs_id, year, file_name, data_source, building_id, building_name,
    district_name, beds_district_code, survey_date
  ) |>
  relocate(ends_with("_flag"), .after = last_col())

stopifnot(!anyDuplicated(wide$bcs_id))
saveRDS(wide, here("03_clean_data", "data_rds", "bcs_harmonized.rds"))

cli::cli_alert_success(
  "{nrow(wide)} building-years x {ncol(wide)} columns harmonized."
)
