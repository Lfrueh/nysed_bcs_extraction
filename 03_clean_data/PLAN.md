# 03_clean_data: plan (draft for your edits)

Goal: one **building-year** table (2005 / 2010 / 2015) with harmonized variables
for the asthma, PM2.5 and temperature study, linked to the matched school.

Inputs
- `01_extract_pdfs/runs/tables/merged_long.csv` (value_clean, flags, source;
  2005/2010 from the PDFs, 2015 from the NYSED spreadsheet)
- `02_identify_schools/data_rds/building_school_match.rds` (building to NCES
  school, `ncessch_alt`, `match_status`, `confidence`)

Proposed scripts
1. `01_pivot_and_flag.R`: merged_long to one row per building-year; flagged
   cells (conflict, blank Y/N, off-list, key missing, question differs)
   become NA in the clean column, flag kept in `*_flag` columns.
2. `02_harmonize_variables.R`: recode each variable per the table below.
3. `03_link_schools.R`: attach the school match; keep matched and unmatched buildings only
   (`match_status`); buildings dropped in 02 (BOCES and non-school buildings) are not in the table (audit file).
4. `04_checks.R`: counts by year, missingness by year, range checks.

## What differs across years (from the merged data)

Counts are non-blank cells per year (2005 / 2010 / 2015) of about 4,300 each.

| Topic | Issue | Proposed handling |
|---|---|---|
| Y/N items | `X` (n/a) and `U` (unknown) appear on some items | Y = 1, N = 0, X and U = NA; keep a separate `_unknown` flag for U where it is informative (leak, condensation items) |
| Condition ratings (`*.condition`) | codes S, E, U, N, X, plus unmapped NF, CF, "C - Critical Failure", "Critical Failure" | One ordered factor: E > S > U > N; NF, CF, "C - Critical Failure" and "Critical Failure" all to N (non-functioning), with a flag keeping the CF cases; X to NA |
| Good/fair/poor (`gfp`) | G, F, P, plus U and X | ordered G > F > P; U and X to NA |
| `*.present` (HVAC, windows, carpet...) | blank in 2005 (0 cells), filled in 2010 and 2015 | For 2005 derive "present" from condition not blank / not X; flag as derived |
| Mold questions | 2005: mold in classrooms, common areas, grilles, other (4 items). 2010: only `mold_where` list, `moldy_odors`, `stains_mold_water_damage`. 2015: one item `mold_visible_or_odors_2015`. No common item | Build `mold_any` (visible or odor reported, any location) with the source items listed in a note; 2005 any of 4 = Y; 2010 any of mold_where / moldy_odors / stains; 2015 the one item. Keep the raw items too. **Not strictly comparable across years: flag in the codebook** |
| Water damage | `class_water_damage` and `other_water_damage` missing in 2010 (0 cells), `stains_mold_water_damage` only 2010 | `water_damage_any` from whichever exists; leaks (roof, plumbing) and condensation exist in all years, use those as the stable moisture set |
| Air intake location | `intake_near_bus/garbage/trucks` exist 2005 and 2010 only; 2015 has one combined `fresh_air_intake_location_2015` | Keep both; build `intake_hazard` from the three in 2005/2010 and the single item in 2015; flag as not comparable |
| IAQ plan / person | `iaq_designated_person` and `paper_faced_surfaces`, `cellulose_surfaces` not asked in 2005 | NA in 2005, not 0 |
| Numbers | `0.00`, `0.0`, `0.000` strings; replacement cost 0 is common | Convert to numeric; keep 0; check `students_permanent` vs registered |
| Years | `year_last_replaced`, `year_built` | numeric; set implausible (before 1800 or after survey year) to NA and flag |
| Grades | `grades_housed` is a list (K; 1; 2...) and missing for about 25% of buildings | Keep list column; derive `grade_min`, `grade_max`, `level` (elem/middle/high/other) using the `std_grades` helper from step 02 |
| Heat source | `hvac.heat_generation.source` free-ish text ("Boiler / Hot Water", "Boiler - Hot Water", "Boiler/hot water") | Standardize to categories: boiler hot water, boiler steam, furnace/warm air, unit heater, heat pump, electric, other (list-valued, so keep `heat_*` dummy columns) |
| Cooling | `cooling.present` empty in 2005; comments often say "window A/C units" | `cooling_central` (condition rated, present = Y) vs window units from the comment text (flag as text-derived) |
| Ventilation | `hvac.technology` list (CV, VAV, dual-duct...) | dummy columns per technology |
| Students / size | `students_permanent`, `gsf`, `classroom_gsf`, `classroom_count` | numeric, plus `gsf_per_student` and `years_since_replaced` as derived variables |
| 2015 source | 2015 values come from the NYSED spreadsheet, not the PDFs | `source` column kept; where a 2015 field merges two older questions it is its own variable (see `01_extract_pdfs/README.md`) |

## Variable groups in scope (asthma / PM2.5 / temperature)

- Identification and size: building id, name, year built, floors, gsf,
  classroom count and gsf, students, grades, ownership
- Ventilation and air quality: all `indoor_air_quality.*`, `hvac.air_handling`,
  `hvac.ducted_distribution`, `hvac.technology`, `hvac.controls`, filter condition
- Heating: `hvac.heat_generation`, `heating_fuel`. Cooling: `hvac.cooling`,
  `central_hvac`. Shared by heating and cooling (the form says so):
  `piped_distribution`, `ducted_distribution`, `air_handling`, `controls`
- Moisture and envelope: roof, windows, exterior walls, foundation, skylights
- Pests and cleanliness: `environment.*`
- Carpet (2010, 2015 only): `interior_floors.carpet.*`
- Overall ratings
- Left raw: architect/engineer, comments (kept as text, not parsed)

## Decisions made

1. Condition codes: NF = N = non-functioning; CF = critical failure, counted as
   non-functioning too. So the ordered scale is E > S > U > N (N includes NF
   and CF); X to NA. A `cond_critical` flag keeps the CF cases separate.
2. Mold, water damage, intake location: the composites below are approved.
3. Only buildings in the matching universe are kept: `match_status` "matched"
   or "unmatched". Buildings dropped in 02_identify_schools/03_standardize.R
   (non-school buildings and BOCES) are not in the table; counts by year and
   reason are in `data_csv/checks_dropped_buildings.csv`.
4. Comments: kept as raw text, not mined.

## Composites (approved)

Each composite is Y if any item asked that year is Y, N if all asked items are
N, NA otherwise, and a `*_basis` column names the items used that year.

- `mold_any`: 2005 any of mold_classrooms / common_areas / grilles / other;
  2010 any of mold_where (non-empty), moldy_odors (stains left out after the EDA);
  2015 mold_visible_or_odors_2015.
- `water_leak_any` (comparable in all years): roof leaks, plumbing leaks and
  condensation, class and other spaces. Water-damage items (2005/2015 only,
  2010 via stains) added as `water_damage_any`.
- `intake_hazard`: 2005/2010 any of near bus / garbage / trucks; 2015 the
  single fresh-air-intake item.

## Decisions after the EDA

- 2005 roof condition kept as extracted (unreliable).
- `<system>_condition_derived`: E/S to U when remaining life <= 5 years (<= 3 years for heat generation, heating fuel and the cooling unit; the shared systems (piped, ducted, air handling, controls) serve both and use 5), not for walls/foundation; original kept.
- `iaq_moisture_rating_derived`: Fair moisture rating becomes Poor when two or more other moisture signs are reported (leaks or condensation, mold / stains / water damage / odors, foundation water penetration); original kept. Only Poor is used in later analyses.
- `iaq_ventilation_rating_derived`: Fair ventilation rating becomes Poor when two or more ventilation signs are reported (dampers not working, outside air inadequate, intakes blocked, duct debris, intake debris; NA counts as 0); original kept. The filter rating is not downgraded.
- `count_ventilation_faults` (0 to 4 of dampers, intakes blocked, duct debris, intake debris; outside air left out because 36% missing in 2005; intake hazard kept separate).
- Water intrusion flags (`leaks_classroom`, `leaks_other`, `leaks_roof_active`, `leaks_foundation`, composite `water_intrusion_any`, and `count_water_intrusion` = how many of the four, 0 to 4) built in `02_harmonize_variables.R`; mold / stains / water damage / odors stay out (questions differ by year). `mold_water_damage` and `mold_water_damage_matched` are the mold / water damage flags (the matched one needs 2+ items in 2005 and 2015 to reach the 2010 level). Mold treatment in analyses still to decide.
- 0/1 quality flags built in `02_harmonize_variables.R` (chosen in the EDA): `heating_poor`, `cooling_none_or_poor`, `hvac_shared_poor`, `moisture_poor`, `ventilation_poor_adj`, `leaks_any`, `intake_hazard_any`, from the numeric `heating_summary`, `cooling_summary`, `shared_summary` (lowest component). Heating = heat generation + fuel; cooling = the unit (none = lowest); shared = piped, ducted, air handling, controls (the form says these serve both). No combined HVAC flag. Not carried forward: `cooling_none`, `cooling_poor`, filter flags, `hvac_poor`.
- District rating style ignored for now; cost 0 and extreme values left as is.
- 2010 `mold_any` drops the stains item, but mold_where only exists when stains is ticked (OPEN: use moldy_odors alone, about 1.5% Y?); derived 2005 `present` accepted.
- Added `mold_damage_odor_any` (mold, stains/water damage or moldy odors, all items per year in its `_basis`) as the main cross-year mold variable.
