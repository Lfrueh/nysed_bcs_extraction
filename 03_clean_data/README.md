---
editor_options: 
  markdown: 
    wrap: 72
---

# 03_clean_data: one harmonized row per building-year

Turns the extracted BCS cells
(`01_extract_pdfs/runs/tables/merged_long.csv`, 2005 / 2010 PDFs plus
the 2015 spreadsheet) into one table, linked to the NCES school match
from `02_identify_schools`. Decisions are in `PLAN.md`.

| Script | Does | Output |
|----|----|----|
| `01_pivot_and_flag.R` | long to wide; flagged cells (conflict, blank yes/no, off-list) become NA, reason kept in `<item>_flag` | `data_rds/bcs_wide_raw.rds`, `data_csv/var_catalog.csv` |
| `02_harmonize_variables.R` | recodes, dummies, composites, derived variables | `data_rds/bcs_harmonized.rds` |
| `03_link_schools.R` | adds the school match; keeps only matched and unmatched buildings (BOCES and non-school buildings were dropped in `02_identify_schools/03_standardize.R`; counts in `checks_dropped_buildings.csv`) | `data_rds/bcs_building_year.rds`, `data_csv/bcs_building_year.csv` |
| `04_checks.R` | counts, missingness by year, ranges, composite logic, answer-mix drift | `data_csv/checks_*.csv` |
| `05_data_dictionary.R` | variable, label, type, years, source items, notes | `data_dictionary.csv` |

Run in order with `Rscript 0X_*.R` (about one minute in total). Needs R
4.5 with `dplyr`, `readr`, `tidyr`, `stringr`, `purrr`, `tibble`, `cli`.
Inputs are not tracked: `01_extract_pdfs/runs/tables/merged_long.csv`
and `02_identify_schools/data_rds/`.

## Final table (`bcs_building_year`)

8,267 rows (2,786 / 2,782 / 2,699 for 2005 / 2010 / 2015; matched plus
unmatched only), key `bcs_id` = `year|file_name`. Columns are the item
paths with the group prefix shortened (`indoor_air_quality.` becomes
`iaq_`, `environment.` `env_`, `hvac.` `hvac_`; the `identification.`,
`occupancy_and_use.`, `moisture_envelope.` and `ratings.` prefixes are
dropped). See `data_dictionary.csv`.

-   Yes/no items are logical (X and U are NA; `_unknown` keeps U for
    leak, condensation and air-adequacy items).
-   Condition ratings are ordered factors E \> S \> U \> N (NF and
    critical failure are N, `_critical` keeps CF; X is NA);
    good/fair/poor G \> F \> P; overall rating E \> S \> U \> F.
-   `<system>_present` is derived from the condition for 2005 where the
    form has no present question (`_present_derived`).
-   `<system>_condition_derived` (HVAC items, roof, skylights, windows,
    carpet; not exterior walls or foundation): E / S downgraded to U
    when remaining life is 5 years or less, or 3 years or less for heat
    generation, heating fuel and the cooling unit
    (`LIFE_CUTOFF` and `LIFE_CUTOFF_HEATING` in
    `02_harmonize_variables.R`). The original rating stays in
    `<system>_condition`. Costs of 0 and extreme values are left as is.
-   `iaq_moisture_rating_derived`: Fair moisture rating downgraded to Poor
    when two or more other moisture signs are reported (`iaq_moisture_signs_n`
    counts leaks or condensation, mold / stains / water damage / odors, and
    foundation water penetration that are TRUE). The original rating stays
    in `iaq_moisture_rating`.
-   `iaq_ventilation_rating_derived`: Fair ventilation rating downgraded to
    Poor when two or more ventilation signs are reported
    (`iaq_ventilation_signs_n` counts dampers not working, outside air
    inadequate, intakes blocked, duct debris and intake debris that are
    TRUE; NA counts as 0). The original rating stays in
    `iaq_ventilation_rating`; the filter rating is not downgraded.
-   **0/1 quality flags** for the school-level analysis (built in
    `02_harmonize_variables.R`, NA where the rating or item is NA):
    `heating_poor` (heat generation or fuel is U or N),
    `cooling_none_or_poor` (no central cooling, or the unit is N or U),
    `hvac_shared_poor` (piped distribution, ducted distribution, air
    handling or controls is U or N), `moisture_poor`,
    `ventilation_poor_adj`, `leaks_any` and `intake_hazard_any`
    (plus a variant, `intake_hazard_bus_truck`, without the garbage item). Water
    intrusion is also split into overlapping flags, `leaks_classroom`,
    `leaks_other`, `leaks_roof_active` (roof section) and `leaks_foundation`,
    a composite `water_intrusion_any` (any of the four) and
    `count_water_intrusion` (how many of the four, 0 to 4). `count_ventilation_faults`
    (0 to 4: dampers not working, intakes blocked, duct debris, intake
    debris; outside air left out for 2005 missingness; NA if fewer than 3
    answered) and `mold_water_damage`
    (visible mold or water damage: 2005 four mold items + water damage;
    2010 the combined question; 2015 the mold-or-odors item + water
    damage) and `mold_water_damage_matched` (2005 and 2015 need two or
    more items, to reach the 2010 level). They are evidence of damage,
    not active intrusion; the plain version's level differs by survey
    because the number of items does (32.5%, 18.3%, 28.2%). Mold, stains,
    water damage and odors are kept out of these because their questions
    differ by year. The
    HVAC flags come from the numeric levels `heating_summary`,
    `cooling_summary` (0 = no cooling, 1 to 4 = N, U, S, E) and
    `shared_summary`, the lowest rating among the components. Heating,
    cooling and the shared systems are kept separate because the form
    says piped / ducted distribution and air handling serve both. There
    is deliberately no combined HVAC flag. `hvac_shared_poor` flags about
    60% of building-years (lowest of four systems).
-   `mold_damage_odor_any`: the broad cross-year mold / stains / water
    damage / moldy-odor composite (2005 has no odor question; 2015
    cannot separate odors from visible mold). Prefer it over `mold_any`
    for comparisons across years.
-   Composites `mold_any`, `water_leak_any`, `water_damage_any`,
    `intake_hazard` made using rule: (Y if any item is Y; N if some item
    is validly answered and none is Y; NA if no item is valid,
    X/U/flagged items ignored); each has `_basis` (items used that year)
    and `_n_missing`. The 2010 `mold_any` leaves out the stains item (it
    still feeds `water_damage_any`), but the 2010 mold-location list is
    only filled when the stains / mold / water damage box is ticked, so
    it is still about 20% Y against 5% and 8%. Mold, water damage and
    intake are **not comparable across years**.
-   `ownership` is not harmonized: codes stay as printed (A-D, and
    LSD_DIST, LSD_NDE, PART in 2010).
-   `grade_level`: elementary, middle, high, K-8, K-12, 7-12, other
    (cutoffs in `R/helper_functions/grades.R`).
-   `classroom_gsf_per_student` is the main space measure;
    `gsf_per_student` (whole building) is secondary.
-   Flagged cells are NA with the reason in `<item>_flag`.
    `flag_question_differs` (2015 mold and air-intake items) is **not**
    set to NA, since those items are the 2015 side of the composites.

## Known issues to read before analysing

-   **2005 roof condition looks wrong**: about 80% "E" in 2005 against
    about 10% in 2010 and 2015, and almost no "S". In the PDF text the
    value sits after "Comments" ("E - Exellent", the first entry of the
    dropdown), so it is likely a default shown by the form, not a
    rating. The models and the hand extraction all read "E" from the
    PDF, so re-extraction cannot fix it. Decision: kept as extracted and
    flagged as unreliable here and in the data dictionary. `04_checks.R`
    flags it (`checks_answer_mix_drift.csv`).
-   The 2005 roof *concern* items (active leaks, cracks, flashing, drains,
    rot) are checkboxes, not the dropdown behind the "E" default above, and
    they matched the hand extraction on all sampled PDFs (Haiku, 20 PDFs,
    100%). They run higher in 2005 (active roof leaks 36.5% against 24 to
    25% in 2010 and 2015), with no sign of an extraction artifact, so
    `leaks_roof_active` and `water_intrusion_any` are kept for 2005.
-   **Composite flags and unanswered items** (`mold_damage_odor_any`,
    `water_leak_any`, `intake_hazard_any`, and the 0/1 flags built from
    them): a building is "No" when at least one item was answered and none
    is yes, so unanswered items are treated as not-yes. In 2005, 16% of the
    "No" buildings for `mold_damage_odor_any`, 7% for `water_leak_any` and
    2% for `intake_hazard_any` had at least one unanswered item; in 2010
    and 2015 none did (in the 2015 spreadsheet an unticked box is read as
    N, never as missing). 2005 prevalence can therefore be slightly
    understated. `_n_missing` is kept for a sensitivity analysis on fully
    answered buildings; `checks_flags_by_unanswered_items.csv` gives the
    prevalence by number of unanswered items and year.
-   Entry errors are not cleaned beyond years: `checks_ranges.csv` lists
    out-of-range values (remaining life, replacement cost, floors,
    students, gsf per student). Years before 1800 or after the survey
    are NA with `_implausible`.
-   **Derived condition ratings rest on remaining life**: the
    `<system>_condition_derived` variables and the HVAC flags built on them
    (`heating_poor`, `cooling_none_or_poor`, `hvac_shared_poor`) treat an
    E or S item with little remaining life as U. How districts fill in
    remaining life varies by district (see the EDA), so part of the signal
    is reporting habit, clustered by district; the 3-year and 5-year
    cutoffs were chosen after seeing how many buildings each flagged
    (5 years flagged about 45% of heating and 60% of cooling). Remaining
    life of 0 (0.5% to 6% of answered values per system) and the few
    negative values are kept and count as end of life. The original ratings
    stay in `<system>_condition`. Cluster by district in downstream models.
-   HVAC summaries (`heating_summary`, `cooling_summary`, `hvac_shared_poor`) follow fixed conventions: the lowest-rated of heat generation and fuel is used for heating, no central cooling is coded 0, and a system present but unrated is NA (see the data dictionary).
-   2005 grade 3 is mostly unread in the PDFs, so `grade_max` of a 2005
    K-3 school can be one grade low.
-   Heat-source dummies for options not on that year's form (unit
    ventilation, biomass, electric in 2005 / 2010) are NA, not 0.
-   Window-unit cooling (`cooling_window_units_text`) comes from comment
    text only.
