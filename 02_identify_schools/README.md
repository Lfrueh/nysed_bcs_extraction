# 02_identify_schools: matching BCS buildings to CCD schools

Goal: give every BCS building (2005, 2010, 2015) a common school identifier (NCES school ID / BEDS school code) from the CCD.
BCS buildings that cannot be matched to a school (non-school buildings, and buildings of a BOCES) are dropped in `03_standardize.R`, the one place where BCS exclusions are decided; they are listed with a reason in `data_csv/bcs_dropped.csv`. On the CCD side, charter and BOCES schools are flagged (`exclude_reason`) and kept out of the candidate pool; special education schools stay in (CCD flag `is_special_ed`).

| Step | Script | Output (`data_rds/` for R; the same tables as CSV in `data_csv/`) |
|---|---|---|
| ID variables of the BCS | `01_bcs_ids.R` | `bcs_ids.rds` / `.csv` |
| CCD directory 2005-2020 from the Education Data Portal | `02_pull_ccd_educationdata.R` | `ccd_educationdata_nested.rds`, `ccd_educationdata_codebook.xlsx` |
| 1. Standardize names, addresses, ZIPs, grades | `03_standardize.R` (standardizers in `R/helper_functions/std_*.R`) | `bcs_std.rds`, `ccd_std.rds` |
| 2. Match districts | `04_match_districts.R` | `district_crosswalk.rds` / `.csv`, `district_review.csv` |
| Geocode the buildings with the ArcGIS World Geocoder from R, cached | `05_geocode_bcs.R` (helpers in `R/helper_functions/geocode_arcgis.R`) | `data/arcgis_cache.csv`, `bcs_geocodes_arcgis.rds` / `.csv` |
| 3. Match buildings to schools within districts | `06_match_buildings.R` | `building_school_match.rds` / `.csv` (the final table), `building_school_candidates.csv`, `validation_ambali_2015.csv` |
| Supplement: N pairs and assigned matches per score category | `07_scoring_supplement.R` | `results/supplement_score_categories.csv`, `results/supplement_match_confidence.csv` |
| Supplement: scoring rules (points per evidence category, definitions only) | `09_scoring_criteria_table.R` | `results/supplement_score_criteria.docx`, `.csv` |
| Robustness: re-score with weights moved +/-25% (not part of the matching) | `08_weight_sensitivity.R` | `results/sensitivity_one_at_a_time.csv`, `results/sensitivity_random_summary.csv`, `results/sensitivity_random_draws.csv`, `results/sensitivity_cutoffs.csv`, `results/validation_2015_by_score_band.csv`, `results/validation_2015_by_confidence.csv` |

**Columns of every output table are described in `data_dictionary_matching.csv`.**

**Files that are not in the repository.** (1) `from_Ambali_paper_2015.xlsx` is another author's cleaned 2015 file (BCS buildings with BEDS school codes and NCES IDs) and is used for validation only. It is not redistributed, so `06_match_buildings.R` skips the 2015 validation when it is missing (and `08_weight_sensitivity.R` stops with a message, because it needs that validation table). The validation counts in `results/validation_2015_by_*.csv` were made with it. (2) `data/arcgis_cache.csv` holds ArcGIS geocoder answers whose terms limit sharing; without it `05_geocode_bcs.R` queries ArcGIS again (about 5,800 unique addresses; needs a token and uses credits).

## Drop rule and match log
- Exclusion rules (`03_standardize.R` using `R/helper_functions/bcs_exclusion.R`, first thing after reading the IDs; the only place BCS buildings are excluded), in this order:
  1. only PreK / Other / Ungraded grades listed;
  2. "used for instructional purposes" is NOT Y AND (permanent students = 0 OR (permanent students missing AND classroom sq ft is 0 or missing));
  3. 0 or missing permanent students AND no grades listed, even if marked instructional;
  4. the district is a BOCES (a regional shared-service agency whose students are enrolled in and counted by their home districts), judged from the district name ("BOCES", "Board of Cooperative Educational Services" or "Educational Service"); checked last, so rules 1 to 3 are not affected.
  5. the row is an exact repeat of another 2015 form row (same form key without its "[row N]" suffix, and identical name, street, students, areas and grades; the first is kept). Only 3 repeats exist in the data, 2 of them not already dropped by another rule.
  Dropped rows are in `data_csv/bcs_dropped.csv` with `drop_reason`. Matching and geocoding only see the kept rows, which are the matching universe.
- `logs/match_log_table.csv` (from `logs/match_log.csv`, written by `R/helper_functions/match_log.R`) shows the number of records through each step, one column per year. Each script replaces its own rows when re-run.

## What step 1 does
- Names: lower case, abbreviations expanded (es = elementary, hs = high, st = saint, ...), school number kept, generic words dropped (`name_core`), level guessed
  (elementary, middle, high, secondary for Jr/Sr, early), "Main Building"-type names flagged (`name_generic`), bus garage / maintenance / administration names flagged (`name_nonschool`).
- Addresses: street suffixes, directions, state and county routes (RT, CR) and ordinals standardized; house number split off; `street_vague` = no house number or a PO box.
- Grades (BCS): codes PreK = -1, K = 0, 1 ... 12. 2005: when grades 2 and 4 are present and 3 is not, grade 3 is added (`grade3_imputed`; `grade_set_raw` keeps the original).
- Districts: type words (UFSD, CSD = central school district, City SD, common, CHSD, BOCES) separated from the core name ("ALBANY CITY SD" = core "albany", type "city").

## What step 2 does
A BCS district takes the first rule that applies: BEDS code in the CCD of the same year, BEDS code in another CCD year, exact standardized name, fuzzy name with a shared ZIP, none.
A name match counts as a match even if the BEDS codes differ; both IDs are kept (`beds_district_12`, `ccd_beds_district_12`, `ccd_leaid`; `beds_agree`). Each row carries `name_sim` and `zip_overlap` as checks. `name_differs` marks code matches whose names disagree (accepted, both names kept); `data_csv/district_review.csv` lists only weak name matches, fuzzy matches and non-matches.

## Geocoding (`05_geocode_bcs.R`)
Every building in the matching universe is geocoded with the ArcGIS World Geocoder from R (`arcgisgeocode` package), from its street, city and ZIP (building names made no difference in a test). One point per building: `geo_lat`, `geo_long`, `geo_tier` (poi and address, a house number matched, are precise and score alike in the matching; street, where ArcGIS matched the street but not a house number, and postal, a ZIP centre, are coarse), the ArcGIS address type, score and matched address, `geo_dist_ccd_mi` (distance to the nearest CCD school of the district) and `geo_flag` (outside New York, or more than 25 miles from the district's schools). Answers are cached in `data/arcgis_cache.csv` (one row per unique street + city + ZIP), so a run cut short, for example by an expired token, resumes where it stopped, and a rerun with a full cache needs no token.
- Needs `install.packages(c("arcgisutils", "arcgisgeocode"))` once, and a token for the first run. Storing results uses the organisation's ArcGIS credits and its terms apply; the script sends `for_storage = TRUE`.
- Token: in the R session run `Sys.setenv(ARCGIS_TOKEN = "<token>")` (session only; never save a token in a file), or sign in with `arcgisutils::auth_code()` and `set_arc_token()`, then `source()` the script.
- `Rscript 05_geocode_bcs.R --test 20` geocodes 20 random addresses with the free non-storing service, with no token, to check the setup.
- **Reproducibility:** without the cache, a collaborator needs an ArcGIS account (and credits) to rerun this step. The cache can be shared only if the ArcGIS terms allow it.
- History: the first geocodes came from a hand-run ArcGIS Pro project (World Geocoder, 9,410 locations; 2025) linked to buildings by key, with a tidygeocoder (Census, OpenStreetMap) fallback for buildings it missed. The R version replaced both: in a 195-building test its points were within 0.25 mi of the ArcGIS Pro point for 93% of the buildings the Pro run had found precisely, and the buildings that only had a ZIP-centre point got street-level points. Those scripts and files were removed (they are in the git history before the geocoding change).

## Step 3: building-to-school table (`06_match_buildings.R`)
`data_csv/building_school_match.csv` has one row per kept BCS building-year: `ncessch`, `beds_school_12`, CCD school name, `confidence` (high / medium / low / propagated / none), `method`, `score`, `margin`,
`ncessch_alt` (other CCD schools at the same address: Middle/High buildings, campuses), `n_buildings_same_school`, `main_building`, `match_status` (matched / unmatched) and `unmatched_reason`.
School columns (`ncessch`, `beds_school_12`, CCD name, `score`, `margin`, `dist_mi`, ...) are filled only for matched buildings and describe the assigned school itself, including for propagated, elimination, hint and district-name matches. For buildings left unmatched (`confidence` none) the best-scoring candidate is kept in `rejected_ncessch`, `rejected_beds_school_12`, `rejected_ccd_school_name`, `rejected_score`, `rejected_margin` and `rejected_dist_mi`, for review only; do not use it as a match.
Caution: a medium match needs only a score of 40, with no margin over the runner-up. Where `margin` is under 10 (116 of the 211 scored medium matches in the 2015 validation, 385 of 969 overall) only 50% agree exactly with Ambali, against 95% when the margin is 10 or more; filter on `margin` for a stricter sample.
Scoring weights and rules are at the top of the script. Every building-school pair with its score components is in `building_school_candidates.csv`.
Validation (2015, never used for matching): `validation_ambali_2015.csv` compares with Ambali's BEDS school codes. His NCES IDs have errors (his Pine Bush Elementary carries a Guilderland school's ID).

## Grade-level links (`data_csv/building_school_links.csv`)
One row per building x CCD school on the same campus (same address, same street and ZIP, or within 0.2 miles) with overlapping grades. `link_type` = primary (best match) or campus; `grades_shared` are the grades
of the building that belong to that school. A Middle/High building next to a separate middle school and high school gets one row for each; students of grade g belong to the row whose `grades_shared` contains g.
Candidate schools also come from other CCD years (within 5) when a school is missing from the survey year's CCD (closed, renamed): `other_year` in the scoring, -3 points (a CCD school marked closed or inactive loses 5; the building-ID agreement no longer scores).

`grade_ambiguous` = at least one grade of the building is claimed by two schools of that building (listed in `grades_contested`).

## Default by elimination and hand review
After scoring and the cross-year propagation, a still-unmatched building takes the district's only CCD school with the same lowest and highest grade (`confidence = "elimination"`; needs the building's grades; not used for non-school names without permanent students).
Everything else stays unmatched for hand review: `data_csv/unmatched_review.csv` (one row per building with its facts, best candidate and score parts).

Other-year hint: a still-unmatched building whose district code + building ID was matched in another survey year takes that school (`confidence = "hint"`) when it is one school across those years, is in this year's candidate pool,
and nothing contradicts it (school number, level, grade overlap) while something supports it (name, or level together with grades). Rejected hints stay in `unmatched_review.csv` (`other_years_matched`, `hint_*`).

## Filters and last resort (latest)
- First filter in `03_standardize.R`: buildings whose only grades are PreK, Other and/or Ungraded are dropped.
- Last resort in `06_match_buildings.R`: a still-unmatched building takes its best-scoring candidate when that CCD school is named like the district ("PRATTSBURGH CENTRAL SCHOOL" in Prattsburgh CSD; no level word in its name, all its name words are in the district name; `confidence = "district_name"`).
  This covers one-school K-12 districts where "Main Building" means the whole campus.

## Where the files are
- `data_rds/`: the working files the scripts read and write (IDs keep their leading zeros as text). Use these in R.
- `data_csv/`: the same tables (plus the CCD codebook `.xlsx`) for looking at by hand. Open IDs as text in Excel, which drops leading zeros. The scripts never read these.
- `data/`: a cache only: `arcgis_cache.csv` (ArcGIS geocoder answers).
- Limits of `08_weight_sensitivity.R`: it re-scores only the scoring stage (not propagation, elimination, hints or district-name rules), and its baseline tier rule leaves out the non-school-name rule, so its tier counts differ slightly from the final table. Read it as sensitivity of scores, not of the final matches.
- Some helpers are still duplicated across scripts (grade codes, `parse_grades`, `beds_district_12`, the tier rule); to consolidate in the final cleanup before renv.
- `results/`: tables for the paper and supplement (score categories, match confidence by year, weight sensitivity). Made by `07_` and `08_`; not inputs to anything.
- `logs/match_log.csv` (long) and `logs/match_log_table.csv` (wide): counts through each step.

## Code layout
Run the scripts in order, from any folder (`Rscript 0N_name.R`); each reads the previous step's `data_rds/` files and sets up its own folders. Every script follows one layout
(purpose and dependencies at the top, libraries first, sections fenced with `## ====`). Functions live in `R/helper_functions/` (namespaced, no `library()` calls inside):

| File | What it holds |
|---|---|
| `match_log.R` | the match log (`log_init`, `log_start`, `log_add`, `log_add_years`, `log_render`) |
| `std_text.R`, `std_names.R`, `std_address.R`, `std_grades.R` | the standardizers (lookup tables at the top of each) |
| `bcs_exclusion.R`, `ccd_standardize.R` | exclusion rules for BCS records; standardizing one CCD year |
| `ccd_pull.R`, `ccd_codebook.R` | pulling and cleaning the CCD from the portal; building the Excel codebook |
| `district_matching.R` | step 2 district matching |
| `geo_helpers.R`, `geocode_arcgis.R` | distances and the New York bounding box; ArcGIS geocoding with a cache |
| `building_candidates.R`, `building_matching.R`, `building_outputs.R`, `ambali_validation.R` | step 3: candidate pool and scoring, matching rules, output tables, validation |
| `scoring_supplement.R`, `weight_sensitivity.R` | category counts for the supplement; re-scoring with other weights and cutoffs |

