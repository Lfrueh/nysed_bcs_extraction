# NYSED Building Condition Survey: focused AI extraction

Extract a focused set of variables (188 fields) from the NYSED Building Condition Survey PDFs
(`BCS_2005/` 4,339 PDFs, `BCS_2010/` 4,377 PDFs) with a Claude model, with a confidence label on every value,
and decide which model to use. The variables are for studying whether indoor air quality changes the effect of
PM2.5 on asthma, and whether heating and cooling change the effect of temperature on asthma.

**Data.** The PDFs are not in the repository (too large), and neither is the 2015 spreadsheet (see `BCS_2015/README.md`). Download the zipped 2005 and 2010 folders from
https://www.nysed.gov/facilities-planning/building-condition-survey-and-visual-inspection
and unzip them into `BCS_2005/` and `BCS_2010/` in this folder. `runs/` (raw model outputs and merged tables) is also not tracked; the
steps below regenerate it, or keep a copy outside git.

## 1. Decision

**Use Haiku 5.5** with the validate-and-retry layer for the full run. Fall back to Sonnet 5.5 for the roughly 5% of
PDFs where Haiku still leaves fields out after retries. Skip Opus 5.5 (Fable 5.1 was left out to save money).

| | Haiku 5.5 | Sonnet 5.5 | Opus 5.5 |
|---|---|---|---|
| Agreement with hand extraction (2,900 cells, 20 PDFs) | 99.90% | 99.90% | 99.83% |
| Real model errors (rest are hand-entry/formatting differences) | 1 | 1 | 0 |
| Cost per PDF (measured) | $0.008 | $0.145 | $0.283 |
| Projected cost, all 8,716 PDFs, standard price | **$69** | $1,266 | $2,465 |
| Same, Batch API (half price, `--batch`) | $34 | $633 | $1,233 |

All three models are accurate to within noise on the hand-extracted PDFs, so the cheapest one wins. Haiku on every
PDF plus a Sonnet re-run of the PDFs where Haiku left keys missing is projected at about **$132** ($66 with the
Batch API). Caveats are in section 7: read them before trusting the decision.

## 2. Reproducing

R for everything except the paid API call (Python 3.9, `.venv/`; `00_setup.sh` and `requirements.txt`).
Put `ANTHROPIC_API_KEY=...` in `.env` (never in a script).

| Step | Script | Does | Cost |
|---|---|---|---|
| 01 | `01_make_schema.R` | builds `schema/bcs_schema.json` (188 fields, every value `{value, confidence}`), `field_list.csv` | free |
| 02 | `02_draw_sample.R` | scans PDF text for mold answers, draws the 20-PDF hand sample (4 mold-positive + 6 random per year) and a 100-PDF pilot list | free |
| 03a | `03a_make_validation_form.R` | builds `validation_sample/handextraction_form.xlsx` (rows in PDF order per year); never overwrites an existing form unless `--force` | free |
| 03b | `03b_carry_over_entries.R` | rebuilds the form after a layout change and copies your existing entries into it (the old copy is kept in `validation_sample/previous_forms/`, not tracked by git) | free |
| 04 | `04_run_extraction.py` | runs models over a PDF list; resumable; `--dry-run`, `--max-cost`, `--effort`; `--batch` uses the Batch API (half price, `bcs/batch.py`, needs `--confirm-spend` above 25 PDFs) | **paid** |
| 05 | `05_estimate_cost.py` | free token counts and cost estimate | free |
| 06 | `06_build_tables.R` | model JSON to `runs/tables/<model>_long.csv` / `_wide.csv`; applies `config/code_map.csv`; flags | free |
| 07 | `07_score_handextraction.R` | scores each model against the hand extraction | free |
| 08 | `08_compare_models.R` | accuracy, confidence, cross-model agreement, cost projection | free |
| 09 | `09_read_checkboxes.py` | reads checkbox groups exactly from the PDF drawings (building uses, non-instructional spaces, 2005 grades / HVAC technology / heat source); lists PDFs it could not read or find groups in (`runs/tables/pdf_marks_problems.csv`) | free |
| 10a | `10a_merge_sources.R` | chooses the value per cell (checkbox reader > Sonnet > Haiku): `runs/tables/merged_values.csv`, `merged_wide.csv`; stops if the checkbox-reader table does not cover every PDF Haiku read | free |
| 10b | `10b_flag_cells.R` | adds the flags (key missing, blank yes/no, Haiku-vs-Sonnet conflict, off-list, checkbox reader differs from a model): `runs/tables/merged_long.csv`; the reader disagreements to check by eye are in `results/marks_disagreements.csv` | free |
| 10c | `10c_pdf_status.R` | per-PDF status `merged_pdf_status.csv` and the Sonnet re-read lists in `config/` | free |
| 11 | `11_crosswalk_2015.R` | maps the columns of the NYSED 2015 spreadsheet (`BCS_2015/BCS_2015.xlsx`) to the schema fields (`config/crosswalk_2015.csv`); the two 2015 questions that merge older ones are kept as their own variables | free |
| 12 | `12_load_2015.R` | loads the 2015 spreadsheet into the same long/wide layout (`runs/tables/nysed_excel_2015_*.csv`); `10a_merge_sources.R` then adds it to the merged table | free |

Tests (free, canned answers, no API): `tests/test_extract_mock.py`, `tests/test_batch_mock.py`, `tests/test_read_checkboxes.py` (the checkbox reader on small synthetic forms; run with `.venv/bin/python tests/test_read_checkboxes.py`).

Other: `config/extraction_prompt.txt` (current prompt, v2; v1 in `config/prompt_history/`), `config/code_map.csv`,
`R/helper_functions/` (`csv_io.R` reads CSVs as text, `codes.R`, `normalize.R`, `validation_form.R` for 03a/03b, `read_sources.R` for 10a-10c), `bcs/` (extraction library), `tests/test_extract_mock.py` (free test of the retry layer with canned answers).

## 3. Design

- **Schema:** identification and occupancy, reviewer (architect/engineer firm), overall ratings, indoor air quality
  (mold, moisture, ventilation, IAQ plan), HVAC (seven systems), roof/wall/foundation/window/skylight leak and water
  flags, 2010 carpet, appearance, cleanliness, vermin. Fields that only one form year asks are marked in `field_list.csv`.
- **Extraction only, raw values kept.** Coded questions (yes/no, condition, ratings) are extracted as printed
  ("Yes", "S - Satisfactory", "NF"); `config/code_map.csv` maps them to Y/N/U/X etc. afterwards and unmapped values
  (NF, CF) stay as-is. Dates are kept as printed. Numbers are digits only.
- **Validate and retry** (`bcs/extract.py`): sections returned as strings are recovered, a malformed or flattened
  answer is repeated (at most twice), and fields the model left out are re-asked for only the missing sections. A text-layer
  page check records PDFs with missing pages. Flags in the tables: `key_missing`, `not_asked_but_filled`, `off_list`,
  `review_M`, `review_L`, `page_missing`.

## 4. Hand extraction (ground truth)

20 PDFs (10 per year), `validation_sample/`. The 2005 sheet was entered by hand. The 2010 cells for PDFs 5 to 10
were pre-filled from the PDF text layer and the drawn checkmarks by a script and then verified field by field by
the user.
All cells count as hand-extracted.
An audit of the hand entries against the PDFs found 23 wrong cells of 1,370 in 2005 and 6 of 514 in 2010
(`validation_sample/audit_2005_findings.csv`, `audit_2010_findings.csv`), all corrected in the form.

## 5. Results against the hand extraction (prompt v2)

Per-model detail: `results/handextraction/<model>/` (`mismatches.csv`, `by_kind.csv`, `by_section.csv`, ...);
summary tables: `results/model_comparison.csv`, `confidence_comparison.csv`, `cross_model.csv`, `cost_measured.csv`, `cost_projection.csv`.

- **Mismatches (11 distinct cells over the three models, 2,900 cells each):**
  - Mold "other areas, specify": the hand entry holds the PDF's comment text; the prompt tells models not to put comments there. All three disagree with the hand entry here.
  - Zip plus-four spacing (hand "13491 2006", PDF "13491 - 2006"; Opus writes "13491-2006"): formatting only.
  - Real model errors: Haiku left one visible-water-damage answer empty (Syracuse 5051); Sonnet dropped "NY" from "Jasper NY".
- **Confidence labels:** 97 to 99% of cells are labelled H. Cells labelled M were right 94 to 98% of the time (H: 99.9%), but
  M/L labels flagged only 1 of each model's 3 to 5 mismatches, so confidence alone does not find the errors.
- **Agreement between models:** all three agree on 2,893 of 2,900 cells and on every one of those they match the hand
  extraction; the other 7 cells are exactly the cells where any model is wrong. No error was shared by all three, so a
  disagreement between two models is a good review trigger (Haiku vs Sonnet disagree on 3 cells).
- **Haiku reliability (100-PDF pilot):** 100 of 100 PDFs completed; 50 needed one retry and 4 needed two; 5 PDFs still had
  fields missing after retries (flagged `key_missing`). Sonnet returned one malformed answer in its first run, repaired
  by the new re-ask logic. Opus needed no retries.

## 6. Cost

Measured with list prices (`bcs/config.py`; the Haiku cache-read price is an assumption). Sonnet and Opus ran with effort "low".
This pipeline so far: Haiku pilot (v1 prompt) $0.76 plus (v2 prompt) $0.79, Sonnet $3.17, Opus $5.66 (log: `runs/cost_log.csv`).
Check real spend in the Anthropic Console before a full run.

## 7. Caveats

- The comparison has 2,900 cells but most are easy (blank, 0, Y/N). The models make 0 to 1 real errors each, so
  accuracy cannot separate them; the choice rests on cost and reliability.
- Prompt v2 was written after reading the v1 errors on these same 20 PDFs, so its scores are somewhat optimistic.
  A small fresh hand extraction (about 10 more PDFs) would give an untouched test.
- The 2010 hand extraction is not fully independent (see section 4).
- Cost projections assume the sample is typical; Sonnet/Opus per-PDF costs come from 20 PDFs.
- Only the 20 hand-extracted PDFs were scored; the other 80 pilot PDFs only show completion, retries and cost.
- Batch mode was tested live on 4 new PDFs (2 per year): all completed on the first pass, about $0.004 per PDF, matching the $34 projection for the full set (a small sample). The full-run cost is still a projection.
- Free-text comment fields are extracted but were not hand-extracted (except cooling comments), so they are not scored.

## 8. Next steps

1. Build a fresh hand extraction of about 10 more PDFs to test prompt v2 untouched.
2. Review the cells where Haiku and Sonnet disagree (`conflict`, 253 cells).
3. Decide what to do with the 4,766 `blank_yn` cells that Sonnet also left blank (likely unanswered on the form); the clean table sets them to NA with the reason kept.

Done: Haiku full run, Sonnet fallback, Sonnet re-read of the blank yes/no PDFs, the 2015 spreadsheet, and the analysis table (`03_clean_data/`). A step-by-step account is in `EXTRACTION_STEPS.md`.

## 9. Tiered re-run: calibration on 80 pilot PDFs

Sonnet (Batch API, effort low) was run on the 80 pilot PDFs that have no hand extraction ($5.63, all 80 complete, no missing keys)
and compared with Haiku (`results/calibration_disagreements.csv`; verdicts checked against the PDFs in
`results/calibration_adjudication.csv`; trigger test in `results/tier_triggers.csv`).

- 13,240 cells compared: 100 differ (97 beyond formatting; 21 are comment/description text). 75 non-comment cells in 22 PDFs.
- Where checked against the PDFs, Sonnet was right in every case except Jericho 2005 grades, which both got wrong.
- 47 of the 75 are whole blocks Haiku left empty after retries (5 PDFs). The other 28 are individual cells, about 0.2% of cells.
- Triggers for a second look (Haiku's own flags): M/L confidence flags 2.2% of cells in 75 of 80 PDFs and catches 12 of the 75;
  a blank yes/no or rating catches 34 of 75 (16 PDFs); a missing key after retries catches 47 of 75 (5 PDFs); all together catch 67 of 75.
- Checkbox groups (grades, heat source) are the weakest field type for both models. The checkmarks are drawn shapes whose
  box positions are in the PDF, so they can be read exactly in code (as done for the hand extraction) at no cost.

## 10. Full run (Oct to Nov 2026)

| Stage | PDFs | Cost (batch, list prices) |
|---|---|---|
| Haiku pilot, standard API | 104 | $0.81 |
| Haiku Batch API, four random chunks (`config/full_run_chunk1-4.csv`) | 8,612 | $38.87 ($0.0045 per PDF; 5,629 of 8,616 finished on the first pass) |
| Sonnet Batch API, full re-extraction of PDFs where Haiku still had missing fields (`config/sonnet_fallback_missing_keys.csv`) | 367 | $26.51 ($0.072 per PDF; all complete, none missing keys) |
| Sonnet Batch API, re-read of PDFs with a blank yes/no or rating (`config/reread_blank_yn.csv`) | 1,478 | $100.98 (all complete; 37 needed a retry batch) |

Analysis table: `runs/tables/merged_wide.csv` (one row per PDF) and `merged_long.csv` (source and flags per value). The merge now covers 12,988 building-years and 2,156,283 cells from four sources: Haiku 1,090,487, Sonnet 295,887, the 2015 spreadsheet 713,424 and the exact checkbox reader 56,485.
Flags to handle: `blank_yn` (4,766 cells, all in PDFs where Sonnet also left the answer blank: 4,591 in 2005, 175 in 2010), `conflict` (Haiku vs Sonnet differ; 253 cells), `off_list` (636 cells). No PDFs remain on the re-read lists (`10c_pdf_status.R`).
Empty checkbox lists: in `merged_wide.csv` a list that was answered but has nothing ticked is written `(none ticked)`, so an empty cell (NA) always means no answer (group not found or key missing). `merged_long.csv` keeps the plain empty value and carries the same distinction in `flag_key_missing`, which is what `03_clean_data` reads.
Where Sonnet left a cell blank that Haiku answered (426 cells, mostly years, counts and comments), `10a_merge_sources.R` keeps Haiku's answer and marks `flag_sonnet_blank` (a note, not an error): in the PDF text layer 93% of the longer Haiku values were found, against 33% for a value from another PDF.

## 11. 2015 (NYSED spreadsheet)

The 2015 survey comes as a spreadsheet (`BCS_2015/BCS_2015.xlsx`, 4,413 rows, 748 columns), so there is no PDF extraction for it. It is mapped
to the same fields (167 of the schema's 188 map 1:1; 23 have no 2015 question) and appended to the merged table with year 2015 and source
`nysed_excel_2015`. 4,272 buildings are loaded; 141 rows were never submitted and are left out (`runs/tables/nysed_excel_2015_not_submitted.csv`).
Differences to keep in mind:
- 2015 asks "mold visible or odors" and "fresh air intake location" as single questions. They are the variables
  `mold_visible_or_odors_2015` and `fresh_air_intake_location_2015` (flag `flag_question_differs`); `stains_mold_water_damage` and `intake_near_*` are empty for 2015.
- Checkbox options are one column each in 2015; they are converted to Y/N or to the same "; "-joined lists. Heat source has extra options (unit ventilation, geothermal, biomass, electric); mold location has "Ventilation system".
- Grades housed is free text; 84 strings could not be parsed and are flagged `off_list` (raw text kept).
- Some building keys repeat (double submissions, or one facility number used for two buildings): all rows are kept and `file_name` carries the sheet row number. Link buildings across years with `identification.beds_district_code` and `identification.building_id`.
- 2015 has 558 columns that are not used (`config/columns_2015_unmapped.csv`).


## Shared tables and people's details

The forms print the name, license number, phone and email of the architect or engineer who signed them. These four
fields (`config/private_fields.csv`) are extracted like the rest, but every table meant for sharing leaves them out:
`merged_long.csv` and `merged_wide.csv` drop them, and the hand-extraction files in `results/handextraction/` show
`[removed]` in their value columns (the match flags stay, so the counts still reconcile). The hand-entered form
(`validation_sample/handextraction_form.xlsx`) holds the typed values, so it is not tracked.
