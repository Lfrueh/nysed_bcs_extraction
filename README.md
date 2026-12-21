# NYSED Building Condition Survey, 2005-2015

Compiles the New York State Education Department (NYSED) Building Condition Survey (BCS) for 2005, 2010 and 2015
into one table of building characteristics per building and survey year, and links every building to a National
Center for Education Statistics (NCES) school from the Common Core of Data (CCD). The table was built to study how
indoor air quality (moisture, mold, ventilation) and heating and cooling conditions in school buildings change the
effect of PM2.5 and temperature on asthma.

## What the pipeline does

```
BCS 2005 + 2010 PDFs (8,716)          BCS 2015 spreadsheet
        |  01_extract_pdfs                 |
        |  Claude Haiku/Sonnet + checkbox reader      mapped to the same fields
        v                                  v
        runs/tables/merged_long.csv  (12,988 building-years x 188 fields)
        |
        |  02_identify_schools: exclusions, geocoding, matching to CCD schools
        v
        building_school_match   (8,267 building-years; 8,164 matched)
        |
        |  03_clean_data: recoding, harmonizing across years, flags
        v
        bcs_building_year       (8,267 rows x 425 columns)
```

| Folder | Does | Main output | Documentation |
|---|---|---|---|
| `01_extract_pdfs/` | Reads the 2005 and 2010 PDFs with Claude models (188 fields, a confidence label per value), reads checkbox marks directly from the PDF drawings, validates against 20 hand-extracted forms (2,900 cells), and adds the 2015 spreadsheet | `runs/tables/merged_long.csv`, `merged_wide.csv` (not tracked: see below) | `README.md`, `EXTRACTION_STEPS.md`, `data_dictionary_extraction.csv`, `schema/field_list.csv` |
| `02_identify_schools/` | Drops records that are not school buildings, standardizes names and addresses, matches districts, geocodes with ArcGIS, scores every building against every school in its district, and grades each match | `data_csv/building_school_match.csv` | `README.md`, `data_dictionary_matching.csv`, `results/supplement_*.csv` |
| `03_clean_data/` | Recodes and harmonizes the items across the three survey years, builds the flags (water intrusion, moisture, ventilation, HVAC), links the school match, runs checks | `data_csv/bcs_building_year.csv` (also `.rds`) | `README.md`, `data_dictionary.csv`, `results/variables_*.csv`, `PLAN.md` |

### Key numbers

| | 2005 | 2010 | 2015 | Total |
|---|---|---|---|---|
| BCS records (PDFs or spreadsheet rows) | 4,339 | 4,377 | 4,272 | 12,988 |
| Dropped before matching (BOCES, not instructional, only PreK / Other / Ungraded, no students and no grades, exact repeats) | 1,553 | 1,595 | 1,573 | 4,721 |
| Building-years in the final table | 2,786 | 2,782 | 2,699 | 8,267 |
| Matched to a CCD school | 2,734 | 2,756 | 2,674 | 8,164 (98.8%) |
| Unmatched | 52 | 26 | 25 | 103 |

### How the three stages link

Every building-year has one key, `bcs_id` = `year|file_name`, used in all three folders. `merged_long` holds the
extracted values, `building_school_match` links `bcs_id` to an NCES school ID (`ncessch`), and `bcs_building_year`
holds the harmonized variables with the match columns attached.

## Running it

1. **Get the inputs that are not in the repository** (see the box below): the 2005 and 2010 PDFs and the 2015
   spreadsheet from NYSED. Python 3 and R (4.5) are needed.
2. **One-time setup:** `01_extract_pdfs/00_setup.sh` (Python environment, R package check).
3. **Run a stage** with `./run_pipeline.sh extract | match | clean | all` from this folder. It runs only the free
   steps, in order, and stops at the first error. The paid extraction (`01_extract_pdfs/04_run_extraction.py`, about
   $130 for the full run) is never run by it; follow `01_extract_pdfs/README.md` for that.

Starting point without the PDFs or an API key: the `match` and `clean` stages need only
`01_extract_pdfs/runs/tables/merged_long.csv`. If you want to skip extraction, ask for it from the authors or use the
released copy `[add link]`.

### Not in the repository

| What | Why | Where it comes from |
|---|---|---|
| 2005 and 2010 survey PDFs (about 1.3 GB) | size | NYSED: https://www.nysed.gov/facilities-planning/building-condition-survey-and-visual-inspection |
| `01_extract_pdfs/BCS_2015/BCS_2015.xlsx` | has architect / engineer contact columns | same NYSED page |
| `01_extract_pdfs/runs/` (raw model output, merged tables, about 700 MB) | size | regenerate with `01_extract_pdfs/` (paid) or request the merged table |
| `01_extract_pdfs/validation_sample/handextraction_form.xlsx` | typed values include architect / engineer names, emails and phones | the validation record in `01_extract_pdfs/results/handextraction/` has those values removed |
| `02_identify_schools/from_Ambali_paper_2015.xlsx`, `data_csv/validation_ambali_2015.csv` | another author's data | the 2015 validation is skipped when missing |
| `02_identify_schools/data/arcgis_cache.csv` | ArcGIS terms limit sharing | step 05 queries ArcGIS again (needs an `ARCGIS_TOKEN`, uses credits) |
| `.env` | API key | copy `01_extract_pdfs/.env.example` |

### Personal information

The forms print the name, license number, phone and email of the architect or engineer who signed them. Those four
fields (`01_extract_pdfs/config/private_fields.csv`) are extracted but left out of `merged_long` and `merged_wide`,
and blanked in the hand-extraction results. Nothing in `03_clean_data` uses them.

## Reproducibility notes

- All scripts find their files with `here`, so run them from anywhere inside the repository.
- R package versions are not yet locked (`renv.lock` to be added once the code is final); the Python packages are
  listed in `01_extract_pdfs/requirements.txt`.
- The LLM extraction is not exactly repeatable (a new run may differ in a small share of cells); the shared
  `merged_long` table is the record of what was used.
