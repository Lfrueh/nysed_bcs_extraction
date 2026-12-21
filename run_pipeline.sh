#!/bin/bash
# Runs the free parts of the pipeline in order. Usage (from the repository root):
#   ./run_pipeline.sh extract   # 01_extract_pdfs: tables from the model outputs already in runs/ (no API calls)
#   ./run_pipeline.sh match     # 02_identify_schools: BCS buildings -> CCD schools
#   ./run_pipeline.sh clean     # 03_clean_data: building-year table, checks, dictionary
#   ./run_pipeline.sh all       # extract, match and clean
# The paid extraction (01_extract_pdfs/04_run_extraction.py) is never run here: see
# 01_extract_pdfs/README.md. Stops at the first error.
set -e
cd "$(dirname "$0")"

run_r() { echo "== Rscript $1"; (cd "$(dirname "$1")" && Rscript "$(basename "$1")"); }

stage_extract() {
  # Needs runs/ from step 04 and the PDFs in BCS_2005/ and BCS_2010/
  # (and BCS_2015/BCS_2015.xlsx for the 2015 steps)
  run_r 01_extract_pdfs/06_build_tables.R
  echo "== python 09_read_checkboxes.py"
  (cd 01_extract_pdfs && .venv/bin/python 09_read_checkboxes.py)
  run_r 01_extract_pdfs/11_crosswalk_2015.R
  run_r 01_extract_pdfs/12_load_2015.R
  run_r 01_extract_pdfs/10a_merge_sources.R
  run_r 01_extract_pdfs/10b_flag_cells.R
  run_r 01_extract_pdfs/10c_pdf_status.R
}

stage_match() {
  # Step 02 needs internet (Education Data Portal); step 05 needs ARCGIS_TOKEN
  # unless data/arcgis_cache.csv covers every address (see 02_identify_schools/README.md)
  for f in 01_bcs_ids 02_pull_ccd_educationdata 03_standardize 04_match_districts \
           05_geocode_bcs 06_match_buildings 07_scoring_supplement 09_scoring_criteria_table; do
    run_r "02_identify_schools/$f.R"
  done
  # Weight sensitivity uses the 2015 validation table, which needs the Ambali file
  if [ -f 02_identify_schools/data_csv/validation_ambali_2015.csv ]; then
    run_r 02_identify_schools/08_weight_sensitivity.R
  else
    echo "skipping 08_weight_sensitivity.R (needs the Ambali validation table)"
  fi
}

stage_clean() {
  for f in 01_pivot_and_flag 02_harmonize_variables 03_link_schools 04_checks \
           05_data_dictionary 07_variable_table; do
    run_r "03_clean_data/$f.R"
  done
}

case "${1:-}" in
  extract) stage_extract ;;
  match)   stage_match ;;
  clean)   stage_clean ;;
  all)     stage_extract; stage_match; stage_clean ;;
  *) echo "usage: $0 extract|match|clean|all"; exit 1 ;;
esac
