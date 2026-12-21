#' Build the hand-extraction form: a spreadsheet you fill in from the 20 sample
#' PDFs (one column per PDF, one row per field, one sheet per form year). The
#' form never shows model output, so the hand extraction is blind.
#' Needs 01_make_schema.R (schema/field_list.csv) and 02_draw_sample.R
#' (config/validation_sample.csv). Run: Rscript 03a_make_validation_form.R
#' ================================================

#' Writes validation_sample/handextraction_form.xlsx
#'        (sheets: Instructions, Sample, 2005, 2010)
#' and config/handextract_variables.csv, which lists the fields that go into the
#' form: edit its `include` column (1/0), then re-run to regenerate the form.
#' The layout and workbook code is in R/helper_functions/validation_form.R.
#'
#' Coded fields have a drop-down of the standard codes; any other typed value
#' (what is printed, e.g. NF, CF) is accepted without a warning (openxlsx
#' cannot set warning-style validation). Checkbox groups are ONE row: type the
#' ticked boxes comma-separated. Free-text comment fields are left out by
#' default (include = 0).
#'
#' SAFETY: if a form already exists it is never overwritten (it may hold your
#' entries); a fresh blank form is written to handextraction_form_NEW_blank.xlsx
#' instead. Option:
#'   --force       overwrites the existing form
#' To rebuild the form AND keep your entries, use 03b_carry_over_entries.R.

## ===============================================
#' Setup ----
## ===============================================

# Libraries ----
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(here)
})

# Paths and helpers ----
source(here("01_extract_pdfs", "R", "helper_functions", "csv_io.R"))
source(here("01_extract_pdfs", "R", "helper_functions", "validation_form.R"))

OUT_DIR <- here("01_extract_pdfs", "validation_sample")
VARS_CSV <- here("01_extract_pdfs", "config", "handextract_variables.csv")
args <- commandArgs(TRUE)

# Inputs ----
all_fields <- read_csv_chr(here("01_extract_pdfs", "schema", "field_list.csv"))
val_sample <- read_csv_chr(here("01_extract_pdfs", "config", "validation_sample.csv"))

if ("--carry-over" %in% args) {
  cli::cli_abort(c(
    "--carry-over moved to its own script.",
    i = "Run Rscript 03b_carry_over_entries.R"
  ))
}

## ===============================================
#' Which fields go in the form ----
## ===============================================

# Kept as edited by hand once it exists
if (!file.exists(VARS_CSV)) {
  all_fields |>
    transmute(
      path,
      kind,
      include = as.integer(kind != "comment"),
      reason = if_else(
        kind == "comment",
        "free-text comment, skipped by default",
        ""
      )
    ) |>
    write_csv(VARS_CSV)
  cat(
    "wrote", VARS_CSV,
    ": edit the `include` column (1/0) to change what the form asks\n"
  )
}
vars <- read_csv_chr(VARS_CSV)

# Fields added to the schema since the list was written
new_fields <- all_fields |>
  filter(!path %in% vars$path)
if (nrow(new_fields)) {
  vars |>
    bind_rows(
      new_fields |>
        transmute(
          path,
          kind,
          # the CSV is read as text, so keep the new rows text too
          include = as.character(as.integer(kind != "comment")),
          reason = "added to the schema later"
        )
    ) |>
    write_csv(VARS_CSV)
  cat(
    "added to", basename(VARS_CSV), ":",
    paste(new_fields$path, collapse = ", "), "\n"
  )
}
fields <- read_form_fields(here("01_extract_pdfs"))

## ===============================================
#' Workbook ----
## ===============================================

wb <- build_form_workbook(
  fields, val_sample,
  machine_filled = file.path(OUT_DIR, "machine_filled_2010.csv")
)

## ===============================================
#' Export ----
## ===============================================

# Never overwrite a form that may hold entries, unless --force
dir.create(OUT_DIR, showWarnings = FALSE)
out <- file.path(OUT_DIR, "handextraction_form.xlsx")
if (file.exists(out) && !"--force" %in% args) {
  cat(out, "already exists and was NOT touched (it may hold your entries).\n")
  out <- file.path(OUT_DIR, "handextraction_form_NEW_blank.xlsx")
  cat(
    "Wrote a fresh blank form to", basename(out),
    "instead; use 03b_carry_over_entries.R to rebuild and keep your entries,",
    "or --force to overwrite.\n"
  )
}
openxlsx::saveWorkbook(wb, out, overwrite = TRUE)
cat("wrote", out, "\n")
