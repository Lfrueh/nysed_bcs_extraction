#' Summarise the merged table per PDF and write the lists of PDFs that still
#' need a Sonnet re-read. Free: no API calls. Needs 10b_flag_cells.R
#' (merged_long.csv) and the source tables. Run: Rscript 10c_pdf_status.R
#' ================================================

#' Writes runs/tables/merged_pdf_status.csv: one row per PDF with cells per
#' source, flags, and whether a Sonnet re-read is still wanted; and the lists
#' for the re-read tier (config/):
#'   reread_missing_keys.csv  PDFs where the value still comes from a Haiku
#'                            answer with missing fields
#'   reread_blank_yn.csv      PDFs where Haiku left a yes/no or rating blank
#'                            (only those not yet re-read with Sonnet)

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
source(here("01_extract_pdfs", "R", "helper_functions", "read_sources.R"))

TABLE_DIR <- here("01_extract_pdfs", "runs", "tables")

# Inputs ----
long <- read_csv_chr(file.path(TABLE_DIR, "merged_long.csv"), na = "") |>
  mutate(across(c(flag_key_missing, flag_blank_yn, conflict), as.logical))
src_rows <- read_source_rows(TABLE_DIR)

## ===============================================
#' Status per PDF ----
## ===============================================

# A PDF counts as re-read if Sonnet has any answer for it, even when Haiku's
# value was finally kept for some cells
has_sonnet <- unique(
  paste(src_rows$year, src_rows$file_name)[src_rows$source == "claude-sonnet-5-5"]
)
status <- long |>
  summarise(
    cells = n(),
    from_nysed_excel_2015 = sum(source == "nysed_excel_2015"),
    from_pdf_marks = sum(source == "pdf_marks"),
    from_sonnet = sum(source == "claude-sonnet-5-5"),
    from_haiku = sum(source == "claude-haiku-5-5"),
    key_missing = sum(flag_key_missing),
    blank_yn = sum(flag_blank_yn),
    conflicts = sum(conflict),
    .by = c(year, file_name)
  ) |>
  arrange(year, file_name) |>
  mutate(
    sonnet_read = paste(year, file_name) %in% has_sonnet,
    needs_sonnet_for_missing_keys = key_missing > 0 & !sonnet_read,
    needs_sonnet_for_blank_yn = blank_yn > 0 & !sonnet_read
  )

## ===============================================
#' Exports ----
## ===============================================

write_csv(status, file.path(TABLE_DIR, "merged_pdf_status.csv"))
status |>
  filter(needs_sonnet_for_missing_keys) |>
  select(year, file_name) |>
  write_csv(here("01_extract_pdfs", "config", "reread_missing_keys.csv"))
status |>
  filter(needs_sonnet_for_blank_yn) |>
  select(year, file_name) |>
  write_csv(here("01_extract_pdfs", "config", "reread_blank_yn.csv"))

cat(sprintf(
  "merged: %d PDFs, %d cells. Source of the values: %s\n",
  nrow(status),
  nrow(long),
  paste(names(table(long$source)), table(long$source), sep = " ", collapse = "; ")
))
cat(sprintf(
  paste0(
    "PDFs with missing keys still to re-read: %d | ",
    "PDFs with a blank yes/no still to re-read: %d | ",
    "Haiku-vs-Sonnet conflicts: %d\n"
  ),
  sum(status$needs_sonnet_for_missing_keys),
  sum(status$needs_sonnet_for_blank_yn),
  sum(long$conflict)
))
