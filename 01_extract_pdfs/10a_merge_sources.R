#' Merge the sources into one analysis table, keeping track of where every
#' value came from. Free: no API calls. Needs the tables from 06
#' (<model>_long.csv), 09_read_checkboxes.py (pdf_marks_long.csv) and
#' 12_load_2015.R (nysed_excel_2015_long.csv).
#' Run: Rscript 10a_merge_sources.R, then 10b_flag_cells.R, 10c_pdf_status.R
#' ================================================

#' Sources, best first (a value is taken from the first source that has it for
#' that PDF and field):
#'   pdf_marks          checkboxes read exactly from the PDF drawings (09):
#'                      building uses, non-instructional spaces, 2005 grades /
#'                      HVAC technology / heat source
#'   claude-sonnet-5-5  where Sonnet was run on the PDF (the re-read tier)
#'   claude-haiku-5-5   the first tier, every PDF
#'   nysed_excel_2015   the 2015 survey, loaded from the NYSED spreadsheet
#'                      (12_load_2015.R); year 2015 only
#' Re-run 10a, 10b and 10c whenever a new source arrives (for example the
#' Sonnet re-read after Nov 4); nothing is overwritten upstream, so analyses
#' only need to read the merged table again.
#'
#' This script only chooses the value; the flags are added by 10b_flag_cells.R
#' and the per-PDF status by 10c_pdf_status.R.
#'
#' Writes to runs/tables/:
#'   merged_values.csv  one row per PDF x field: the chosen value and its
#'                      source (input of 10b; no flags yet). Where Sonnet left
#'                      a cell blank that Haiku answered, Haiku's answer is
#'                      kept (flag_sonnet_blank)
#'   merged_wide.csv    one row per PDF, one column per field (value_clean).
#'                      An answered but empty checkbox list is "(none ticked)";
#'                      NA means no answer (not found / key missing)

## ===============================================
#' Setup ----
## ===============================================

# Libraries ----
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(here)
})

# Paths and helpers ----
source(here("01_extract_pdfs", "R", "helper_functions", "csv_io.R"))
source(here("01_extract_pdfs", "R", "helper_functions", "private_fields.R"))
source(here("01_extract_pdfs", "R", "helper_functions", "read_sources.R"))

TABLE_DIR <- here("01_extract_pdfs", "runs", "tables")

# Source tables ----
src_rows <- read_source_rows(TABLE_DIR)
cat(
  "sources:",
  paste(
    sprintf(
      "%s (%d PDFs)",
      SOURCES,
      map_int(SOURCES, \(s) {
        n_distinct(paste(src_rows$year, src_rows$file_name)[src_rows$source == s])
      })
    ),
    collapse = "; "
  ),
  "\n"
)

## ===============================================
#' Check the checkbox-reader table is current ----
## ===============================================

# pdf_marks_long.csv is written by a Python script and carries no link to the
# PDFs it was built from. A stale or partial table would otherwise merge
# silently, and the reader outranks both models, so stop instead.
pdf_id <- \(rows, s) unique(paste(rows$year, rows$file_name)[rows$source == s])
missing_marks <- setdiff(pdf_id(src_rows, "claude-haiku-5-5"), pdf_id(src_rows, "pdf_marks"))
if (length(missing_marks) > 0) {
  stop(
    length(missing_marks), " PDFs have Haiku rows but no checkbox-reader rows ",
    "(e.g. ", missing_marks[1], "). Re-run 09_read_checkboxes.py on the full list."
  )
}
marks_file <- file.path(TABLE_DIR, "pdf_marks_long.csv")
reader_script <- here("01_extract_pdfs", "09_read_checkboxes.py")
if (file.mtime(marks_file) < file.mtime(reader_script)) {
  warning(
    "pdf_marks_long.csv is older than 09_read_checkboxes.py; re-run the reader ",
    "if the script changed how marks are read.", call. = FALSE
  )
}

## ===============================================
#' Choose the value per cell ----
## ===============================================

# Best-ranked usable source; if none is usable keep the best-ranked row (10b
# flags it key_missing)
chosen <- src_rows |>
  arrange(across(all_of(KEY)), desc(usable), rank) |>
  slice(1, .by = all_of(KEY))

# Sonnet sometimes leaves a cell blank that Haiku answered (about 430 cells,
# mostly years, counts and comments). Checking Haiku's answers against the PDF
# text layer found them in the text 93% of the time (33% by chance for a value
# from another PDF), so Haiku's answer is kept and the cell is marked
# flag_sonnet_blank instead of letting a blank override it.
is_blank <- \(x) is.na(x) | x == ""
# Not for checkbox / text lists: there Sonnet's empty answer is a real answer
# ("none ticked"), so it must not be replaced by Haiku's list
LIST_KINDS <- c("checkbox_list", "list_text")
haiku_kept <- chosen |>
  filter(
    source == "claude-sonnet-5-5", is_blank(value_raw),
    !kind %in% LIST_KINDS
  ) |>
  select(all_of(KEY)) |>
  inner_join(
    src_rows |> filter(source == "claude-haiku-5-5", usable, !is_blank(value_raw)),
    by = join_by(year, file_name, path), relationship = "one-to-one"
  ) |>
  mutate(flag_sonnet_blank = TRUE)
chosen <- chosen |>
  anti_join(haiku_kept, by = join_by(year, file_name, path)) |>
  mutate(flag_sonnet_blank = FALSE) |>
  bind_rows(haiku_kept)

# Only 11 / 12 write this column, so older tables may lack it
if (!"flag_question_differs" %in% names(chosen)) {
  chosen$flag_question_differs <- NA_character_
}

## ===============================================
#' Exports ----
## ===============================================

# The source's own flags are carried through so 10b needs only this table plus
# the sources
values <- chosen |>
  select(
    all_of(KEY), kind, value_raw, value_clean, confidence, source, usable,
    flag_key_missing, flag_off_list, flag_question_differs, flag_sonnet_blank
  )
write_csv(values, file.path(TABLE_DIR, "merged_values.csv"), na = "")

# In the wide table a blank list is ambiguous: "nothing ticked" (a real answer)
# and "not found" (no answer) are both empty. Spell out the first so NA only
# means no answer. merged_long.csv, which 03_clean_data reads, is unchanged and
# keeps the distinction in flag_key_missing.
wide <- values |>
  mutate(value_clean = if_else(
    kind %in% LIST_KINDS & usable & is_blank(value_clean),
    "(none ticked)", value_clean
  )) |>
  # person-identifying fields are left out of the shared wide table
  filter(!path %in% private_field_paths()) |>
  select(year, file_name, path, value_clean) |>
  pivot_wider(names_from = path, values_from = value_clean)
write_csv(wide, file.path(TABLE_DIR, "merged_wide.csv"), na = "")

cat(sprintf(
  "chose %d cells on %d PDFs. Source of the values: %s\n",
  nrow(values),
  n_distinct(values$year, values$file_name),
  paste(names(table(values$source)), table(values$source), sep = " ", collapse = "; ")
))
