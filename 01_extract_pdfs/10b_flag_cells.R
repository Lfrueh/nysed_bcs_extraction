#' Add the review flags to the merged cells and write the final merged table.
#' Free: no API calls. Needs 10a_merge_sources.R (merged_values.csv) and the
#' source tables it read. Run: Rscript 10b_flag_cells.R
#' ================================================

#' Writes runs/tables/merged_long.csv: one row per PDF x field with value_raw,
#' value_clean, confidence, source and the flags
#'   flag_key_missing  Haiku left the key out after retries and no better
#'                     source has the value
#'   flag_blank_yn     Haiku left a yes/no or rating blank where the form
#'                     should have one
#'   conflict          Haiku and Sonnet both answered and differ
#'   flag_off_list     a coded answer not in config/code_map.csv
#'   flag_marks_differs  the checkbox reader (pdf_marks) won the cell, but
#'                     Haiku or Sonnet gave a different non-blank answer.
#'                     The reader decides "ticked" from drawn marks, so a
#'                     missed or false tick would show up here; the PDF page
#'                     must be checked by eye (results/marks_disagreements.csv)
#'   flag_sonnet_blank Sonnet left the cell blank, Haiku answered, and Haiku's
#'                     answer was kept (a value is present; the flag is a note)
#'   flag_question_differs  the 2015 question differs from 2005/2010 (see
#'                     11_crosswalk_2015.R)

## ===============================================
#' Setup ----
## ===============================================

# Libraries ----
suppressPackageStartupMessages({
  library(dplyr)
  library(stringr)
  library(readr)
  library(here)
})

# Paths and helpers ----
source(here("01_extract_pdfs", "R", "helper_functions", "csv_io.R"))
source(here("01_extract_pdfs", "R", "helper_functions", "private_fields.R"))
source(here("01_extract_pdfs", "R", "helper_functions", "read_sources.R"))
source(here("01_extract_pdfs", "R", "helper_functions", "codes.R"))
source(here("01_extract_pdfs", "R", "helper_functions", "normalize.R")) # canon

TABLE_DIR <- here("01_extract_pdfs", "runs", "tables")

# Inputs ----
values <- read_csv_chr(file.path(TABLE_DIR, "merged_values.csv"), na = "") |>
  mutate(usable = as.logical(usable))
src_rows <- read_source_rows(TABLE_DIR)

## ===============================================
#' Conflict between Haiku and Sonnet ----
## ===============================================

haiku <- src_rows |>
  filter(source == "claude-haiku-5-5") |>
  select(
    all_of(KEY),
    haiku_value = value_clean,
    haiku_raw = value_raw
  )
sonnet <- src_rows |>
  filter(source == "claude-sonnet-5-5") |>
  select(all_of(KEY), sonnet_value = value_clean, sonnet_raw = value_raw)

# Conflict: Haiku and Sonnet both answered and differ. Both sides are compared
# from their raw answers (canon() does the cleaning), so neither has been
# cleaned by a different route. The checkbox reader is left out: its marks are
# compared with the models below instead
m <- values |>
  left_join(haiku, by = join_by(year, file_name, path), relationship = "many-to-one") |>
  left_join(sonnet, by = join_by(year, file_name, path), relationship = "many-to-one") |>
  mutate(
    conflict = !is.na(haiku_value) | !is.na(haiku_raw),
    conflict = conflict &
      !is.na(sonnet_value) &
      source != "pdf_marks" &
      canon(kind, ifelse(is.na(haiku_raw), "", haiku_raw)) !=
        canon(kind, ifelse(is.na(sonnet_raw), "", sonnet_raw))
  )

## ===============================================
#' Checkbox reader vs the models ----
## ===============================================

# The reader outranks both models, so a tick it misses (or invents) silently
# overrides a model answer. Compared only where a model gave a non-blank
# answer: a blank model answer says nothing about the reader. Each side is
# put through canon() first so spelling variants of the labels agree.
model_differs <- function(kind, marks_raw, model_raw, path = "", year = "") {
  answered <- !is.na(model_raw) & nzchar(trimws(model_raw))
  a <- canon(kind, marks_raw)
  b <- canon(kind, model_raw)
  # Known bug of the 2005 form: grade 3 was never marked, even for elementary
  # schools, so a grade-3-only difference is not a reader error
  g3 <- path == "occupancy_and_use.grades_housed" & year == "2005"
  drop3 <- \(x) gsub("^3,|,3(?=,|$)|^3$", "", x, perl = TRUE)
  a[g3] <- drop3(a[g3])
  b[g3] <- drop3(b[g3])
  answered & a != b
}

# canon() is slow, so only the reader's own cells are compared
m$marks_differs_haiku <- FALSE
m$marks_differs_sonnet <- FALSE
from_marks <- m$source == "pdf_marks"
m$marks_differs_haiku[from_marks] <- model_differs(
  m$kind[from_marks], m$value_raw[from_marks], m$haiku_raw[from_marks],
  m$path[from_marks], m$year[from_marks]
)
m$marks_differs_sonnet[from_marks] <- model_differs(
  m$kind[from_marks], m$value_raw[from_marks], m$sonnet_raw[from_marks],
  m$path[from_marks], m$year[from_marks]
)
m$flag_marks_differs <- m$marks_differs_haiku | m$marks_differs_sonnet

## ===============================================
#' Blank yes/no flag ----
## ===============================================

# Computed from Haiku's own answer, whichever source finally supplied the
# value. A block answered "no" on its `present` question is not expected to
# have the other answers.
haiku_rows <- src_rows |>
  filter(source == "claude-haiku-5-5")
present <- haiku_rows |>
  filter(str_detect(path, "\\.present$")) |>
  transmute(
    year,
    file_name,
    block = str_remove(path, "\\.present$"),
    absent = tolower(substr(trimws(value_raw), 1, 1)) %in% "n"
  )
haiku_rows <- haiku_rows |>
  mutate(block = str_remove(path, "\\.[^.]+$")) |>
  left_join(
    present,
    by = join_by(year, file_name, block),
    relationship = "many-to-one"
  ) |>
  mutate(
    blank_yn = is.na(value_raw) &
      kind %in% c("yn", "gfp", "overall") &
      flag_key_missing != "TRUE" &
      !str_detect(path, "other_iaq_plan|rescue_windows|\\.present$") &
      !(absent %in% TRUE)
  )

## ===============================================
#' Final flags and export ----
## ===============================================

long <- m |>
  left_join(
    haiku_rows |> select(all_of(KEY), haiku_blank_yn = blank_yn),
    by = join_by(year, file_name, path),
    relationship = "many-to-one"
  ) |>
  mutate(
    flag_key_missing = flag_key_missing == "TRUE" & usable == FALSE,
    flag_blank_yn = haiku_blank_yn %in% TRUE,
    flag_off_list = flag_off_list == "TRUE",
    flag_sonnet_blank = flag_sonnet_blank %in% "TRUE",
    flag_marks_differs = flag_marks_differs %in% TRUE,
    flag_question_differs = flag_question_differs %in% "TRUE"
  ) |>
  select(
    year, file_name, path, kind, value_raw, value_clean, confidence, source,
    flag_key_missing, flag_blank_yn, conflict, flag_off_list,
    flag_sonnet_blank, flag_marks_differs, flag_question_differs
  )
# person-identifying fields (architect / engineer contact details) are left out
# of the shared long table; 03_clean_data does not use them
long <- filter(long, !path %in% private_field_paths())
write_csv(long, file.path(TABLE_DIR, "merged_long.csv"), na = "")

# Pages to check by eye ----
# Where on the form each reader field sits (technology and heat source are in
# the HVAC part, on a later page that varies by PDF)
marks_review <- m |>
  filter(flag_marks_differs) |>
  transmute(
    year, file_name, path,
    marks = value_raw,
    haiku = haiku_raw,
    sonnet = sonnet_raw,
    differs_from = case_when(
      marks_differs_haiku & marks_differs_sonnet ~ "haiku + sonnet",
      marks_differs_haiku ~ "haiku",
      .default = "sonnet"
    ),
    where_on_form = if_else(
      str_detect(path, "^hvac\\."), "HVAC section (technology / heat source)",
      "page 1"
    )
  ) |>
  arrange(path, year, file_name)
dir.create(here("01_extract_pdfs", "results"), showWarnings = FALSE)
write_csv(marks_review, here("01_extract_pdfs", "results", "marks_disagreements.csv"), na = "")

cat(sprintf(
  "flagged %d cells: key_missing %d, blank_yn %d, conflict %d, off_list %d, sonnet_blank (Haiku kept) %d, marks_differs %d\n",
  nrow(long),
  sum(long$flag_key_missing), sum(long$flag_blank_yn), sum(long$conflict),
  sum(long$flag_off_list), sum(long$flag_sonnet_blank),
  sum(long$flag_marks_differs)
))
