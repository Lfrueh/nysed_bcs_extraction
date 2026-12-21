#' Score each model against your hand extraction: every field of the 20
#' hand-extracted PDFs is compared after normalizing both sides. Free: no API
#' calls. Needs the filled-in hand-extraction form (03a) and
#' runs/tables/<model>_long.csv (06).
#' ================================================

#' Run:
#'   Rscript 07_score_handextraction.R                    # every scorable model table
#'   Rscript 07_score_handextraction.R claude-haiku-5-5   # one model
#'   Rscript 07_score_handextraction.R claude-haiku-5-5 \
#'     --form validation_sample/handextraction_form.xlsx
#'
#' Writes to results/handextraction/<model>/:
#'   cell_level.csv  every compared cell: hand value, model value, both
#'                   normalized, match, error type, confidence
#'   mismatches.csv  only the disagreements, for review (check each against the
#'                   PDF: the error may be in the hand entry)
#'   by_kind.csv  by_section.csv  by_year.csv  by_confidence.csv  by_variable.csv
#'   summary.txt     the headline numbers
#'
#' How a cell is compared (both sides are normalized first, so spacing and case
#' never count as errors):
#'   coded answers      mapped with config/code_map.csv (R/helper_functions/
#'                      codes.R); "Yes" = "Y", "S - Satisfactory" = "S"; a value
#'                      not in the table (NF) is compared as text
#'   building-use boxes Y if checked, N if not (an empty hand cell counts as N)
#'   numbers            compared as numbers (33,110 = 33110)
#'   checkbox lists     compared as sets (order and punctuation ignored;
#'                      Pre-K = PreK; none ticked = empty)
#'   text               case-insensitive, whitespace collapsed
#' An empty hand cell means the form left that line empty, so a model value
#' there counts as an error ("extra"). HVAC technology: "Variable Air Volume
#' (VAV)" (the 2005 box label) and "VAV" are treated as the same answer.
#' Error types: missed (hand has a value, model is empty), extra (hand empty,
#' model has a value), different (both have values and they differ).
#' `lenient_match` is TRUE when a mismatch disappears if only letters and digits
#' are compared (e.g. a hyphen or spacing difference): useful when reviewing
#' mismatches.

## ===============================================
#' Setup ----
## ===============================================

# Libraries ----
suppressPackageStartupMessages({
  library(openxlsx)
  library(dplyr)
  library(readr)
  library(tidyr)
  library(purrr)
  library(stringr)
  library(here)
})

# Paths and helpers ----
source(here("01_extract_pdfs", "R", "helper_functions", "csv_io.R"))
source(here("01_extract_pdfs", "R", "helper_functions", "private_fields.R"))
source(here("01_extract_pdfs", "R", "helper_functions", "codes.R"))
source(here("01_extract_pdfs", "R", "helper_functions", "normalize.R")) # norm_text, alnum, canon

# Command-line arguments ----
args <- commandArgs(TRUE)
form <- if ("--form" %in% args) {
  args[which(args == "--form") + 1]
} else {
  here("01_extract_pdfs", "validation_sample", "handextraction_form.xlsx")
}
models <- setdiff(args, c("--form", form))
if (!length(models)) {
  # Every *_long.csv with an `asked` column. merged_long.csv (10b) has none,
  # because it is already a merge of the models and its cells are not "asked"
  # per model, so it cannot be scored like one; skipping it lets a run with no
  # arguments finish instead of failing at the first such table.
  tables <- here("01_extract_pdfs", "runs", "tables") |>
    list.files(pattern = "_long\\.csv$", full.names = TRUE)
  has_asked <- map_lgl(tables, \(f) {
    header <- read_csv(f, n_max = 0, col_types = cols(), progress = FALSE)
    "asked" %in% names(header)
  })
  models <- tables[has_asked] |>
    basename() |>
    sub(pattern = "_long\\.csv$", replacement = "")
}

## ===============================================
#' Hand extraction ----
## ===============================================

cell_chr <- function(x) {
  x <- ifelse(is.na(x), "", as.character(x))
  trimws(x)
}

# Layout of the form sheets: PDF columns 6-15 (names in the header row), the
# schema path in column 16 and the field type in column 17
read_hand_sheet <- function(y) {
  d <- read.xlsx(
    form,
    sheet = y, startRow = 4, colNames = FALSE,
    skipEmptyRows = FALSE, na.strings = character()
  )
  hdr <- unlist(d[1, 6:15])
  d <- d[-1, ]
  1:10 |>
    map(\(k) {
      data.frame(
        year = y,
        file_name = sub("^[0-9]+\\. ", "", hdr[k]),
        path = as.character(d[[16]]),
        kind = as.character(d[[17]]),
        hand_raw = cell_chr(d[[5 + k]]),
        stringsAsFactors = FALSE
      )
    }) |>
    bind_rows()
}

hand <- c("2005", "2010") |>
  map(read_hand_sheet) |>
  bind_rows() |>
  filter(hand_raw != "(page missing)") |>
  mutate(hand_raw = if_else(hand_raw == "(blank)", "", hand_raw))
cat(sprintf(
  "hand extraction: %d cells (%d filled) on %d PDFs\n",
  nrow(hand), sum(hand$hand_raw != ""), n_distinct(hand$file_name)
))

## ===============================================
#' Score each model ----
## ===============================================

# Agreement rate per group. Groups are sorted like group_by() would, so the row
# order of the output files does not depend on the order of the cells.
rate <- function(d, by) {
  d |>
    summarise(
      cells = n(),
      agree = sum(match),
      pct = round(100 * mean(match), 1),
      .by = all_of(by)
    ) |>
    arrange(across(all_of(by)))
}

for (model in models) {
  long_file <- here("01_extract_pdfs", "runs", "tables", paste0(model, "_long.csv"))
  if (!file.exists(long_file)) {
    cat("no table for", model, "(run 06_build_tables.R)\n")
    next
  }
  long <- read_csv_chr(long_file, na = "")
  model_cells <- long |>
    filter(asked == "TRUE") |>
    select(year, file_name, path, model_raw = value_raw, confidence, flag_page_missing)

  # Compare ----
  # Partial tables (pdf_marks) score only their own PDFs and fields
  cells <- hand |>
    left_join(
      model_cells,
      by = join_by(year, file_name, path),
      relationship = "many-to-one"
    ) |>
    filter(file_name %in% model_cells$file_name, path %in% model_cells$path) |>
    mutate(
      hand_c = canon(kind, hand_raw),
      model_c = canon(kind, model_raw),
      match = hand_c == model_c,
      hand_blank = hand_c == "",
      model_blank = model_c == "",
      error_type = case_when(
        match ~ NA_character_,
        !hand_blank & model_blank ~ "missed",
        hand_blank & !model_blank ~ "extra",
        TRUE ~ "different"
      ),
      lenient_match = alnum(hand_c) == alnum(model_c),
      section = str_remove(path, "\\..*")
    )

  # Tables whose PDFs are not hand-extracted (batches, the 2015 spreadsheet)
  # have nothing to score
  if (!nrow(cells)) {
    cat("no hand-extracted PDFs in the", model, "table: skipped\n")
    next
  }

  # Export ----
  # Values of the person-identifying fields are blanked in the shared files;
  # the match flags stay, so counts and the by_* tables still reconcile
  private <- private_field_paths()
  cells_shared <- cells |>
    mutate(across(
      c(hand_raw, model_raw, hand_c, model_c),
      \(x) if_else(path %in% private, "[removed]", as.character(x))
    ))
  out_dir <- here("01_extract_pdfs", "results", "handextraction", model)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  cells_shared |>
    select(
      year, file_name, path, kind, section, hand_raw, model_raw, hand_c,
      model_c, match, error_type, confidence, lenient_match
    ) |>
    write_csv(file.path(out_dir, "cell_level.csv"), na = "")
  cells_shared |>
    filter(!match) |>
    select(
      year, file_name, path, hand_raw, model_raw, error_type, confidence,
      lenient_match
    ) |>
    arrange(path, file_name) |>
    write_csv(file.path(out_dir, "mismatches.csv"), na = "")

  by_kind <- cells |>
    rate("kind") |>
    arrange(pct)
  by_section <- cells |>
    rate("section") |>
    arrange(pct)
  by_year <- cells |>
    rate("year")
  # "(none)" groups the cells the model gave no confidence label for
  by_confidence <- cells |>
    mutate(confidence = if_else(is.na(confidence), "(none)", confidence)) |>
    rate("confidence")
  by_variable <- cells |>
    summarise(
      cells = n(),
      errors = sum(!match),
      pct = round(100 * mean(match), 1),
      .by = c(path, kind)
    ) |>
    arrange(path, kind) |>
    arrange(desc(errors), path)
  write_csv(by_kind, file.path(out_dir, "by_kind.csv"))
  write_csv(by_section, file.path(out_dir, "by_section.csv"))
  write_csv(by_year, file.path(out_dir, "by_year.csv"))
  write_csv(by_confidence, file.path(out_dir, "by_confidence.csv"))
  write_csv(by_variable, file.path(out_dir, "by_variable.csv"))

  # Headline numbers ----
  filled <- cells |>
    filter(!hand_blank)
  blank <- cells |>
    filter(hand_blank)
  summary_lines <- c(
    sprintf(
      "Model %s vs hand extraction: %d PDFs, %d cells",
      model, n_distinct(cells$file_name), nrow(cells)
    ),
    sprintf(
      "agreement, all cells:               %5.1f%%  (%d of %d)",
      100 * mean(cells$match), sum(cells$match), nrow(cells)
    ),
    sprintf(
      "agreement where hand has a value:   %5.1f%%  (%d of %d)",
      100 * mean(filled$match), sum(filled$match), nrow(filled)
    ),
    sprintf(
      "agreement where hand is empty:      %5.1f%%  (%d of %d)",
      100 * mean(blank$match), sum(blank$match), nrow(blank)
    ),
    sprintf(
      "agreement if letters/digits-only matches are counted: %5.1f%%",
      100 * mean(cells$match | cells$lenient_match)
    ),
    sprintf(
      paste0(
        "mismatches: %d  (missed %d, extra %d, different %d); ",
        "%d would match if only letters/digits were compared"
      ),
      sum(!cells$match),
      sum(cells$error_type %in% "missed"),
      sum(cells$error_type %in% "extra"),
      sum(cells$error_type %in% "different"),
      sum(!cells$match & cells$lenient_match)
    )
  )
  writeLines(summary_lines, file.path(out_dir, "summary.txt"))
  cat("\n", summary_lines, sep = "\n")
  cat("\nby kind:\n")
  print(as.data.frame(by_kind), row.names = FALSE)
  cat("\nby section:\n")
  print(as.data.frame(by_section), row.names = FALSE)
  cat("\nby model confidence label:\n")
  print(as.data.frame(by_confidence), row.names = FALSE)
}
