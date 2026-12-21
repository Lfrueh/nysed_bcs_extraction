#' Turn the saved model outputs (runs/<model>/<year>/*.json) into long and wide
#' tables, mapping coded answers to standard codes and adding quality flags.
#' Free: no API calls. Needs the model runs from 04_run_extraction.py and
#' schema/field_list.csv (01_make_schema.R).
#' ================================================

#' Run:
#'   Rscript 06_build_tables.R                    # every model folder in runs/
#'   Rscript 06_build_tables.R claude-haiku-5-5   # just one
#'
#' Writes, per model, to runs/tables/:
#'   <model>_long.csv  one row per PDF x field: value_raw (exactly what the
#'                     model returned), confidence, value_clean (coded questions
#'                     mapped to Y/N/U/X, E/S/U/N/X, G/F/P/U/X via
#'                     config/code_map.csv; anything not in the table is kept
#'                     as-is), and flags
#'   <model>_wide.csv  one row per PDF, one column per field, value_clean
#' Flags (value_raw is never overwritten):
#'   key_missing           the form year asks this field but the model left the
#'                         key out entirely
#'   not_asked_but_filled  the model gave a value for a field this form year
#'                         does not ask
#'   off_list              a coded answer that is not in code_map.csv (kept
#'                         as-is, e.g. NF)
#'   review_M / review_L   the model's own confidence was M or L
#'   page_missing          the PDF text layer lacks this field's section (from
#'                         the page check)

## ===============================================
#' Setup ----
## ===============================================

# Libraries ----
suppressPackageStartupMessages({
  library(jsonlite)
  library(dplyr)
  library(readr)
  library(tidyr)
  library(purrr)
  library(stringr)
  library(here)
})

# Paths, helpers, inputs ----
source(here("01_extract_pdfs", "R", "helper_functions", "csv_io.R"))
source(here("01_extract_pdfs", "R", "helper_functions", "codes.R"))

TABLE_DIR <- here("01_extract_pdfs", "runs", "tables")
CODE_KINDS <- c("yn", "cond", "gfp", "overall", "ownership")

fl <- read_csv_chr(here("01_extract_pdfs", "schema", "field_list.csv"))

# Models to build: the command-line arguments, else every folder in runs/
# (tables/ holds the outputs, not a model; folders starting with "_" are skipped)
args <- commandArgs(TRUE)
models <- if (length(args)) {
  args
} else {
  list.dirs(here("01_extract_pdfs", "runs"), full.names = FALSE, recursive = FALSE) |>
    setdiff("tables") |>
    str_subset("^[^_]")
}
dir.create(TABLE_DIR, showWarnings = FALSE)

## ===============================================
#' Flatten one model JSON ----
## ===============================================

# A wrapped leaf is {value, confidence}; anything else named is a block; the
# rest are plain leaves
is_wrapped <- function(x) {
  is.list(x) && !is.null(names(x)) && setequal(names(x), c("value", "confidence"))
}

# -> list(raw, is_list)
as_cell <- function(v) {
  if (is.null(v)) {
    return(list(NA_character_, FALSE))
  }
  # checkbox list ([] -> "")
  if (is.list(v) || length(v) > 1) {
    return(list(paste(unlist(v), collapse = "; "), TRUE))
  }
  list(as.character(v), FALSE)
}

# One-row data frame for a leaf
leaf_row <- function(path, cell, confidence) {
  data.frame(
    path = paste(path, collapse = "."),
    value_raw = cell[[1]],
    is_list = cell[[2]],
    confidence = confidence,
    present = TRUE,
    stringsAsFactors = FALSE
  )
}

# Named "walk_node" so it does not mask purrr::walk
walk_node <- function(x, path = character()) {
  if (is_wrapped(x)) {
    conf <- if (is.null(x$confidence)) NA_character_ else x$confidence
    return(list(leaf_row(path, as_cell(x$value), conf)))
  }
  if (is.list(x) && !is.null(names(x))) {
    return(names(x) |> map(\(k) walk_node(x[[k]], c(path, k))) |> list_c())
  }
  # plain leaf (comments, form_version, notes)
  list(leaf_row(path, as_cell(x), NA_character_))
}

# All field values of one run file, joined onto the fields its form year asks
read_run <- function(f, model) {
  j <- fromJSON(f, simplifyVector = FALSE)
  year <- basename(dirname(f))
  form <- j$report$form
  miss <- unlist(j$report$pdf_check$missing)
  grid <- fl |>
    filter(form_years %in% c("both", year)) |>
    select(path, kind)
  # grid first: keeps the form's field order, then fields the model added
  full_join(grid, bind_rows(walk_node(j$data)), by = join_by(path)) |>
    mutate(
      model = model,
      year = year,
      file_name = paste0(sub("\\.json$", "", basename(f)), ".pdf"),
      form_detected = if (is.null(form)) NA_character_ else form,
      asked = path %in% grid$path,
      sections_missing_pdf = paste(miss, collapse = "|")
    )
}

## ===============================================
#' Build the tables ----
## ===============================================

for (model in models) {
  files <- list.files(
    here("01_extract_pdfs", "runs", model),
    pattern = "\\.json$",
    recursive = TRUE,
    full.names = TRUE
  )
  if (!length(files)) {
    next
  }

  # Long table ----
  long <- files |>
    map(\(f) read_run(f, model)) |>
    bind_rows() |>
    filter(!path %in% c("form_version", "extraction_notes")) |>
    left_join(
      fl |> select(path, kind_fl = kind),
      by = join_by(path),
      relationship = "many-to-one"
    ) |>
    mutate(kind = coalesce(kind, kind_fl)) |>
    select(-kind_fl)

  # value_clean: map coded answers; everything else is trimmed text
  long$value_clean <- trimws(long$value_raw)
  long$mapped <- TRUE
  for (k in CODE_KINDS) {
    rows <- which(long$kind == k & !is.na(long$value_raw))
    if (length(rows)) {
      r <- to_code(k, long$value_raw[rows])
      long$value_clean[rows] <- r$code
      long$mapped[rows] <- r$mapped
    }
  }

  # Flags ----
  long <- long |>
    mutate(
      top = str_remove(path, "\\..*"),
      flag_key_missing = asked & is.na(present),
      flag_not_asked_but_filled = !asked & !is.na(value_raw) & value_raw != "",
      flag_off_list = !mapped,
      flag_review_M = confidence %in% "M",
      flag_review_L = confidence %in% "L",
      flag_page_missing = map2_lgl(
        sections_missing_pdf,
        top,
        \(s, t) nzchar(s) && t %in% strsplit(s, "|", fixed = TRUE)[[1]]
      )
    ) |>
    select(
      model, year, file_name, path, kind, asked, value_raw, confidence,
      value_clean, is_list, starts_with("flag_"), form_detected,
      sections_missing_pdf
    )

  # Export ----
  write_csv(long, file.path(TABLE_DIR, paste0(model, "_long.csv")), na = "")
  wide <- long |>
    filter(asked) |>
    select(year, file_name, path, value_clean) |>
    pivot_wider(names_from = path, values_from = value_clean)
  write_csv(wide, file.path(TABLE_DIR, paste0(model, "_wide.csv")), na = "")
  cat(sprintf(
    paste0(
      "%s: %d PDFs, %d field values; flags: key_missing %d, ",
      "not_asked_but_filled %d, off_list %d, review_M %d, review_L %d\n"
    ),
    model, length(files), nrow(long),
    sum(long$flag_key_missing), sum(long$flag_not_asked_but_filled),
    sum(long$flag_off_list), sum(long$flag_review_M), sum(long$flag_review_L)
  ))
}
