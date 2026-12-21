#' Load the NYSED 2015 spreadsheet into the same long/wide table layout as the
#' model extractions, through the column crosswalk. Free: no API calls.
#' Needs config/crosswalk_2015.csv (11_crosswalk_2015.R) and the existing
#' runs/tables/ folder. 10a_merge_sources.R then adds these rows (year 2015,
#' source nysed_excel_2015) to the merged table. Run: Rscript 12_load_2015.R
#' ================================================

#' Reads BCS_2015/BCS_2015.xlsx (sheet "Data") and writes to runs/tables/:
#'   nysed_excel_2015_long.csv   one row per building x field: value_raw (as in
#'                               the spreadsheet), value_clean (coded answers
#'                               mapped with config/code_map.csv), flags; same
#'                               columns as the model tables
#'   nysed_excel_2015_wide.csv   one row per building, value_clean
#'   nysed_excel_2015_not_submitted.csv  buildings whose 2015 survey was never
#'                               submitted (no data), left out
#'
#' How the spreadsheet is converted (extraction only: odd values are kept as
#' they are):
#'   one column      coded answers (Yes/No, condition, ratings, ownership) ->
#'                   value_raw as is, value_clean via the code map ("Critical
#'                   Failure" is not in the map and stays as written, flagged
#'                   off_list); numbers -> text kept in value_raw, parsed in
#'                   value_clean; text as is
#'   checkbox columns  2015 stores one column per option (the option text =
#'                   ticked, empty = not ticked):
#'                     yes/no field (e.g. active roof leak in classrooms) ->
#'                       Y if ticked, else N
#'                     list field (e.g. non-instructional spaces) -> the ticked
#'                       option texts joined with "; " ("None" dropped)
#'   grades housed   a free-text string ("K-5", "9, 10, 11, 12", "Pre K - 8",
#'                   "N/A"): value_raw keeps it; value_clean expands it into
#'                   the grade list (PreK; K; 1 ... 12; Ungraded; Other); a
#'                   string that cannot be parsed is kept in value_raw and
#'                   flagged off_list
#'   file_name       "<ENTITY_NAME> Building <facility control number>", with
#'                   " [row N]" added when that key repeats (some buildings were
#'                   submitted twice, and a few districts reuse a number for two
#'                   buildings)
#' Flag flag_question_differs marks the two variables whose 2015 question
#' differs from 2005/2010 (see 11_crosswalk_2015.R).

## ===============================================
#' Setup ----
## ===============================================

# Libraries ----
suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(readr)
  library(tidyr)
  library(purrr)
  library(here)
})

# Paths and helpers ----
source(here("01_extract_pdfs", "R", "helper_functions", "csv_io.R"))
source(here("01_extract_pdfs", "R", "helper_functions", "codes.R"))
source(here("01_extract_pdfs", "R", "helper_functions", "normalize.R"))

TABLE_DIR <- here("01_extract_pdfs", "runs", "tables")
dir.create(TABLE_DIR, showWarnings = FALSE)
FACILITY_COL <- "4 School District Facility Control Number"
DIFFERENT_2015 <- c(
  "indoor_air_quality.mold_visible_or_odors_2015",
  "indoor_air_quality.fresh_air_intake_location_2015"
)
GR <- c("PreK", "K", as.character(1:12), "Ungraded", "Other")

## ===============================================
#' Read the spreadsheet ----
## ===============================================

# Crosswalk ----
# Only fields with a single clean mapping are loaded
cw <- read_csv_chr(here("01_extract_pdfs", "config", "crosswalk_2015.csv")) |>
  filter(match != "none", status == "ok")

# Spreadsheet ----
d <- suppressWarnings(read_excel(
  here("01_extract_pdfs", "BCS_2015", "BCS_2015.xlsx"),
  sheet = "Data",
  col_types = "text"
))
cols <- names(d)
# Row number in the Excel sheet (header = row 1)
d$source_row <- seq_len(nrow(d)) + 1
ns <- d$STATUS %in% "Not Submitted" | is.na(d[[FACILITY_COL]])
d |>
  filter(ns) |>
  select(source_row, ENTITY_NAME, BEDS_CODE, STATUS) |>
  write_csv(file.path(TABLE_DIR, "nysed_excel_2015_not_submitted.csv"))
cat(sprintf(
  "sheet rows %d; not submitted / no facility number %d (left out); loaded %d\n",
  nrow(d), sum(ns), sum(!ns)
))
d <- d |>
  filter(!ns)

# Same building key as the PDFs; a repeated key gets its sheet row appended
key <- paste0(d$ENTITY_NAME, " Building ", d[[FACILITY_COL]])
d$file_name <- if_else(
  key %in% key[duplicated(key)],
  paste0(key, " [row ", d$source_row, "]"),
  key
)

## ===============================================
#' Converters ----
## ===============================================

# Grades housed ----
# Returns list(grade list as "PreK; K; 1; ...", parsed OK?)
parse_grades <- function(x) {
  if (is.na(x)) {
    return(list(NA_character_, TRUE))
  }
  txt <- tolower(gsub("\\s+", " ", trimws(gsub("\n", " ", x))))
  txt <- gsub(
    "pre ?-? ?kindergarten|pre ?-? ?k\\b|\\bpk\\b|\\bpreschool\\b",
    "prek",
    txt
  )
  txt <- gsub("\\bkindergarten\\b", "k", txt)
  txt <- gsub("([0-9])(st|nd|rd|th)\\b", "\\1", txt) # 6th -> 6
  if (grepl("^(0|n/?a\\.?|n\\.a\\.?|none|not applicable|-|no grades)$", txt)) {
    return(list("", TRUE))
  }
  # 6-7-8 is a list, not a range
  if (grepl("^([0-9]{1,2}-){2,}[0-9]{1,2}$", txt)) {
    txt <- gsub("-", ",", txt)
  }
  txt <- gsub("\\.", ",", txt) # "Pre K, K. 1" -> commas
  txt <- gsub("adult education|adult ed\\b|adult", "other", txt)
  pieces <- trimws(unlist(strsplit(txt, "[,;/&]|\\band\\b")))
  out <- character()
  ok <- TRUE
  idx <- function(g) match(g, tolower(GR))
  for (piece in pieces[nzchar(pieces)]) {
    piece <- gsub("^grades? ", "", piece)
    range <- regmatches(
      piece,
      regexec(
        "^(prek|k|[0-9]{1,2}) ?(?:-|to|through|thru) ?(prek|k|[0-9]{1,2})$",
        piece
      )
    )[[1]]
    if (length(range)) {
      from <- idx(range[2])
      to <- idx(range[3])
      if (!is.na(from) && !is.na(to) && from <= to) {
        out <- c(out, GR[from:to])
      } else {
        ok <- FALSE
      }
    } else if (!is.na(idx(piece))) {
      out <- c(out, GR[idx(piece)])
    } else if (piece %in% c("ug", "ungrd", "ungraded", "ungr")) {
      out <- c(out, "Ungraded")
    } else if (piece %in% c("other", "oth")) {
      out <- c(out, "Other")
    } else {
      ok <- FALSE
    }
  }
  list(paste(GR[GR %in% out], collapse = "; "), ok)
}

# Cell cleaners ----
num_clean <- function(v) {
  n <- suppressWarnings(as.numeric(gsub("[^0-9.\\-]", "", v)))
  ifelse(is.na(n), NA_character_, format(n, scientific = FALSE, trim = TRUE))
}

# Collapse whitespace; empty -> NA
tidy <- function(v) {
  v <- trimws(gsub("\\s+", " ", v))
  v[!nzchar(v)] <- NA
  v
}

# One crosswalk row -> long-format rows for every building ----
# `r` is one row of the crosswalk (rule = regex for the 2015 column names)
one_field <- function(r) {
  cs <- grep(r$rule, cols, value = TRUE)
  kind <- r$kind
  base <- data.frame(
    year = "2015",
    file_name = d$file_name,
    source_row = d$source_row,
    path = r$path,
    kind = kind,
    stringsAsFactors = FALSE
  )
  ok <- TRUE
  if (r$path == "occupancy_and_use.grades_housed") {
    parsed <- map(d[[cs[1]]], parse_grades)
    raw <- tidy(d[[cs[1]]])
    clean <- map_chr(parsed, 1)
    ok <- map_lgl(parsed, 2)
  } else if (r$match == "list" && kind %in% c("checkbox_list", "list_text")) {
    # ticked option texts joined with "; "; "None" / "N/A" are not options
    cell <- do.call(cbind, map(cs, \(cn) tidy(d[[cn]])))
    cell[tolower(cell) %in% c("none", "n/a", "na")] <- NA
    raw <- apply(cell, 1, \(z) paste(z[!is.na(z)], collapse = "; "))
    clean <- raw
  } else if (r$match == "list") {
    # checkbox column(s) -> Y/N
    tick <- cs |>
      map(\(cn) !is.na(tidy(d[[cn]]))) |>
      reduce(`|`)
    raw <- ifelse(tick, "Y", "N")
    clean <- raw
  } else {
    raw <- tidy(d[[cs[1]]])
    clean <- if (kind %in% CODE_KINDS) {
      z <- to_code(kind, raw)
      ok <- z$mapped
      z$code
    } else if (kind == "number") {
      num_clean(raw)
    } else {
      raw
    }
  }
  base$value_raw <- raw
  base$value_clean <- clean
  base$ok <- ok
  base
}

## ===============================================
#' Build the tables ----
## ===============================================

# Long table: same columns as the model tables ----
long <- seq_len(nrow(cw)) |>
  map(\(i) one_field(cw[i, ])) |>
  bind_rows() |>
  mutate(
    model = "nysed_excel_2015",
    asked = "TRUE",
    confidence = NA_character_,
    is_list = kind %in% c("checkbox_list", "list_text"),
    flag_key_missing = FALSE,
    flag_not_asked_but_filled = FALSE,
    flag_off_list = !ok & !is.na(value_raw),
    flag_review_M = FALSE,
    flag_review_L = FALSE,
    flag_page_missing = FALSE,
    flag_question_differs = path %in% DIFFERENT_2015,
    form_detected = "2015",
    sections_missing_pdf = ""
  ) |>
  select(
    model, year, file_name, source_row, path, kind, asked, value_raw,
    confidence, value_clean, is_list, starts_with("flag_"), form_detected,
    sections_missing_pdf
  )

# Wide table ----
wide <- long |>
  select(year, file_name, source_row, path, value_clean) |>
  pivot_wider(names_from = path, values_from = value_clean)

## ===============================================
#' Exports ----
## ===============================================

write_csv(long, file.path(TABLE_DIR, "nysed_excel_2015_long.csv"), na = "")
write_csv(wide, file.path(TABLE_DIR, "nysed_excel_2015_wide.csv"), na = "")
cat(sprintf(
  "2015: %d buildings x %d fields = %d rows. Off-list values: %d (%s)\n",
  nrow(wide), nrow(cw), nrow(long), sum(long$flag_off_list),
  paste(
    names(sort(table(long$path[long$flag_off_list]), decreasing = TRUE))[
      1:min(4, sum(long$flag_off_list > 0))
    ],
    collapse = ", "
  )
))
