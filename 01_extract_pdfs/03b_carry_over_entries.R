#' Rebuild the hand-extraction form (e.g. after a layout change or a change to
#' config/handextract_variables.csv) and copy the entries you already made into
#' it. Needs the form from 03a_make_validation_form.R.
#' Run: Rscript 03b_carry_over_entries.R
#' ================================================

#' Entries are matched by schema path and PDF column, so row order and
#' added/removed rows do not matter. The previous form is first copied to
#' validation_sample/previous_forms/ (with a time stamp). Entries whose row no
#' longer exists are listed and not carried over (they stay in the backup).
#' Close the form in Excel first (a lock file stops the script).

## ===============================================
#' Setup ----
## ===============================================

# Libraries ----
suppressPackageStartupMessages({
  library(readr)
  library(here)
})

# Paths and helpers ----
source(here("01_extract_pdfs", "R", "helper_functions", "csv_io.R"))
source(here("01_extract_pdfs", "R", "helper_functions", "validation_form.R"))

OUT_DIR <- here("01_extract_pdfs", "validation_sample")
out <- file.path(OUT_DIR, "handextraction_form.xlsx")

# Inputs ----
val_sample <- read_csv_chr(here("01_extract_pdfs", "config", "validation_sample.csv"))
fields <- read_form_fields(here("01_extract_pdfs"))

# Checks ----
if (!file.exists(out)) {
  cli::cli_abort(c(
    "No form to carry entries from.",
    i = "Run Rscript 03a_make_validation_form.R first."
  ))
}
if (file.exists(file.path(OUT_DIR, "~$handextraction_form.xlsx"))) {
  cli::cli_abort(c(
    "The form is open in Excel (lock file found).",
    i = "Save and close it, then re-run."
  ))
}

## ===============================================
#' Back up and rebuild ----
## ===============================================

dir.create(file.path(OUT_DIR, "previous_forms"), showWarnings = FALSE)
backup <- file.path(
  OUT_DIR, "previous_forms",
  paste0(
    "handextraction_form_",
    format(Sys.time(), "%Y%m%d_%H%M%S"),
    ".xlsx"
  )
)
file.copy(out, backup)

wb <- build_form_workbook(
  fields, val_sample,
  machine_filled = file.path(OUT_DIR, "machine_filled_2010.csv")
)

## ===============================================
#' Copy the entries ----
## ===============================================

carried <- 0
dropped <- character()
for (year in YEARS) {
  old <- openxlsx::read.xlsx(
    out,
    sheet = year, startRow = 4, colNames = FALSE,
    skipEmptyRows = FALSE, na.strings = character()
  )
  old <- old[-1, , drop = FALSE] # row 4 is the header
  files <- val_sample$file_name[val_sample$year == year]
  pcol_old <- 6 + length(files)
  old_path <- as.character(old[[pcol_old]])
  new_rows <- form_rows(fields, year)
  for (k in seq_along(files)) {
    vals <- old[[5 + k]]
    filled <- which(
      !is.na(vals) & nzchar(trimws(as.character(vals))) & old_path != ""
    )
    for (r in filled) {
      j <- match(old_path[r], new_rows$path)
      if (is.na(j)) {
        dropped <- c(
          dropped,
          sprintf("%s | %s | %s = %s", year, files[k], old_path[r], vals[r])
        )
        next
      }
      v <- vals[r]
      # keep numbers numeric so Excel stores them as numbers
      if (new_rows$kind[j] == "number" && !is.na(suppressWarnings(as.numeric(v)))) {
        v <- as.numeric(v)
      } else {
        v <- as.character(v)
      }
      openxlsx::writeData(
        wb, year, v,
        startCol = 5 + k, startRow = 4 + j, colNames = FALSE
      )
      carried <- carried + 1
    }
  }
}
cat(sprintf(
  "carried over %d entries; previous form saved as %s\n",
  carried, basename(backup)
))
if (length(dropped)) {
  cat(
    "These entries have no row in the new form and were NOT carried over ",
    "(still in the backup):\n",
    sep = ""
  )
  writeLines(paste(" ", dropped))
}

## ===============================================
#' Export ----
## ===============================================

openxlsx::saveWorkbook(wb, out, overwrite = TRUE)
cat("wrote", out, "\n")
