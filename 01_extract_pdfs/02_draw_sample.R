#' Draw the 20-PDF validation sample (10 from 2005, 10 from 2010), a 100-PDF
#' pilot list that contains it, and the list of all PDFs. The sample over-weights
#' PDFs with a mold "Yes" in the text layer so rare mold answers appear in it.
#' No dependencies beyond the PDF folders. Run: Rscript 02_draw_sample.R
#' ================================================

#' Why enriched: visible mold is rare (about 2% of 2005 forms), so 10 random
#' PDFs would contain none and could not show whether a model finds mold. Each
#' year's 10 PDFs are 4 "enriched" (PDF text layer shows a mold Y/Yes) and 6
#' "random" (all the others). The text-layer scan is free and local (pdftools;
#' no model, no API) and only chooses PDFs: the hand extraction itself is blind.
#'   2005: any of the four "Is mold visible in ..." lines = Y
#'   2010: Q97a "visible stains, mold or water damage" or Q97c "moldy odors" = Yes
#' Scan results are cached in config/mold_scan.csv (delete to rescan). Fixed
#' seed -> reproducible. Once written, config/validation_sample.csv is never
#' re-drawn (delete it on purpose to redraw).

## ===============================================
#' Setup ----
## ===============================================

# Libraries ----
suppressPackageStartupMessages({
  library(pdftools)
  library(dplyr)
  library(readr)
  library(purrr)
  library(here)
})

# Paths and constants ----
source(here("01_extract_pdfs", "R", "helper_functions", "csv_io.R"))
SCAN_CSV <- here("01_extract_pdfs", "config", "mold_scan.csv")
SAMPLE_CSV <- here("01_extract_pdfs", "config", "validation_sample.csv")
PILOT_CSV <- here("01_extract_pdfs", "config", "pilot_100.csv")
ALL_CSV <- here("01_extract_pdfs", "config", "all_pdfs.csv")
OUT_DIR <- here("01_extract_pdfs", "validation_sample")
YEARS <- c("2005", "2010")
SEED <- 20261022
N_ENRICHED <- 4
N_TOTAL <- 10

## ===============================================
#' Mold scan ----
## ===============================================

# TRUE if any line of the section ends in a stand-alone Y / Yes
ends_yes <- function(lines) {
  any(grepl("(\\s|^)(Y|Yes)\\s*$", lines, ignore.case = FALSE))
}

# NA when the PDF cannot be read or the IAQ page is missing
mold_flag <- function(path, year) {
  txt <- tryCatch(
    paste(pdf_text(path), collapse = "\n"),
    error = \(e) NA_character_
  )
  if (is.na(txt)) {
    return(NA)
  }
  lines <- strsplit(txt, "\n")[[1]]
  if (year == "2005") {
    first <- grep("Is mold visible in any of the following", lines)[1]
    last <- grep("Estimated Cost of Necessary Improvements", lines)
    last <- last[last > first][1]
    if (is.na(first) || is.na(last)) {
      return(NA)
    }
    ends_yes(lines[(first + 1):(last - 1)])
  } else {
    first <- grep("Are there visible stains, mold or water damage", lines)[1]
    odors <- grep("noticeable moldy odors", lines)[1]
    if (is.na(first)) {
      return(NA)
    }
    ends_yes(lines[c(first, odors)[!is.na(c(first, odors))]])
  }
}

# The scan takes a few minutes, so it is cached
if (!file.exists(SCAN_CSV)) {
  cat("scanning PDF text layers (one-off, a few minutes)...\n")
  pdf_files <- YEARS |>
    map(\(y) {
      data.frame(
        year = y,
        file_name = list.files(
          here("01_extract_pdfs", paste0("BCS_", y)),
          pattern = "\\.pdf$"
        ),
        stringsAsFactors = FALSE
      )
    }) |>
    list_rbind()
  pdf_files$mold_yes <- parallel::mclapply(
    seq_len(nrow(pdf_files)),
    \(j) {
      mold_flag(
        here("01_extract_pdfs", paste0("BCS_", pdf_files$year[j]), pdf_files$file_name[j]),
        pdf_files$year[j]
      )
    },
    mc.cores = max(1, parallel::detectCores() - 1)
  ) |>
    unlist()
  write_csv(pdf_files, SCAN_CSV)
}
# mold_yes is the only non-text column (TRUE / FALSE / NA)
mold_scan <- read_csv(
  SCAN_CSV,
  col_types = cols(
    year = col_character(),
    file_name = col_character(),
    mold_yes = col_logical()
  ),
  trim_ws = FALSE,
  progress = FALSE
)
print(table(year = mold_scan$year, mold_yes = mold_scan$mold_yes, useNA = "ifany"))

## ===============================================
#' Validation sample ----
## ===============================================

# Draw ----
if (file.exists(SAMPLE_CSV)) {
  cat("config/validation_sample.csv already exists: not re-drawn.\n")
} else {
  set.seed(SEED)
  drawn <- YEARS |>
    map(\(y) {
      pool <- mold_scan |>
        filter(year == y, !is.na(mold_yes))
      enriched <- sample(pool$file_name[pool$mold_yes], N_ENRICHED)
      random <- sample(setdiff(pool$file_name, enriched), N_TOTAL - N_ENRICHED)
      d <- data.frame(
        year = y,
        file_name = c(enriched, random),
        stratum = rep(c("enriched", "random"), c(N_ENRICHED, N_TOTAL - N_ENRICHED)),
        stringsAsFactors = FALSE
      )
      # alphabetical (base order, not arrange(): same locale as before), so
      # the stratum is not obvious while entering
      d <- d[order(d$file_name), ]
      d$order_in_year <- seq_len(nrow(d))
      d
    }) |>
    list_rbind()
  drawn |>
    select(year, file_name, order_in_year, stratum) |>
    write_csv(SAMPLE_CSV)
  cat("drew sample (seed", SEED, ") ->", SAMPLE_CSV, "\n")
}

# Copy the PDFs next to the form ----
val_sample <- read_csv_chr(SAMPLE_CSV)
# The folder only ever holds the current sample
unlink(file.path(OUT_DIR, YEARS), recursive = TRUE)
walk2(val_sample$year, val_sample$file_name, \(y, f) {
  dst <- file.path(OUT_DIR, y)
  dir.create(dst, recursive = TRUE, showWarnings = FALSE)
  file.copy(here("01_extract_pdfs", paste0("BCS_", y), f), dst)
})
cat(nrow(val_sample), "PDFs in validation_sample/\n")
print(table(val_sample$year, val_sample$stratum))

## ===============================================
#' Pilot and full PDF lists ----
## ===============================================

# Pilot list: the 20 hand-extracted PDFs + 40 more per year drawn at random
# (50 per year, 100 in all). The 80 extra PDFs have no hand extraction: they
# show how often a model fails, what it costs, and how the outputs behave
# across many buildings. Fixed seed; never re-drawn once written.
if (!file.exists(PILOT_CSV)) {
  set.seed(SEED + 1)
  pilot <- YEARS |>
    map(\(y) {
      have <- val_sample$file_name[val_sample$year == y]
      pool <- setdiff(mold_scan$file_name[mold_scan$year == y], have)
      data.frame(
        year = y,
        file_name = c(have, sample(pool, 50 - length(have))),
        hand_extracted = c(rep(TRUE, length(have)), rep(FALSE, 50 - length(have))),
        stringsAsFactors = FALSE
      )
    }) |>
    list_rbind()
  write_csv(pilot, PILOT_CSV)
  cat("wrote", PILOT_CSV, "\n")
}
print(table(read_csv_chr(PILOT_CSV)[, c("year", "hand_extracted")]))

# Full list of PDFs (for the full extraction run)
if (!file.exists(ALL_CSV)) {
  mold_scan |>
    select(year, file_name) |>
    write_csv(ALL_CSV)
}
cat(nrow(read_csv_chr(ALL_CSV)), "PDFs in config/all_pdfs.csv\n")
