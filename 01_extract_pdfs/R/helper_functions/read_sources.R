#' Read the per-source long tables that feed the merge, in the order of
#' preference. Used by 10a_merge_sources.R, 10b_flag_cells.R and
#' 10c_pdf_status.R. Needs R/helper_functions/csv_io.R sourced first
#' (read_csv_chr). Packages are called with `::`.
#' ================================================

#' Usage
#'   src_rows <- read_source_rows(here::here("01_extract_pdfs", "runs", "tables"))
#'   -> every asked cell of every source, plus `source`, `rank` (1 = best) and
#'      `usable` (FALSE when a model left the key out)

## ===============================================
#' Constants ----
## ===============================================

# Best first: a value is taken from the first source that has it. The 2015
# rows come from the NYSED spreadsheet (12_load_2015.R); they never compete
# with the others (different year).
SOURCES <- c("pdf_marks", "claude-sonnet-5-5", "claude-haiku-5-5", "nysed_excel_2015")
KEY <- c("year", "file_name", "path")

## ===============================================
#' Functions ----
## ===============================================

# One source's table, or NULL if it has not been built yet
read_source <- function(table_dir, s) {
  f <- file.path(table_dir, paste0(s, "_long.csv"))
  if (!file.exists(f)) {
    return(NULL)
  }
  dplyr::mutate(read_csv_chr(f, na = ""), source = s)
}

read_source_rows <- function(table_dir) {
  SOURCES |>
    purrr::map(\(s) read_source(table_dir, s)) |>
    dplyr::bind_rows() |>
    dplyr::filter(asked == "TRUE") |>
    dplyr::mutate(
      rank = match(source, SOURCES),
      # a missing key (model) or a checkbox group not found in the PDF is not
      # an answer; an empty list = none ticked is
      usable = flag_key_missing != "TRUE"
    )
}
