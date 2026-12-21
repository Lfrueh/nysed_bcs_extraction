#' CSV reading shared by the scripts, so every column comes in as text: ids,
#' zip codes and BEDS codes keep their leading zeros, and "TRUE" / "3" are
#' converted only where a script asks for it.
#' ================================================

#' Usage
#'   read_csv_chr("config/all_pdfs.csv")             # "NA" text becomes NA
#'   read_csv_chr("runs/tables/x_long.csv", na = "") # empty cell becomes NA

## ===============================================
#' Functions ----
## ===============================================

# `na` matches what each file was written with: tables written with
# write_csv(na = "") are read with na = "". trim_ws = FALSE keeps leading and
# trailing spaces exactly as stored (readr trims them by default).
read_csv_chr <- function(path, na = "NA") {
  readr::read_csv(
    path,
    col_types = readr::cols(.default = readr::col_character()),
    na = na,
    trim_ws = FALSE,
    progress = FALSE
  )
}
