#' Map the text printed on the form (as extracted, or as typed in the
#' hand-extraction form) to the standard codes in config/code_map.csv.
#' Used by 06, 07, 10a and 12. Finds config/ with here::here().
#' ================================================

#' Usage
#'   source("R/helper_functions/codes.R")
#'   to_code("yn", "Yes")                 -> code "Y",  mapped TRUE
#'   to_code("cond", "S - Satisfactory")  -> code "S",  mapped TRUE
#'   to_code("cond", "NF")                -> code "NF", mapped FALSE
#'                                           (not in the table: kept as-is)
#'
#' to_code(kind, x) is vectorised and returns data.frame(code, mapped). Callers
#' never overwrite the raw text: store the code in a separate column. Add
#' mappings in config/code_map.csv.

## ===============================================
#' Code map ----
## ===============================================

# Read once when sourced
.code_root <- here::here("01_extract_pdfs")
CODE_MAP <- readr::read_csv(
  file.path(.code_root, "config", "code_map.csv"),
  col_types = readr::cols(.default = readr::col_character()),
  na = "NA",
  trim_ws = FALSE,
  progress = FALSE
)
# "\r" cannot occur in the CSV text, so kind + text never collide
.map_key <- paste(CODE_MAP$kind, CODE_MAP$printed_text, sep = "\r")

## ===============================================
#' Functions ----
## ===============================================

.norm <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- gsub("\\s+", " ", x)
  # strip stray punctuation, e.g. the form's "-nable to determine"
  gsub("^[ .:;-]+|[ .:;-]+$", "", x)
}

to_code <- function(kind, x) {
  n <- .norm(x)
  # try the whole text, then the part before / after " - "
  # ("S - Satisfactory" -> "s", "satisfactory")
  parts <- strsplit(n, "\\s+-\\s*")
  code <- vapply(seq_along(n), function(j) {
    if (is.na(x[j])) {
      return(NA_character_)
    }
    for (cand in unique(c(n[j], .norm(parts[[j]])))) {
      hit <- match(paste(kind, cand, sep = "\r"), .map_key)
      if (!is.na(hit)) {
        return(CODE_MAP$code[hit])
      }
    }
    NA_character_
  }, character(1))
  mapped <- !is.na(code) | is.na(x)
  code[is.na(code) & !is.na(x)] <- as.character(x)[is.na(code) & !is.na(x)]
  data.frame(code = code, mapped = mapped, stringsAsFactors = FALSE)
}
