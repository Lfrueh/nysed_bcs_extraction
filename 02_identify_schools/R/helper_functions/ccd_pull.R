#' Helpers to pull and clean the CCD directory from the Education Data Portal
#' Used by 02_pull_ccd_educationdata.R; no dependencies to run beforehand.
#' ================================================

## ===============================================
#' Portal metadata ----
## ===============================================

# The portal's variable metadata is HTML-escaped and uses "None" for blanks
clean_portal_text <- function(x) {
  x <- x |>
    stringr::str_replace_all(stringr::fixed("&mdash;"), "—") |>
    stringr::str_replace_all(stringr::fixed("&ndash;"), "–") |>
    stringr::str_replace_all(stringr::fixed("&amp;"), "&")
  x[x %in% c("None", "")] <- NA

  x
}

#' Value labels of one coded variable, from the portal metadata
#'
#' @param variable Variable name.
#' @param meta Portal metadata (columns `variable`, `values`).
#' @return Tibble with `variable`, `code`, `label`, or `NULL` if the
#'   variable has no value labels.
portal_value_labels <- function(variable, meta) {
  s <- meta$values[meta$variable == variable]
  if (!length(s) || is.na(s) || s == "None") {
    return(NULL)
  }

  pairs <- regmatches(s, gregexpr('"[^"]*" : "[^"]*"', s))[[1]]
  if (!length(pairs)) {
    return(NULL)
  }

  tibble::tibble(
    variable = variable,
    code = sub('^"([^"]*)".*', "\\1", pairs),
    label = clean_portal_text(sub('.*" : "([^"]*)"$', "\\1", pairs))
  )
}

## ===============================================
#' Pulling ----
## ===============================================

#' Pull one year of the NY CCD directory, retrying on API hiccups
#'
#' @param year Portal year (fall year of the school year).
#' @param fips State FIPS code.
#' @param tries Number of attempts; waits 5 s longer after each failure.
#' @return Tibble, one row per school.
pull_ccd_year <- function(year, fips, tries = 3) {
  for (k in seq_len(tries)) {
    pulled <- tryCatch(
      educationdata::get_education_data(
        level = "schools",
        source = "ccd",
        topic = "directory",
        filters = list(year = year, fips = fips),
        verbose = FALSE
      ),
      error = function(e) NULL
    )
    if (!is.null(pulled) && nrow(pulled) > 0) {
      return(tibble::as_tibble(pulled))
    }
    Sys.sleep(5 * k)
  }

  cli::cli_abort("Could not pull CCD year {.val {year}} after {tries} tries.")
}

## ===============================================
#' Cleaning ----
## ===============================================

#' Last (or first) run of 12 digits in a string
#'
#' The portal changes the format of `seasch` and `state_leaid` in 2016
#' ("211003040002" became "211003040000-211003040002" and "NY-211003040000"),
#' so the 12-digit BEDS code is parsed out instead of read as is.
#'
#' @param x Character vector.
#' @param which "first" or "last" 12-digit run.
#' @return Character vector, `NA` where there is no 12-digit run.
extract_beds_12 <- function(x, which = c("last", "first")) {
  which <- match.arg(which)
  runs <- stringr::str_extract_all(x, "[0-9]{12}")

  purrr::map_chr(runs, \(z) {
    if (!length(z)) {
      return(NA_character_)
    }
    if (which == "first") z[1] else z[length(z)]
  })
}

#' Recode the portal's special codes to NA
#'
#' The portal codes missing values as -1 (missing / not reported), -2 (not
#' applicable) and -3 (suppressed). In numeric and text variables they mean
#' "no value", so they become NA; coded categories keep their codes.
#'
#' @param raw One year of the pulled directory.
#' @param year Portal year.
#' @param keep Variables to keep.
#' @param coded Coded-category variables (left alone).
#' @param special Special codes, as character.
#' @return List: `data` (cleaned) and `recoded` (tibble of recoded cells).
recode_special_codes <- function(raw, year, keep, coded, special) {
  data <- raw[, intersect(keep, names(raw))]
  recoded <- list()

  for (v in setdiff(names(data), c(coded, "year", "fips"))) {
    x <- data[[v]]
    hit <- !is.na(x) & as.character(x) %in% special
    if (any(hit)) {
      recoded[[length(recoded) + 1]] <- tibble::tibble(
        year = year, variable = v, code = as.character(x[hit])
      )
      x[hit] <- NA
      data[[v]] <- x
    }
  }

  list(data = data, recoded = dplyr::bind_rows(recoded))
}

#' Clean one year of the CCD directory
#'
#' Keeps the identifying variables, recodes special codes, adds the portal's
#' label next to each coded category and derives the 12-digit BEDS codes.
#'
#' @inheritParams recode_special_codes
#' @param value_labels Tibble of portal value labels (`variable`, `code`,
#'   `label`).
#' @return List: `data` and `recoded`.
clean_ccd_year <- function(raw, year, keep, coded, special, value_labels) {
  cleaned <- recode_special_codes(raw, year, keep, coded, special)
  data <- cleaned$data

  for (v in intersect(coded, names(data))) {
    labels <- value_labels[value_labels$variable == v, ]
    data[[paste0(v, "_label")]] <-
      labels$label[match(as.character(data[[v]]), labels$code)]
  }

  data$beds_school_12 <- extract_beds_12(data$seasch, "last")
  data$beds_district_12 <- extract_beds_12(data$state_leaid, "first")

  cleaned$data <- data
  cleaned
}
