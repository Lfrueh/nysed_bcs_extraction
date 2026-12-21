#' Dummy columns for list-valued BCS items (heat source, ventilation, carpet)
#' Used by 02_harmonize_variables.R. No dependencies to run beforehand.
#' ================================================

## ===============================================
#' Option tables ----
## ===============================================

# pattern: matched on the lower-cased list string. years: survey years whose
# form lists the option; elsewhere an unticked option is NA (not asked), not 0.
# Write-in cases (2010 "BIOMASS", "electricity") are TRUE wherever found.
HEAT_OPTIONS <- list(
  boiler_hot_water = list(pattern = "hot water", years = c("2005", "2010", "2015")),
  boiler_steam = list(pattern = "steam", years = c("2005", "2010", "2015")),
  furnace = list(pattern = "furnace", years = c("2005", "2010", "2015")),
  unit_ventilation = list(pattern = "unit vent", years = "2015"),
  geothermal = list(pattern = "geothermal", years = c("2010", "2015")),
  biomass = list(pattern = "biomass", years = "2015"),
  electric = list(pattern = "electric", years = "2015"),
  other = list(pattern = "other", years = c("2005", "2010", "2015"))
)

TECH_OPTIONS <- list(
  cv = list(pattern = "\\bcv\\b|constant volume", years = c("2005", "2010", "2015")),
  vav = list(pattern = "\\bvav\\b|variable air", years = c("2005", "2010", "2015")),
  dual_duct = list(pattern = "dual-duct|multi-zon", years = c("2005", "2010", "2015")),
  other = list(pattern = "other", years = c("2005", "2010", "2015"))
)

CARPET_OPTIONS <- list(
  instructional = list(pattern = "instruct", years = c("2010", "2015")),
  common = list(pattern = "common", years = c("2010", "2015"))
)

## ===============================================
#' Functions ----
## ===============================================

#' Build one dummy column per option from a list-valued string
#'
#' A blank list is NA, not 0: for these items a blank means either "not
#' asked / not applicable" or "nothing ticked" and the PDFs do not tell us
#' which.
#'
#' @param text Character vector (semicolon-joined options).
#' @param year Survey year, same length.
#' @param options One of HEAT_OPTIONS, TECH_OPTIONS, CARPET_OPTIONS.
#' @param prefix Column name prefix (e.g. "heat_").
#' @return Tibble of logical columns.
make_list_dummies <- function(text, year, options, prefix) {
  blank <- is.na(text) | !nzchar(trimws(text))
  lower <- tolower(text)
  cols <- purrr::imap(options, \(opt, name) {
    found <- stringr::str_detect(lower, opt$pattern)
    on_form <- year %in% opt$years
    dplyr::case_when(
      blank ~ NA,
      found ~ TRUE,
      on_form ~ FALSE,
      .default = NA
    )
  })
  names(cols) <- paste0(prefix, names(options))
  tibble::as_tibble(cols)
}
