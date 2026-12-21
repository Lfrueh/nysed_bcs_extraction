#' Fields that identify individual people (the architect / engineer who signed
#' the form), kept out of every table that is meant to be shared. They are
#' extracted like any other field (the schema is unchanged); only the shared
#' copies drop or blank them. The list is config/private_fields.csv.
#' ================================================

#' Paths of the fields that must not be shared
#'
#' @return Character vector of field paths.
private_field_paths <- function() {
  readr::read_csv(
    here::here("01_extract_pdfs", "config", "private_fields.csv"),
    col_types = "cc", progress = FALSE
  )$path
}
