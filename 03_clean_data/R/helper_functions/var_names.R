#' Short column names for the BCS item paths
#' Used by 01_pivot_and_flag.R. No dependencies to run beforehand.
#' ================================================

## ===============================================
#' Name rules ----
## ===============================================

# Top-level groups get a short prefix (or none) so that columns stay readable
# but never collide: e.g. indoor_air_quality.* -> iaq_*, environment.* -> env_*
VAR_PREFIX <- c(
  identification = "",
  occupancy_and_use = "",
  ratings = "",
  indoor_air_quality = "iaq_",
  hvac = "hvac_",
  moisture_envelope = "",
  interior_floors = "",
  environment = "env_"
)

## ===============================================
#' Functions ----
## ===============================================

#' Turn item paths into snake_case column names
#'
#' @param path Character vector of paths such as "hvac.cooling.condition".
#' @return Character vector of column names ("hvac_cooling_condition").
make_var_name <- function(path) {
  group <- stringr::str_extract(path, "^[a-z_]+(?=\\.)")
  prefix <- unname(VAR_PREFIX[group])
  # a new top-level group should fail loudly instead of getting a silent NA
  if (anyNA(prefix)) {
    cli::cli_abort(
      "No prefix rule for group{?s}: {.val {unique(group[is.na(prefix)])}}."
    )
  }
  rest <- stringr::str_remove(path, "^[a-z_]+\\.")
  paste0(prefix, stringr::str_replace_all(rest, "\\.", "_"))
}
