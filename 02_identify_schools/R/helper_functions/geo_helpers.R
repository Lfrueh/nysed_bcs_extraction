#' Geographic helpers shared by the geocoding and matching scripts
#' No dependencies to run beforehand.
#' ================================================

## ===============================================
#' Distance ----
## ===============================================

#' Great-circle distance in miles (haversine)
#'
#' @param lat1,lon1,lat2,lon2 Coordinates in degrees; vectors are recycled.
#' @return Numeric vector of miles.
haversine_miles <- function(lat1, lon1, lat2, lon2) {
  to_rad <- pi / 180
  a <- sin((lat2 - lat1) * to_rad / 2)^2 +
    cos(lat1 * to_rad) * cos(lat2 * to_rad) *
      sin((lon2 - lon1) * to_rad / 2)^2

  3958.8 * 2 * asin(pmin(1, sqrt(a)))
}

#' Distance from each geocoded building to the nearest CCD school of its district
#'
#' A plausibility check on a geocode, not a match: a point far from every
#' school of the building's own district is probably wrong. The district is
#' the one the crosswalk matched in step 2, in the matched CCD year.
#'
#' @param points Tibble with `bcs_id`, `geo_lat`, `geo_long`.
#' @param bcs Standardized BCS (`bcs_id`, `year`, `beds_district_12`).
#' @param crosswalk District crosswalk (step 2).
#' @param ccd Standardized CCD, nested by year.
#' @param digits Round the distance to this many digits (`NULL` = no rounding).
#' @return Tibble with `bcs_id` and `geo_dist_ccd_mi` (`NA` if the district
#'   has no CCD school with coordinates).
nearest_ccd_school_miles <- function(points, bcs, crosswalk, ccd, digits = NULL) {
  ccd_points <- purrr::map2(ccd$data, ccd$year, \(d, y) {
    dplyr::transmute(
      d,
      year = as.character(y), beds_district_12,
      ccd_lat = latitude, ccd_long = longitude
    )
  }) |>
    purrr::list_rbind() |>
    dplyr::filter(!is.na(ccd_lat))

  district_of <- bcs |>
    dplyr::select(bcs_id, year, beds_district_12) |>
    dplyr::left_join(
      dplyr::select(
        crosswalk, year, beds_district_12, ccd_year, ccd_beds_district_12
      ),
      by = dplyr::join_by(year, beds_district_12),
      relationship = "many-to-one"
    ) |>
    # No matched CCD year (e.g. no match): fall back to the survey year
    dplyr::mutate(ccd_year = dplyr::coalesce(ccd_year, year))

  distances <- points |>
    dplyr::left_join(
      district_of, by = dplyr::join_by(bcs_id), relationship = "many-to-one"
    ) |>
    dplyr::filter(!is.na(ccd_beds_district_12)) |>
    dplyr::inner_join(
      ccd_points,
      by = dplyr::join_by(
        ccd_year == year, ccd_beds_district_12 == beds_district_12
      ),
      relationship = "many-to-many"
    ) |>
    dplyr::mutate(
      miles = haversine_miles(geo_lat, geo_long, ccd_lat, ccd_long)
    ) |>
    dplyr::summarise(
      geo_dist_ccd_mi = min(miles),
      .by = bcs_id
    )

  if (!is.null(digits)) {
    distances$geo_dist_ccd_mi <- round(distances$geo_dist_ccd_mi, digits)
  }

  distances
}

#' Is a point inside a loose bounding box around New York State?
#'
#' @param lat,long Coordinates in degrees.
#' @param west Western limit; the geocoded files use slightly different
#'   limits (see the callers).
#' @return Logical vector.
in_new_york <- function(lat, long, west = -79.8) {
  lat > 40.4 & lat < 45.1 & long > west & long < -71.7
}
