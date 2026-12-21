#' ArcGIS World Geocoder from R, with a cache
#' Used by 05_geocode_bcs.R. Needs the arcgisgeocode and arcgisutils
#' packages (CRAN). Answers are cached so a re-run (or a run cut short by an
#' expired token) sends only the queries that are still missing.
#' ================================================

## ===============================================
#' Cache ----
## ===============================================

ARCGIS_CACHE_COLUMNS <- c(
  "street_q", "city_q", "zip_q", "lon", "lat", "addr_type", "score",
  "match_addr", "queried_at"
)

#' Read the cache of earlier geocoder answers
#'
#' @param path CSV path.
#' @return Tibble with the `ARCGIS_CACHE_COLUMNS`; empty if the file is missing.
read_arcgis_cache <- function(path) {
  if (!file.exists(path)) {
    return(tibble::tibble(
      street_q = character(), city_q = character(), zip_q = character(),
      lon = numeric(), lat = numeric(), addr_type = character(),
      score = numeric(), match_addr = character(), queried_at = character()
    ))
  }

  readr::read_csv(
    path,
    col_types = readr::cols(
      street_q = "c", city_q = "c", zip_q = "c", lon = "d", lat = "d",
      addr_type = "c", score = "d", match_addr = "c", queried_at = "c"
    ),
    show_col_types = FALSE
  ) |>
    # An empty city or ZIP is saved as empty text and read back as NA; turn it
    # back into "" so the cache key matches the query key
    dplyr::mutate(dplyr::across(c(street_q, city_q, zip_q), \(x) dplyr::coalesce(x, "")))
}

## ===============================================
#' Geocoding ----
## ===============================================

#' Send one chunk of queries to the ArcGIS World Geocoder
#'
#' One candidate per query (`max_locations = 1`). A query with no candidate
#' comes back with `addr_type = "no_match"` so it is cached and not retried.
#' The coordinates are the candidate's `x` / `y` (the same fields the hand-run
#' ArcGIS Pro output called X / Y).
#'
#' @param queries Tibble with `street_q`, `city_q`, `zip_q`.
#' @param for_storage TRUE when the answers will be kept (the cache); this is
#'   what Esri's terms and credit use depend on.
#' @param token Token from `arcgisutils::arc_token()`; NULL for the free,
#'   non-storing service (test runs only).
#' @return `queries` plus `lon`, `lat`, `addr_type`, `score`, `match_addr`,
#'   `queried_at`.
geocode_arcgis_chunk <- function(queries, for_storage, token) {
  answers <- arcgisgeocode::find_address_candidates(
    address = queries$street_q,
    city = queries$city_q,
    region = "NY",
    postal = queries$zip_q,
    max_locations = 1,
    for_storage = for_storage,
    token = token,
    .progress = FALSE
  ) |>
    sf::st_drop_geometry() |>
    dplyr::transmute(
      input_id,
      lon = as.numeric(x), lat = as.numeric(y), addr_type,
      score = as.numeric(score), match_addr
    )

  queries |>
    dplyr::mutate(input_id = dplyr::row_number()) |>
    dplyr::left_join(answers, by = dplyr::join_by(input_id), relationship = "one-to-one") |>
    dplyr::mutate(
      addr_type = dplyr::coalesce(addr_type, "no_match"),
      queried_at = format(Sys.time(), "%Y-%m-%d %H:%M")
    ) |>
    dplyr::select(dplyr::all_of(ARCGIS_CACHE_COLUMNS))
}

#' Geocode the queries that are not in the cache yet
#'
#' Chunks are appended to the cache as they finish, so an error part-way (for
#' example an expired token) keeps everything already done.
#'
#' @param queries Tibble with `street_q`, `city_q`, `zip_q` (unique rows).
#' @param cache Current cache from `read_arcgis_cache()`.
#' @param cache_path Where the cache is saved.
#' @param token Token for the stored run.
#' @param chunk_size Queries per request to the service.
#' @return The cache, extended.
geocode_arcgis_queries <- function(queries, cache, cache_path, token, chunk_size = 100) {
  key <- \(d) paste(d$street_q, d$city_q, d$zip_q, sep = "|")
  todo <- queries[!key(queries) %in% key(cache), ]
  cli::cli_alert_info("{nrow(todo)} queries to send, {nrow(queries) - nrow(todo)} already cached")

  for (start in seq(1, max(nrow(todo), 1), by = chunk_size)) {
    if (!nrow(todo)) {
      break
    }
    chunk <- todo[start:min(start + chunk_size - 1, nrow(todo)), ]
    answered <- geocode_arcgis_chunk(chunk, for_storage = TRUE, token = token)
    readr::write_csv(answered, cache_path, append = file.exists(cache_path))
    cache <- dplyr::bind_rows(cache, answered)
    cli::cli_alert_success("cached {nrow(cache)} of {nrow(queries)}")
  }

  cache
}

#' ArcGIS address type to the geocode tier used in the matching
#'
#' poi and address (a house number matched) are precise and score alike in the
#' matching. street (StreetName / StreetInt: the street matched but not a house
#' number, so the point is somewhere along it) and postal (a ZIP centre) are
#' coarse.
#'
#' @param addr_type Character vector of ArcGIS `Addr_type` values.
#' @return Character vector: poi, address, street, postal, other or NA.
arcgis_tier <- function(addr_type) {
  dplyr::case_when(
    addr_type %in% c(
      "PointAddress", "StreetAddress", "StreetAddressExt", "Subaddress"
    ) ~ "address",
    addr_type %in% c("StreetInt", "StreetName") ~ "street",
    addr_type == "POI" ~ "poi",
    grepl("^Postal", addr_type) ~ "postal",
    addr_type == "no_match" | is.na(addr_type) ~ NA_character_,
    .default = "other"
  )
}
