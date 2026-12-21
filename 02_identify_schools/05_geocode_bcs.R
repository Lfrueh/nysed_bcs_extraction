#' STEP 5: geocode the BCS buildings with the ArcGIS World Geocoder from R, so
#' the geocoding is reproducible from the repository (it replaces the earlier
#' hand-run ArcGIS Pro file and the scripted fallback). Queries
#' are the street, city and ZIP of each building in the matching universe;
#' building names are not needed (the test run found they did not change the
#' result). Answers are cached in data/arcgis_cache.csv.
#' Run after 04_match_districts.R. Needs the arcgisgeocode and arcgisutils
#' packages and a token: set ARCGIS_TOKEN in the R session first (or call
#' arcgisutils::set_arc_token() yourself). See the README.
#'   Rscript 05_geocode_bcs.R --test 20   # free service, no token, nothing stored
#' Output: data_rds/bcs_geocodes_arcgis.rds and data_csv/bcs_geocodes_arcgis.csv
#' Read by 06_match_buildings.R.
#' ================================================

## ===============================================
#' Setup ----
## ===============================================

library(dplyr)
library(readr)
library(here)

for (file in c("match_log", "geo_helpers", "geocode_arcgis")) {
  source(here("02_identify_schools", "R", "helper_functions", paste0(file, ".R")))
}

args <- commandArgs(trailingOnly = TRUE)
TEST_N <- if ("--test" %in% args) as.integer(args[which(args == "--test") + 1]) else NA_integer_
CACHE_PATH <- here("02_identify_schools", "data", "arcgis_cache.csv")
FAR_FROM_DISTRICT_MILES <- 25 # flag: far from every school of the district

log_init(here("02_identify_schools"))
STEP <- "05 Geocode (ArcGIS from R)"
log_start(STEP)

## ===============================================
#' Imports ----
## ===============================================

bcs <- readRDS(here("02_identify_schools", "data_rds", "bcs_std.rds"))
crosswalk <- readRDS(here("02_identify_schools", "data_rds", "district_crosswalk.rds"))
ccd <- readRDS(here("02_identify_schools", "data_rds", "ccd_std.rds"))

## ===============================================
#' Queries ----
## ===============================================

# Unique street + city + ZIP, because the same address repeats across years
# and buildings; a missing city or ZIP is sent as an empty string
universe <- bcs |>
  filter(!is.na(street)) |>
  mutate(
    street_q = street,
    city_q = coalesce(city, ""),
    zip_q = coalesce(zip5, "")
  )
queries <- distinct(universe, street_q, city_q, zip_q)

## ===============================================
#' Test run (free service, nothing stored) ----
## ===============================================

if (!is.na(TEST_N)) {
  set.seed(1)
  answers <- geocode_arcgis_chunk(slice_sample(queries, n = TEST_N), for_storage = FALSE, token = NULL)
  print(answers |> mutate(tier = arcgis_tier(addr_type)) |> count(addr_type, tier))
  print(select(answers, street_q, city_q, lon, lat, addr_type, score), n = TEST_N)
  # stop() instead of quit() so a sourced session is not closed
  stop("Test run finished (nothing stored); set TEST_N <- NA for the full run", call. = FALSE)
}

## ===============================================
#' Geocode ----
## ===============================================

cache <- read_arcgis_cache(CACHE_PATH)
key <- \(d) paste(d$street_q, d$city_q, d$zip_q, sep = "|")

# A token is only needed when there are queries the cache does not have yet
token <- NULL
if (any(!key(queries) %in% key(cache))) {
  if (is.null(arcgisutils::arc_token())) {
    token_string <- Sys.getenv("ARCGIS_TOKEN")
    if (!nzchar(token_string)) {
      cli::cli_abort(c(
        "No ArcGIS token found, and some queries are not cached yet.",
        i = "In the R session run {.code Sys.setenv(ARCGIS_TOKEN = \"<your token>\")} (do not save it in a file), or call {.fn arcgisutils::set_arc_token}.",
        i = "For a free test without a token run with {.code --test 20}."
      ))
    }
    arcgisutils::set_arc_token(arcgisutils::auth_key(token_string))
  }
  token <- arcgisutils::arc_token()
}
cache <- geocode_arcgis_queries(queries, cache, CACHE_PATH, token)

## ===============================================
#' One row per building ----
## ===============================================

geocodes <- universe |>
  select(bcs_id, year, street_q, city_q, zip_q) |>
  left_join(cache, by = join_by(street_q, city_q, zip_q), relationship = "many-to-one") |>
  transmute(
    bcs_id, year,
    geo_lat = lat, geo_long = lon,
    geo_tier = arcgis_tier(addr_type),
    geo_source = "arcgis_r",
    arcgis_addr_type = addr_type, arcgis_score = score, arcgis_match_addr = match_addr
  )

# Plausibility checks: distance to the nearest CCD
# school of the building's district, and a bounding box around New York
distances <- geocodes |>
  filter(!is.na(geo_lat)) |>
  select(bcs_id, geo_lat, geo_long) |>
  nearest_ccd_school_miles(bcs, crosswalk, ccd, digits = 2)

geocodes <- geocodes |>
  left_join(distances, by = join_by(bcs_id), relationship = "one-to-one") |>
  mutate(
    geo_flag = case_when(
      is.na(geo_lat) ~ NA_character_,
      !in_new_york(geo_lat, geo_long, west = -79.9) ~ "outside_ny",
      geo_dist_ccd_mi > FAR_FROM_DISTRICT_MILES ~ "far_from_district_schools",
      .default = "ok"
    )
  )

## ===============================================
#' Exports and log ----
## ===============================================

saveRDS(geocodes, here("02_identify_schools", "data_rds", "bcs_geocodes_arcgis.rds"))
write_csv(geocodes, here("02_identify_schools", "data_csv", "bcs_geocodes_arcgis.csv"), na = "")

for (y in c("2005", "2010", "2015")) {
  in_year <- filter(geocodes, year == y)
  log_add(STEP, "buildings in the universe with a street", nrow(in_year), y)
  for (tier in c("poi", "address", "street", "postal", "other")) {
    log_add(STEP, paste("tier", tier), sum(in_year$geo_tier %in% tier), y)
  }
  log_add(STEP, "no match", sum(is.na(in_year$geo_tier)), y)
  log_add(STEP, "flagged (outside NY or > 25 mi from the district's schools)",
          sum(!in_year$geo_flag %in% c("ok", NA)), y)
}
log_render()
print(count(geocodes, year, geo_tier))
