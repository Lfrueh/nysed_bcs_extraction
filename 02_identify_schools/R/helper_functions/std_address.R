#' Standardize street addresses and ZIP codes
#' No dependencies to run beforehand.
#' ================================================

## ===============================================
#' Lookup tables ----
## ===============================================

SUFFIX <- c(
  STREET = "ST", AVENUE = "AVE", AV = "AVE", ROAD = "RD", DRIVE = "DR",
  BOULEVARD = "BLVD", LANE = "LN", COURT = "CT", PLACE = "PL",
  HIGHWAY = "HWY", PARKWAY = "PKWY", TURNPIKE = "TPKE", CIRCLE = "CIR",
  TERRACE = "TER", SQUARE = "SQ", EXTENSION = "EXT", TRAIL = "TRL",
  PLAZA = "PLZ", ALLEY = "ALY", WAY = "WAY", LOOP = "LOOP", ROW = "ROW",
  PIKE = "PIKE"
)

DIRS <- c(
  NORTH = "N", SOUTH = "S", EAST = "E", WEST = "W",
  NORTHEAST = "NE", NORTHWEST = "NW", SOUTHEAST = "SE", SOUTHWEST = "SW"
)

ORD <- c(
  FIRST = "1ST", SECOND = "2ND", THIRD = "3RD", FOURTH = "4TH",
  FIFTH = "5TH", SIXTH = "6TH", SEVENTH = "7TH", EIGHTH = "8TH",
  NINTH = "9TH", TENTH = "10TH"
)

# County routes are replaced before state routes so "CR" is not read as a
# state route
COUNTY_ROUTE <- paste0(
  "\\b(COUNTY ROUTE|COUNTY RTE|COUNTY ROAD|COUNTY RD|CO ROUTE|CO RTE|",
  "CO ROAD|CO RD|CNTY RD|CR)\\b ?"
)
STATE_ROUTE <- paste0(
  "\\b(STATE ROUTE|STATE RTE|STATE RT|STATE HIGHWAY|STATE HWY|NYS ROUTE|",
  "NYS RTE|NYS RT|NYS HWY|NY ROUTE|NY RTE|NY RT|NY HWY|ST RT|ST RTE|SR|",
  "ROUTE|RTE|RT|US ROUTE|US RT|US HWY|US HIGHWAY)\\b ?"
)

## ===============================================
#' Street ----
## ===============================================

#' Replace each name of a lookup vector by its short form
#'
#' @param s Character vector.
#' @param lookup Named character vector (names = long form).
#' @return Character vector, same length as `s`.
replace_words <- function(s, lookup) {
  for (nm in names(lookup)) {
    s <- stringr::str_replace_all(s, paste0("\\b", nm, "\\b"), lookup[[nm]])
  }

  s
}

#' Standardize a street address
#'
#' Suffixes, directions, ordinals and state / county routes are made
#' uniform so addresses from the BCS and the CCD compare equal. An address
#' is "vague" when it has no house number or is a PO box.
#'
#' @param x Character vector of street addresses.
#' @return Tibble with `street_std`, `street_num` (first house number),
#'   `street_name` (without suffix and leading / trailing direction),
#'   `street_pobox` and `street_vague`.
std_street <- function(x) {
  s <- toupper(stringi::stri_trans_general(ifelse(is.na(x), "", x), "Latin-ASCII")) |>
    stringr::str_replace_all("[.,#;]", " ") |>
    stringr::str_replace_all("\\s+", " ") |>
    stringr::str_trim()

  pobox <- stringr::str_detect(
    s, "\\bP ?O BOX\\b|\\bPOST OFFICE BOX\\b|\\bBOX [0-9]+\\b"
  )

  s <- s |>
    stringr::str_replace(
      "\\b(APT|UNIT|STE|SUITE|BLDG|BUILDING|FLOOR|FL|RM|ROOM|TRAILER|LOT)\\b.*$",
      ""
    ) |>
    stringr::str_trim() |>
    stringr::str_replace_all(COUNTY_ROUTE, "CR ") |>
    # "NY 22" and "NYS 22" are state route 22
    stringr::str_replace_all("\\b(NYS|NY) (?=[0-9])", "RT ") |>
    stringr::str_replace_all(STATE_ROUTE, "RT ") |>
    replace_words(ORD) |>
    replace_words(DIRS) |>
    replace_words(SUFFIX) |>
    stringr::str_replace_all("\\bSAINT\\b|\\bSTE\\b", "ST") |>
    stringr::str_squish()

  num <- stringr::str_extract(s, "^[0-9]+")

  # "191 & 145 CLINTON ST" and "123-125 MAIN ST" drop all their numbers
  rest <- s |>
    stringr::str_replace("^[0-9]+( ?(&|AND|,|-) ?[0-9]+)*[A-Z]?\\b", "") |>
    stringr::str_trim() |>
    stringr::str_replace("^[0-9]+ ", "") |>
    stringr::str_trim()

  name <- rest |>
    stringr::str_replace(
      "\\b(ST|AVE|RD|DR|BLVD|LN|CT|PL|HWY|PKWY|TPKE|CIR|TER|SQ|EXT|TRL|PLZ|ALY)$",
      ""
    ) |>
    stringr::str_trim() |>
    stringr::str_replace("^[NSEW] (?=[A-Z0-9])", "") |>
    stringr::str_replace(" [NSEW]$", "") |>
    stringr::str_trim()

  tibble::tibble(
    street_std = s,
    street_num = num,
    street_name = name,
    street_pobox = pobox,
    street_vague = is.na(num) | s == "" | pobox
  )
}

## ===============================================
#' ZIP ----
## ===============================================

#' First five digits of a ZIP code ("14801 - 1335" -> "14801")
#'
#' @param x Character vector.
#' @return Character vector, same length as `x`.
std_zip5 <- function(x) {
  stringr::str_extract(x, "[0-9]{5}")
}
