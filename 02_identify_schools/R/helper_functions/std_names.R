#' Standardize district and school / building names
#' Needs std_text.R (std_ascii, expand_abbrev) to be sourced first.
#' Rules live in the tables at the top so they are easy to extend as the
#' matching shows new problems.
#' ================================================

## ===============================================
#' District names ----
## ===============================================

# Type words come first (longest phrases first) because a district's type
# rarely changes when its name does. In New York "CSD" is a CENTRAL school
# district and "City SD" is a separate type.
DISTRICT_TYPE <- tibble::tribble(
  ~pattern, ~type,
  # "Educational Service" alone catches BOCES with no "BOCES" in the name
  # (Champlain Valley Educational Service)
  "\\bboard of cooperative educational services?\\b|\\bboces\\b|\\beducational services?\\b", "boces",
  "\\bcentral high school district\\b|\\bchsd\\b|\\bcentral high sd\\b", "chsd",
  paste0(
    "\\bunion free school district\\b|\\bunion free sd\\b|\\bu f s d\\b|",
    "\\bufsd\\b|\\busfd\\b|\\bufs d\\b|\\bunion free\\b"
  ), "ufsd",
  paste0(
    "\\bcentral school district\\b|\\bcentral sd\\b|\\bc s d\\b|",
    "\\bcsd\\b|\\bcent sd\\b"
  ), "csd",
  paste0(
    "\\bcity school district\\b|\\bcity sd\\b|\\bcity school dist\\b|",
    "\\bcity schools?\\b"
  ), "city",
  paste0(
    "\\bcommon school district\\b|\\bcommon sd\\b|\\bcomn sd\\b|",
    "\\bcomn\\b|\\bcommon\\b"
  ), "common",
  "\\bspecial act\\b", "specialact"
)

DISTRICT_ABBREV <- tibble::tribble(
  ~pattern, ~to,
  "\\bst\\b|\\bste\\b", "saint",
  "\\bmt\\b", "mount",
  "\\bft\\b", "fort",
  "\\bn y\\b|\\bnys\\b|\\bny\\b", " ",
  paste0(
    "\\bsch dist\\b|\\bschool district\\b|\\bschool dist\\b|\\bdistrict\\b|",
    "\\bdist\\b|\\bsd\\b|\\bschools?\\b"
  ), " ",
  "\\bthe\\b|\\bof\\b|\\btown\\b|\\bvillage\\b", " ",
  "\\bcentral\\b|\\bcent\\b", " "
)

#' Split a district name into its core name and its type
#'
#' "ALBANY CITY SD" and "Albany City School District" both give core
#' "albany" and type "city". A leading "NY" is read as "New York" ("NY
#' Mills"). Word order is kept; hyphenated names stay separate words.
#'
#' @param x Character vector of district names.
#' @return Tibble with `district_core` and `district_type`.
std_district_name <- function(x) {
  s <- std_ascii(x) |>
    stringr::str_replace("^(ny|n y)\\b", "new york")
  type <- rep(NA_character_, length(s))

  for (i in seq_len(nrow(DISTRICT_TYPE))) {
    hit <- is.na(type) & stringr::str_detect(s, DISTRICT_TYPE$pattern[i])
    type[hit] <- DISTRICT_TYPE$type[i]
  }
  for (i in seq_len(nrow(DISTRICT_TYPE))) {
    s <- stringr::str_replace_all(s, DISTRICT_TYPE$pattern[i], " ")
  }

  core <- expand_abbrev(s, DISTRICT_ABBREV) |>
    stringr::str_replace_all("\\s+", " ")

  tibble::tibble(district_core = core, district_type = type)
}

## ===============================================
#' School / building names ----
## ===============================================

LEVEL_WORDS <- tibble::tribble(
  ~pattern, ~to,
  paste0(
    "\\b(jr sr high|junior senior high|jr sr|junior senior|middle high|",
    "ms hs|m s h s|6 12|7 12)\\b"
  ), "secondary",
  paste0(
    "\\b(elementary|elem|elm|el|es|e s|primary|prim|",
    "intermediate elementary|lower)\\b"
  ), "elementary",
  paste0(
    "\\b(middle|ms|m s|jr high|junior high|jhs|j h s|jr sr high|",
    "intermediate|interm|inter|int)\\b"
  ), "middle",
  "\\b(high|hs|h s|senior high|sr high|shs|s h s|secondary)\\b", "high",
  paste0(
    "\\b(early childhood|early learning|ecc|pre k|prek|pre kindergarten|",
    "kindergarten center)\\b"
  ), "early"
)

NAME_ABBREV <- tibble::tribble(
  ~pattern, ~to,
  "\\bsaint\\b|\\bst\\b|\\bste\\b", "saint",
  "\\bmt\\b", "mount",
  "\\bft\\b", "fort",
  "\\bsci\\b", "science",
  "\\btech\\b", "technology",
  "\\b(science technology|science tech|scitech|sciencetech)\\b",
  "science technology",
  "\\b(ben|benjamin) franklin\\b", "franklin",
  "\\b(alex|alexander) hamilton\\b", "hamilton",
  "\\bjfk\\b|\\bj f k\\b", "john kennedy",
  "\\bgeorge washington\\b", "washington",
  "\\bmlk\\b", "martin luther king",
  "\\bfrederick law olmstead\\b|\\bfrederick olmstead\\b", "olmstead"
)

# Words that carry no information about WHICH school it is
GENERIC <- paste0(
  "\\b(school|schools|building|bldg|bldgs|bld|annex|campus|the|and|of|at|",
  "for|in|main|admin|administration|academy|public|magnet|achievement|",
  "center|centre|ctr|community|district|unit|portable|temporary)\\b"
)

# Words that mark a building that is not a school (bus garage, offices ...)
NONSCHOOL <- paste0(
  "\\b(bus|buses|transportation|transport|garage|maintenance|warehouse|",
  "storage|stadium|field house|fieldhouse|press box|cogeneration|cogen|",
  "plant|district offices?|central offices?|offices?|board of education|",
  "boe|operations|grounds|facilities|pool|natatorium|concession|",
  "athletic complex|ice rink|farm|greenhouse|shop barn|salt|fuel|",
  "administration|administrative|admin)\\b"
)

#' Standardize school or building names
#'
#' @param x Character vector of school / building names.
#' @return Tibble with `name_clean`, `name_core` (no generic or level
#'   words), `name_level` (elementary, middle, high, secondary, early),
#'   `name_num` (school number), `name_generic` (nothing left but generic
#'   words) and `name_nonschool` (bus garage, offices ...).
std_school_name <- function(x) {
  s <- std_ascii(x) |>
    # "PS 66" and "P.S. #66" keep only the number
    stringr::str_replace_all(
      "\\b(p s|ps|i s|is|j h s|public school)\\s*(?=[0-9])", " "
    )
  s <- expand_abbrev(s, NAME_ABBREV)

  # An ordinal ("5th avenue") is not a school number
  s_noord <- stringr::str_replace_all(s, "\\b[0-9]+(st|nd|rd|th)\\b", " ")
  num <- stringr::str_extract(s_noord, "[0-9]+")
  nonschool <- stringr::str_detect(s, NONSCHOOL)

  level <- rep(NA_character_, length(s))
  for (i in seq_len(nrow(LEVEL_WORDS))) {
    hit <- is.na(level) & stringr::str_detect(s, LEVEL_WORDS$pattern[i])
    level[hit] <- LEVEL_WORDS$to[i]
  }

  # "High School / Middle School" houses both levels
  has_mid <- stringr::str_detect(
    s, "\\b(middle|ms|m s|jr high|junior high|jhs|j h s)\\b"
  )
  has_hi <- s |>
    stringr::str_replace_all("\\b(jr high|junior high)\\b", " ") |>
    stringr::str_detect("\\b(high|hs|h s|shs|s h s)\\b")
  level[level %in% c("middle", "high") & has_mid & has_hi] <- "secondary"

  clean <- expand_abbrev(s, LEVEL_WORDS) |>
    stringr::str_replace_all("\\b(school|schools|building|bldg|bld)\\b", " ") |>
    stringr::str_squish()

  core <- clean |>
    stringr::str_replace_all(GENERIC, " ") |>
    stringr::str_replace_all(
      "\\b(elementary|middle|high|early|secondary)\\b", " "
    ) |>
    stringr::str_replace_all("\\b[a-z]\\b", " ") |>
    stringr::str_replace_all("\\b[0-9]+(st|nd|rd|th)\\b", " ") |>
    stringr::str_replace_all("[0-9]+", " ") |>
    stringr::str_squish()

  tibble::tibble(
    name_clean = clean,
    name_core = core,
    name_level = level,
    name_num = num,
    name_generic = core == "" | is.na(core),
    name_nonschool = nonschool
  )
}
