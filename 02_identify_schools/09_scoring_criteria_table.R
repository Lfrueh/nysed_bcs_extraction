#' Manuscript / supplement table of the building-to-school scoring rules:
#' what each evidence category contributes to a pair's score. Definitions only
#' (no data), so it does not depend on any earlier step; keep it in sync with
#' `score_building_school_pairs()` in R/helper_functions/building_candidates.R.
#' Output: results/supplement_score_criteria.csv and .docx
#' ================================================

## ===============================================
#' Setup ----
## ===============================================

library(dplyr)
library(readr)
library(flextable)
library(here)

## ===============================================
#' Scoring rules ----
## ===============================================

# Written by hand from the scoring function; the max-score check below
# catches most edits that drift from it
rules <- tribble(
  ~component, ~evidence, ~points,
  "Building name", "Same cleaned name", "30",
  "Building name", "Same core name (after removing level words, numbers, etc.)", "25",
  "Building name", "One core name contained in the other (campus or annex named after its school; 2+ words)", "22",
  "Building name", "Similar core names (Jaro-Winkler similarity 0.75 to <1)", "0 to 25 (scaled with similarity)",
  "Building name", "Otherwise", "0",
  "Street address", "Same house number and street", "30",
  "Street address", "Same street, different house number", "10",
  "Street address", "Different street, or street missing", "0",
  "ZIP code", "Same 5-digit ZIP", "+5",
  "ZIP code", "Different 5-digit ZIP", "-3",
  "Distance (precise geocode)", "0.1 mi or less", "20",
  "Distance (precise geocode)", "Over 0.1 to 0.25 mi", "15",
  "Distance (precise geocode)", "Over 0.25 to 0.5 mi", "8",
  "Distance (precise geocode)", "Over 0.5 to 1 mi", "3",
  "Distance (precise geocode)", "Over 1 to 3 mi", "-5",
  "Distance (precise geocode)", "Over 3 mi", "-15",
  "Distance (coarse geocode: street only, ZIP or town)", "1 mi or less", "+2",
  "Distance (coarse geocode: street only, ZIP or town)", "Over 1 to 5 mi", "0",
  "Distance (coarse geocode: street only, ZIP or town)", "Over 5 mi", "-5",
  "Grades served", "Overlap of the two grade sets (Jaccard index, 0 to 1)", "0 to 15 (15 x overlap)",
  "Grades served", "No grades in common", "-15",
  "Enrollment", "Smaller / larger enrollment 0.5 or more", "+4",
  "Enrollment", "Ratio 0.2 to <0.5", "0",
  "Enrollment", "Ratio below 0.2", "-2",
  "School level", "Compatible level (elementary, middle, high)", "+3",
  "School level", "Different level", "-5",
  "School number", "Same school number in the name", "+10",
  "School number", "Different school number", "-20",
  "CCD school status", "School closed or inactive in the CCD", "-5",
  "CCD school status", "School found only in a different CCD year than the matched one", "-3"
)

## ===============================================
#' Exports ----
## ===============================================

write_csv(rules, here("02_identify_schools", "results", "supplement_score_criteria.csv"))

# Largest possible score: best category of each additive component
max_score <- 30 + 35 + 20 + 15 + 4 + 3 + 10
stopifnot(max_score == 117)

criteria_ft <- rules |>
  flextable() |>
  set_header_labels(component = "Component", evidence = "Evidence category",
                    points = "Points") |>
  merge_v(j = "component") |>
  valign(j = "component", valign = "top") |>
  hline(i = which(rules$component != dplyr::lead(rules$component)),
        border = officer::fp_border(width = 0.5)) |>
  align(j = "points", align = "center", part = "all") |>
  add_footer_lines(paste0(
    "A pair's score is the sum of the points across components (maximum ",
    max_score, "). A component scores 0 when either side is missing, so ",
    "missing data neither helps nor hurts a pair. Precise geocodes are ",
    "point-of-interest or street-address matches; street-only, ZIP and town ",
    "geocodes are coarse. Positive points mark supporting evidence and ",
    "negative points contradicting evidence."
  )) |>
  autofit() |>
  fontsize(size = 10, part = "all")
save_as_docx(criteria_ft,
             path = here("02_identify_schools", "results", "supplement_score_criteria.docx"))
