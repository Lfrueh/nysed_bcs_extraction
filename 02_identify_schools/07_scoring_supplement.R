#' Supplement table for the building-to-school scoring: how many candidate
#' pairs, and how many assigned matches, fall into each category of each score
#' component. Free (no matching is redone).
#' Run after 06_match_buildings.R.
#' Output: results/supplement_score_categories.csv (pairs and assigned matches
#' per score category) and results/supplement_match_confidence.csv
#' (building-years by match confidence and year), and
#' results/supplement_top_score_summary.csv (distribution of each building's
#' best score), and results/supplement_records_dropped.csv (records dropped
#' and kept before matching, from the match log), and
#' results/low_confidence_match_info.csv (what the low-confidence and unmatched
#' buildings look like), and results/supplement_score_direction.csv and .docx (one row per
#' score component: share of assigned matches with supporting, neutral and
#' contradicting evidence; for the manuscript).
#' ================================================

## ===============================================
#' Setup ----
## ===============================================

library(dplyr)
library(readr)
library(tidyr)
library(stringr)
library(flextable)
library(here)

source(here("02_identify_schools", "R", "helper_functions", "scoring_supplement.R"))

## ===============================================
#' Imports ----
## ===============================================

# ncessch is read as text so IDs keep their leading zeros
pairs <- read_csv(
  here("02_identify_schools", "data_csv", "building_school_candidates.csv"),
  col_types = cols(.default = col_guess(), ncessch = col_character()),
  progress = FALSE
)
match <- readRDS(here("02_identify_schools", "data_rds", "building_school_match.rds"))
geocodes <- readRDS(here("02_identify_schools", "data_rds", "bcs_geocodes_arcgis.rds"))

## ===============================================
#' Label pairs and count ----
## ===============================================

# `assigned` = the pair is the school the building was finally given (this
# includes schools assigned by the weaker rules, as long as the school is in
# the candidate pool)
pairs <- pairs |>
  left_join(select(geocodes, bcs_id, geo_tier),
            by = join_by(bcs_id), relationship = "many-to-one") |>
  left_join(
    transmute(match, bcs_id, ncessch, assigned = TRUE),
    by = join_by(bcs_id, ncessch), relationship = "one-to-one"
  ) |>
  mutate(assigned = coalesce(assigned, FALSE))

labels <- label_score_categories(pairs) |>
  mutate(assigned = pairs$assigned[pair_row])

n_assigned_total <- sum(pairs$assigned)

# Points are one value per category, except the fuzzy-name category, whose
# points vary with the similarity (shown as a range)
fmt_pts <- \(x) if_else(
  min(x) == max(x), as.character(round(min(x), 1)),
  paste(round(min(x), 1), "to", round(max(x), 1))
)

supplement <- labels |>
  summarise(
    top_points = max(points),
    points = fmt_pts(points),
    n_pairs = n(),
    n_assigned = sum(assigned),
    .by = c(component, category)
  ) |>
  mutate(
    pct_pairs = round(100 * n_pairs / nrow(pairs), 1),
    pct_assigned = round(100 * n_assigned / n_assigned_total, 1)
  ) |>
  arrange(factor(component, levels = unique(labels$component)), desc(top_points)) |>
  select(-top_points)

## ===============================================
#' Match confidence by year ----
## ===============================================

# Share of the matching universe (matched + unmatched) in each confidence tier
tiers <- tribble(
  ~confidence, ~definition,
  "high", "best score >= 60 and 10 or more points ahead of the runner-up, or the only candidate with score >= 45",
  "medium", "best score 40 to below the high rule",
  "low", "best score 20 to below 40",
  "propagated", "school matched in another survey year (same district and building ID)",
  "elimination", "the district's only CCD school with the same lowest and highest grade",
  "hint", "school from another survey year, accepted when nothing contradicts it",
  "district_name", "school named like the district (one-school K-12 districts)",
  "unmatched", "best score below 20 and no weaker rule applied"
)

by_tier <- match |>
  filter(match_status %in% c("matched", "unmatched")) |>
  mutate(confidence = if_else(match_status == "unmatched", "unmatched", confidence)) |>
  count(year, confidence)

year_totals <- by_tier |> summarise(total = sum(n), .by = year)

confidence_table <- tiers |>
  cross_join(distinct(by_tier, year)) |>
  left_join(by_tier, by = join_by(confidence, year)) |>
  mutate(n = coalesce(n, 0L)) |>
  left_join(year_totals, by = join_by(year)) |>
  mutate(pct = round(100 * n / total, 1)) |>
  select(confidence, definition, year, n, pct) |>
  pivot_wider(names_from = year, values_from = c(n, pct), names_glue = "{.value}_{year}") |>
  mutate(
    n_all = rowSums(pick(starts_with("n_"))),
    pct_all = round(100 * n_all / sum(year_totals$total), 1)
  ) |>
  select(confidence, definition, ends_with("2005"), ends_with("2010"),
         ends_with("2015"), n_all, pct_all)

# The tiers must add up to the universe
stopifnot(sum(confidence_table$n_all) == sum(year_totals$total))
confidence_table <- mutate(confidence_table, row_type = "final tier (rows add to the universe)")

# Summary rows (they overlap the tier rows, so they are not added to them):
# unmatched after the scoring step alone vs after every later rule
scored <- read_csv(
  here("02_identify_schools", "data_csv", "scoring_stage_confidence.csv"),
  col_types = cols(.default = col_character()), progress = FALSE
)
stage_row <- function(label, definition, per_year_n) {
  n <- per_year_n[c("2005", "2010", "2015")]
  tot <- year_totals$total[match(c("2005", "2010", "2015"), year_totals$year)]
  tibble(
    confidence = label, definition = definition,
    n_2005 = n[[1]], pct_2005 = round(100 * n[[1]] / tot[1], 1),
    n_2010 = n[[2]], pct_2010 = round(100 * n[[2]] / tot[2], 1),
    n_2015 = n[[3]], pct_2015 = round(100 * n[[3]] / tot[3], 1),
    n_all = sum(n), pct_all = round(100 * sum(n) / sum(tot), 1),
    row_type = "stage summary (overlaps the tier rows)"
  )
}
count_year <- \(d) table(factor(d$year, levels = c("2005", "2010", "2015")))
scored <- semi_join(scored, filter(match, match_status %in% c("matched", "unmatched")),
                    by = join_by(bcs_id))
confidence_table <- bind_rows(
  confidence_table,
  stage_row("unmatched after scoring",
            "best score below 20 (or non-school name), before propagation, elimination, hint and district-named rules",
            count_year(filter(scored, confidence_scored == "none"))),
  stage_row("unmatched after all steps",
            "still no school after every rule",
            count_year(filter(match, match_status == "unmatched")))
)
write_csv(confidence_table, here("02_identify_schools", "results", "supplement_match_confidence.csv"))

## ===============================================
#' Exports ----
## ===============================================

write_csv(supplement, here("02_identify_schools", "results", "supplement_score_categories.csv"))

## ===============================================
#' Direction of evidence per component (manuscript table) ----
## ===============================================

# Every assigned match is scored on all components, so the 38 category rows
# overlap across components. Collapsing each component to supporting / neutral /
# contradicting gives rows that sum to 100% and compare directly.
# Direction comes from the points: any positive value (including partial-credit
# ranges such as "0 to 24") = supporting, negative = contradicting, 0 = neutral
# (no evidence, not compared, or no penalty).
component_labels <- c(
  name = "Building name", address_street = "Street address",
  address_zip = "ZIP code", distance = "Distance between locations",
  grades = "Grades served", enrollment = "Enrollment",
  level = "School level", school_number = "School number",
  school_closed_or_inactive = "CCD school closed or inactive",
  school_from_other_year = "School from another CCD year"
)
score_direction <- supplement |>
  mutate(
    # largest number in the points string ("7.5 to 13.9" -> 13.9; "-20" -> -20)
    max_points = purrr::map_dbl(points, \(x) max(as.numeric(str_extract_all(x, "-?[0-9.]+")[[1]]))),
    direction = case_when(
      max_points > 0 ~ "supporting",
      max_points < 0 ~ "contradicting",
      .default = "neutral"
    )
  ) |>
  summarise(n_assigned = sum(n_assigned), .by = c(component, direction)) |>
  complete(component, direction = c("supporting", "neutral", "contradicting"),
           fill = list(n_assigned = 0)) |>
  mutate(
    total = sum(n_assigned), pct = 100 * n_assigned / total, .by = component
  ) |>
  select(component, direction, pct) |>
  pivot_wider(names_from = direction, values_from = pct) |>
  mutate(
    component = factor(component, levels = names(component_labels),
                       labels = component_labels),
    across(c(supporting, neutral, contradicting), \(x) round(x, 1))
  ) |>
  arrange(desc(supporting)) |>
  select(component, supporting, neutral, contradicting)
# every component must total 100% of assigned matches (up to rounding)
stopifnot(all(abs(rowSums(score_direction[, -1]) - 100) < 0.2))
write_csv(score_direction, here("02_identify_schools", "results", "supplement_score_direction.csv"))

# Word version for the manuscript; flextable keeps it editable in Word
n_assigned_total <- sum(filter(supplement, component == "name")$n_assigned)
direction_ft <- score_direction |>
  mutate(across(-component, \(x) formatC(x, format = "f", digits = 1))) |>
  flextable() |>
  set_header_labels(component = "Score component", supporting = "Supporting",
                    neutral = "Neutral", contradicting = "Contradicting") |>
  add_header_row(values = c("", "% of assigned matches"), colwidths = c(1, 3)) |>
  add_footer_lines(paste0(
    "N = ", format(n_assigned_total, big.mark = ","), " assigned building-year matches. ",
    "Supporting = the component added points to the assigned school's score; ",
    "contradicting = it subtracted points; neutral = no points (no evidence, or ",
    "the item was missing on either side and not compared). ",
    "Rows sum to 100%."
  )) |>
  align(j = 2:4, align = "center", part = "all") |>
  autofit() |>
  fontsize(size = 10, part = "all")
save_as_docx(direction_ft,
             path = here("02_identify_schools", "results", "supplement_score_direction.docx"))
print(score_direction, n = Inf)

## ===============================================
#' Records dropped before matching ----
## ===============================================

# Counts from step 03 of the match log, in the order the rules are applied
records_metrics <- c(
  "BCS building records in",
  "dropped: only PreK / Other / Ungraded grades listed (first filter)",
  "dropped: not instructional and 0 permanent students",
  "dropped: not instructional, permanent students missing, no classroom sq ft",
  "dropped: 0 or missing permanent students and no grades listed",
  "dropped: BOCES district (regional shared-service agency)",
  "dropped: exact repeat of another 2015 form row",
  "dropped, total",
  "BCS building records kept (the matching universe)"
)
records_dropped <- read_csv(
  here("02_identify_schools", "logs", "match_log_table.csv"),
  col_types = cols(.default = col_character()), progress = FALSE
) |>
  filter(step == "03 Standardize", metric %in% records_metrics) |>
  select(metric, `2005`, `2010`, `2015`) |>
  arrange(match(metric, records_metrics))
stopifnot(nrow(records_dropped) == length(records_metrics))
write_csv(records_dropped, here("02_identify_schools", "results", "supplement_records_dropped.csv"))

## ===============================================
#' Low-confidence and unmatched buildings ----
## ===============================================

# Three traits of the hard-to-match buildings: a generic name ("Main Building"
# or a level word only), a route / highway address with no house number, and a
# rural location by the CCD locale. Rural: for a low-confidence match, the
# matched school's CCD locale; an unmatched building has no school, so the
# locale of the schools in its district is used (rural when at least half are).
bcs_std <- readRDS(here("02_identify_schools", "data_rds", "bcs_std.rds"))
ccd_std <- readRDS(here("02_identify_schools", "data_rds", "ccd_std.rds"))
crosswalk <- readRDS(here("02_identify_schools", "data_rds", "district_crosswalk.rds"))

is_rural <- \(x) stringr::str_detect(coalesce(as.character(x), ""), stringr::regex("rural", ignore_case = TRUE))
locales <- purrr::map2(ccd_std$data, ccd_std$year, \(d, y) {
  transmute(d, ccd_year = as.character(y), ncessch, leaid = as.character(leaid),
            locale = urban_centric_locale_label)
}) |> bind_rows()
district_rural <- locales |>
  summarise(district_rural_share = mean(is_rural(locale)), .by = c(leaid, ccd_year))

hard <- match |>
  filter(match_status == "unmatched" | confidence == "low") |>
  select(bcs_id, year, confidence, match_status, ncessch, ccd_year, beds_district_12) |>
  left_join(select(bcs_std, bcs_id, name_generic, street_std, street_num), by = join_by(bcs_id)) |>
  left_join(select(crosswalk, year, beds_district_12, ccd_leaid, cw_ccd_year = ccd_year),
            by = join_by(year, beds_district_12)) |>
  left_join(select(locales, ncessch, ccd_year, school_locale = locale),
            by = join_by(ncessch, ccd_year)) |>
  left_join(district_rural, by = join_by(ccd_leaid == leaid, cw_ccd_year == ccd_year)) |>
  mutate(
    group = if_else(match_status == "unmatched", "Unmatched", "Low confidence"),
    generic_name = coalesce(name_generic, FALSE),
    route_no_number = stringr::str_detect(
      tolower(coalesce(street_std, "")),
      "\\b(hwy|highway|rt|rte|route|co rt|county rt|state rt|us|ny|cr)\\b"
    ) & (is.na(street_num) | street_num == ""),
    rural = if_else(!is.na(school_locale), is_rural(school_locale), district_rural_share >= 0.5)
  )

low_confidence_info <- bind_rows(hard, mutate(hard, group = "Low confidence + unmatched")) |>
  summarise(
    N = n(),
    generic_name_n = sum(generic_name), route_no_number_n = sum(route_no_number),
    rural_n = sum(rural, na.rm = TRUE),
    .by = group
  ) |>
  mutate(
    generic_name_pct = round(100 * generic_name_n / N, 1),
    route_no_number_pct = round(100 * route_no_number_n / N, 1),
    rural_pct = round(100 * rural_n / N, 1)
  ) |>
  arrange(match(group, c("Low confidence", "Unmatched", "Low confidence + unmatched")))
write_csv(low_confidence_info, here("02_identify_schools", "results", "low_confidence_match_info.csv"))

## ===============================================
#' Best-score distribution ----
## ===============================================

# Each building-year's highest-scoring candidate (rank 1), before the later
# rules; overall and by survey year
top_score_stats <- \(x) tibble(
  n = length(x), min = min(x), p25 = quantile(x, 0.25, names = FALSE),
  median = median(x), mean = mean(x), p75 = quantile(x, 0.75, names = FALSE),
  max = max(x)
)
top_scores <- filter(pairs, rank == 1)
top_score_summary <- bind_rows(
  top_scores |> summarise(top_score_stats(score)) |> mutate(year = "all"),
  top_scores |> summarise(top_score_stats(score), .by = year) |>
    mutate(year = as.character(year)) |> arrange(year)
) |>
  relocate(year) |>
  mutate(across(min:max, \(x) round(x, 1)))
write_csv(top_score_summary, here("02_identify_schools", "results", "supplement_top_score_summary.csv"))

cat("written:", nrow(supplement), "category rows and", nrow(confidence_table), "confidence rows\n")
