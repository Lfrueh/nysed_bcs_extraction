#' STEP 4 of the BCS cleaning: checks on the final building-year table.
#' Counts by year, missingness by year for every variable, range and
#' consistency checks, and a look at items whose answer mix jumps between
#' years (a sign of an extraction or form change problem). Tables go to
#' data_csv/checks_*.csv and a summary is printed.
#' Run after 03_link_schools.R.
#' ================================================

## ===============================================
#' Setup ----
## ===============================================

library(dplyr)
library(readr)
library(tidyr)
library(purrr)
library(stringr)
library(here)

OUT <- here("03_clean_data", "data_csv")

# A level share that moves this much between survey years is worth a look
DRIFT_THRESHOLD <- 0.30

## ===============================================
#' Imports ----
## ===============================================

bld <- readRDS(here("03_clean_data", "data_rds", "bcs_building_year.rds"))
row_counts <- read_csv(file.path(OUT, "pivot_row_counts.csv"),
                       col_types = cols(.default = col_character()),
                       progress = FALSE)

## ===============================================
#' Counts by year ----
## ===============================================

# Rows by year and status ----
counts <- bld |>
  count(year, data_source, match_status) |>
  arrange(year, match_status)

# Row count against the input ----
# One row per building-year; kept rows + dropped rows (BOCES, non-instructional)
# must equal distinct year + file_name in merged_long
dropped_audit <- read_csv(file.path(OUT, "checks_dropped_buildings.csv"),
                          col_types = cols(.default = col_character()),
                          progress = FALSE) |>
  summarise(n_dropped = sum(as.integer(n_dropped)), .by = year)
count_check <- bld |>
  count(year, name = "n_rows") |>
  left_join(
    mutate(row_counts, n_input_buildings = as.integer(n_input_buildings)),
    by = join_by(year)
  ) |>
  left_join(dropped_audit, by = join_by(year)) |>
  mutate(
    rows_match_input = n_rows + n_dropped == n_input_buildings,
    only_in_universe = all(bld$match_status %in% c("matched", "unmatched"))
  )
stopifnot(all(bld$match_status %in% c("matched", "unmatched")))

stopifnot(all(count_check$rows_match_input), !anyDuplicated(bld$bcs_id))

## ===============================================
#' Missingness by year ----
## ===============================================

# List columns (grades_list) are summarised through grade_min instead
miss_vars <- setdiff(names(bld), c("bcs_id", "year", "file_name", "grades_list"))

missingness <- bld |>
  summarise(across(all_of(miss_vars), \(x) sum(is.na(x))), n = n(),
            .by = year) |>
  pivot_longer(-c(year, n), names_to = "variable", values_to = "n_na") |>
  mutate(pct_na = round(100 * n_na / n, 1)) |>
  arrange(variable, year)

## ===============================================
#' Flagged cells ----
## ===============================================

# Which items lost the most cells to flags (conflict, blank yes/no, ...)
flag_cols <- str_subset(names(bld), "_flag$")
flagged <- bld |>
  summarise(across(all_of(flag_cols), \(x) sum(!is.na(x))), .by = year) |>
  pivot_longer(-year, names_to = "variable", values_to = "n_flagged") |>
  filter(n_flagged > 0) |>
  mutate(variable = str_remove(variable, "_flag$")) |>
  arrange(desc(n_flagged))

## ===============================================
#' Range and consistency checks ----
## ===============================================

# Single-variable ranges ----
# Limits are generous: they catch entry errors, not unusual buildings
range_rules <- bind_rows(
  tribble(
    ~variable, ~lo, ~hi,
    "year_built", 1800, 2015,
    "floors", 0, 20,
    "gsf", 0, 3e6,
    "classroom_gsf", 0, 2e6,
    "classroom_count", 0, 300,
    "students_registered", 0, 10000,
    "students_permanent", 0, 10000,
    "students_temporary", 0, 2000,
    "students_noninstructional", 0, 5000,
    "closure_days", 0, 365,
    "custodians_full_time", 0, 100,
    "custodians_part_time", 0, 100,
    "capital_expenses_est", 0, 5e8,
    "classroom_gsf_per_student", 10, 500,
    "gsf_per_student", 20, 2000,
    "building_age", 0, 250,
    "grade_min", -1, 12,
    "grade_max", -1, 12
  ),
  tibble(variable = str_subset(names(bld), "_remaining_life_years$"),
         lo = 0, hi = 100),
  tibble(variable = str_subset(names(bld), "_replacement_cost$"),
         lo = 0, hi = 2e8),
  tibble(variable = str_subset(names(bld), "_years_since_replaced$"),
         lo = 0, hi = 215)
) |>
  filter(variable %in% names(bld))

ranges <- pmap(range_rules, \(variable, lo, hi) {
  x <- bld[[variable]]
  tibble(
    variable, lo, hi,
    n_checked = sum(!is.na(x)),
    n_below = sum(x < lo, na.rm = TRUE),
    n_above = sum(x > hi, na.rm = TRUE),
    min = min(x, na.rm = TRUE),
    max = max(x, na.rm = TRUE)
  )
}) |>
  list_rbind()

# Cross-variable checks ----
survey_year <- as.integer(bld$year)
survey_date_year <- as.integer(format(bld$survey_date, "%Y"))

consistency <- tribble(
  ~check, ~n_violations, ~n_checked,
  "classroom_gsf > gsf",
  sum(bld$classroom_gsf > bld$gsf, na.rm = TRUE),
  sum(!is.na(bld$classroom_gsf) & !is.na(bld$gsf)),
  "students_permanent > students_registered",
  sum(bld$students_permanent > bld$students_registered, na.rm = TRUE),
  sum(!is.na(bld$students_permanent) & !is.na(bld$students_registered)),
  "grade_min > grade_max",
  sum(bld$grade_min > bld$grade_max, na.rm = TRUE),
  sum(!is.na(bld$grade_min)),
  "survey_date outside survey year .. year + 1",
  sum(survey_date_year < survey_year | survey_date_year > survey_year + 1,
      na.rm = TRUE),
  sum(!is.na(bld$survey_date))
)

# Replacement before construction is possible (renovation of a later wing),
# so this is a count to read, not a rule
replaced_before_built <- bld |>
  select(year_built, ends_with("_year_last_replaced")) |>
  mutate(any_early = if_any(-year_built, \(x) (x < year_built) %in% TRUE),
         any_early = if_else(is.na(year_built), NA, any_early)) |>
  pull(any_early)
consistency <- consistency |>
  add_row(
    check = "year_last_replaced earlier than year_built (any component)",
    n_violations = sum(replaced_before_built, na.rm = TRUE),
    n_checked = sum(!is.na(replaced_before_built))
  )

# Composite logic ----
# Recompute each composite from its basis items and compare; any mismatch
# means the helper and the approved definition have drifted apart
check_composite <- function(name) {
  basis <- bld[[paste0(name, "_basis")]]
  items_list <- str_split(basis, " \\+ ")
  expected <- map_chr(seq_len(nrow(bld)), \(i) {
    vals <- unlist(bld[i, items_list[[i]]], use.names = FALSE)
    # revised rule: Y if any Y; N if any valid answer; NA if none
    if (any(vals, na.rm = TRUE)) "TRUE"
    else if (any(!is.na(vals))) "FALSE"
    else NA_character_
  })
  tibble(
    composite = name,
    n_rows = nrow(bld),
    n_mismatch = sum(is.na(expected) != is.na(bld[[name]]) |
                       (!is.na(expected) & !is.na(bld[[name]]) &
                          expected != as.character(bld[[name]])))
  )
}
composite_checks <- map(
  c("mold_any", "water_leak_any", "water_damage_any", "mold_damage_odor_any",
    "intake_hazard"),
  check_composite
) |>
  list_rbind()
stopifnot(all(composite_checks$n_mismatch == 0))

## ===============================================
#' Answer mix by year ----
## ===============================================

# Level shares for yes/no, condition and rating items ----
# A condition item that is 80% "E" in one year and 10% in the others usually
# means a form or extraction problem, not a real change in buildings
shares <- bld |>
  select(year, where(is.logical) | where(is.ordered)) |>
  select(-matches("_derived$|_implausible$|_unknown$|_critical$|dummy")) |>
  mutate(across(-year, as.character)) |>
  pivot_longer(-year, names_to = "variable", values_to = "level",
               values_drop_na = TRUE) |>
  count(year, variable, level) |>
  mutate(share = n / sum(n), .by = c(year, variable))

# a level absent in a year counts as 0, so pad before taking the spread
# Items not asked in a year (all NA) are left out: their shift is by design
asked_all_years <- shares |>
  summarise(n_years = n_distinct(year), .by = variable) |>
  filter(n_years == 3) |>
  pull(variable)

drift_full <- shares |>
  filter(variable %in% asked_all_years) |>
  complete(nesting(variable, level), year, fill = list(n = 0, share = 0)) |>
  summarise(
    share_2005 = share[year == "2005"],
    share_2010 = share[year == "2010"],
    share_2015 = share[year == "2015"],
    .by = c(variable, level)
  ) |>
  mutate(spread = pmax(share_2005, share_2010, share_2015) -
           pmin(share_2005, share_2010, share_2015)) |>
  filter(spread >= DRIFT_THRESHOLD) |>
  arrange(desc(spread))

## ===============================================
#' Flags and unanswered items ----
## ===============================================

# An any-yes composite is "No" when at least one item was answered and none was
# yes, so a building with some items unanswered can still be coded No. That is
# common in 2005 (PDF extraction can leave items blank) and impossible in 2015,
# where an unticked box in the spreadsheet is read as N. This table gives the
# prevalence by number of unanswered items, so a sensitivity analysis can
# restrict to fully answered buildings and the year difference is visible.
composite_pairs <- c(
  mold_damage_odor_any = "mold_damage_odor_any_n_missing",
  water_leak_any = "water_leak_any_n_missing",
  intake_hazard_any = "intake_hazard_n_missing"
)
flag_by_missing <- imap(composite_pairs, \(n_col, flag) {
  bld |>
    transmute(
      year,
      composite = flag,
      items_unanswered = case_when(
        is.na(.data[[n_col]]) ~ "NA",
        .data[[n_col]] >= 2 ~ "2+",
        .default = as.character(.data[[n_col]])
      ),
      value = .data[[flag]]
    ) |>
    summarise(
      n = n(),
      pct_yes = round(100 * mean(value %in% TRUE), 1),
      pct_no = round(100 * mean(value %in% FALSE), 1),
      pct_na = round(100 * mean(is.na(value)), 1),
      .by = c(year, composite, items_unanswered)
    )
}) |>
  list_rbind() |>
  arrange(composite, year, items_unanswered)

## ===============================================
#' Exports ----
## ===============================================

write_csv(counts, file.path(OUT, "checks_counts_by_year.csv"))
write_csv(count_check, file.path(OUT, "checks_row_counts.csv"))
write_csv(missingness, file.path(OUT, "checks_missingness_by_year.csv"))
write_csv(flagged, file.path(OUT, "checks_flagged_cells.csv"))
write_csv(ranges, file.path(OUT, "checks_ranges.csv"))
write_csv(consistency, file.path(OUT, "checks_consistency.csv"))
write_csv(composite_checks, file.path(OUT, "checks_composites.csv"))
write_csv(drift_full, file.path(OUT, "checks_answer_mix_drift.csv"))
write_csv(flag_by_missing, file.path(OUT, "checks_flags_by_unanswered_items.csv"))

## ===============================================
#' Summary ----
## ===============================================

cli::cli_h1("BCS building-year checks")
cli::cli_h2("Rows by year and status")
print(counts |> pivot_wider(names_from = match_status, values_from = n),
      n = Inf)
cli::cli_h2("Rows kept + dropped against merged_long (distinct year + file_name)")
print(count_check)

cli::cli_h2("Highest missingness, analysis variables (share NA by year)")
print(
  missingness |>
    filter(!str_detect(variable, "_flag$|_basis$|_comments$|_derived$")) |>
    pivot_wider(id_cols = variable, names_from = year, values_from = pct_na,
                names_prefix = "pct_na_") |>
    filter(if_any(starts_with("pct_na_"), \(x) x > 0 & x < 100)) |>
    arrange(desc(pmax(pct_na_2005, pct_na_2010, pct_na_2015))) |>
    head(25),
  n = Inf
)

cli::cli_h2("Items that lost the most cells to flags")
print(head(flagged, 10))

cli::cli_h2("Range violations")
print(filter(ranges, n_below + n_above > 0), n = Inf)
cli::cli_h2("Consistency checks")
print(consistency)
cli::cli_h2("Composite logic (mismatches must be 0)")
print(composite_checks)
cli::cli_h2("Answer mix shifting by 0.30 or more between years")
print(head(drift_full, 25), n = Inf)
