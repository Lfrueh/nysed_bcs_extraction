#' Robustness check for the building-to-school scoring weights. The weights are
#' researcher-chosen, so this re-scores every building with the weights moved
#' by +/-25% and reports how many buildings would get a different school.
#' Does not change the matching; separate from the main pipeline.
#' Run after 06_match_buildings.R.
#' Output: results/sensitivity_one_at_a_time.csv (one weight at a time and all
#' together), results/sensitivity_random_summary.csv (mean, 95th percentile and
#' max over the random draws) and results/sensitivity_random_draws.csv (every
#' draw), results/sensitivity_cutoffs.csv (moving the score cutoffs) and
#' results/validation_2015_by_score_band.csv / validation_2015_by_confidence.csv
#' (agreement with the external 2015 file by score band and confidence tier).
#' ================================================

## ===============================================
#' Setup ----
## ===============================================

library(dplyr)
library(readr)
library(purrr)
library(here)

source(here("02_identify_schools", "R", "helper_functions", "weight_sensitivity.R"))

SHIFT <- 0.25 # weights move by this share, up or down
N_DRAWS <- 500 # random joint perturbations
set.seed(20261119) # fixed so the table can be reproduced

## ===============================================
#' Imports ----
## ===============================================

pairs <- read_csv(
  here("02_identify_schools", "data_csv", "building_school_candidates.csv"),
  col_types = cols(.default = col_guess(), ncessch = col_character()),
  progress = FALSE
) |>
  # no coordinates, grades or name evidence = 0 points, never NA
  mutate(across(all_of(COMPONENTS), \(x) coalesce(x, 0)))

base_w <- setNames(rep(1, length(COMPONENTS)), COMPONENTS)
base <- rescore_best(pairs, base_w)

## ===============================================
#' One component at a time ----
## ===============================================

# Each component's points x (1 - 25%) and x (1 + 25%), the rest as coded
one_at_a_time <- tidyr::expand_grid(component = COMPONENTS, direction = c("down", "up")) |>
  mutate(
    result = map2(component, direction, \(comp, dir) {
      w <- base_w
      w[comp] <- if (dir == "down") 1 - SHIFT else 1 + SHIFT
      compare_scenarios(base, rescore_best(pairs, w))
    })
  ) |>
  tidyr::unnest(result)

# All components together, down and up (moves points against the fixed cutoffs)
all_together <- tibble(component = "all components", direction = c("down", "up")) |>
  mutate(result = map(direction, \(dir) {
    w <- base_w * if (dir == "down") 1 - SHIFT else 1 + SHIFT
    compare_scenarios(base, rescore_best(pairs, w))
  })) |>
  tidyr::unnest(result)

one_at_a_time <- bind_rows(one_at_a_time, all_together)

## ===============================================
#' Random joint perturbations ----
## ===============================================

# Every weight multiplied by its own uniform draw from [0.75, 1.25]
random_draws <- map(seq_len(N_DRAWS), \(i) {
  w <- setNames(runif(length(COMPONENTS), 1 - SHIFT, 1 + SHIFT), COMPONENTS)
  compare_scenarios(base, rescore_best(pairs, w)) |> mutate(draw = i)
}) |> list_rbind()

random_summary <- random_draws |>
  select(-draw) |>
  summarise(across(everything(), list(
    mean = mean, p95 = \(x) quantile(x, 0.95), max = max
  ))) |>
  tidyr::pivot_longer(everything(), names_to = c("measure", "stat"),
                      names_pattern = "(.*)_(mean|p95|max)$") |>
  tidyr::pivot_wider(names_from = stat, values_from = value)

## ===============================================
#' Cutoffs ----
## ===============================================

# The weights above are scaled; here the cutoffs move instead. Only the accept
# cutoff (default 20) changes which buildings get a school at the scoring
# stage; the medium (40) and high (60 with a 10-point margin) cutoffs only
# relabel the confidence of the same school. They matter downstream because
# propagation treats high / medium matches as sources and low ones as
# replaceable.
tier_counts <- function(setting, value, ...) {
  tiers <- assign_tier(base$score, base$margin, base$n_cand, ...)
  tibble(
    cutoff = setting, value = value, n = length(tiers),
    n_accepted = sum(tiers != "none"),
    pct_high = 100 * mean(tiers == "high"), pct_medium = 100 * mean(tiers == "medium"),
    pct_low = 100 * mean(tiers == "low"), pct_none = 100 * mean(tiers == "none")
  )
}
cutoff_table <- bind_rows(
  map_dfr(c(10, 15, 20, 25, 30), \(v) tier_counts("accept (low tier starts)", v, accept_min = v)),
  map_dfr(c(30, 35, 40, 45, 50), \(v) tier_counts("medium tier starts", v, medium_min = v)),
  map_dfr(c(50, 55, 60, 65, 70), \(v) tier_counts("high tier starts", v, high_min = v)),
  map_dfr(c(5, 10, 15, 20), \(v) tier_counts("high tier margin over runner-up", v, high_margin = v))
) |>
  mutate(
    n_accepted_vs_default = n_accepted - sum(assign_tier(base$score, base$margin, base$n_cand) != "none"),
    across(starts_with("pct_"), \(x) round(x, 1))
  )

# Does the 2015 agreement with the external file fall off around the cutoffs?
# Score of the school each 2015 building was finally given vs the Ambali BEDS code
VALIDATION_PATH <- here("02_identify_schools", "data_csv", "validation_ambali_2015.csv")
if (!file.exists(VALIDATION_PATH)) {
  stop("data_csv/validation_ambali_2015.csv is not shared (it holds another author's data). ",
       "Run 06_match_buildings.R with the Ambali file in place to make it; see the README.")
}
validation <- read_csv(
  VALIDATION_PATH,
  col_types = cols(.default = col_character()), progress = FALSE
) |>
  mutate(score = as.numeric(score), exact = exact == "TRUE", hit = hit == "TRUE")
agreement_by_score <- validation |>
  mutate(score_band = cut(score, c(-Inf, 20, 40, 60, Inf), right = FALSE,
                          labels = c("below 20", "20 to <40", "40 to <60", "60 or more"))) |>
  summarise(n = n(), pct_same_school = round(100 * mean(exact), 1),
            pct_same_or_campus_alt = round(100 * mean(hit), 1), .by = score_band) |>
  arrange(score_band)
agreement_by_tier <- validation |>
  summarise(n = n(), pct_same_school = round(100 * mean(exact), 1),
            pct_same_or_campus_alt = round(100 * mean(hit), 1), .by = confidence) |>
  arrange(desc(n))

## ===============================================
#' Exports ----
## ===============================================

# Readable component names and rounded percentages for the supplement
component_labels <- c(
  s_name = "name", s_num = "school number", s_level = "level", s_addr = "address",
  s_grade = "grades", s_dist = "distance", s_enr = "enrollment",
  s_closed = "school closed or inactive", s_other_year = "school from other year",
  "all components" = "all components"
)
one_at_a_time <- one_at_a_time |>
  mutate(component = unname(component_labels[component]),
         across(where(is.numeric), \(x) round(x, 3)))
random_summary <- mutate(random_summary, across(where(is.numeric), \(x) round(x, 3)))

write_csv(one_at_a_time, here("02_identify_schools", "results", "sensitivity_one_at_a_time.csv"))
write_csv(random_draws, here("02_identify_schools", "results", "sensitivity_random_draws.csv"))

write_csv(random_summary, here("02_identify_schools", "results", "sensitivity_random_summary.csv"))
write_csv(cutoff_table, here("02_identify_schools", "results", "sensitivity_cutoffs.csv"))
write_csv(agreement_by_score, here("02_identify_schools", "results", "validation_2015_by_score_band.csv"))
write_csv(agreement_by_tier, here("02_identify_schools", "results", "validation_2015_by_confidence.csv"))
print(one_at_a_time, n = 30)
print(random_summary)
