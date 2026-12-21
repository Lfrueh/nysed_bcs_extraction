#' Compare the models: accuracy against the hand extraction, confidence labels,
#' agreement between models, and cost (measured on the 20 hand-extracted PDFs,
#' projected to the full 8,716 PDFs). Free: no API calls.
#' Needs results/handextraction/<model>/cell_level.csv (07) and
#' runs/cost_log.csv (04_run_extraction.py). Run: Rscript 08_compare_models.R
#' ================================================

#' Writes results/: model_comparison.csv, confidence_comparison.csv,
#' cross_model.csv, cost_measured.csv, cost_projection.csv

## ===============================================
#' Setup ----
## ===============================================

# Libraries ----
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tidyr)
  library(purrr)
  library(here)
})

# Paths and constants ----
source(here("01_extract_pdfs", "R", "helper_functions", "csv_io.R"))
MODELS <- c("claude-haiku-5-5", "claude-sonnet-5-5", "claude-opus-5-5")
SHORT <- c(
  "claude-haiku-5-5" = "Haiku 5.5",
  "claude-sonnet-5-5" = "Sonnet 5.5",
  "claude-opus-5-5" = "Opus 5.5"
)
N_FULL <- 4339 + 4377 # PDFs in BCS_2005 + BCS_2010
dir.create(here("01_extract_pdfs", "results"), showWarnings = FALSE)

# Compared cells of all models ----
cells <- MODELS |>
  map(\(m) {
    here("01_extract_pdfs", "results", "handextraction", m, "cell_level.csv") |>
      read_csv_chr(na = "") |>
      mutate(model = m)
  }) |>
  bind_rows() |>
  mutate(
    # blank = empty string
    hand_c = replace_na(as.character(hand_c), ""),
    model_c = replace_na(as.character(model_c), ""),
    match = as.logical(match),
    lenient_match = as.logical(lenient_match),
    # formatting-only differences (hyphens/spacing) forgiven
    ok_adj = match | lenient_match
  )

## ===============================================
#' Accuracy and confidence ----
## ===============================================

# Per-model groups are sorted by name, as group_by() would, so the output row
# order stays alphabetical (haiku, opus, sonnet).

# 1. Accuracy ----
acc <- cells |>
  summarise(
    pdfs = n_distinct(file_name),
    cells = n(),
    agree = sum(match),
    pct = round(100 * mean(match), 2),
    pct_formatting_forgiven = round(100 * mean(ok_adj), 2),
    errors = sum(!match),
    missed = sum(error_type %in% "missed"),
    extra = sum(error_type %in% "extra"),
    different = sum(error_type %in% "different"),
    errors_not_formatting = sum(!ok_adj),
    .by = model
  ) |>
  arrange(model)

# 2. Confidence ----
conf <- cells |>
  mutate(confidence = if_else(is.na(confidence), "none", confidence)) |>
  summarise(
    cells = n(),
    errors = sum(!match),
    pct_correct = round(100 * mean(match), 2),
    .by = c(model, confidence)
  ) |>
  arrange(model, confidence) |>
  mutate(share_of_cells = round(100 * cells / sum(cells), 2), .by = model)
flag <- cells |>
  summarise(
    errors = sum(!match),
    errors_labelled_ML = sum(!match & confidence %in% c("M", "L")),
    errors_labelled_H = sum(!match & confidence %in% "H"),
    cells_labelled_ML = sum(confidence %in% c("M", "L")),
    .by = model
  ) |>
  arrange(model)

## ===============================================
#' Agreement between models ----
## ===============================================

wide <- cells |>
  select(model, year, file_name, path, model_c, hand_c) |>
  pivot_wider(names_from = model, values_from = model_c) |>
  rename(
    haiku = `claude-haiku-5-5`,
    sonnet = `claude-sonnet-5-5`,
    opus = `claude-opus-5-5`
  ) |>
  mutate(
    all_agree = haiku == sonnet & sonnet == opus,
    n_match_hand = (haiku == hand_c) + (sonnet == hand_c) + (opus == hand_c),
    majority_ok = n_match_hand >= 2
  )
cross <- data.frame(
  cells = nrow(wide),
  models_all_agree = sum(wide$all_agree),
  models_disagree = sum(!wide$all_agree),
  all_three_match_hand = sum(wide$n_match_hand == 3),
  majority_matches_hand = sum(wide$majority_ok),
  all_three_wrong_same_way = sum(wide$n_match_hand == 0 & wide$all_agree)
)
for (m in c("haiku", "sonnet", "opus")) {
  err <- wide[[m]] != wide$hand_c
  cross[[paste0(m, "_errors")]] <- sum(err)
  cross[[paste0(m, "_errors_with_other_model_disagreeing")]] <-
    sum(err & !wide$all_agree)
}

## ===============================================
#' Cost ----
## ===============================================

# Last (successful) run per model x PDF, sorted by model and PDF
# Text columns named; everything else (tokens, cost, seconds) is numeric
cost_log <- read_csv(
  here("01_extract_pdfs", "runs", "cost_log.csv"),
  col_types = cols(
    .default = col_double(),
    model = col_character(),
    effort = col_character(),
    year = col_character(),
    file_name = col_character(),
    error = col_character()
  ),
  progress = FALSE
) |>
  slice_tail(n = 1, by = c(model, file_name)) |>
  arrange(model, file_name)
hand_pdfs <- unique(cells$file_name)

# Per-PDF cost summary of one set of runs
cost_summary <- function(d, set_name) {
  d |>
    summarise(
      set = set_name,
      pdfs = n(),
      cost_per_pdf = mean(cost_usd),
      secs_per_pdf = mean(secs),
      output_tokens = mean(output),
      pdfs_needing_retry = sum(attempts > 1),
      pdfs_still_missing_keys = sum(still_missing > 0, na.rm = TRUE),
      .by = model
    ) |>
    arrange(model)
}
cost <- bind_rows(
  cost_log |>
    filter(file_name %in% hand_pdfs) |>
    cost_summary("20 hand PDFs"),
  cost_log |>
    filter(model == "claude-haiku-5-5") |>
    cost_summary("100 pilot PDFs")
)

# Projection to all PDFs ----
per <- cost |>
  filter(set == "20 hand PDFs") |>
  select(model, cost_per_pdf)
is_haiku_pilot <- cost$model == "claude-haiku-5-5" & cost$set == "100 pilot PDFs"
hk100 <- cost$cost_per_pdf[is_haiku_pilot]
fallback_share <- cost$pdfs_still_missing_keys[is_haiku_pilot] / 100
sn <- per$cost_per_pdf[per$model == "claude-sonnet-5-5"]
proj <- bind_rows(
  per |>
    transmute(
      plan = paste(SHORT[model], "on every PDF"),
      per_pdf = ifelse(model == "claude-haiku-5-5", hk100, cost_per_pdf)
    ),
  data.frame(
    plan = paste0(
      "Haiku on every PDF + Sonnet re-run of PDFs where Haiku left ",
      "keys missing"
    ),
    per_pdf = hk100 + fallback_share * sn
  )
) |>
  mutate(
    standard_usd = round(per_pdf * N_FULL, 0),
    batch_usd_half_price = round(per_pdf * N_FULL * 0.5, 0),
    per_pdf = round(per_pdf, 4)
  )

## ===============================================
#' Exports ----
## ===============================================

write_csv(acc, here("01_extract_pdfs", "results", "model_comparison.csv"))
write_csv(conf, here("01_extract_pdfs", "results", "confidence_comparison.csv"))
write_csv(cross, here("01_extract_pdfs", "results", "cross_model.csv"))
write_csv(cost, here("01_extract_pdfs", "results", "cost_measured.csv"))
write_csv(proj, here("01_extract_pdfs", "results", "cost_projection.csv"))

options(width = 200)
cat("\n== Accuracy vs hand extraction (20 PDFs)\n")
print(as.data.frame(acc), row.names = FALSE)
cat("\n== Confidence labels\n")
print(as.data.frame(conf), row.names = FALSE)
cat("\n== Do the confidence labels catch the errors?\n")
print(as.data.frame(flag), row.names = FALSE)
cat("\n== Agreement between models\n")
print(as.data.frame(t(cross)))
cat("\n== Measured cost\n")
print(as.data.frame(cost), row.names = FALSE)
cat(sprintf(
  "\n== Projected cost for all %s PDFs (list prices, effort low for Sonnet/Opus)\n",
  format(N_FULL, big.mark = ",")
))
print(as.data.frame(proj), row.names = FALSE)
