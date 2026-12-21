#' STEP 1 of the BCS cleaning: turn the long table of extracted cells
#' (merged_long.csv, one row per building x year x item) into one row per
#' building-year. A cell with a flag (Haiku/Sonnet conflict, blank yes/no,
#' off-list value, missing key) is set to NA and the reason is kept in a
#' `<column>_flag` column. Values are still raw codes here; 02 recodes them.
#' Run after 01_extract_pdfs/10b_flag_cells.R (needs runs/tables/merged_long.csv).
#' Output: data_rds/bcs_wide_raw.rds, data_csv/var_catalog.csv,
#' data_csv/pivot_row_counts.csv.
#' ================================================

## ===============================================
#' Setup ----
## ===============================================

library(dplyr)
library(readr)
library(tidyr)
library(stringr)
library(here)

for (file in c("var_names", "cell_flags")) {
  source(here("03_clean_data", "R", "helper_functions", paste0(file, ".R")))
}
for (folder in c("data_rds", "data_csv")) {
  dir.create(here("03_clean_data", folder), showWarnings = FALSE)
}

# Items left out of this study (PLAN.md): the architect / engineer block
EXCLUDED_GROUP <- "^architect_engineer\\."
SURVEY_YEARS <- c("2005", "2010", "2015")

## ===============================================
#' Imports ----
## ===============================================

# All columns as text: IDs such as "0004" must keep their leading zeros, and
# na = character() keeps empty strings, which mean "asked but left blank"
long <- read_csv(
  here("01_extract_pdfs", "runs", "tables", "merged_long.csv"),
  col_types = cols(.default = col_character()),
  na = character(),
  progress = FALSE
)

## ===============================================
#' Cell flags ----
## ===============================================

# Flag each cell ----
# flag_question_differs is NOT turned into NA: it only says that the 2015
# question is worded differently (mold, air intake). Those two items are the
# 2015 side of the approved composites, so blanking them would remove 2015.
cells <- long |>
  filter(!str_detect(path, EXCLUDED_GROUP)) |>
  mutate(
    var = make_var_name(path),
    across(c(conflict, flag_blank_yn, flag_off_list, flag_key_missing),
           \(x) x == "TRUE"),
    # NF / CF / LSD_* etc. are recoded by rule in step 02, not discarded
    flag_off_list = flag_off_list & !is_resolved_off_list(kind, value_clean),
    flag = combine_flags(conflict, flag_blank_yn, flag_off_list,
                         flag_key_missing),
    # List-valued items keep "" (nothing ticked) because the mold composite
    # needs it; for everything else a blank cell is simply NA
    value = case_when(
      !is.na(flag) ~ NA_character_,
      kind %in% c("list_text", "checkbox_list") ~ value_clean,
      value_clean == "" ~ NA_character_,
      .default = value_clean
    )
  )

# Two paths must never map to one column name
name_check <- distinct(cells, path, var) |> count(var) |> filter(n > 1)
if (nrow(name_check) > 0) {
  cli::cli_abort("Column name collision for {.val {name_check$var}}.")
}
dup_check <- count(cells, year, file_name, var) |> filter(n > 1)
if (nrow(dup_check) > 0) {
  cli::cli_abort("{nrow(dup_check)} building-year-item cells are duplicated.")
}

## ===============================================
#' Pivot to one row per building-year ----
## ===============================================

# Values ----
values_wide <- cells |>
  pivot_wider(
    id_cols = c(year, file_name),
    names_from = var,
    values_from = value
  )

# Flags ----
# Only items that were flagged at least once get a flag column
flags_wide <- cells |>
  filter(!is.na(flag)) |>
  pivot_wider(
    id_cols = c(year, file_name),
    names_from = var,
    names_glue = "{var}_flag",
    values_from = flag
  )

# Per-building fields ----
# The raw grades text is kept because 65 grade lists were flagged off list
# but are readable ("K - 12"); 02 rescues them
grades_raw <- cells |>
  filter(path == "occupancy_and_use.grades_housed") |>
  select(year, file_name, grades_housed_raw = value_raw)

building_info <- cells |>
  summarise(
    n_cells_flagged = sum(!is.na(flag)),
    n_cells_from_sonnet = sum(source == "claude-sonnet-5-5"),
    .by = c(year, file_name)
  ) |>
  mutate(
    # 2005 / 2010 come from the PDFs, 2015 from the NYSED spreadsheet
    data_source = if_else(year == "2015", "nysed_excel", "pdf_extraction")
  )

wide <- values_wide |>
  left_join(grades_raw, by = join_by(year, file_name)) |>
  left_join(flags_wide, by = join_by(year, file_name)) |>
  left_join(building_info, by = join_by(year, file_name)) |>
  mutate(bcs_id = paste(year, file_name, sep = "|"), .before = 1)

## ===============================================
#' Item catalog and row counts ----
## ===============================================

# Catalog of items ----
# `kind` is taken with first(), so check an item never has two kinds
stopifnot(all(summarise(cells, n_kind = n_distinct(kind), .by = c(path, var))$n_kind == 1))
# One row per item: used by 02 to choose the recode and by 05 for the
# data dictionary (which years each item was asked)
catalog <- cells |>
  summarise(
    kind = first(kind),
    n_2005 = sum(year == "2005" & !is.na(value) & value != ""),
    n_2010 = sum(year == "2010" & !is.na(value) & value != ""),
    n_2015 = sum(year == "2015" & !is.na(value) & value != ""),
    n_flagged = sum(!is.na(flag)),
    question_differs = any(flag_question_differs == "TRUE"),
    .by = c(path, var)
  ) |>
  arrange(path)

# Row counts ----
# Compared in 04_checks.R: output rows must equal distinct year + file_name
# in the input
row_counts <- long |>
  distinct(year, file_name) |>
  count(year, name = "n_input_buildings") |>
  left_join(count(wide, year, name = "n_output_rows"), by = join_by(year))

stopifnot(all(row_counts$n_input_buildings == row_counts$n_output_rows))
stopifnot(!anyDuplicated(wide$bcs_id))

## ===============================================
#' Exports ----
## ===============================================

saveRDS(wide, here("03_clean_data", "data_rds", "bcs_wide_raw.rds"))
write_csv(catalog, here("03_clean_data", "data_csv", "var_catalog.csv"))
write_csv(row_counts, here("03_clean_data", "data_csv", "pivot_row_counts.csv"))

cli::cli_alert_success(
  "{nrow(wide)} building-years x {ncol(wide)} columns; {sum(!is.na(cells$flag))} flagged cells set to NA."
)
