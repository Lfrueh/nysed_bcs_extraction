#' Match log: counts of records through each step of the matching
#' Call `log_init(here::here("02_identify_schools"))` once at the top of a script, then `log_start()`,
#' `log_add()` and `log_render()`; each script replaces only its own rows.
#' ================================================

## ===============================================
#' Log file ----
## ===============================================

#' Point the log at the project folder
#'
#' @param root Folder that holds `logs/` and receives `logs/match_log_table.csv`.
#' @return `root`, invisibly.
log_init <- function(root) {
  options(match_log_root = root)
  dir.create(file.path(root, "logs"), showWarnings = FALSE)
  invisible(root)
}

log_path <- function() {
  root <- getOption("match_log_root")
  if (is.null(root)) {
    cli::cli_abort(c(
      "The match log has no folder yet.",
      i = "Call {.fn log_init} with the project folder first."
    ))
  }

  file.path(root, "logs", "match_log.csv")
}

read_log <- function() {
  readr::read_csv(
    log_path(),
    col_types = readr::cols(.default = readr::col_character()),
    na = character(),
    trim_ws = FALSE,
    show_col_types = FALSE
  )
}

#' Clear one step's rows so a re-run replaces its own numbers
#'
#' @param step Step label; start it with a number so the log sorts by step.
#' @return `NULL`, invisibly.
log_start <- function(step) {
  if (file.exists(log_path())) {
    log_all <- read_log()
    readr::write_csv(log_all[log_all$step != step, ], log_path())
  }

  invisible(NULL)
}

#' Add one number to the log
#'
#' @param step Step label.
#' @param metric What was counted.
#' @param value The count.
#' @param year Survey / CCD year, or "all".
#' @param note Short caveat shown in the last column.
#' @return `NULL`, invisibly.
log_add <- function(step, metric, value, year = "all", note = "") {
  tibble::tibble(
    step = step,
    metric = metric,
    year = as.character(year),
    value = as.character(value),
    note = note,
    run_time = format(Sys.time(), "%Y-%m-%d %H:%M")
  ) |>
    readr::write_csv(log_path(), append = file.exists(log_path()))

  invisible(NULL)
}

## ===============================================
#' Results table ----
## ===============================================

#' Rewrite the wide results table from the log file
#'
#' One row per step x metric, one column per year (and "all"), plus the notes.
#' Values stay numbers (no thousands separators) so the file opens cleanly in a
#' spreadsheet or R. Written to `logs/match_log_table.csv`.
#'
#' @return `NULL`, invisibly.
log_render <- function() {
  log_all <- dplyr::arrange(read_log(), step)

  years <- unique(log_all$year)
  years <- c(sort(setdiff(years, "all")), intersect("all", years))

  notes <- log_all |>
    dplyr::filter(nzchar(note)) |>
    dplyr::summarise(note = paste(unique(note), collapse = "; "), .by = c(step, metric))

  table <- log_all |>
    dplyr::mutate(value = dplyr::if_else(value == "NA", "", value)) |>
    dplyr::summarise(
      value = dplyr::first(value), .by = c(step, metric, year)
    ) |>
    tidyr::pivot_wider(names_from = year, values_from = value) |>
    dplyr::select(step, metric, dplyr::all_of(years)) |>
    dplyr::left_join(notes, by = dplyr::join_by(step, metric)) |>
    dplyr::mutate(note = dplyr::coalesce(note, ""))

  readr::write_csv(
    table, file.path(getOption("match_log_root"), "logs", "match_log_table.csv"),
    na = ""
  )
  invisible(NULL)
}

## ===============================================
#' Counting by year ----
## ===============================================

#' Count flagged records per year
#'
#' @param year Vector of years, one per record.
#' @param flag Logical vector, same length as `year` (or a single `TRUE`
#'   to count all records).
#' @param years Years to report.
#' @return Named integer vector of counts, named by year.
sum_by_year <- function(year, flag, years = c("2005", "2010", "2015")) {
  flag <- rep_len(flag, length(year))
  counts <- purrr::map_int(years, \(y) sum(flag[year == y], na.rm = TRUE))
  stats::setNames(counts, years)
}

#' Add one count per year to the log
#'
#' @param step Step label.
#' @param metric What was counted.
#' @param counts Named vector, names are the years (see `sum_by_year()`).
#' @param note Short caveat shown in the last column.
#' @return `NULL`, invisibly.
log_add_years <- function(step, metric, counts, note = "") {
  for (y in names(counts)) {
    log_add(step, metric, counts[[y]], y, note)
  }

  invisible(NULL)
}
