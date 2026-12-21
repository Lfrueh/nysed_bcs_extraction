#' Layout and workbook builder for the hand-extraction form, shared by
#' 03a_make_validation_form.R (blank form) and 03b_carry_over_entries.R
#' (rebuild and keep your entries). Needs R/helper_functions/csv_io.R sourced
#' first (read_csv_chr). Packages are called with `::` (openxlsx, dplyr,
#' purrr, cli), so this file loads nothing.
#' ================================================

#' Usage
#'   fields <- read_form_fields(here::here("01_extract_pdfs"))     # schema fields marked include = 1
#'   wb <- build_form_workbook(fields, val_sample, machine_filled_csv)
#'   form_rows(fields, "2010")              # the rows of one year's sheet
#'
#' Form layout (also relied on by 07_score_handextraction.R): rows start at
#' sheet row 5, row 4 is the header; PDF columns are 6 to 15; the schema path
#' and field type sit in the two columns after the last PDF.

## ===============================================
#' Constants ----
## ===============================================

YEARS <- c("2005", "2010")
BLANK <- "(blank)"
MISSING <- "(page missing)"
NONE_TICKED <- "(none ticked)"
FIRST <- 6 # first PDF column on each year's sheet

## ===============================================
#' Which fields go in the form ----
## ===============================================

# Schema fields whose `include` is 1 in config/handextract_variables.csv
# (03a creates and extends that file; edit it by hand to change the form)
read_form_fields <- function(root) {
  fields <- read_csv_chr(file.path(root, "schema", "field_list.csv"))
  vars <- read_csv_chr(file.path(root, "config", "handextract_variables.csv"))
  dplyr::filter(fields, path %in% vars$path[vars$include == "1"])
}

## ===============================================
#' Form layout ----
## ===============================================

# How each kind of field is entered ----
CODES <- list(
  yn = list(
    opts = c("Y", "N", "U", "X"),
    hint = "Y=Yes N=No U=Unable to determine X=N/A"
  ),
  cond = list(
    opts = c("E", "S", "U", "N", "X"),
    hint = paste0(
      "E=Excellent S=Satisfactory U=Unsatisfactory N=Non-functioning X=N/A. ",
      "If something else is printed (NF, CF...) type it as printed."
    )
  ),
  gfp = list(
    opts = c("G", "F", "P", "U", "X"),
    hint = "G=Good F=Fair P=Poor U=Unable to determine X=N/A"
  ),
  overall = list(
    opts = c("E", "S", "U", "F"),
    hint = "E=Excellent S=Satisfactory U=Unsatisfactory F=Failing"
  ),
  ownership = list(
    opts = c("A", "B", "C", "D"),
    hint = paste0(
      "A=owned+used by district B=owned, leased out C=part used/part leased ",
      "D=owned by other, leased to district (2010 prints DISTRICT = A)"
    )
  ),
  checkbox = list(
    opts = c("Y", "N"),
    hint = "Y = box checked, N = box empty"
  )
)
SECTIONS <- c(
  identification = "Identification",
  occupancy_and_use = "Occupancy & use",
  architect_engineer = "Reviewer (architect/engineer)",
  ratings = "Ratings",
  indoor_air_quality = "Indoor air quality",
  hvac = "HVAC",
  moisture_envelope = "Moisture: roof/walls/windows",
  interior_floors = "Floors (carpet)",
  environment = "Appearance/cleanliness/vermin"
)
unsnake <- function(x) gsub("_", " ", x)

# Row order: the order the questions appear on each year's PDF ----
# A token is a full field path or a path prefix (a whole block). A block
# expands in schema order, except that the fields of a building-system block
# (present, extras, condition, year, remaining life, cost, comments) follow
# the order printed on the form. Fields placed by an earlier token are not
# repeated; a field a year's form does not ask is skipped.
HUMIDITY <- "indoor_air_quality."
ROOF_2005 <- paste0(
  "moisture_envelope.roof.roofing_concerns.",
  c(
    "failures_splits_cracks", "rot_decay_corrosion", "inadequate_flashing",
    "water_penetration_active_leaks", "other", "poor_roof_drains"
  )
)
ROOF_2010 <- paste0(
  "moisture_envelope.roof.roofing_concerns.",
  c(
    "failures_splits_cracks", "rot_decay_corrosion", "inadequate_flashing",
    "poor_roof_drains", "water_penetration_active_leaks", "other"
  )
)
HUMID_2005 <- paste0(
  HUMIDITY,
  c(
    "class_water_damage", "class_roof_leaks", "class_plumbing_leaks",
    "class_condensation", "other_water_damage", "other_roof_leaks",
    "other_plumbing_leaks", "other_condensation"
  )
)
HUMID_2010 <- paste0(
  HUMIDITY,
  c(
    "class_roof_leaks", "other_roof_leaks", "class_plumbing_leaks",
    "other_plumbing_leaks", "class_condensation", "other_condensation"
  )
)
IDENT <- c(
  paste0(
    "identification.",
    c(
      "district_name", "beds_district_code", "building_name", "building_id",
      "survey_date", "street", "city", "zip", "year_built", "gsf", "floors"
    )
  ),
  "occupancy_and_use.custodians_full_time",
  "occupancy_and_use.custodians_part_time",
  "identification.ownership",
  "occupancy_and_use"
)
RATINGS <- paste0(
  "ratings.",
  c(
    "space_adequacy", "capital_expenses_est", "overall_rating",
    "hs_committee_consulted"
  )
)
WINDOWS <- paste0(
  "moisture_envelope.windows.",
  c("present", "condition", "rescue_windows_operable")
)
ORDER <- list(
  "2005" = c(
    IDENT, RATINGS, "architect_engineer", # Part 1
    "moisture_envelope.foundation", "moisture_envelope.exterior_walls", # Parts 2-3
    WINDOWS, "moisture_envelope.windows", "moisture_envelope.skylights.present",
    "moisture_envelope.skylights.condition", ROOF_2005, "moisture_envelope.roof",
    "hvac", "environment", # Parts 5-6
    "indoor_air_quality.mold_classrooms", "indoor_air_quality.mold_common_areas",
    "indoor_air_quality.mold_grilles", "indoor_air_quality.mold_other",
    "indoor_air_quality.mold_other_specify",
    "indoor_air_quality.mold_improvement_cost", "indoor_air_quality.mold_comments",
    HUMID_2005, "indoor_air_quality"
  ),
  "2010" = c(
    IDENT, # Q1-24
    "moisture_envelope.foundation", "interior_floors.carpet", # Q44, Q56
    "moisture_envelope.exterior_walls", WINDOWS, "moisture_envelope.windows",
    ROOF_2010, "moisture_envelope.roof", "moisture_envelope.skylights", # Q61-69
    "hvac", "environment", # Q74-95
    "indoor_air_quality.stains_mold_water_damage",
    "indoor_air_quality.mold_where", "indoor_air_quality.mold_where_comments",
    "indoor_air_quality.moldy_odors", "indoor_air_quality.moldy_odors_where",
    "indoor_air_quality.moldy_odors_comments",
    "indoor_air_quality.paper_faced_surfaces",
    "indoor_air_quality.cellulose_surfaces",
    "indoor_air_quality.mold_improvement_cost", "indoor_air_quality.mold_comments",
    HUMID_2010, "indoor_air_quality", # Q97-100
    RATINGS, "architect_engineer" # Q105-114
  )
)
# Position of a building-system block's fields on the printed form
RANK <- c(
  present = 1, condition = 3, year_last_replaced = 4,
  remaining_life_years = 5, replacement_cost = 6, comments = 7
)
COMPONENTS <- c(
  paste0(
    "hvac.",
    c(
      "heat_generation", "heating_fuel", "cooling", "air_handling",
      "piped_distribution", "ducted_distribution", "controls"
    )
  ),
  paste0(
    "moisture_envelope.",
    c("roof", "exterior_walls", "foundation", "windows", "skylights")
  ),
  "interior_floors.carpet"
)

# Building-system block a path belongs to (NA if none)
component_of <- function(p) {
  h <- COMPONENTS[startsWith(p, paste0(COMPONENTS, "."))]
  if (length(h)) h[1] else NA_character_
}

order_paths <- function(paths, year) {
  placed <- character()
  for (tok in ORDER[[year]]) {
    m <- paths[paths == tok | startsWith(paths, paste0(tok, "."))]
    m <- setdiff(m, placed)
    if (!length(m)) {
      next
    }
    comp <- vapply(m, component_of, "")
    # first element below the block
    first <- sub(
      "\\..*$", "",
      ifelse(is.na(comp), m, substring(m, nchar(comp) + 2))
    )
    # unlisted fields: before 'condition'
    rank <- ifelse(
      is.na(comp), 0,
      ifelse(first %in% names(RANK), RANK[first], 2)
    )
    idx <- seq_along(m)
    grp_first <- ave(idx, ifelse(is.na(comp), as.character(idx), comp), FUN = min)
    m <- m[order(grp_first, rank, idx)]
    placed <- c(placed, m)
  }
  unique(placed)
}

# One row per field the year's form asks, with how to enter it
form_rows <- function(fields, year) {
  f <- fields |>
    dplyr::filter(form_years %in% c("both", year))
  f <- f[match(order_paths(f$path, year), f$path), ]
  left_out <- setdiff(
    fields$path[fields$form_years %in% c("both", year)],
    f$path
  )
  if (length(left_out)) {
    cli::cli_abort(c(
      "Fields are missing from the row order for {year}.",
      x = "Not placed: {.val {left_out}}"
    ))
  }
  seq_len(nrow(f)) |>
    purrr::map(\(j) {
      r <- f[j, ]
      p <- strsplit(r$path, ".", fixed = TRUE)[[1]]
      desc <- trimws(sub(" ?As printed\\.$", "", r$description))
      opts <- NULL
      hint <- switch(r$kind,
        number = "digits only (no $ or commas)",
        text = if (grepl("date", r$path)) {
          "exactly as printed, e.g. 3/1/2005 (no padding or reformatting)"
        } else {
          "as printed (keep leading zeros)"
        },
        comment = paste0(
          "type the comment as printed (e.g. APPLIES TO OFFICES ONLY); ",
          BLANK, " if the line is empty"
        ),
        list_text = paste0(
          "type each value as printed, comma-separated; ",
          NONE_TICKED, " if none"
        ),
        checkbox_list = paste0(
          "type every TICKED box, comma-separated, spelled as below; ",
          NONE_TICKED, " if none.\nBoxes: ",
          paste(strsplit(r$options, "|", fixed = TRUE)[[1]], collapse = "; ")
        ),
        CODES[[r$kind]]$hint
      )
      if (r$kind %in% names(CODES)) {
        opts <- CODES[[r$kind]]$opts
      }
      data.frame(
        path = r$path,
        kind = r$kind,
        section = SECTIONS[[p[1]]],
        item = paste(unsnake(p[-c(1, length(p))]), collapse = " > "),
        field = unsnake(p[length(p)]),
        hint = paste(c(if (nzchar(desc)) desc, hint), collapse = "\n"),
        opts = if (is.null(opts)) "" else paste(c(opts, BLANK, MISSING), collapse = ","),
        boxes = r$options,
        stringsAsFactors = FALSE
      )
    }) |>
    purrr::list_rbind()
}

## ===============================================
#' Workbook ----
## ===============================================

# Build the whole workbook in memory; the caller decides where (and whether)
# to save it. machine_filled is the CSV of cells to shade (may not exist).
build_form_workbook <- function(fields, val_sample, machine_filled) {
  # Styles ----
  wb <- openxlsx::createWorkbook()
  bold <- openxlsx::createStyle(textDecoration = "bold")
  wrap_style <- openxlsx::createStyle(wrapText = TRUE, valign = "top")
  head_fill <- openxlsx::createStyle(
    fgFill = "#D9E7F5", textDecoration = "bold", wrapText = TRUE, valign = "top"
  )
  grey_head <- openxlsx::createStyle(
    fgFill = "#EEEEEE", fontColour = "#777777", textDecoration = "bold"
  )
  grey_txt <- openxlsx::createStyle(fontColour = "#999999")
  # Text format: Excel will not reformat dates / strip leading zeros
  in_text <- openxlsx::createStyle(fgFill = "#FFF9DB", numFmt = "@")
  in_num <- openxlsx::createStyle(fgFill = "#FFF9DB")

  # Instructions sheet ----
  openxlsx::addWorksheet(wb, "Instructions")
  instructions <- c(
    "HAND-EXTRACTION FORM - Building Condition Surveys",
    paste0(
      "Purpose: your own readings of 20 PDFs become the ground truth for ",
      "judging the AI extractions. Enter what the PDF shows, not what you ",
      "expect. Do not look at any model output while filling this in."
    ),
    "",
    "How to fill it in",
    paste0(
      "1. Use the 2005 sheet for the 2005 PDFs and the 2010 sheet for the 2010 ",
      "PDFs (folders validation_sample/2005 and /2010). The same building can ",
      "differ between years: always use the PDF named in the column header."
    ),
    paste0(
      "2. One column per PDF, one row per field. The header (row 4) gives the ",
      "PDF file name (the files are in validation_sample/<year>/); row 3 counts ",
      "how many cells you have filled."
    ),
    paste0(
      "3. Coded fields (yes/no, condition, good/fair/poor, overall rating, ",
      "ownership) have a drop-down of codes. Typing the code (Y, S, F ...) or ",
      "the printed word is fine. If the form shows something not in the list ",
      "(e.g. NF or CF written for a condition), type it exactly as printed ",
      "(Excel accepts any typed value)."
    ),
    paste0(
      "4. Checkbox groups are ONE row: type every ticked box, comma-separated, ",
      "spelled as listed in the row (e.g. Cafeteria, Library). Type (none ",
      "ticked) if no box is ticked. The checkbox lists printed in 2010 as text ",
      "(mold 'where', carpet location): type the values as printed."
    ),
    paste0(
      "5. If the form left the line empty, enter ", BLANK, ". If the page ",
      "holding the field is missing from the PDF, enter ", MISSING,
      ". Leave a cell truly empty only for 'not entered yet'."
    ),
    paste0(
      "6. Numbers: digits only (no $, no commas). Dates: exactly as printed, ",
      "with or without zero-padding (e.g. 3/1/2005); the cells are ",
      "text-formatted so Excel will not change them. Text and IDs: as printed, ",
      "leading zeros kept."
    ),
    paste0(
      "7. Free-text comment fields are not in the form. To add or remove rows, ",
      "edit the `include` column of config/handextract_variables.csv and re-run ",
      "03a_make_validation_form.R (the sample never changes)."
    ),
    paste0(
      "8. Do not delete or reorder rows, and do not edit the grey 'schema path' ",
      "columns: the scoring script reads them."
    ),
    paste0(
      "9. Save the file in this folder (keep the name) and tell Claude when ",
      "done, or partly done; empty cells are skipped."
    )
  )
  openxlsx::writeData(wb, "Instructions", instructions, startCol = 1, startRow = 1)
  openxlsx::addStyle(
    wb, "Instructions", wrap_style,
    rows = seq_along(instructions), cols = 1, gridExpand = TRUE
  )
  openxlsx::addStyle(
    wb, "Instructions", openxlsx::createStyle(textDecoration = "bold", fontSize = 13),
    rows = 1, cols = 1
  )
  openxlsx::addStyle(wb, "Instructions", bold, rows = 4, cols = 1)
  openxlsx::setColWidths(wb, "Instructions", cols = 1, widths = 130)

  # Sample sheet ----
  openxlsx::addWorksheet(wb, "Sample")
  openxlsx::writeData(
    wb, "Sample",
    data.frame(
      year = val_sample$year,
      `#` = as.integer(val_sample$order_in_year),
      `file name` = val_sample$file_name,
      folder = paste0("validation_sample/", val_sample$year, "/"),
      check.names = FALSE
    ),
    headerStyle = bold
  )
  openxlsx::setColWidths(wb, "Sample", cols = 1:4, widths = c(7, 5, 55, 28))

  # One sheet per form year ----
  FIRST <- 6 # first PDF column
  for (year in YEARS) {
    files <- val_sample$file_name[val_sample$year == year]
    rows <- form_rows(fields, year)
    n <- nrow(rows)
    openxlsx::addWorksheet(wb, year)
    openxlsx::writeData(
      wb, year, paste(year, "form - hand extraction (one column per PDF)"),
      startCol = 1, startRow = 1
    )
    openxlsx::addStyle(
      wb, year, openxlsx::createStyle(textDecoration = "bold", fontSize = 13),
      rows = 1, cols = 1
    )
    openxlsx::writeData(wb, year, "cells filled ->", startCol = 5, startRow = 3)
    openxlsx::writeData(
      wb, year,
      rbind(c("#", "Section", "Item", "Field", "Question / how to enter")),
      startCol = 1, startRow = 4, colNames = FALSE
    )
    first <- 5
    last <- 4 + n
    for (k in seq_along(files)) {
      col <- FIRST + k - 1
      L <- openxlsx::int2col(col)
      openxlsx::writeFormula(
        wb, year,
        sprintf('COUNTA(%s%d:%s%d)&" / %d"', L, first, L, last, n),
        startCol = col, startRow = 3
      )
      openxlsx::writeData(
        wb, year, sprintf("%d. %s", k, files[k]),
        startCol = col, startRow = 4
      )
    }
    pcol <- FIRST + length(files)
    openxlsx::writeData(
      wb, year,
      rbind(c("schema path (do not edit)", "type", "boxes (do not edit)")),
      startCol = pcol, startRow = 4, colNames = FALSE
    )
    openxlsx::addStyle(
      wb, year, head_fill,
      rows = 4, cols = 1:(FIRST + length(files) - 1), gridExpand = TRUE
    )
    openxlsx::addStyle(
      wb, year, grey_head,
      rows = 4, cols = pcol:(pcol + 2), gridExpand = TRUE
    )
    openxlsx::writeData(
      wb, year,
      data.frame(seq_len(n), rows$section, rows$item, rows$field, rows$hint),
      startCol = 1, startRow = first, colNames = FALSE
    )
    openxlsx::writeData(
      wb, year,
      data.frame(rows$path, rows$kind, rows$boxes),
      startCol = pcol, startRow = first, colNames = FALSE
    )
    openxlsx::addStyle(wb, year, wrap_style, rows = first:last, cols = 1:5, gridExpand = TRUE)
    openxlsx::addStyle(
      wb, year, grey_txt,
      rows = first:last, cols = pcol:(pcol + 2), gridExpand = TRUE
    )
    in_cols <- FIRST:(FIRST + length(files) - 1)
    num_rows <- which(rows$kind == "number") + 4
    txt_rows <- setdiff(first:last, num_rows)
    openxlsx::addStyle(wb, year, in_text, rows = txt_rows, cols = in_cols, gridExpand = TRUE)
    openxlsx::addStyle(wb, year, in_num, rows = num_rows, cols = in_cols, gridExpand = TRUE)
    for (j in seq_len(n)) {
      row <- first + j - 1
      # Drop-down of codes; no error message, so any other typed value
      # (NF, CF ...) is accepted
      if (nzchar(rows$opts[j])) {
        openxlsx::dataValidation(
          wb, year,
          cols = in_cols, rows = row, type = "list",
          value = paste0('"', rows$opts[j], '"'),
          allowBlank = TRUE, showErrorMsg = FALSE
        )
      }
      # Tall enough to show every box name
      if (rows$kind[j] == "checkbox_list") {
        openxlsx::setRowHeights(
          wb, year,
          rows = row,
          heights = max(30, 15 * (nchar(rows$hint[j]) %/% 42 + 1))
        )
      }
    }
    openxlsx::setColWidths(wb, year, cols = 1:5, widths = c(5, 20, 30, 34, 52))
    openxlsx::setColWidths(wb, year, cols = in_cols, widths = 24)
    openxlsx::setColWidths(wb, year, cols = pcol:(pcol + 2), widths = c(34, 14, 20))
    openxlsx::freezePane(wb, year, firstActiveRow = 5, firstActiveCol = FIRST)
    cat(sprintf(
      "%s: %d rows x %d PDFs = %d cells to fill\n",
      year, n, length(files), n * length(files)
    ))
  }

  # Shade machine-filled cells ----
  # Cells pre-filled by Claude from the PDF text (not by hand) are shaded so
  # you review them. validation_sample/machine_filled_2010.csv lists them
  # (pdf, path, value); delete the file once reviewed.
  if (file.exists(machine_filled)) {
    mf <- read_csv_chr(machine_filled)
    rows10 <- form_rows(fields, "2010")
    files10 <- val_sample$file_name[val_sample$year == "2010"]
    r <- 4 + match(mf$path, rows10$path)
    cl <- 5 + match(mf$pdf, files10)
    ok <- !is.na(r) & !is.na(cl)
    openxlsx::addStyle(
      wb, "2010", openxlsx::createStyle(fgFill = "#DDEFD6"),
      rows = r[ok], cols = cl[ok], stack = TRUE
    )
    cat(sum(ok), "pre-filled cells shaded green on the 2010 sheet\n")
  }

  wb
}
