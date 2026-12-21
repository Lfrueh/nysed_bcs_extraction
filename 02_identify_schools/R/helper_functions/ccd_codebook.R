#' Helpers to build the Excel codebook of the CCD pull
#' Used by 02_pull_ccd_educationdata.R; needs the pulled and cleaned CCD.
#' ================================================

## ===============================================
#' Codebook tables ----
## ===============================================

# One row per variable: portal metadata plus what the data shows
codebook_variables <- function(all_years, meta, keep, group_of, recoded) {
  summarise_variable <- function(v) {
    m <- meta[meta$variable == v, ]
    x <- all_years[[v]]
    years <- sort(unique(all_years$year[!is.na(x)]))

    tibble::tibble(
      variable = v,
      group = group_of[[v]],
      label = m$label,
      description = m$description,
      portal_format = m$format,
      portal_data_type = m$data_type,
      first_year = if (length(years)) min(years) else NA,
      last_year = if (length(years)) max(years) else NA,
      pct_missing = round(100 * mean(is.na(x)), 1),
      n_unique = length(unique(stats::na.omit(x))),
      special_codes_recoded_to_NA =
        if (nrow(recoded)) sum(recoded$variable == v) else 0,
      examples = paste(
        utils::head(unique(stats::na.omit(as.character(x))), 4),
        collapse = "; "
      )
    )
  }

  purrr::map(keep, summarise_variable) |> purrr::list_rbind()
}

# The two BEDS codes are not in the portal; describe how they are derived
codebook_derived <- function(all_years) {
  derived <- tibble::tibble(
    variable = c("beds_school_12", "beds_district_12"),
    group = "IDs (derived)",
    label = c(
      "NYSED BEDS school code, 12 digits (derived)",
      "NYSED BEDS district code, 12 digits (derived)"
    ),
    description = c(
      paste0(
        "Derived from seasch: the last 12-digit group (seasch is ",
        "'211003040002' in 2005-2015 and '211003040000-211003040002' from 2016)."
      ),
      paste0(
        "Derived from state_leaid: the first 12-digit group (state_leaid is ",
        "'211003040000' in 2005-2015 and 'NY-211003040000' from 2016)."
      )
    )
  )

  for (v in derived$variable) {
    x <- all_years[[v]]
    row <- derived$variable == v
    derived$first_year[row] <- min(all_years$year[!is.na(x)])
    derived$last_year[row] <- max(all_years$year[!is.na(x)])
    derived$pct_missing[row] <- round(100 * mean(is.na(x)), 1)
    derived$n_unique[row] <- length(unique(stats::na.omit(x)))
    derived$examples[row] <- paste(
      utils::head(unique(stats::na.omit(x)), 3), collapse = "; "
    )
  }

  derived
}

# The `<variable>_label` columns added next to each coded category
codebook_label_columns <- function(all_years, meta, coded) {
  labels <- tibble::tibble(
    variable = paste0(coded, "_label"),
    group = "Matching aids / Geography",
    label = paste(meta$label[match(coded, meta$variable)], "(label)"),
    description = paste(
      "Label of the numeric code in the column of the same name",
      "(from the portal's value labels)."
    )
  )
  labels$pct_missing <- purrr::map_dbl(
    labels$variable, \(v) round(100 * mean(is.na(all_years[[v]])), 1)
  )

  labels
}

# One row per CCD year: how complete the identifying variables are
codebook_years <- function(ccd) {
  purrr::map(seq_len(nrow(ccd)), \(i) {
    d <- ccd$data[[i]]

    tibble::tibble(
      year = ccd$year[i],
      school_year = ccd$school_year[i],
      schools = nrow(d),
      with_seasch_raw_12digit = sum(grepl("^[0-9]{12}$", d$seasch)),
      with_beds_school_12 = sum(!is.na(d$beds_school_12)),
      with_street_location = sum(!is.na(d$street_location)),
      with_zip_location = sum(!is.na(d$zip_location)),
      with_lat_long = sum(!is.na(d$latitude) & !is.na(d$longitude)),
      with_enrollment = sum(!is.na(d$enrollment)),
      with_phone = sum(!is.na(d$phone)),
      status_open_new_reopened =
        sum(d$school_status_label %in% c("Open", "New", "Reopened")),
      status_closed_inactive =
        sum(d$school_status_label %in% c("Closed", "Inactive")),
      status_changed_agency = sum(d$school_status_label %in% "Changed agency")
    )
  }) |>
    purrr::list_rbind()
}

codebook_readme <- function(years_tab, years, fips) {
  tibble::tibble(
    item = c(
      "What this is", "Source", "Query", "Date pulled", "Year convention",
      "Coverage", "Special codes", "Kept as is", "Not pulled",
      "How to read it in R"
    ),
    detail = c(
      paste(
        "The NCES Common Core of Data (CCD) public school directory for New",
        "York schools, 2005-06 to 2020-21, limited to identifiers, location",
        "and total enrollment."
      ),
      paste(
        "Urban Institute Education Data Portal (https://educationdata.urban.org),",
        "CCD school directory endpoint; the codebook text is the portal's",
        "variable metadata."
      ),
      paste0(
        "educationdata::get_education_data(level = 'schools', source = 'ccd', ",
        "topic = 'directory', filters = list(year = <each of ", min(years),
        "-", max(years), ">, fips = ", fips, "))"
      ),
      as.character(Sys.Date()),
      paste(
        "The portal's `year` is the fall year of the school year: year 2015 =",
        "school year 2015-16. `school_year` gives the label."
      ),
      sprintf(
        "%d portal years; %s to %s schools per year; ncessch is unique within a year.",
        length(years),
        format(min(years_tab$schools), big.mark = ","),
        format(max(years_tab$schools), big.mark = ",")
      ),
      paste(
        "-1 = missing / not reported, -2 = not applicable, -3 = suppressed.",
        "Recoded to NA in numeric and text variables (sheet recoded_codes);",
        "kept (with a label column) in the coded categories."
      ),
      paste(
        "Names and addresses are as in the portal (upper case,",
        "abbreviations). seasch is the 12-digit state (BEDS) school code and",
        "state_leaid the 12-digit district code."
      ),
      paste(
        "Race/ethnicity, grade codes (lowest/highest grade), lunch counts,",
        "Title I and teacher FTE: see sheet not_pulled."
      ),
      paste0(
        "ccd <- readRDS('data_rds/ccd_educationdata_nested.rds');  ",
        "d2015 <- ccd$data[[which(ccd$year == 2015)]];  ",
        "all_years <- tidyr::unnest(ccd, data)"
      )
    )
  )
}

## ===============================================
#' Workbook ----
## ===============================================

#' Write the codebook workbook
#'
#' @param sheets Named list of data frames; the names become sheet names.
#' @param widths Named list of column widths, same names as `sheets`.
#' @param path Output `.xlsx` path.
#' @return `path`, invisibly.
write_codebook_workbook <- function(sheets, widths, path) {
  wb <- openxlsx::createWorkbook()
  header_style <- openxlsx::createStyle(
    textDecoration = "bold", fgFill = "#D9E7F5", wrapText = TRUE, valign = "top"
  )
  wrap_style <- openxlsx::createStyle(wrapText = TRUE, valign = "top")

  for (name in names(sheets)) {
    df <- sheets[[name]]
    openxlsx::addWorksheet(wb, name)
    openxlsx::writeData(wb, name, df, headerStyle = header_style)
    openxlsx::setColWidths(wb, name, cols = seq_along(widths[[name]]), widths = widths[[name]])
    openxlsx::addStyle(
      wb, name, wrap_style,
      rows = 2:(nrow(df) + 1), cols = seq_len(ncol(df)),
      gridExpand = TRUE, stack = TRUE
    )
    openxlsx::freezePane(wb, name, firstRow = TRUE)
  }

  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}
