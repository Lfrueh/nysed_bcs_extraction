#' Normalize values so they can be compared: the hand extraction vs a model
#' (07), and one model vs another (10b).
#' Needs R/helper_functions/codes.R sourced first (to_code).
#' ================================================

#' canon(kind, v) returns one comparable string per value:
#'   coded answers      -> code via config/code_map.csv
#'   building-use boxes -> Y/N
#'   numbers            -> number
#'   lists              -> sorted set
#'   text               -> lower case

## ===============================================
#' Constants ----
## ===============================================

CODE_KINDS <- c("yn", "cond", "gfp", "overall", "ownership")

## ===============================================
#' Functions ----
## ===============================================

norm_text <- function(v) tolower(gsub("\\s+", " ", trimws(v)))

alnum <- function(v) gsub("[^a-z0-9]", "", tolower(v))

canon <- function(kind, v) {
  v <- ifelse(is.na(v), "", as.character(v))
  vapply(seq_along(v), function(i) {
    x <- v[i]
    if (kind[i] %in% CODE_KINDS) {
      if (!nzchar(trimws(x))) {
        return("")
      }
      r <- to_code(kind[i], x)
      return(if (r$mapped) r$code else paste0("raw:", norm_text(x)))
    }
    if (kind[i] == "checkbox") {
      return(if (toupper(trimws(x)) == "Y") "Y" else "N")
    }
    if (kind[i] == "number") {
      n <- suppressWarnings(as.numeric(gsub("[^0-9.\\-]", "", x)))
      return(if (is.na(n)) "" else format(n, scientific = FALSE, trim = TRUE))
    }
    if (kind[i] %in% c("checkbox_list", "list_text")) {
      parts <- trimws(unlist(strsplit(x, "[,;|\n]")))
      placeholders <- c("(none ticked)", "(blank)")
      parts <- alnum(parts[nzchar(parts) & !tolower(parts) %in% placeholders])
      # spelling variants seen on the forms
      parts <- sub("^storagespace$", "storage", parts)
      parts <- sub("^ungrd$", "ungraded", parts)
      parts <- sub("^pk$", "prek", parts)
      # HVAC technology: box label = abbreviation
      parts[grepl("variableairvolume|^vav$", parts)] <- "vav"
      parts[grepl("constantvolume|^cv$", parts)] <- "cv"
      parts[grepl("dualduct|multizon", parts)] <- "dualductmultizone"
      return(paste(sort(unique(parts)), collapse = ","))
    }
    norm_text(x)
  }, character(1))
}
