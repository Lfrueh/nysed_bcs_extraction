#' Build one harmonized JSON schema for the 2005 and 2010-11 NYSED Building
#' Condition Survey forms, limited to the variables used in the asthma / PM2.5 /
#' temperature analysis (identification, IAQ, HVAC, leaks and water damage).
#' No dependencies: this is the first step. Run: Rscript 01_make_schema.R
#' ================================================

## ===============================================
#' Setup ----
## ===============================================

# Libraries ----
suppressPackageStartupMessages({
  library(jsonlite)
  library(dplyr)
  library(readr)
  library(purrr)
  library(here)
})

# Paths ----
SCHEMA_DIR <- here("01_extract_pdfs", "schema")

## ===============================================
#' Schema design ----
## ===============================================

# Forms: 2005 = "Part X of 6"; 2010 = "BCS 2010-11", questions 1-115.
# Blocks: A identification / occupancy / classrooms, B reviewing architect,
# C overall ratings, D indoor air quality, E HVAC, F leaks, carpet,
# appearance, cleanliness, vermin.
#
# Design rules
# - Every field is REQUIRED but NULLABLE: the model writes null when the value
#   is blank, unreadable, on a missing page, or not asked on that year's form.
# - Coded questions (yes/no, condition, good/fair/poor, overall rating,
#   ownership) are extracted as the text PRINTED on the form ("Yes",
#   "S - Satisfactory", "NF"...). Mapping to Y/N/U/X etc. happens afterwards
#   from config/code_map.csv (R/helper_functions/codes.R); unmapped values are
#   kept as-is. Only checkboxes (building uses) are Y/N, and checkbox LISTS use
#   fixed option names.
# - Dates are returned exactly as printed (MM/DD/YYYY on both forms).
# - Confidence: each leaf is {value, confidence H/M/L}; free-text comments are
#   left unwrapped.
# - Descriptions starting "2005:" / "2010:" mark fields asked on only one form
#   year.
# Do not change the schema between model-comparison runs: it is part of what
# is compared.

# Reusable field types ----
# Each returns a JSON-Schema fragment as an R list. `kind` (an attribute)
# records the code kind for field_list.csv; jsonlite ignores attributes.
with_desc <- function(x, desc) {
  if (nzchar(desc)) {
    x$description <- desc
  }
  x
}

s <- function(desc = "") with_desc(list(type = c("string", "null")), desc)

i <- function(desc = "") with_desc(list(type = c("integer", "null")), desc)

num <- function(desc = "") with_desc(list(type = c("number", "null")), desc)

enum <- function(vals, desc = "") {
  with_desc(list(type = c("string", "null"), enum = c(vals, NA)), desc)
}

# Checkbox group: list of ticked options
multi <- function(vals, desc) {
  list(
    type = c("array", "null"),
    items = list(type = "string", enum = vals),
    description = desc
  )
}

# List whose options are not enumerated: values as printed
verbatim_list <- function(desc) {
  list(
    type = c("array", "null"),
    items = list(type = "string"),
    description = desc
  )
}

obj <- function(props, desc = "") {
  with_desc(
    list(
      type = "object",
      additionalProperties = FALSE,
      properties = props,
      required = I(names(props))
    ),
    desc
  )
}

# Coded question, extracted as printed
coded <- function(kind, desc) {
  node <- s(paste0(if (nzchar(desc)) paste0(desc, " ") else "", "As printed."))
  attr(node, "kind") <- kind
  node
}

YN <- function(d = "") coded("yn", d)
COND <- function(d = "") coded("cond", d)
GFP <- function(d = "") coded("gfp", d)
OVERALL <- function(d = "") coded("overall", d)
OWNER <- function(d = "") coded("ownership", d)

# A checkbox: Y if a mark is drawn in the box, N if visibly empty
CHK <- function(d) {
  node <- enum(c("Y", "N"), paste(d, "Y = box checked, N = box empty."))
  attr(node, "kind") <- "checkbox"
  node
}

# Standard building-system block used throughout the form
component <- function(desc, extra = list(), present = TRUE, condition = TRUE) {
  p <- list()
  if (present) {
    p$present <- YN("2010: 'Does the facility have ...?' answer.")
  }
  if (condition) {
    p$condition <- COND()
  }
  p <- c(
    p,
    extra,
    list(
      year_last_replaced = i(),
      remaining_life_years = i(),
      replacement_cost = num(),
      comments = s()
    )
  )
  obj(p, desc)
}

GRADES <- c("PreK", "K", as.character(1:12), "Ungraded", "Other")
NONINSTR <- c(
  "Cafeteria", "Gymnasium", "Administrative Space", "Library", "Lobby",
  "Stairwell", "Storage", "Other"
)

# Schema ----
schema <- obj(
  list(
    ## Metadata ----
    form_version = enum(
      c("2005", "2010"),
      paste0(
        "2005 = 'Building Condition Survey Instrument, Part X of 6'; ",
        "2010 = 'BCS 2010-11' with numbered questions 1-115."
      )
    ),
    extraction_notes = s(paste0(
      "Anything odd: illegible fields, contradictory answers, ",
      "cut-off pages. Else null."
    )),

    ## A. Identification ----
    identification = obj(list(
      district_name = s("Name of school district."),
      beds_district_code = s("BEDS district code, as printed (keep leading zeros)."),
      building_name = s("Building name."),
      building_id = s(paste0(
        "SED control number / building ID, keep leading zeros, ",
        "e.g. '0004'."
      )),
      survey_date = s(paste0(
        "Survey inspection date exactly as printed, e.g. 3/1/2005 or ",
        "03/01/2005 (digits may or may not be zero-padded); do not reformat."
      )),
      street = s("911 street address."),
      city = s("City."),
      zip = s("ZIP (plus four if given)."),
      year_built = i("Year of original building."),
      gsf = i("Gross square footage as currently configured (digits only)."),
      floors = i("Number of floors."),
      ownership = OWNER(paste0(
        "Ownership option a-d: a=owned & used by district; b=owned, leased ",
        "to non-district; c=owned, part used/part leased; d=owned by ",
        "non-district, leased to district. The 2010 form prints one word, ",
        "e.g. DISTRICT."
      ))
    )),

    ## A. Use, occupancy, classrooms ----
    occupancy_and_use = obj(list(
      use_instructional = CHK("Used for student instructional purposes."),
      use_district_admin = CHK("Used for district administration."),
      use_other_district = CHK("Used for other district purposes."),
      use_other_district_desc = s("Description of other district purposes."),
      use_other_org = CHK("Used by other organizations."),
      custodians_full_time = i("2010: full-time custodians (Q14A)."),
      custodians_part_time = i("2010: part-time custodians (Q14B)."),
      students_registered = i("Students registered as of October 1."),
      students_permanent = i("Students mostly in permanent instructional spaces."),
      students_temporary = i("Students mostly in temporary/portable spaces."),
      students_noninstructional = i("Students mostly in non-instructional spaces."),
      noninstructional_spaces_used = multi(
        NONINSTR,
        "Non-instructional spaces used for instruction (checked boxes)."
      ),
      noninstructional_other_desc = s(paste0(
        "2005: text written beside 'Other (Describe here)' for ",
        "non-instructional spaces used for instruction."
      )),
      noninstructional_spaces_comments = s(paste0(
        "2010 Q18d: comments beside the non-instructional-spaces checkboxes."
      )),
      grades_housed = multi(
        GRADES,
        "Grades housed. 2010 lists them as text, e.g. '1,2,3'."
      ),
      closure_days = i("Instruction days closed due to facility failures."),
      summer_instruction = YN("Used for instruction in summer."),
      renovations_past_12mo = YN("Renovations/construction in past twelve months."),
      classroom_count = i(paste0(
        "Number of general purpose (2005) / instructional (2010) classrooms."
      )),
      classroom_gsf = i("GSF of those classrooms combined.")
    )),

    ## B. Reviewer ----
    architect_engineer = obj(list(
      firm_name = s("Firm name."),
      firm_address = s(paste0(
        "2010: firm address, printed as ONE line (street, city, state, ZIP); ",
        "copy it exactly as printed."
      )),
      firm_street = s("2005: firm street."),
      firm_city = s("2005: firm city."),
      firm_state = s("2005: firm state."),
      firm_zip = s("2005: firm ZIP."),
      phone = s("Phone."),
      email = s("Email."),
      ae_name = s("A/E name."),
      ae_license = s("A/E license number, keep leading zeros.")
    )),

    ## C. Overall ratings ----
    ratings = obj(list(
      overall_rating = OVERALL(paste0(
        "Overall building rating ",
        "(Excellent/Satisfactory/Unsatisfactory/Failing)."
      )),
      hs_committee_consulted = YN(paste0(
        "Overall rating set after consulting Health & Safety Committee."
      )),
      space_adequacy = GFP("Rating of space adequacy."),
      space_adequacy_comments = s("Space adequacy comments."),
      capital_expenses_est = num(paste0(
        "Estimated capital construction expenses through 2010-11 (2005 form) ",
        "or 2015-16 (2010 form), dollars, digits only."
      ))
    )),

    ## D. Indoor air quality ----
    indoor_air_quality = obj(list(
      # mold
      mold_classrooms = YN("2005: mold visible in classrooms."),
      mold_common_areas = YN("2005: mold visible in common areas."),
      mold_grilles = YN("2005: mold on supply/return grilles."),
      mold_other = YN("2005: mold in other areas."),
      mold_other_specify = s(paste0(
        "2005: text naming the 'Other Areas (Specify Below)' where mold is ",
        "visible."
      )),
      stains_mold_water_damage = YN("2010 Q97a: visible stains, mold or water damage."),
      mold_where = verbatim_list(paste0(
        "2010 Q97b 'If yes, where?': every checked box, as printed ",
        "(e.g. CLASSROOMS, HALLWAYS, Supply return grille, OTHER); ",
        "[] if none checked."
      )),
      mold_where_comments = s(paste0(
        "2010 Q97b: comments under 'If yes, where?' ",
        "(separate from the final Comments, 97h)."
      )),
      moldy_odors = YN("2010: noticeable moldy odors."),
      moldy_odors_where = s(paste0(
        "2010 Q97d: if moldy odors, where (verbatim, e.g. CLASSROOMS)."
      )),
      moldy_odors_comments = s("2010 Q97d: comments under the moldy-odors question."),
      paper_faced_surfaces = YN("2010: paper-faced interior surfaces."),
      cellulose_surfaces = YN("2010: cellulose interior surfaces (e.g. ceiling tiles)."),
      mold_improvement_cost = num("Estimated cost of mold improvements, dollars."),
      mold_comments = s("Comments."),
      # humidity / moisture
      class_water_damage = YN("2005: visible water damage in classrooms."),
      class_roof_leaks = YN("Active roof leaks in classrooms."),
      class_plumbing_leaks = YN("Active plumbing leaks in classrooms."),
      class_condensation = YN("Moisture condensation in classrooms."),
      other_water_damage = YN("2005: visible water damage in other areas."),
      other_roof_leaks = YN("Active roof leaks in other areas."),
      other_plumbing_leaks = YN("Active plumbing leaks in other areas."),
      other_condensation = YN("Moisture condensation in other areas."),
      moisture_rating = GFP("Overall humidity/moisture rating."),
      # ventilation
      intake_near_bus = YN("Fresh air intake near bus loading."),
      intake_near_trucks = YN("Near truck delivery."),
      intake_near_garbage = YN("Near garbage storage/disposal."),
      intake_debris = YN("Dirt/debris accumulated around intakes."),
      intakes_unblocked = YN("Intakes free of blockages."),
      duct_debris = YN("Dirt/debris visible in ductwork."),
      dampers_working = YN("Dampers functioning as designed."),
      filter_condition = GFP("Condition of air filters."),
      outside_air_adequate = YN("Outside air adequate for occupant load."),
      ventilation_rating = GFP("Ventilation/IAQ rating."),
      ventilation_comments = s("Comments."),
      # IAQ plan
      epa_tools_for_schools = YN("Uses EPA Tools for Schools."),
      other_iaq_plan = YN("Uses another IAQ plan."),
      iaq_designated_person = YN("2010: IAQ responsibilities assigned to a person."),
      iaq_plan_comments = s(paste0(
        "2005: comments under the IAQ management plan questions."
      ))
    )),

    ## E. HVAC ----
    hvac = obj(list(
      central_hvac = YN("Building has a central HVAC system."),
      technology = verbatim_list(paste0(
        "HVAC technology. 2005: the label of every checked box ",
        "(e.g. Constant Volume (CV), Variable Air Volume (VAV)); ",
        "2010: each item printed as text (e.g. CV, Dual-duct or multi-zone). ",
        "As printed; [] if none."
      )),
      heat_generation = component(
        "Heat generating systems.",
        list(
          source = verbatim_list(paste0(
            "Heat generation source. 2005: the label of every checked box ",
            "(e.g. Boiler - Hot Water, Furnace-Forced Air); ",
            "2010: each item printed as text ",
            "(e.g. Boiler/hot water, Boiler/Steam, FURNACE, OTHER). ",
            "As printed; [] if none."
          ))
        )
      ),
      heating_fuel = component("Heating fuel/energy systems."),
      cooling = component("Cooling/AC generating systems."),
      air_handling = component("Air handling and ventilation equipment."),
      piped_distribution = component("Piped heating/cooling distribution."),
      ducted_distribution = component("Ducted heating/cooling distribution."),
      controls = component("HVAC control systems.")
    )),

    ## F. Asthma-adjacent: leaks and water damage ----
    moisture_envelope = obj(list(
      roof = component(
        "Roof.",
        list(
          roofing_concerns = obj(
            list(
              failures_splits_cracks = YN("Failures/splits/cracks."),
              rot_decay_corrosion = YN("Rot/decay/corrosion."),
              inadequate_flashing = YN("Inadequate flashing/curbs/pitch pockets."),
              water_penetration_active_leaks = YN(
                "Evidence of water penetration/active leaks."
              ),
              poor_roof_drains = YN("Inadequate or poorly functioning roof drains."),
              other = s("Other concerns, verbatim.")
            ),
            paste0(
              "Evidence of concerns with roofing, flashing and drains. ",
              "On the 2005 form this question covers roof AND skylights."
            )
          )
        ),
        present = FALSE
      ),
      exterior_walls = component(
        "Exterior walls/columns.",
        list(
          cladding_concerns = obj(
            list(
              cracks_gaps = YN("Cracks/gaps."),
              inadequate_flashing = YN("Inadequate flashing."),
              efflorescence = YN("Efflorescence."),
              moisture_penetration = YN("Moisture penetration."),
              rot_decay_corrosion = YN("Rot/decay/corrosion."),
              other = s("Other problems, verbatim.")
            ),
            "Evidence of concerns with exterior cladding."
          )
        ),
        present = FALSE
      ),
      foundation = component(
        "Foundation.",
        list(
          water_penetration = YN("Evidence of water penetration (structural concerns).")
        ),
        present = FALSE
      ),
      windows = component(
        "Windows.",
        list(rescue_windows_operable = YN("All rescue windows operable."))
      ),
      # 2005 form: skylights have only "has skylights?" and a condition; their
      # year / remaining life / cost are the ROOF's (one set of lines for roof
      # + skylights). The 2010 form asks them separately.
      skylights = obj(
        list(
          present = YN("'Does the building have skylights?'"),
          condition = COND(),
          year_last_replaced = i(
            "2010: skylight year of last major reconstruction/replacement."
          ),
          remaining_life_years = i("2010: skylight expected remaining useful life."),
          replacement_cost = num("2010: skylight cost of reconstruction/replacement."),
          comments = s("2010: skylight comments.")
        ),
        "Skylights."
      )
    )),

    interior_floors = obj(list(
      carpet = component(
        "2010: carpet.",
        list(
          location = verbatim_list("2010: where located (INSTRUCT, COMMON), as printed.")
        )
      )
    )),

    environment = obj(list(
      appearance = GFP("General appearance rating."),
      appearance_comments = s("Comments."),
      cleanliness = GFP("Cleanliness rating."),
      cleanliness_comments = s("Comments."),
      rodents = YN("Active rodent infestation."),
      wood_insects = YN("Wood-boring/eating insects."),
      cockroaches = YN("Cockroaches."),
      other_vermin = YN("Other vermin."),
      vermin_comments = s("Comments.")
    ))
  ),
  paste0(
    "NYSED Building Condition Survey, focused on identification, IAQ, HVAC ",
    "and moisture, harmonized across the 2005 and 2010-11 forms."
  )
)

## ===============================================
#' Confidence wrapper and field list ----
## ===============================================

# Per-field confidence ----
# Each extracted leaf becomes {"value": <original type>, "confidence": "H"|"M"|"L"}.
# H = value clearly legible and unambiguously matched to its question;
# M = some doubt (faint mark, value far from its label, possible misread);
# L = guess-like / conflicting marks / hard to read.
UNWRAPPED <- c("form_version", "extraction_notes")
CONF <- list(type = "string", enum = c("H", "M", "L"))

is_free_text <- function(k) {
  k == "comments" || grepl("(_comments|_desc)$", k)
}

wrap_leaf <- function(v, k, top) {
  if (top && k %in% UNWRAPPED) {
    v
  } else if (identical(v$type, "object")) {
    wrap(v, top = FALSE)
  } else if (is_free_text(k)) {
    # verbatim free text: confidence adds tokens, little value
    v
  } else {
    list(
      type = "object",
      additionalProperties = FALSE,
      properties = list(value = v, confidence = CONF),
      required = I(c("value", "confidence"))
    )
  }
}

wrap <- function(node, top = TRUE) {
  props <- imap(node$properties, \(v, k) wrap_leaf(v, k, top))
  node$properties <- props
  node$required <- I(names(props))
  node
}

# field_list.csv ----
leaf_rows <- function(node, path = character()) {
  node$properties |>
    imap(\(v, k) {
      if (identical(v$type, "object")) {
        leaf_rows(v, c(path, k))
      } else {
        list(list(path = paste(c(path, k), collapse = "."), node = v))
      }
    }) |>
    unname() |>
    list_flatten()
}

describe_leaf <- function(path, v) {
  desc <- if (is.null(v$description)) "" else v$description
  years <- if (startsWith(desc, "2005")) {
    "2005"
  } else if (startsWith(desc, "2010")) {
    "2010"
  } else {
    "both"
  }
  if (startsWith(path, "interior_floors.carpet")) {
    years <- "2010"
  }
  # 2005 asks 'has skylights?', other blocks' `present` are 2010-only
  if (grepl("\\.present$", path) && !grepl("skylights", path)) {
    years <- "2010"
  }
  base <- setdiff(v$type, "null")[1]
  k <- sub(".*\\.", "", path)
  code_kind <- attr(v, "kind")
  kind <- if (!is.null(code_kind)) {
    code_kind
  } else if (base == "array") {
    if (is.null(v$items$enum)) "list_text" else "checkbox_list"
  } else if (base %in% c("integer", "number")) {
    "number"
  } else if (is_free_text(k)) {
    "comment"
  } else {
    "text"
  }
  options <- if (kind == "checkbox_list") {
    paste(v$items$enum, collapse = "|")
  } else if (kind == "checkbox") {
    "Y|N"
  } else {
    ""
  }
  data.frame(
    path = path,
    kind = kind,
    options = options,
    form_years = years,
    description = desc,
    stringsAsFactors = FALSE
  )
}

## ===============================================
#' Exports ----
## ===============================================

# Writes `x` as JSON and reports its compact size (a rough token count)
write_json_file <- function(x, file) {
  write_json(x, file, auto_unbox = TRUE, pretty = 1, na = "null", null = "null")
  compact <- toJSON(x, auto_unbox = TRUE, na = "null", null = "null")
  cat(sprintf(
    "wrote %s: compact %s chars (~4 chars/token)\n",
    file,
    format(nchar(compact), big.mark = ",")
  ))
}

# Skipped when sourced, so the schema objects can be reused interactively
if (sys.nframe() == 0) {
  dir.create(SCHEMA_DIR, showWarnings = FALSE)
  write_json_file(schema, file.path(SCHEMA_DIR, "bcs_schema_plain.json"))
  write_json_file(wrap(schema), file.path(SCHEMA_DIR, "bcs_schema.json"))
  rows <- leaf_rows(schema) |>
    map(\(r) describe_leaf(r$path, r$node)) |>
    list_rbind() |>
    filter(!path %in% UNWRAPPED)
  write_csv(rows, file.path(SCHEMA_DIR, "field_list.csv"))
  cat(nrow(rows), "fields -> schema/field_list.csv\n")
}
