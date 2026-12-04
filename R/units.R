#' Upload units
#'
#' Adds units (texts, images, ...) to a study's draft: coders get them once
#' they are deployed ([deploy()]). The first upload sets the study's unit
#' fields (the columns, with their types: text, number or boolean); later
#' uploads must have values for those fields and may add new ones.
#'
#' The columns `coder_set`, `condition_set`, `part_set` and `test_set` have a
#' role (who codes a unit, ...) and are not unit data; they are not uploaded
#' here: give them to [create_study()] when creating the study.
#'
#' @param study The study's id.
#' @param units A data frame with a row per unit.
#' @param id_col The column with the units' ids (your own ids, unique in
#'   the study).
#' @param overwrite Replace units whose id exists already (else that is an
#'   error).
#' @param overwrite_coded Also replace units that were coded. Their answers
#'   stay, pointing to the version their coder saw.
#' @param chunk_size Units per request (at most 200).
#' @return The study's unit ids (a tibble, see [list_units()]), invisibly.
#' @export
upload_units <- function(study, units, id_col = "id", overwrite = FALSE, overwrite_coded = FALSE,
                         chunk_size = 200) {
  records <- units_to_records(units, id_col)
  role <- intersect(names(units), ROLE_COLUMNS)
  if (length(role)) {
    cli::cli_warn("Not uploading the role column{?s} {.field {role}}: create the study with them in {.fn create_study}.")
  }
  chunks <- split(records, ceiling(seq_along(records) / min(chunk_size, 200)))
  progress <- length(chunks) > 1
  if (progress) cli::cli_progress_bar("Uploading units", total = length(records))
  for (chunk in chunks) {
    body <- list(units = lapply(chunk, function(r) list(externalId = r$id, data = r$data)))
    if (overwrite) body$overwrite <- TRUE
    if (overwrite_coded) body$overwriteCoded <- TRUE
    at_perform(at_request(c("study", study, "units"), body = body))
    if (progress) cli::cli_progress_update(length(chunk))
  }
  if (progress) cli::cli_progress_done()
  at_inform("Uploaded {length(records)} unit{?s} to study {study}.")
  invisible(list_units(study))
}

#' List a study's units
#'
#' @param study The study's id.
#' @return A tibble with the units' (internal) `id`, their `externalId` (the
#'   id you gave), and a hash of their content. Without the units' data.
#' @export
list_units <- function(study) {
  records_to_tibble(paginate(c("study", study, "units"), "units"))
}

ROLE_COLUMNS <- c("coder_set", "condition_set", "part_set", "test_set")

# A data frame of units as [{id, data}], role columns left out
units_to_records <- function(units, id_col) {
  if (!is.data.frame(units)) cli::cli_abort("{.arg units} must be a data frame.")
  if (!id_col %in% names(units)) cli::cli_abort("{.arg units} has no column {.field {id_col}} (see {.arg id_col}).")
  ids <- as.character(units[[id_col]])
  if (anyNA(ids) || any(ids == "")) cli::cli_abort("Every unit needs an id ({.field {id_col}}).")
  dup <- unique(ids[duplicated(ids)])
  if (length(dup)) cli::cli_abort("Unit ids must be unique; used more than once: {.val {utils::head(dup, 5)}}.")
  fields <- setdiff(names(units), c(id_col, ROLE_COLUMNS))
  if (length(fields) == 0) cli::cli_abort("{.arg units} has no data columns besides the id.")
  bad <- fields[!grepl("^[A-Za-z][A-Za-z0-9_]*$", fields)]
  if (length(bad)) {
    cli::cli_abort("Unit fields are letters, digits and {.code _}, starting with a letter; rename {.field {bad}}.")
  }
  columns <- lapply(units[fields], unit_column)
  lapply(seq_along(ids), function(i) {
    list(id = ids[[i]], data = lapply(columns, function(col) col[[i]]))
  })
}

# A column as values the API takes: text, numbers, booleans (NA: null)
unit_column <- function(x) {
  if (is.factor(x) || inherits(x, c("Date", "POSIXt"))) x <- as.character(x)
  if (is.integer(x)) x <- as.numeric(x)
  if (!(is.character(x) || is.numeric(x) || is.logical(x))) {
    cli::cli_abort("Unit fields are text, numbers or logical; not {.cls {class(x)}}.")
  }
  x
}
