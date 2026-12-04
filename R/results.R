#' Download the answers
#'
#' Gets a study's answers as one long table: a row per value a coder gave.
#' Most questions give one row per answer; a scale gives a row per `item`,
#' a question with several answers (`multiple`) a row per answer, a span
#' question a row per span (or per piece of a disjoint span: `slice`), and a
#' relation question a row per relation. A question that wasn't asked
#' (`skip`), or a confirm question, has one row without a value.
#'
#' All answers are downloaded, a page at a time. To get only the answers
#' given since an earlier download, pass `after = max(old$id)`: answers are
#' numbered in the order they were first written (an answer with several
#' rows has the same `id` on each). A coder who changes an answer updates it
#' (same `id`, later `updated`), so such a download misses changed answers;
#' to be sure you have the final answers, download everything again.
#'
#' Needs a key with the scope `results:read`; for the text of spans also
#' `units:read`.
#'
#' @param study The study's id.
#' @param units Only the answers on these units (your unit ids). `NULL`: all,
#'   including answers outside unit loops.
#' @param after Only answers with an `id` above this.
#' @param limit At most this many answers. `NULL`: all.
#' @param retired Also answers a researcher reset, with when (`retiredAt`).
#' @return A tibble with a row per value:
#'
#'   * which answer: `id`, `externalId` (your unit id; `NA` outside unit
#'     loops), `coder`, `sessionId`, `variable`;
#'   * the value: `item` (of a scale), `value` (character, as a question's
#'     values may be text or numbers: use `as.numeric()` for numeric or
#'     ordinal questions; for spans and relations, their code), `special`
#'     (the kind of special answer, e.g. "don't know"), `comment`;
#'   * only if the study has span answers: `span` (its id), `field`,
#'     `slice`, `offset`, `length` and `text`;
#'   * only if it has relation answers: `relation` (its id), `from` and `to`
#'     (the `span` ids it links);
#'   * about the answer: `skip` (the question wasn't asked: a condition hid
#'     it), `assigned` (set by the server, e.g. a random condition),
#'     `unitVersionId` (the unit as the coder saw it: see [download_unit_versions()]),
#'     `unitId`, `designVersionId`, `deviceId`, the browser's timing
#'     (`firstMs`, `totalMs`, `hiddenMs`, `edits`, `tries`), `servedAt`,
#'     `created` and `updated` (and `retiredAt`).
#' @seealso [download_annotations_raw()] for the answers as the server stores them.
#' @examples
#' \dontrun{
#' a <- download_annotations(study$id)
#'
#' # Later: add what is new
#' a <- rbind(a, download_annotations(study$id, after = max(a$id)))
#' }
#' @export
download_annotations <- function(study, units = NULL, after = NULL, limit = NULL, retired = FALSE) {
  long_annotations(download_annotations_raw(study, units = units, after = after, limit = limit, retired = retired))
}

#' Download the answers as the server stores them
#'
#' Like [download_annotations()], but with a row per answer and the answer itself in
#' the list column `value`, as the server stores it. Use it for anything the
#' long table doesn't show.
#'
#' @inheritParams download_annotations
#' @return A tibble with a row per answer: the columns of [download_annotations()]
#'   that are about the answer, and `value` (a list column).
#' @export
download_annotations_raw <- function(study, units = NULL, after = NULL, limit = NULL, retired = FALSE) {
  query <- list(after = after, retired = if (retired) "true")
  rows <- paginate_units(c("study", study, "annotations"), "annotations", units, query, limit)
  annotations_from_rows(rows, retired)
}

annotations_from_rows <- function(rows, retired = FALSE) {
  timing <- function(f) num_col(lapply(rows, function(r) r$timing[[f]]))
  result <- tibble::tibble(
    id = num_col(lapply(rows, `[[`, "id")),
    externalId = chr_col(lapply(rows, `[[`, "externalId")),
    coder = chr_col(lapply(rows, `[[`, "coder")),
    sessionId = num_col(lapply(rows, `[[`, "sessionId")),
    variable = chr_col(lapply(rows, `[[`, "variable")),
    value = lapply(rows, `[[`, "value"),
    skip = vapply(rows, function(r) isTRUE(r$value$skip), logical(1)),
    assigned = vapply(rows, function(r) isTRUE(r$assigned), logical(1)),
    unitVersionId = num_col(lapply(rows, `[[`, "unitVersionId")),
    unitId = num_col(lapply(rows, `[[`, "unitId")),
    designVersionId = num_col(lapply(rows, `[[`, "designVersionId")),
    deviceId = num_col(lapply(rows, `[[`, "deviceId")),
    firstMs = timing("firstMs"),
    totalMs = timing("totalMs"),
    hiddenMs = timing("hiddenMs"),
    edits = timing("edits"),
    tries = timing("tries"),
    servedAt = parse_datetime(chr_col(lapply(rows, `[[`, "servedAt"))),
    created = parse_datetime(chr_col(lapply(rows, `[[`, "created"))),
    updated = parse_datetime(chr_col(lapply(rows, `[[`, "updated")))
  )
  if (retired) result$retiredAt <- parse_datetime(chr_col(lapply(rows, `[[`, "retiredAt")))
  result
}

#' The units as coders saw them
#'
#' A unit that was replaced after it was coded has several versions; every
#' answer points to the one its coder saw (`unitVersionId` in
#' [download_annotations()]). A version has the fields the design showed.
#'
#' Needs a key with the scope `units:read`.
#'
#' @inheritParams download_annotations
#' @param after Only versions with an `id` above this.
#' @param limit At most this many versions. `NULL`: all.
#' @return A tibble with a row per unit version: `id` (join it with the
#'   answers' `unitVersionId`), `unitId`, `externalId` (your unit id),
#'   `hash`, `created`, and a column per field shown (prefixed with `data_`
#'   if it has the name of one of the others).
#' @export
download_unit_versions <- function(study, units = NULL, after = NULL, limit = NULL) {
  rows <- paginate_units(c("study", study, "unit-versions"), "versions", units, list(after = after), limit)
  result <- tibble::tibble(
    id = num_col(lapply(rows, `[[`, "id")),
    unitId = num_col(lapply(rows, `[[`, "unitId")),
    externalId = chr_col(lapply(rows, `[[`, "externalId")),
    hash = chr_col(lapply(rows, `[[`, "hash")),
    created = parse_datetime(chr_col(lapply(rows, `[[`, "created")))
  )
  data <- records_to_tibble(lapply(rows, function(r) r$data %||% list()))
  if (ncol(data) == 0) return(result)
  clash <- names(data) %in% names(result)
  names(data)[clash] <- paste0("data_", names(data)[clash])
  tibble::as_tibble(c(result, data))
}

## ---- internals -------------------------------------------------------------

# The long table: the raw answers' value list column turned into a row per value
long_annotations <- function(raw) {
  parts <- lapply(raw$value, answer_parts)
  values <- if (length(parts)) do.call(rbind, parts) else answer_part(0)
  answer <- raw[rep(seq_len(nrow(raw)), vapply(parts, nrow, integer(1))), setdiff(names(raw), "value")]
  if (all(is.na(values$span))) values <- values[setdiff(names(values), span_columns)]
  if (all(is.na(values$relation))) values <- values[setdiff(names(values), relation_columns)]
  keys <- c("id", "externalId", "coder", "sessionId", "variable")
  tibble::as_tibble(c(answer[keys], values, answer[setdiff(names(answer), keys)]))
}

span_columns <- c("span", "field", "slice", "offset", "length", "text")
relation_columns <- c("relation", "from", "to")

# The rows of one answer's value: per span slice, per relation, or per value
answer_parts <- function(v) {
  if (length(v$spans)) {
    return(do.call(rbind, lapply(v$spans, function(s) {
      slices <- s$slices
      if (length(slices) == 0) slices <- list(list())
      answer_part(length(slices), value = chr_col(list(s$value)), comment = chr_col(list(s$comment)),
                  span = chr_col(list(s$id)), field = chr_col(list(s$field)), slice = seq_along(slices),
                  offset = num_col(lapply(slices, `[[`, "offset")),
                  length = num_col(lapply(slices, `[[`, "length")),
                  text = chr_col(lapply(slices, `[[`, "text")))
    })))
  }
  if (length(v$relations)) {
    r <- v$relations
    return(answer_part(length(r), value = chr_col(lapply(r, `[[`, "value")),
                       comment = chr_col(lapply(r, `[[`, "comment")),
                       relation = chr_col(lapply(r, `[[`, "id")),
                       from = chr_col(lapply(r, `[[`, "fromId")),
                       to = chr_col(lapply(r, `[[`, "toId"))))
  }
  values <- v$values
  comment <- chr_col(list(v$comment))
  if (length(values) == 0) return(answer_part(1, comment = comment))
  answer_part(length(values), item = chr_col(lapply(values, `[[`, "item")),
              value = chr_col(lapply(values, `[[`, "value")),
              special = chr_col(lapply(values, `[[`, "special")), comment = comment)
}

# n rows of the long table's value columns: those given, the others NA
answer_part <- function(n, ...) {
  cols <- list(item = NA_character_, value = NA_character_, special = NA_character_, comment = NA_character_,
               span = NA_character_, field = NA_character_, slice = NA_integer_, offset = NA_real_,
               length = NA_real_, text = NA_character_,
               relation = NA_character_, from = NA_character_, to = NA_character_)
  given <- list(...)
  cols[names(given)] <- given
  tibble::as_tibble(lapply(cols, rep_len, length.out = n))
}

# Pages of a list that can be filtered by unit ids: at most 200 per request
paginate_units <- function(path, field, units, query, limit) {
  if (is.null(units)) return(paginate(path, field, query = query, limit = limit))
  units <- unique(as.character(units))
  rows <- list()
  for (chunk in split(units, ceiling(seq_along(units) / 200))) {
    left <- if (is.null(limit)) NULL else limit - length(rows)
    if (!is.null(left) && left <= 0) break
    rows <- c(rows, paginate(path, field, query = c(query, list(units = chunk)), limit = left))
  }
  rows[order(vapply(rows, function(r) r$id, numeric(1)))]
}

# A column from a list of scalars, with NULL as NA
chr_col <- function(x) vapply(x, function(v) if (is.null(v)) NA_character_ else as.character(v), character(1))
num_col <- function(x) vapply(x, function(v) if (is.null(v)) NA_real_ else as.numeric(v), numeric(1))
