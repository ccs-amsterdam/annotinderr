#' Download the answers
#'
#' Gets a study's answers: one row per answer (a coder's answer to one
#' question, on one unit or outside the unit loops). The answer itself is in
#' the list column `value`, as the server stores it; use [answer_values()],
#' [answer_spans()] and [answer_relations()] for tidy tables of it.
#'
#' All answers are downloaded, a page at a time. To get only the answers
#' given since an earlier download, pass `after = max(old$id)`: rows are
#' numbered in the order they were first written. A coder who changes an
#' answer updates its row (same `id`, later `updated`), so such a download
#' misses changed answers; to be sure you have the final answers, download
#' everything again.
#'
#' Needs a key with the scope `results:read`; for the text of spans also
#' `units:read`.
#'
#' @param study The study's id.
#' @param units Only the answers on these units (your unit ids). `NULL`: all,
#'   including answers outside unit loops.
#' @param after Only rows with an `id` above this.
#' @param limit At most this many rows. `NULL`: all.
#' @param retired Also answers a researcher reset, with when (`retiredAt`).
#' @return A tibble with a row per answer: `id`, `externalId` (your unit id;
#'   `NA` outside unit loops), `coder`, `sessionId`, `variable`, `value` (a
#'   list column), `skip` (the question wasn't asked: a condition hid it),
#'   `assigned` (set by the server, e.g. a random condition),
#'   `unitVersionId` (the unit as the coder saw it: see [unit_versions()]),
#'   `unitId`, `designVersionId`, `deviceId`, the browser's timing
#'   (`firstMs`, `totalMs`, `hiddenMs`, `edits`, `tries`), `servedAt`,
#'   `created` and `updated` (and `retiredAt`).
#' @examples
#' \dontrun{
#' a <- annotations(study$id)
#' answer_values(a)
#'
#' # Later: add what is new
#' a <- rbind(a, annotations(study$id, after = max(a$id)))
#' }
#' @export
annotations <- function(study, units = NULL, after = NULL, limit = NULL, retired = FALSE) {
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
#' [annotations()]). A version has the fields the design showed.
#'
#' Needs a key with the scope `units:read`.
#'
#' @inheritParams annotations
#' @return A tibble with a row per unit version: `id` (join it with the
#'   answers' `unitVersionId`), `unitId`, `externalId` (your unit id),
#'   `hash`, `created`, and a column per field shown (prefixed with `data_`
#'   if it has the name of one of the others).
#' @export
unit_versions <- function(study, units = NULL, after = NULL, limit = NULL) {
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

#' Tidy tables of the answers
#'
#' Turns the answers from [annotations()] into long tables, by kind of
#' question:
#'
#' * `answer_values()`: a row per value, for the questions that store values
#'   (nominal, ordinal, numeric, scale, text, ...): a scale has a row per
#'   `item`, a question with several answers (`multiple`) a row per answer.
#'   A question that wasn't asked (`skip`), or a confirm question, has one
#'   row without a value.
#' * `answer_spans()`: a row per span, for span questions: the text a coder
#'   marked and its code. A span that is in pieces has a row per piece
#'   (`slice`).
#' * `answer_relations()`: a row per relation, for relation questions: two
#'   spans (`from`, `to`, the spans' `span` ids) and its code.
#'
#' Each row has the answer's `id`, `externalId`, `coder`, `sessionId`,
#' `variable` and `unitVersionId`, to join with [unit_versions()].
#'
#' @param annotations Answers from [annotations()].
#' @return A tibble. In `answer_values()`, `value` is character, as a
#'   question's values may be text or numbers: use `as.numeric()` for
#'   numeric or ordinal questions. `special` is the kind of special answer
#'   (e.g. "don't know"), if it is one.
#' @examples
#' \dontrun{
#' a <- annotations(study$id)
#' values <- answer_values(a)
#' spans <- answer_spans(a)
#' }
#' @export
answer_values <- function(annotations) {
  rows <- lapply(seq_len(nrow(annotations)), function(i) {
    v <- annotations$value[[i]]
    if (!is.null(v$spans) || !is.null(v$relations)) return(NULL)
    values <- v$values %||% list()
    if (length(values) == 0) values <- list(list())
    tibble::tibble(
      answer_keys(annotations, i, length(values)),
      item = chr_col(lapply(values, `[[`, "item")),
      value = chr_col(lapply(values, `[[`, "value")),
      special = chr_col(lapply(values, `[[`, "special")),
      skip = isTRUE(v$skip),
      comment = v$comment %||% NA_character_
    )
  })
  bind_or_empty(rows, answer_keys(annotations, integer(), 0),
                item = character(), value = character(), special = character(),
                skip = logical(), comment = character())
}

#' @rdname answer_values
#' @export
answer_spans <- function(annotations) {
  rows <- lapply(seq_len(nrow(annotations)), function(i) {
    spans <- annotations$value[[i]]$spans
    lapply(spans, function(s) {
      slices <- s$slices
      tibble::tibble(
        answer_keys(annotations, i, length(slices)),
        span = s$id,
        field = s$field,
        value = s$value,
        slice = seq_along(slices),
        offset = num_col(lapply(slices, `[[`, "offset")),
        length = num_col(lapply(slices, `[[`, "length")),
        text = chr_col(lapply(slices, `[[`, "text")),
        comment = s$comment %||% NA_character_
      )
    })
  })
  bind_or_empty(unlist(rows, recursive = FALSE), answer_keys(annotations, integer(), 0),
                span = character(), field = character(), value = character(), slice = integer(),
                offset = numeric(), length = numeric(), text = character(), comment = character())
}

#' @rdname answer_values
#' @export
answer_relations <- function(annotations) {
  rows <- lapply(seq_len(nrow(annotations)), function(i) {
    relations <- annotations$value[[i]]$relations
    if (length(relations) == 0) return(NULL)
    tibble::tibble(
      answer_keys(annotations, i, length(relations)),
      relation = chr_col(lapply(relations, `[[`, "id")),
      from = chr_col(lapply(relations, `[[`, "fromId")),
      to = chr_col(lapply(relations, `[[`, "toId")),
      value = chr_col(lapply(relations, `[[`, "value")),
      comment = chr_col(lapply(relations, `[[`, "comment"))
    )
  })
  bind_or_empty(rows, answer_keys(annotations, integer(), 0),
                relation = character(), from = character(), to = character(),
                value = character(), comment = character())
}

## ---- internals -------------------------------------------------------------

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

# The columns that say which answer a row of a tidy table is from: row i, n times
answer_keys <- function(annotations, i, n) {
  keys <- c("id", "externalId", "coder", "sessionId", "variable", "unitVersionId")
  tibble::as_tibble(lapply(annotations[i, keys, drop = FALSE], rep, times = n))
}

bind_or_empty <- function(rows, keys, ...) {
  rows <- Filter(Negate(is.null), rows)
  if (length(rows) == 0) return(tibble::tibble(keys, ...))
  do.call(rbind, rows)
}

# A column from a list of scalars, with NULL as NA
chr_col <- function(x) vapply(x, function(v) if (is.null(v)) NA_character_ else as.character(v), character(1))
num_col <- function(x) vapply(x, function(v) if (is.null(v)) NA_real_ else as.numeric(v), numeric(1))
