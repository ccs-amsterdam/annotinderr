row <- function(id, variable, value, unit = "u1", coder = "c1", ...) {
  list(
    id = id, unitId = if (is.null(unit)) NULL else 10, externalId = unit, sessionId = 5, coder = coder,
    variable = variable, value = value, designVersionId = 1,
    unitVersionId = if (is.null(unit)) NULL else 100, deviceId = 7, assigned = FALSE,
    timing = list(firstMs = 1200, totalMs = 3000, hiddenMs = 0, edits = 1),
    servedAt = NULL, created = "2026-12-01T10:00:00.000Z", updated = "2026-12-01T10:00:05.000Z", ...
  )
}

answers <- list(
  row(1, "sentiment", list(done = TRUE, skip = FALSE, values = list(list(value = "positive")))),
  row(2, "trust", list(done = TRUE, skip = FALSE, values = list(
    list(item = "parliament", value = 2), list(item = "press", special = "dont_know")
  ))),
  row(3, "relevant", list(done = FALSE, skip = TRUE)),
  row(4, "age", list(done = TRUE, skip = FALSE, values = list(list(value = 42))), unit = NULL),
  row(5, "actors", list(done = TRUE, skip = FALSE, spans = list(
    list(id = "s1", field = "text", value = "politician",
         slices = list(list(offset = 0, length = 5, text = "Rutte"), list(offset = 10, length = 4, text = "said"))),
    list(id = "s2", field = "text", value = "party", slices = list(list(offset = 20, length = 3, text = "VVD")), comment = "?")
  ))),
  row(6, "links", list(done = TRUE, skip = FALSE, relations = list(
    list(id = "r1", fromId = "s1", toId = "s2", value = "member_of")
  )))
)

# A fake server that pages `rows` by id, `size` at a time
mock_pages <- function(rows, field = "annotations", size = 2, log = new.env()) {
  function(req) {
    q <- httr2::url_parse(req$url)$query
    log$queries <- c(log$queries, list(q))
    after <- as.numeric(q$after %||% 0)
    limit <- min(as.numeric(q$limit), size)
    ids <- vapply(rows, `[[`, numeric(1), "id")
    page <- rows[ids > after][seq_len(min(limit, sum(ids > after)))]
    last <- if (length(page)) page[[length(page)]]$id else after
    more <- any(ids > last)
    json_response(stats::setNames(list(page, if (more) last else NULL), c(field, "next")))
  }
}

test_that("download_annotations_raw pages through all answers, one row each", {
  local_fake_login()
  httr2::local_mocked_responses(mock_pages(answers))
  a <- download_annotations_raw(1)
  expect_equal(a$id, 1:6)
  expect_equal(a$externalId, c("u1", "u1", "u1", NA, "u1", "u1"))
  expect_equal(a$skip, c(FALSE, FALSE, TRUE, FALSE, FALSE, FALSE))
  expect_type(a$value, "list")
  expect_equal(a$firstMs[1], 1200)
  expect_true(all(is.na(a$tries)))
  expect_s3_class(a$created, "POSIXct")
  expect_false("retiredAt" %in% names(a))
})

test_that("after and limit give what is new, and no more than asked", {
  local_fake_login()
  log <- new.env()
  httr2::local_mocked_responses(mock_pages(answers, log = log))
  expect_equal(download_annotations_raw(1, after = 4)$id, 5:6)
  expect_equal(log$queries[[1]]$after, "4")
  expect_equal(download_annotations_raw(1, limit = 3)$id, 1:3)
})

test_that("a unit filter is sent in chunks of 200 ids, each repeated", {
  local_fake_login()
  log <- new.env()
  httr2::local_mocked_responses(function(req) {
    log$urls <- c(log$urls, req$url)
    json_response(list(annotations = list(), "next" = NULL))
  })
  a <- download_annotations(1, units = paste0("u", 1:250))
  expect_length(log$urls, 2)
  expect_equal(lengths(regmatches(log$urls, gregexpr("units=", log$urls))), c(200, 50))
  expect_equal(nrow(a), 0)
})

test_that("download_annotations has a row per value, per scale item, per span slice and per relation", {
  local_fake_login()
  httr2::local_mocked_responses(mock_pages(answers))
  a <- download_annotations(1)
  expect_equal(a$id, c(1, 2, 2, 3, 4, 5, 5, 5, 6))
  expect_equal(names(a)[1:9], c("id", "externalId", "coder", "sessionId", "variable",
                                "item", "value", "special", "comment"))
  expect_equal(a$item, c(NA, "parliament", "press", NA, NA, NA, NA, NA, NA))
  expect_equal(a$value, c("positive", "2", NA, NA, "42", "politician", "politician", "party", "member_of"))
  expect_equal(a$special, c(NA, NA, "dont_know", NA, NA, NA, NA, NA, NA))
  expect_equal(a$skip, c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE))
  expect_equal(a$unitVersionId, c(100, 100, 100, 100, NA, 100, 100, 100, 100))
  expect_equal(a$span, c(NA, NA, NA, NA, NA, "s1", "s1", "s2", NA))
  expect_equal(a$slice, c(NA, NA, NA, NA, NA, 1, 2, 1, NA))
  expect_equal(a$text, c(NA, NA, NA, NA, NA, "Rutte", "said", "VVD", NA))
  expect_equal(a$comment, c(NA, NA, NA, NA, NA, NA, NA, "?", NA))
  expect_equal(a[9, c("relation", "from", "to")], tibble::tibble(relation = "r1", from = "s1", to = "s2"))
  expect_equal(a$firstMs[2:3], c(1200, 1200))
  expect_type(a$value, "character")
})

test_that("span and relation columns are only there if a study has such answers", {
  a <- annotinderr:::long_annotations(annotinderr:::annotations_from_rows(answers[1:4]))
  expect_false(any(c("span", "text", "relation", "from") %in% names(a)))
  expect_equal(nrow(a), 5)
  a <- annotinderr:::long_annotations(annotinderr:::annotations_from_rows(answers[1:5]))
  expect_true("text" %in% names(a))
  expect_false("relation" %in% names(a))
})

test_that("an answer without values, spans or relations keeps one row", {
  empty <- list(row(1, "actors", list(done = TRUE, skip = FALSE, spans = list(), comment = "none here")))
  a <- annotinderr:::long_annotations(annotinderr:::annotations_from_rows(empty))
  expect_equal(nrow(a), 1)
  expect_equal(a$comment, "none here")
  expect_true(is.na(a$value))
})

test_that("no answers give an empty table with its columns", {
  local_fake_login()
  httr2::local_mocked_responses(mock_pages(list()))
  a <- download_annotations(1)
  expect_equal(nrow(a), 0)
  expect_equal(names(a)[5:9], c("variable", "item", "value", "special", "comment"))
  expect_true("created" %in% names(a))
  expect_equal(nrow(download_annotations_raw(1)), 0)
})

test_that("download_unit_versions has the fields as columns, prefixed on a clash", {
  local_fake_login()
  versions <- list(
    list(id = 100, unitId = 10, externalId = "u1", hash = "h", created = "2026-12-01T10:00:00.000Z",
         data = list(text = "Rutte said", id = "own id")),
    list(id = 101, unitId = 11, externalId = "u2", hash = "i", created = "2026-12-01T10:00:00.000Z",
         data = list(text = "VVD"))
  )
  httr2::local_mocked_responses(mock_pages(versions, field = "versions"))
  u <- download_unit_versions(1)
  expect_equal(u$text, c("Rutte said", "VVD"))
  expect_equal(u$data_id, c("own id", NA))
  expect_equal(u$id, c(100, 101))
})
