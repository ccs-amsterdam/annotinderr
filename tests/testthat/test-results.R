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

test_that("annotations pages through all answers, one row each", {
  local_fake_login()
  httr2::local_mocked_responses(mock_pages(answers))
  a <- annotations(1)
  expect_equal(a$id, 1:6)
  expect_equal(a$externalId, c("u1", "u1", "u1", NA, "u1", "u1"))
  expect_equal(a$skip, c(FALSE, FALSE, TRUE, FALSE, FALSE, FALSE))
  expect_equal(a$firstMs[1], 1200)
  expect_true(all(is.na(a$tries)))
  expect_s3_class(a$created, "POSIXct")
  expect_false("retiredAt" %in% names(a))
})

test_that("after and limit give what is new, and no more than asked", {
  local_fake_login()
  log <- new.env()
  httr2::local_mocked_responses(mock_pages(answers, log = log))
  expect_equal(annotations(1, after = 4)$id, 5:6)
  expect_equal(log$queries[[1]]$after, "4")
  expect_equal(annotations(1, limit = 3)$id, 1:3)
})

test_that("a unit filter is sent in chunks of 200 ids, each repeated", {
  local_fake_login()
  log <- new.env()
  httr2::local_mocked_responses(function(req) {
    log$urls <- c(log$urls, req$url)
    json_response(list(annotations = list(), "next" = NULL))
  })
  a <- annotations(1, units = paste0("u", 1:250))
  expect_length(log$urls, 2)
  expect_equal(lengths(regmatches(log$urls, gregexpr("units=", log$urls))), c(200, 50))
  expect_equal(nrow(a), 0)
})

test_that("answer_values has a row per value; skipped and empty answers one without", {
  a <- annotinder:::annotations_from_rows(answers)
  v <- answer_values(a)
  expect_equal(v$id, c(1, 2, 2, 3, 4))
  expect_equal(v$item, c(NA, "parliament", "press", NA, NA))
  expect_equal(v$value, c("positive", "2", NA, NA, "42"))
  expect_equal(v$special, c(NA, NA, "dont_know", NA, NA))
  expect_equal(v$skip, c(FALSE, FALSE, FALSE, TRUE, FALSE))
  expect_equal(v$unitVersionId, c(100, 100, 100, 100, NA))
})

test_that("answer_spans has a row per slice, answer_relations per relation", {
  a <- annotinder:::annotations_from_rows(answers)
  s <- answer_spans(a)
  expect_equal(s$span, c("s1", "s1", "s2"))
  expect_equal(s$slice, c(1, 2, 1))
  expect_equal(s$text, c("Rutte", "said", "VVD"))
  expect_equal(s$comment, c(NA, NA, "?"))
  r <- answer_relations(a)
  expect_equal(r[c("relation", "from", "to", "value")],
               tibble::tibble(relation = "r1", from = "s1", to = "s2", value = "member_of"))
})

test_that("no answers give empty tables with their columns", {
  a <- annotinder:::annotations_from_rows(list())
  expect_equal(nrow(a), 0)
  expect_true(all(c("id", "variable", "value") %in% names(a)))
  expect_equal(names(answer_values(a))[7:9], c("item", "value", "special"))
  expect_equal(nrow(answer_spans(a)), 0)
  expect_equal(nrow(answer_relations(a)), 0)
})

test_that("unit_versions has the fields as columns, prefixed on a clash", {
  local_fake_login()
  versions <- list(
    list(id = 100, unitId = 10, externalId = "u1", hash = "h", created = "2026-12-01T10:00:00.000Z",
         data = list(text = "Rutte said", id = "own id")),
    list(id = 101, unitId = 11, externalId = "u2", hash = "i", created = "2026-12-01T10:00:00.000Z",
         data = list(text = "VVD"))
  )
  httr2::local_mocked_responses(mock_pages(versions, field = "versions"))
  u <- unit_versions(1)
  expect_equal(u$text, c("Rutte said", "VVD"))
  expect_equal(u$data_id, c("own id", NA))
  expect_equal(u$id, c(100, 101))
})
