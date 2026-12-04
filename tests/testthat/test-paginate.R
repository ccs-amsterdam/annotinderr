test_that("paginate follows next until it is absent", {
  local_fake_login()
  seen <- list()
  pages <- list(
    list(studies = list(list(id = 1), list(id = 2)), `next` = 2),
    list(studies = list(list(id = 3)))
  )
  httr2::local_mocked_responses(function(req) {
    seen[[length(seen) + 1]] <<- httr2::url_parse(req$url)$query
    json_response(pages[[length(seen)]])
  })
  items <- annotinderr:::paginate("study", "studies")
  expect_equal(vapply(items, `[[`, numeric(1), "id"), c(1, 2, 3))
  expect_length(seen, 2)
  expect_null(seen[[1]]$after)
  expect_equal(seen[[2]]$after, "2")
})

test_that("paginate stops at limit and asks for no more than needed", {
  local_fake_login()
  limits <- c()
  httr2::local_mocked_responses(function(req) {
    q <- httr2::url_parse(req$url)$query
    limits <<- c(limits, as.numeric(q$limit))
    n <- as.numeric(q$limit)
    start <- if (is.null(q$after)) 0 else as.numeric(q$after)
    json_response(list(studies = lapply(start + seq_len(n), function(i) list(id = i)), `next` = start + n))
  })
  items <- annotinderr:::paginate("study", "studies", limit = 5, page_size = 2)
  expect_length(items, 5)
  expect_equal(limits, c(2, 2, 1))
})

test_that("list_studies returns a tibble with parsed dates", {
  local_fake_login()
  httr2::local_mocked_responses(function(req) {
    json_response(list(studies = list(
      list(id = 1, publicId = "abcdefabcdef", name = "a", archived = FALSE, coderKind = NULL,
           created = "2026-01-02T03:04:05.000Z", reopenMinutes = 1440, redirectUrls = setNames(list(), character())),
      list(id = 2, publicId = "bcdefabcdefa", name = "b", archived = TRUE, coderKind = "crowd",
           created = "2026-02-02T03:04:05.000Z", reopenMinutes = NULL, redirectUrls = list(panel = "https://x"))
    )))
  })
  s <- list_studies()
  expect_s3_class(s, "tbl_df")
  expect_equal(s$name, c("a", "b"))
  expect_equal(s$coderKind, c(NA, "crowd"))
  expect_s3_class(s$created, "POSIXct")
  expect_equal(format(s$created[1], tz = "UTC"), "2026-01-02 03:04:05")
  expect_type(s$redirectUrls, "list")
})

test_that("list_studies on an empty list gives an empty tibble", {
  local_fake_login()
  httr2::local_mocked_responses(function(req) json_response(list(studies = list())))
  expect_equal(nrow(list_studies()), 0)
})
