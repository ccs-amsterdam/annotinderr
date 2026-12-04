coders_page <- function(details) {
  coder <- function(id, pseudonym, name) {
    c(list(coder = id, kind = "expert", pseudonym = pseudonym, created = "2026-01-01T00:00:00.000Z", assigned = 2),
      if (details) list(name = name, email = NULL))
  }
  list(coders = list(coder("c1", "quick brown bear", "anna"), coder("c2", "quiet jade bear", "bob")),
       unassigned = list(live = 0, draft = 0))
}

mock_coders <- function(allow_details) {
  function(req) {
    details <- identical(httr2::url_parse(req$url)$query$details, "true")
    if (details && !allow_details) {
      return(json_response(list(error = "Insufficient scope", code = "insufficient_scope"), status = 403))
    }
    json_response(coders_page(details))
  }
}

test_that("list_coders gives names when the key may see them", {
  local_fake_login()
  httr2::local_mocked_responses(mock_coders(TRUE))
  coders <- list_coders(1)
  expect_equal(coders$name, c("anna", "bob"))
  expect_equal(coders$pseudonym, c("quick brown bear", "quiet jade bear"))
})

test_that("list_coders falls back to pseudonyms, telling so once", {
  local_fake_login()
  rm(list = ls(annotinderr:::the), envir = annotinderr:::the)
  httr2::local_mocked_responses(mock_coders(FALSE))
  expect_message(coders <- list_coders(1), "pseudonym")
  expect_false("name" %in% names(coders))
  expect_no_message(list_coders(1))
  expect_error(list_coders(1, details = TRUE), class = "annotinder_error_insufficient_scope")
})
