test_that("error responses become classed conditions", {
  local_fake_login()
  httr2::local_mocked_responses(function(req) {
    json_response(list(error = "Not allowed with an API key", code = "not_with_api_key"), status = 403)
  })
  err <- expect_error(me(), class = "annotinder_error_not_with_api_key")
  expect_s3_class(err, "annotinder_http_403")
  expect_s3_class(err, "annotinder_error")
  expect_equal(err$status, 403)
  expect_equal(err$code, "not_with_api_key")
  expect_match(conditionMessage(err), "Not allowed with an API key")
})

test_that("validation issues are listed in the message", {
  local_fake_login()
  httr2::local_mocked_responses(function(req) {
    json_response(list(error = "Invalid request body", issues = list(list(path = "name", message = "Too short"))), status = 400)
  })
  err <- expect_error(create_study(""), class = "annotinder_http_400")
  expect_null(err$code)
  expect_equal(err$issues[[1]]$path, "name")
  expect_match(conditionMessage(err), "name: Too short")
})

test_that("errors without a JSON body still give a condition", {
  local_fake_login()
  httr2::local_mocked_responses(function(req) httr2::response(status_code = 502))
  expect_error(me(), class = "annotinder_http_502")
})

test_that("a missing login gives a clear error", {
  withr::local_envvar(ANNOTINDER_SERVER = NA, ANNOTINDER_KEY = NA)
  expect_error(me(), class = "annotinder_no_login")
})

test_that("requests carry the key and go to /api", {
  local_fake_login()
  httr2::local_mocked_responses(function(req) {
    expect_equal(req$url, "http://annotinder.test/api/study/7")
    expect_equal(httr2::req_get_headers(req, "reveal")$Authorization, "Bearer atk_test")
    json_response(list(id = 7))
  })
  expect_equal(get_study(7)$id, 7)
})

test_that("requests are retried (httr2 retries 429 and 503, honouring Retry-After)", {
  # mocked responses skip httr2's retry loop, so only the policy is checked here
  local_fake_login()
  req <- annotinderr:::at_request("me")
  expect_equal(req$policies$retry_max_tries, 4)
})
