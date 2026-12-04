# Fake credentials for tests that mock the server
local_fake_login <- function(env = parent.frame()) {
  withr::local_envvar(
    ANNOTINDER_SERVER = "http://annotinder.test",
    ANNOTINDER_KEY = "atk_test",
    .local_envir = env
  )
}

json_response <- function(body, status = 200, headers = list()) {
  httr2::response(
    status_code = status,
    headers = c(list("Content-Type" = "application/json"), headers),
    body = charToRaw(jsonlite::toJSON(body, auto_unbox = TRUE, null = "null"))
  )
}
