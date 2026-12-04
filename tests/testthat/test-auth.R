# A server whose /me knows the keys in `good`
mock_me <- function(good, log = new.env()) {
  function(req) {
    key <- sub("^Bearer ", "", httr2::req_get_headers(req, "reveal")$Authorization)
    log$keys <- c(log$keys, key)
    if (key %in% good) return(json_response(list(email = "r@uni.nl", role = "researcher")))
    json_response(list(error = "Invalid API key"), status = 401)
  }
}

local_login_state <- function(env = parent.frame()) {
  withr::local_envvar(
    R_USER_CONFIG_DIR = withr::local_tempdir(.local_envir = env),
    ANNOTINDER_SERVER = NA, ANNOTINDER_KEY = NA,
    .local_envir = env
  )
}

server <- "http://annotinder.test"

test_that("saved keys are kept per server, readable only by the user, until they expire", {
  local_login_state()
  annotinderr:::cache_key(server, "atk_a", unclass(Sys.time()) + 3600)
  annotinderr:::cache_key("http://other.test", "atk_b", unclass(Sys.time()) - 10)
  expect_equal(annotinderr:::cached_key(server)$key, "atk_a")
  expect_null(annotinderr:::cached_key("http://other.test"))
  expect_null(annotinderr:::cached_key("http://none.test"))
  if (.Platform$OS.type == "unix") {
    expect_equal(format(file.mode(annotinderr:::key_cache_path())), "600")
  }
})

test_that("a given key comes first, then the environment's, then a saved one", {
  local_login_state()
  httr2::local_mocked_responses(mock_me(c("atk_given", "atk_env", "atk_saved")))
  local_mocked_bindings(oauth_login = function(...) stop("no browser in tests"))
  annotinderr:::cache_key(server, "atk_saved")

  expect_message(annotinder_login(server, key = "atk_given"), "the given key")
  expect_equal(Sys.getenv("ANNOTINDER_KEY"), "atk_given")

  Sys.setenv(ANNOTINDER_KEY = "atk_env")
  expect_message(annotinder_login(paste0(server, "/api/")), "ANNOTINDER_KEY")

  Sys.unsetenv("ANNOTINDER_KEY")
  expect_message(annotinder_login(server), "the saved key")
  expect_equal(Sys.getenv("ANNOTINDER_KEY"), "atk_saved")
})

test_that("without a working key, it logs in through the browser and saves the key", {
  local_login_state()
  withr::local_options(rlang_interactive = TRUE)
  httr2::local_mocked_responses(mock_me("atk_new"))
  local_mocked_bindings(oauth_login = function(server, scopes) {
    expect_equal(server, "http://annotinder.test")
    list(access_token = "atk_new", expires_at = unclass(Sys.time()) + 30 * 86400)
  })
  annotinderr:::cache_key(server, "atk_revoked")
  msgs <- capture_messages(annotinder_login(server))
  expect_match(paste(msgs, collapse = ""), "no longer works")
  expect_match(paste(msgs, collapse = ""), "a new key, until")
  expect_equal(annotinderr:::cached_key(server)$key, "atk_new")

  # Later calls with only the server set use the saved key
  Sys.unsetenv("ANNOTINDER_KEY")
  expect_equal(annotinderr:::at_credentials()$key, "atk_new")

  expect_message(annotinder_logout(), "forgot its saved key")
  expect_null(annotinderr:::cached_key(server))
  expect_equal(Sys.getenv("ANNOTINDER_SERVER"), "")
})

test_that("not interactive and no key: a clear error, no browser", {
  local_login_state()
  withr::local_options(rlang_interactive = FALSE)
  local_mocked_bindings(oauth_login = function(...) stop("no browser in tests"))
  expect_error(annotinder_login(server), class = "annotinder_no_login")
})

test_that("a given key that doesn't work is an error, and not kept", {
  local_login_state()
  httr2::local_mocked_responses(mock_me(character()))
  expect_error(suppressMessages(annotinder_login(server, key = "atk_wrong")), class = "annotinder_http_401")
  expect_equal(Sys.getenv("ANNOTINDER_KEY"), "")
})
