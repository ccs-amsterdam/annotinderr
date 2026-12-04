#' Log in to an AnnoTinder server
#'
#' Sets the server and an API key for all other functions, in the
#' environment variables `ANNOTINDER_SERVER` and `ANNOTINDER_KEY`, and checks
#' the key by asking the server whose it is. The key is, in this order:
#'
#' 1. `key`, if given;
#' 2. `ANNOTINDER_KEY`, if it is set and `ANNOTINDER_SERVER` is this server
#'    (e.g. from `.Renviron`, for scripts and CI);
#' 3. a key saved by an earlier login to this server, while it works;
#' 4. else a new key, through your browser: you log in to AnnoTinder and
#'    allow this R package (with the scopes it asks for, the studies it may
#'    use, and for 30 or 90 days). The key is saved for later logins, in
#'    your R configuration folder (see [tools::R_user_dir()]), readable only
#'    by you. It shows in your key list in AnnoTinder, where you can revoke
#'    it.
#'
#' You can also make a key by hand in the AnnoTinder web interface (your
#' account page) and give it as `key`.
#'
#' @param server The server's URL, e.g. `"https://annotinder.example.org"`
#'   (without `/api`).
#' @param key An API key (`atk_...`). `NULL`: from the environment, saved,
#'   or new through the browser (see above).
#' @param scopes The scopes to ask for when logging in through the browser.
#'   You can untick some on the consent page; `studies:create` you have to
#'   tick yourself.
#' @param refresh Log in through the browser even if there is a saved key
#'   (e.g. for other scopes).
#'
#' @return The account the key belongs to (a list, see [me()]), invisibly.
#' @seealso [annotinder_logout()] to forget the saved key.
#' @export
annotinder_login <- function(server, key = NULL,
                             scopes = c("studies:read", "studies:create", "studies:write",
                                        "studies:deploy", "units:read", "results:read"),
                             refresh = FALSE) {
  server <- normalize_server(server)
  if (!is.null(key)) return(use_key(server, trimws(key), "the given key"))

  env_key <- Sys.getenv("ANNOTINDER_KEY")
  if (!refresh && env_key != "" && identical(normalize_server(Sys.getenv("ANNOTINDER_SERVER")), server)) {
    return(use_key(server, env_key, "{.envvar ANNOTINDER_KEY}"))
  }

  saved <- if (refresh) NULL else cached_key(server)
  if (!is.null(saved)) {
    account <- tryCatch(
      use_key(server, saved$key, "the saved key"),
      annotinder_http_401 = function(e) NULL,
      annotinder_error_key_inactive = function(e) NULL
    )
    if (!is.null(account)) return(account)
    at_inform("The saved key for {.url {server}} no longer works; logging in again.")
  }

  if (!rlang::is_interactive()) {
    cli::cli_abort(c(
      "No API key for {.url {server}}, and not in an interactive session to log in through the browser.",
      i = "Give {.arg key}, or set {.envvar ANNOTINDER_SERVER} and {.envvar ANNOTINDER_KEY}."
    ), class = "annotinder_no_login")
  }
  token <- oauth_login(server, scopes)
  cache_key(server, token$access_token, token$expires_at)
  use_key(server, token$access_token, "a new key", expires = token$expires_at)
}

#' Forget the saved key
#'
#' Removes the key that [annotinder_login()] saved for a server, and logs
#' out of it in this session. The key itself keeps working until it expires:
#' to stop it at once, revoke it in your key list in AnnoTinder.
#'
#' @param server The server's URL. `NULL`: the server you are logged in to.
#' @return Whether a saved key was removed, invisibly.
#' @export
annotinder_logout <- function(server = NULL) {
  server <- normalize_server(server %||% Sys.getenv("ANNOTINDER_SERVER"))
  if (server == "") cli::cli_abort("Not logged in: give {.arg server}.")
  keys <- read_key_cache()
  removed <- !is.null(keys[[server]])
  keys[[server]] <- NULL
  write_key_cache(keys)
  if (identical(normalize_server(Sys.getenv("ANNOTINDER_SERVER")), server)) {
    Sys.unsetenv(c("ANNOTINDER_SERVER", "ANNOTINDER_KEY"))
  }
  at_inform(if (removed) "Logged out of {.url {server}}; forgot its saved key." else "Logged out of {.url {server}}.")
  invisible(removed)
}

## ---- internals -------------------------------------------------------------

normalize_server <- function(server) sub("/api$", "", sub("/+$", "", server))

# Set the key for this session and check it
use_key <- function(server, key, what, expires = NULL) {
  Sys.setenv(ANNOTINDER_SERVER = server, ANNOTINDER_KEY = key)
  account <- tryCatch(me(), error = function(e) {
    Sys.unsetenv("ANNOTINDER_KEY")
    stop(e)
  })
  until <- if (!is.null(expires)) paste0(", until ", format(as.POSIXct(expires, origin = "1970-01-01"), "%Y-%m-%d"))
  at_inform(paste0("Logged in to {.url {server}} as {.strong {account$email}} with ", what, "{until}."))
  invisible(account)
}

# A new key through the browser: OAuth 2.1 with PKCE, this R session a
# public client registered on the fly (RFC 7591), the researcher API the
# resource (RFC 8707). The key is the access token; there are no refresh
# tokens. See the server's docs/api/mcp.md.
oauth_login <- function(server, scopes, redirect_uri = "http://localhost:1410/") {
  resp <- httr2::request(server) |>
    httr2::req_url_path("/.well-known/oauth-authorization-server") |>
    httr2::req_error(is_error = function(resp) FALSE) |>
    httr2::req_perform()
  if (httr2::resp_is_error(resp) || !grepl("json", httr2::resp_content_type(resp) %||% "")) {
    cli::cli_abort(c(
      "{.url {server}} doesn't offer logging in through the browser (OAuth).",
      i = "Please check that this is the correct URL of an AnnoTinder server.",
      i = "If it is, the server may be a version without OAuth, or its proxy may not pass {.path /.well-known/} to AnnoTinder.",
      i = "Make an API key in AnnoTinder (your account page) and give it as {.arg key}."
    ), class = "annotinder_no_oauth")
  }
  meta <- httr2::resp_body_json(resp)
  reg <- httr2::request(meta$registration_endpoint) |>
    httr2::req_body_json(list(
      client_name = "AnnoTinder R package",
      client_uri = "https://github.com/ccs-amsterdam/annotinder-r",
      redirect_uris = list(redirect_uri),
      token_endpoint_auth_method = "none",
      grant_types = list("authorization_code"),
      response_types = list("code")
    )) |>
    httr2::req_perform() |>
    httr2::resp_body_json()
  client <- httr2::oauth_client(id = reg$client_id, token_url = meta$token_endpoint, name = "annotinder")
  resource <- paste0(server, "/api")
  at_inform("Log in to AnnoTinder in your browser, and allow this R package there.")
  httr2::oauth_flow_auth_code(
    client,
    auth_url = meta$authorization_endpoint,
    scope = paste(scopes, collapse = " "),
    pkce = TRUE,
    redirect_uri = redirect_uri,
    auth_params = list(resource = resource),
    token_params = list(resource = resource)
  )
}

# Saved keys: one JSON file, by server, readable only by the user
key_cache_path <- function() file.path(tools::R_user_dir("annotinder", "config"), "keys.json")

read_key_cache <- function() {
  path <- key_cache_path()
  if (!file.exists(path)) return(list())
  tryCatch(jsonlite::read_json(path), error = function(e) list())
}

write_key_cache <- function(keys) {
  path <- key_cache_path()
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE, mode = "0700")
  old <- Sys.umask("077")
  on.exit(Sys.umask(old))
  jsonlite::write_json(if (length(keys)) keys else structure(list(), names = character()), path,
                       auto_unbox = TRUE, digits = NA)
  Sys.chmod(path, "0600")
}

cache_key <- function(server, key, expires = NULL) {
  keys <- read_key_cache()
  keys[[server]] <- c(list(key = key), if (!is.null(expires)) list(expires = expires))
  write_key_cache(keys)
}

# The saved key for a server, unless it has expired
cached_key <- function(server) {
  saved <- read_key_cache()[[server]]
  if (is.null(saved$key)) return(NULL)
  if (is.numeric(saved$expires) && saved$expires < unclass(Sys.time()) + 60) return(NULL)
  saved
}
