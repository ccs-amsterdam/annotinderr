#' Log in to an AnnoTinder server
#'
#' Stores the server URL and a personal API key (`atk_...`) in the
#' environment variables `ANNOTINDER_SERVER` and `ANNOTINDER_KEY`, which all
#' other functions use, and checks them by asking the server who the key
#' belongs to. To log in without calling this function (e.g. in scripts or
#' CI), set those variables in `.Renviron`.
#'
#' Make an API key in the AnnoTinder web interface (your account page), or on
#' a server without login with the server's `keys` command.
#'
#' @param server The server's URL, e.g. `"https://annotinder.example.org"`
#'   (without `/api`).
#' @param key The API key. If `NULL`, it is asked for interactively.
#'
#' @return The account the key belongs to (a list, see [me()]), invisibly.
#' @export
annotinder_login <- function(server, key = NULL) {
  server <- sub("/+$", "", server)
  server <- sub("/api$", "", server)
  if (is.null(key)) {
    if (!interactive()) {
      cli::cli_abort("No {.arg key} given, and not in an interactive session to ask for it.")
    }
    key <- readline("AnnoTinder API key: ")
  }
  key <- trimws(key)
  Sys.setenv(ANNOTINDER_SERVER = server, ANNOTINDER_KEY = key)
  account <- me()
  at_inform("Logged in to {.url {server}} as {.strong {account$email}} ({account$role}).")
  invisible(account)
}

#' The account the API key belongs to
#'
#' @return A list with (among others) `email`, `name`, `role`, `limits` and
#'   `usage`. Note that a key always acts as a researcher at most, so `role`
#'   is `"researcher"` for an admin's key.
#' @export
me <- function() {
  at_perform(at_request("me"))
}

## ---- internals -------------------------------------------------------------

#' Tell the user what happened, after the AnnoTinder icon (in its colour)
#'
#' `message` is a cli format string, interpolated in the caller's environment.
#' @noRd
at_inform <- function(message, .envir = parent.frame()) {
  icon <- if (cli::is_utf8_output()) "\u2263" else "="
  icon <- cli::make_ansi_style("#c1905c")(icon)
  message[1] <- paste(icon, message[1])
  cli::cli_inform(message, .envir = .envir)
}

at_credentials <- function() {
  server <- Sys.getenv("ANNOTINDER_SERVER")
  key <- Sys.getenv("ANNOTINDER_KEY")
  if (server == "" || key == "") {
    cli::cli_abort(c(
      "Not logged in to an AnnoTinder server.",
      i = "Call {.fn annotinder_login} first, or set {.envvar ANNOTINDER_SERVER} and {.envvar ANNOTINDER_KEY}."
    ), class = "annotinder_no_login")
  }
  list(server = server, key = key)
}

#' Build a request to the researcher API
#'
#' @param path The path relative to `/api`, as one string (`"study/1/units"`)
#'   or pieces (`c("study", 1, "units")`).
#' @param query A named list of query parameters; `NULL`s are dropped.
#' @param body A body to send as JSON, or `NULL` for none.
#' @param method The HTTP method; by default GET, or POST with a body.
#' @noRd
at_request <- function(path, query = list(), body = NULL, method = NULL) {
  cred <- at_credentials()
  req <- httr2::request(cred$server)
  req <- httr2::req_url_path_append(req, "api", as.character(path))
  query <- Filter(Negate(is.null), query)
  if (length(query)) req <- httr2::req_url_query(req, !!!query)
  req <- httr2::req_auth_bearer_token(req, cred$key)
  req <- httr2::req_user_agent(req, paste0("annotinder-r/", utils::packageVersion("annotinder")))
  req <- httr2::req_headers(req, Accept = "application/json")
  if (!is.null(body)) req <- httr2::req_body_json(req, body, auto_unbox = TRUE, null = "null", na = "null", digits = NA)
  if (!is.null(method)) req <- httr2::req_method(req, method)
  # 429 (with Retry-After, which httr2 honours) and 503 are retried
  req <- httr2::req_retry(req, max_tries = 4)
  # Errors are turned into conditions by at_perform, not by httr2
  httr2::req_error(req, is_error = function(resp) FALSE)
}

#' Perform a request and return its parsed JSON body (or NULL if empty)
#' @noRd
at_perform <- function(req) {
  resp <- httr2::req_perform(req)
  if (httr2::resp_is_error(resp)) at_abort(resp)
  if (!httr2::resp_has_body(resp)) return(invisible(NULL))
  httr2::resp_body_json(resp, simplifyVector = FALSE)
}

#' Turn an error response into an R condition
#'
#' The server answers errors as `{error, code?, issues?, requestId?}`. The
#' condition has classes `annotinder_error_<code>` (if there is a code),
#' `annotinder_http_<status>` and `annotinder_error`, and keeps `status`,
#' `code`, `issues` and `request_id` as fields.
#' @noRd
at_abort <- function(resp, call = rlang::caller_env()) {
  status <- httr2::resp_status(resp)
  body <- tryCatch(httr2::resp_body_json(resp, simplifyVector = FALSE), error = function(e) NULL)
  if (!is.list(body)) body <- list()
  message <- body$error %||% httr2::resp_status_desc(resp) %||% "Request failed"
  code <- body$code
  issues <- body$issues
  details <- c()
  for (issue in issues) {
    where <- if (is.null(issue$path) || identical(issue$path, "")) "(body)" else issue$path
    details <- c(details, "*" = paste0(where, ": ", issue$message))
  }
  if (!is.null(body$requestId)) details <- c(details, i = paste0("Request id: ", body$requestId))
  if (status == 401) details <- c(details, i = "Check your API key, or log in again with {.fn annotinder_login}.")
  header <- paste0("AnnoTinder: ", message, " (HTTP ", status, if (!is.null(code)) paste0(", ", code), ")")
  rlang::abort(
    c(header, details),
    class = c(if (!is.null(code)) paste0("annotinder_error_", code), paste0("annotinder_http_", status), "annotinder_error"),
    status = status,
    code = code,
    issues = issues,
    request_id = body$requestId,
    call = call,
    use_cli_format = FALSE
  )
}

#' Read all pages of a list
#'
#' Lists are `{<field>: [...], next?}`; the next page is asked for with
#' `after = next` until a response has no `next`.
#'
#' @param path The list's path.
#' @param field The name of the field holding the items.
#' @param query Other query parameters.
#' @param limit The most items to return in total; `NULL` for all.
#' @param page_size The most items per request (the server's maximum: 10,000).
#' @return A list of items.
#' @noRd
paginate <- function(path, field, query = list(), limit = NULL, page_size = 10000) {
  items <- list()
  after <- query$after
  repeat {
    size <- page_size
    if (!is.null(limit)) size <- min(size, limit - length(items))
    if (size <= 0) break
    q <- utils::modifyList(query, list(limit = size, after = after))
    page <- at_perform(at_request(path, query = q))
    items <- c(items, page[[field]])
    after <- page[["next"]]
    if (is.null(after) || length(page[[field]]) == 0) break
  }
  items
}

#' Turn a list of records (from JSON) into a tibble
#'
#' Fields that are a single value in every record become plain columns
#' (`NULL` becomes `NA`); other fields become list columns.
#' @noRd
records_to_tibble <- function(records, dates = character()) {
  if (length(records) == 0) return(tibble::tibble())
  fields <- unique(unlist(lapply(records, names)))
  cols <- lapply(stats::setNames(fields, fields), function(f) {
    values <- lapply(records, function(r) r[[f]])
    scalar <- vapply(values, function(v) is.null(v) || (is.atomic(v) && length(v) == 1), logical(1))
    if (all(scalar)) {
      values <- lapply(values, function(v) if (is.null(v)) NA else v)
      col <- unlist(values)
      if (f %in% dates) col <- parse_datetime(col)
      col
    } else {
      values
    }
  })
  tibble::as_tibble(cols)
}

parse_datetime <- function(x) {
  as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")
}
