#' Upload a design version
#'
#' Uploads a design as a new version of the study's design. It is a draft
#' until it is deployed ([deploy()]); a draft may have issues (the response
#' says if it is `valid`), but only a valid design can be deployed.
#'
#' @param study The study's id.
#' @param design A design made with [design()], or a list in the API's JSON
#'   format.
#' @param note What changed in this version.
#' @return The design version (a list with its `id` and `valid`), invisibly.
#' @export
upload_design <- function(study, design, note = NULL) {
  body <- as_design_body(design)
  if (!is.null(note)) body$note <- note
  version <- at_perform(at_request(c("study", study, "design"), body = body))
  if (isTRUE(version$valid)) {
    at_inform("Saved design version {version$id} of study {study}.")
  } else {
    at_inform("Saved design version {version$id} of study {study}, as a draft with issues: it can't be deployed yet.")
  }
  invisible(version)
}

#' List a study's design versions
#'
#' @param study The study's id.
#' @return A tibble with a row per version, oldest first: `id`, `note`,
#'   `created`, `immutable` (deployed once, so no longer editable) and
#'   `valid`.
#' @export
list_designs <- function(study) {
  records_to_tibble(paginate(c("study", study, "design"), "versions"), dates = c("created", "updated"))
}

#' Get a design version
#'
#' @param study The study's id.
#' @param version The design version's id.
#' @return The design version, as a list.
#' @export
get_design <- function(study, version) {
  at_perform(at_request(c("study", study, "design", version)))
}

#' Deploy a study
#'
#' Makes a design version (by default the latest) what coders get, with the
#' draft units and sets. Deploying makes the coders' links ([list_links()]).
#'
#' A deploy is checked first, without deploying anything: the check says
#' what the deploy would do, and finds errors (which keep it from being
#' deployed) and warnings (things to know first, e.g. units no coder gets,
#' or finished codings that reopen because a loop gained questions).
#'
#' Deploying a paused study resumes it.
#'
#' @param study The study's id.
#' @param version The design version's id. `NULL`: the latest.
#' @param units Deploy the draft units and sets too (the first deploy always
#'   does).
#' @param mode What to do after the check:
#'   * `"yes"` (default): deploy if the check found no warnings; else stop
#'     with the warnings, deploying nothing;
#'   * `"check"`: only show what the check found;
#'   * `"force"`: deploy despite warnings (errors still keep it from being
#'     deployed). This also confirms deploying a design that makes many
#'     links.
#' @return The deployment as a list (for `"check"`: what the check found),
#'   invisibly. When deploying, errors from the check are conditions of
#'   class `annotinder_deploy_errors`, and warnings that stop a deploy of
#'   class `annotinder_deploy_warnings`; both have the check's result as
#'   `plan`.
#' @export
deploy <- function(study, version = NULL, units = TRUE, mode = c("yes", "check", "force")) {
  mode <- match.arg(mode)
  given_version <- version
  if (is.null(version)) {
    versions <- list_designs(study)
    if (nrow(versions) == 0) cli::cli_abort("Study {study} has no design yet: see {.fn upload_design}.")
    version <- versions$id[nrow(versions)]
  }
  body <- list(designVersionId = version, units = units, active = TRUE)
  plan <- at_perform(at_request(c("study", study, "deployment", "check"), body = body))

  what <- cli_escape(deploy_plan_lines(plan))
  warnings <- cli_escape(vapply(plan$warnings, deploy_issue_text, character(1)))
  errors <- cli_escape(vapply(plan$errors, deploy_issue_text, character(1)))
  bullets <- function(x, bullet) stats::setNames(x, rep(bullet, length(x)))
  again <- function(mode) {
    args <- c(study, if (!is.null(given_version)) paste0("version = ", given_version),
              if (!units) "units = FALSE", if (mode != "yes") paste0('mode = "', mode, '"'))
    paste0("deploy(", paste(args, collapse = ", "), ")")
  }

  if (length(errors) && mode == "check") {
    at_inform(c(
      "Checked deploying design version {version} of study {study}: it can't be deployed.",
      bullets(errors, "x"), bullets(warnings, "!"), i = "Fix the errors first."
    ))
    return(invisible(plan))
  }
  if (length(errors)) {
    cli::cli_abort(
      c("Design version {version} of study {study} can't be deployed:", bullets(errors, "x"), bullets(warnings, "!")),
      class = "annotinder_deploy_errors", plan = plan
    )
  }
  if (mode == "check") {
    hint <- if (length(warnings)) {
      paste0("To deploy despite the warnings, call {.code ", again("force"), "}.")
    } else {
      paste0("To deploy, call {.code ", again("yes"), "}.")
    }
    at_inform(c(
      "Checked deploying design version {version} of study {study}; nothing was deployed.",
      bullets(what, "*"), bullets(warnings, "!"), i = hint
    ))
    return(invisible(plan))
  }
  if (mode == "yes" && length(warnings)) {
    cli::cli_abort(c(
      "Design version {version} of study {study} was not deployed, because of {length(warnings)} warning{?s}:",
      bullets(warnings, "!"),
      i = paste0("To deploy anyway, call {.code ", again("force"), "}.")
    ), class = "annotinder_deploy_warnings", plan = plan)
  }

  body$confirm <- plan$token
  deployment <- at_perform(at_request(c("study", study, "deployment"), body = body, method = "PUT"))
  at_inform(c("Deployed design version {version} of study {study}.", bullets(what, "*"), bullets(warnings, "!")))
  invisible(deployment)
}

#' List a study's links
#'
#' The links coders open to start coding: one for a crowd, or one per expert
#' coder. Deploying makes them.
#'
#' @param study The study's id.
#' @return A tibble with a row per link: its `url` (to send to the coder),
#'   `label`, `coder` (the coder's name, for a coder's link), `uses` and
#'   further fields. Active links first.
#' @export
list_links <- function(study) {
  links <- paginate(c("study", study, "links"), "links")
  if (length(links) == 0) return(tibble::tibble())
  public_id <- get_study(study)$publicId
  server <- at_credentials()$server
  coder_ids <- vapply(links, function(l) l$params$coder %||% NA_character_, character(1))
  coder_names <- rep(NA_character_, length(links))
  if (any(!is.na(coder_ids))) {
    coders <- list_coders_raw(study)
    lookup <- stats::setNames(
      vapply(coders, function(c) c$name %||% c$pseudonym %||% NA_character_, character(1)),
      vapply(coders, function(c) c$coder, character(1))
    )
    coder_names <- unname(lookup[coder_ids])
  }
  result <- records_to_tibble(links, dates = c("created", "revokedAt", "retiredAt"))
  result$url <- paste0(server, "/code/", public_id, "?link=", result$secret)
  result$coder <- coder_names
  first <- c("url", "label", "coder", "uses")
  result[c(first, setdiff(names(result), first))]
}

#' List a study's coders
#'
#' @param study The study's id.
#' @param details Include personal data: expert coders' `name` and `email`,
#'   and a crowd's `participantId`. This needs an API key with the scope
#'   `coders:details`. `NA` (default): include them if the key may see them,
#'   else leave them out (with a message once per session).
#' @return A tibble with a row per coder: `coder` (their id), `kind`
#'   (`"expert"` or `"crowd"`), `pseudonym` (a readable id, e.g. "quick brown
#'   bear"), the personal data if asked for, and their progress.
#' @export
list_coders <- function(study, details = NA) {
  records_to_tibble(list_coders_raw(study, details), dates = c("created", "lastActive", "emailVerifiedAt"))
}

list_coders_raw <- function(study, details = NA) {
  path <- c("study", study, "coders")
  if (isFALSE(details)) return(paginate(path, "coders"))
  tryCatch(
    paginate(path, "coders", query = list(details = "true")),
    annotinder_http_403 = function(e) {
      if (isTRUE(details)) rlang::cnd_signal(e)
      if (!isTRUE(the$warned_details)) {
        the$warned_details <- TRUE
        at_inform(c(
          "Showing coders by pseudonym: this API key may not see their names.",
          i = "For names, use a key with the scope {.val coders:details} (and {.val results:read})."
        ))
      }
      paginate(path, "coders")
    }
  )
}

the <- new.env(parent = emptyenv())
