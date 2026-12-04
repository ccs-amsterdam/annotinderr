#' Create a study
#'
#' Creates a study: an empty one from just a name, or a complete one with
#' its units, design and coders, in one go (all or nothing). It is created
#' as a draft; a study with a design is then checked for deploying, and
#' deployed if `deploy` says so. Deployed, the coders' links are printed.
#'
#' An empty study can be filled step by step with [upload_units()],
#' [upload_design()] and [deploy()].
#'
#' Creating a study needs the account role `researcher`, and a key with the
#' scope `studies:create` (and `studies:deploy` to deploy). You become the
#' study's owner and `ADMIN`.
#'
#' @param name The study's name (1 to 256 characters).
#' @param units A data frame with a row per unit (see [upload_units()]), or
#'   `NULL` for none (e.g. a survey). It may have the role columns
#'   `coder_set` (which coders code a unit, by name; several separated by
#'   `;`), `condition_set`, `part_set` and `test_set`.
#' @param design A design made with [design()], or a list in the API's JSON
#'   format. `NULL`: none yet.
#' @param coders Expert coders: a character vector of names, or a data frame
#'   with `name` and optionally `email`. Each gets a link of their own. If
#'   `units` has no `coder_set` column, every coder codes every unit. `NULL`:
#'   a crowd codes, with one link for anyone.
#' @param id_col The column of `units` with the units' ids.
#' @param deploy Whether to deploy a study with a design (see [deploy()]):
#'   * `"check"` (default): create it as a draft, check deploying it, and
#'     show what the check found; call [deploy()] to go ahead;
#'   * `"no"` (or `FALSE`): create it as a draft, without checking;
#'   * `"yes"` (or `TRUE`): deploy it if the check finds no warnings; else
#'     it stays a draft and the warnings are an error;
#'   * `"force"`: deploy it despite warnings.
#'
#'   Errors from the check always keep it from being deployed; the study is
#'   created anyway.
#' @return The new study (a list with its `id`), invisibly. Get its links
#'   with [list_links()].
#' @examples
#' \dontrun{
#' # An empty study
#' create_study("my study")
#'
#' # A complete study, checked but not deployed yet
#' units <- data.frame(id = c("a", "b"), text = c("Good news!", "Bad news..."))
#' d <- design(unit_loop(
#'   question("sentiment", "Is this good or bad news?", options = c("good", "bad"))
#' ))
#' study <- create_study("sentiment", units, d, coders = c("anna", "bob"))
#' deploy(study$id)
#'
#' # Or deployed at once, if the check finds no warnings
#' create_study("sentiment", units, d, coders = c("anna", "bob"), deploy = "yes")
#' }
#' @export
create_study <- function(name, units = NULL, design = NULL, coders = NULL, id_col = "id",
                         deploy = c("check", "no", "yes", "force")) {
  if (isTRUE(deploy)) deploy <- "yes"
  if (isFALSE(deploy)) deploy <- "no"
  deploy <- match.arg(deploy)
  if (deploy %in% c("yes", "force") && is.null(design)) cli::cli_abort("A study without a design can't be deployed.")
  if (is.null(design)) deploy <- "no"
  if (is.null(units) && is.null(design) && is.null(coders)) {
    study <- at_perform(at_request("study", body = list(name = name)))
    at_inform("Created study {.val {study$name}} (id {study$id}).")
    return(invisible(study))
  }
  recipe <- study_recipe(name, units, design, coders, id_col)
  study <- at_perform(at_request(c("study", "from-recipe"), body = recipe))
  n_units <- length(recipe$units)
  at_inform("Created study {.val {study$name}} (id {study$id}) with {n_units} unit{?s}, as a draft.")
  if (deploy != "no") deploy(study$id, mode = deploy)
  if (deploy %in% c("yes", "force")) {
    # Deploying fixes who codes (coderKind): the study as it is now
    study <- get_study(study$id)
    links <- list_links(study$id)
    if (nrow(links) > 0) {
      lines <- ifelse(is.na(links$coder), links$url, paste0(links$coder, ": ", links$url))
      cli::cli_inform(c(" " = "Links:", stats::setNames(lines, rep("*", length(lines)))))
    }
  }
  invisible(study)
}

# The recipe for POST /study/from-recipe
# It is always a draft: create_study() deploys it with deploy(), which checks first.
study_recipe <- function(name, units = NULL, design = NULL, coders = NULL, id_col = "id") {
  body <- if (is.null(design)) list(items = list()) else as_design_body(design)
  recipe <- list(name = name, deploy = FALSE)

  if (!is.null(units)) {
    records <- units_to_records(units, id_col)
    recipe$units <- lapply(records, function(r) list(id = r$id, data = r$data))
    fields <- setdiff(names(units), c(id_col, ROLE_COLUMNS))
    body <- add_default_layouts(body, fields)
  } else {
    recipe$units <- list()
  }

  coders <- as_coders(coders)
  if (is.null(body$session$invite) && (!is.null(design) || length(coders))) {
    body$session$invite <- as_invite(if (length(coders)) "coders" else "crowd")
  }
  if (identical(body$session$invite$mode, "coders") && length(coders) == 0) {
    cli::cli_abort("The design invites expert coders: give {.arg coders}.")
  }
  if (length(coders)) recipe$coders <- coders

  sets <- list()
  if (!is.null(units)) {
    ids <- as.character(units[[id_col]])
    for (column in intersect(ROLE_COLUMNS, names(units))) {
      sets[[length(sets) + 1]] <- list(column = column, sets = role_sets(ids, units[[column]]))
    }
    if (length(coders) && !"coder_set" %in% names(units)) {
      coder_names <- vapply(coders, function(c) c$name, character(1))
      sets[[length(sets) + 1]] <- list(
        column = "coder_set",
        sets = lapply(coder_names, function(n) list(name = n, units = I(ids)))
      )
    }
  }
  recipe$sets <- sets
  recipe$design <- body
  recipe
}

as_coders <- function(coders) {
  if (is.null(coders)) return(list())
  if (is.data.frame(coders)) {
    if (!"name" %in% names(coders)) cli::cli_abort("A data frame of {.arg coders} needs a {.field name} column.")
    return(lapply(seq_len(nrow(coders)), function(i) {
      coder <- list(name = as.character(coders$name[i]))
      if (!is.null(coders$email) && !is.na(coders$email[i])) coder$email <- as.character(coders$email[i])
      coder
    }))
  }
  coders <- as.character(coders)
  dup <- unique(tolower(coders)[duplicated(tolower(coders))])
  if (length(dup)) cli::cli_abort("Coder names must be unique; used twice: {.val {dup}}.")
  lapply(coders, function(n) list(name = n))
}

# A role column's values (several separated by ;) as sets of unit ids
role_sets <- function(ids, values) {
  values <- as.character(values)
  pairs <- lapply(seq_along(ids), function(i) {
    if (is.na(values[i]) || values[i] == "") return(NULL)
    v <- trimws(strsplit(values[i], ";", fixed = TRUE)[[1]])
    v <- v[v != ""]
    data.frame(id = rep(ids[i], length(v)), set = v)
  })
  pairs <- do.call(rbind, pairs)
  if (is.null(pairs)) return(list())
  lapply(unique(pairs$set), function(s) list(name = s, units = I(pairs$id[pairs$set == s])))
}
