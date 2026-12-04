# What a deploy check finds, as plain text. A port of `deployIssueText` in
# the server's contracts (packages/contracts/src/deployIssues.ts): the API
# gives issues as a code and params, not as text. Keep the two in step;
# a code this file doesn't know is shown with its params.

deploy_issue_text <- function(issue) {
  p <- issue$params
  n <- p$count
  switch(issue$code,
    design_invalid = {
      msgs <- vapply(p$issues, function(i) i$message, character(1))
      k <- length(msgs)
      paste0(
        "The design has ", plural(k, "problem"), ": fix ", if (k == 1) "it" else "them",
        " before deploying (", paste(utils::head(msgs, 3), collapse = "; "), if (k > 3) "; \u2026", ")."
      )
    },
    undeclared_fields = paste0("The design uses unit fields it doesn't declare: ", paste(unlist(p$fields), collapse = ", "), "."),
    no_coder_set = "Expert coders: the units have no coder_set column yet, which says who codes which units: make one.",
    coders_without_email = paste0(
      "Coders sign in with their email address, but ", plural(n, "coder has", "coders have"),
      " none. Give them an email address (Coders), or give each coder a link."
    ),
    coder_ids_like_email = paste0(
      "Coders pick their name from a list that anyone with the link sees, and ",
      plural(n, "coder id looks", "coder ids look"), " like an email address (Coders)."
    ),
    no_condition_set = paste0(
      "Experiment '", p$experiment, "' selects units by condition_set, but the units have no condition_set column yet: make one."
    ),
    conditions_without_units = paste0(
      "Experiment '", p$experiment, "': condition_set has no units for ", quoted(p$conditions), "."
    ),
    conditions_not_listed = paste0(
      "Experiment '", p$experiment, "' doesn't have the conditions ", quoted(p$conditions),
      " of condition_set: no coder gets those units."
    ),
    loop_part_empty = if (isTRUE(p$column)) {
      paste0("Loop '", p$loop, "' shows part '", p$part, "', but no unit has it in part_set: it gets no units.")
    } else {
      paste0("Loop '", p$loop, "' shows part '", p$part, "', but the units have no part_set column yet: it gets no units.")
    },
    part_not_shown = paste0("Part '", p$part, "' isn't shown by any loop."),
    units_unassigned = {
      by <- unlist(p$by)
      paste0(
        plural(n, "unit is", "units are"), " in no ", or_words(by), " set",
        if ("part" %in% by) " a loop shows", " and ", if (n == 1) "isn't a test unit" else "aren't test units",
        ": no coder gets ", if (n == 1) "it" else "them", "."
      )
    },
    test_units_missing = paste0(
      "Loop '", p$loop, "': it checks ", p$type, " units, but it has none (test_set '", p$type, "')."
    ),
    answer_keys_unfit = paste0(
      "Loop '", p$loop, "': ", plural(n, "unit has an answer", "units have answers"), " in ", p$column,
      " that ", if (n == 1) "doesn't" else "don't", " fit '", p$question, "': ",
      if (n == 1) "it" else "those", " can never be right."
    ),
    answer_keys_missing = paste0(
      "Loop '", p$loop, "': ", plural(n, paste(p$type, "unit has"), paste(p$type, "units have")),
      " no right answer for '", p$question, "' in column ", p$column,
      if (identical(p$type, "gold")) ": they aren't checked" else ": no feedback on them", "."
    ),
    loop_removed = paste0(
      "Loop '", p$loop, "' (", p$id, ") is no longer in the design: ", plural(p$coders, "coder"),
      " reached it (", plural(p$codings, "finished unit coding"), "). Their answers are kept, but coders no ",
      "longer get this loop. To continue it, put the loop back with its id."
    ),
    loop_reopens = paste0(
      "Loop '", p$loop, "' gained questions (", paste(unlist(p$questions), collapse = ", "), "): ",
      plural(p$codings, "finished unit coding"), " will be unfinished again, and coders get these units ",
      "back to answer the new questions."
    ),
    redirect_unset = paste0(
      "End items send coders on with the setting '", p$setting, "', which has no URL yet: set it in the study's Settings."
    ),
    too_many_links = paste0("This design makes ", p$links, " links; at most ", p$max, " are possible."),
    many_links = paste0("This design makes ", p$links, " links."),
    paste0(issue$code, ": ", jsonlite::toJSON(p, auto_unbox = TRUE))
  )
}

plural <- function(n, one, many = paste0(one, "s")) paste(n, if (n == 1) one else many)
quoted <- function(values) paste0("'", unlist(values), "'", collapse = ", ")
or_words <- function(words) {
  if (length(words) <= 1) return(paste(words, collapse = ""))
  paste(paste(utils::head(words, -1), collapse = ", "), "or", utils::tail(words, 1))
}

# What a deploy does, besides the issues (as the MCP tool says it)
deploy_plan_lines <- function(plan) {
  lines <- character()
  first <- plan$firstDeploy
  if (!is.null(first)) {
    kind <- if (identical(first$coderKind, "crowd")) "a crowd (anyone with the link)" else "expert coders"
    lines <- c(lines, paste0(
      "This is the first deploy: it fixes for good that ", kind,
      " code this study (a study for the other kind is a new study)."
    ))
    if (isTRUE(first$expertCodersDeleted > 0)) {
      lines <- c(lines, paste0(
        "As a crowd study, its ", first$expertCodersDeleted,
        " expert coders made before are deleted (they have no answers yet)."
      ))
    }
  }
  if (isTRUE(plan$changes$design)) lines <- c(lines, "Coders get the new design version.")
  u <- plan$changes$units
  if (!is.null(u)) {
    lines <- c(lines, paste0(
      "Units: ", u$added, " added, ", u$changed, " changed, ", u$removed, " removed",
      if (isTRUE(u$sets)) ", sets changed", "."
    ))
  }
  if (is.null(first) && !isTRUE(plan$changes$design) && is.null(u)) {
    lines <- c(lines, "Nothing changes: the design and units are deployed already.")
  }
  c(lines, paste0("It makes ", plural(plan$links, "active link"), "."))
}

# Text for cli, which would otherwise read {braces} as code
cli_escape <- function(x) gsub("([{}])", "\\1\\1", x)
