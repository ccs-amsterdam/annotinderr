#' Build a design
#'
#' A design says what coders see and answer: questions outside a unit loop
#' (asked once, e.g. a survey before or after the coding) and [unit_loop()]s
#' (questions asked for every unit). Make one with [question()] and
#' [unit_loop()], and use it in [create_study()] or [create_design()].
#'
#' Items can also be given as lists in the JSON format of the API (see the
#' AnnoTinder documentation), for features that have no builder yet.
#'
#' @param ... The design's items, in order: [question()]s, [unit_loop()]s, or
#'   items as lists.
#' @param title The study's title, as coders see it. `NULL`: none.
#' @param invite Who codes: `"coders"` (expert coders, a link each),
#'   `"crowd"` (one link for anyone), or `NULL` to leave it for
#'   [create_study()] to choose (expert coders if it is given coders, else a
#'   crowd). Can also be the invitation as a list, e.g.
#'   `list(mode = "coders", link = "pick_name")`.
#' @param end_message Shown at the end. `NULL`: the default.
#' @return An `annotinder_design` object.
#' @examples
#' design(
#'   question("age", "How old are you?", type = "numeric", min = 0, max = 120),
#'   unit_loop(
#'     question("sentiment", "Is this good or bad news?",
#'              options = c(negative = "Bad news", positive = "Good news"))
#'   ),
#'   title = "News headlines"
#' )
#' @export
design <- function(..., title = NULL, invite = NULL, end_message = NULL) {
  items <- list(...)
  if (length(items) == 0) cli::cli_abort("A design needs at least one item.")
  items <- lapply(items, design_item, where = "top level")
  items <- assign_loop_ids(items)
  check_unique_names(items)

  session <- list()
  if (!is.null(invite)) session$invite <- as_invite(invite)
  if (!is.null(end_message)) session$end <- list(message = end_message)
  structure(
    list(
      public = if (!is.null(title)) list(title = title),
      session = session,
      items = items
    ),
    class = "annotinder_design"
  )
}

#' A question
#'
#' @param name The variable name: letters, digits and `_`, starting with a
#'   letter. This is the name of the answer in the results.
#' @param question The question text (markdown). In a unit loop it can refer
#'   to the unit's fields as `$unit.<field>`.
#' @param type The answer type:
#'   * `"nominal"`: pick one of the `options` (or several, with
#'     `multiple = TRUE`);
#'   * `"ordinal"`: pick one of ordered `options`, stored as 1, 2, ...;
#'   * `"numeric"`: a number (use `min`, `max`);
#'   * `"scale"`: several `items` rated on the same ordinal `options` (a
#'     battery, e.g. Likert);
#'   * `"swipe"`: swipe a card left, right (or up): 2 or 3 `options`, in that
#'     order;
#'   * `"confirm"`: a button to continue;
#'   * `"text"`: an open answer (`multiline = TRUE` for longer ones).
#' @param options The answer options (for nominal, ordinal, scale and
#'   swipe): a character vector of labels, or a named vector whose names are
#'   the values stored and whose elements are the labels shown
#'   (`c(neg = "Negative", pos = "Positive")`). For full control (e.g.
#'   colors), a data frame with columns `value`, `label` and optionally
#'   `color`.
#' @param ... Further settings of the answer type, e.g. `multiple = TRUE`,
#'   `min = 0`, `max = 10`, `layout = "dropdown"`, `items = c(...)` for a
#'   scale, `multiline = TRUE`. See the AnnoTinder design documentation.
#' @param instruction In a unit loop: how to apply the question to a unit
#'   (markdown), which coders can open from the question.
#' @return An `annotinder_item` (a list).
#' @export
question <- function(name, question,
                     type = c("nominal", "ordinal", "numeric", "scale", "swipe", "confirm", "text"),
                     options = NULL, ..., instruction = NULL) {
  check_name(name, "question name")
  type <- if (is.character(type) && length(type) == 1) type else match.arg(type)
  variable <- c(list(type = type, question = question), list(...))
  needs_options <- type %in% c("nominal", "ordinal", "scale", "swipe")
  if (needs_options && is.null(options)) {
    cli::cli_abort("A {type} question needs {.arg options}.")
  }
  if (!is.null(options)) variable$options <- as_options(options, type)
  if (type == "scale") {
    if (is.null(variable$items)) cli::cli_abort("A scale question needs {.arg items}.")
    variable$items <- as_scale_items(variable$items)
  }
  item <- list(type = "question", name = name, variable = variable)
  if (!is.null(instruction)) item$instruction <- instruction
  structure(item, class = c("annotinder_item", "list"))
}

#' A unit loop
#'
#' Its questions are asked for every unit a coder gets.
#'
#' @param ... The loop's items: [question()]s, or items as lists.
#' @param layout How a unit is shown: a markdown template, with the unit's
#'   fields as `$unit.<field>`, e.g. `"## $unit.headline\n\n$unit.text"`.
#'   `NULL`: [create_study()] shows all the units' fields, one paragraph each.
#' @param label A label for the loop, shown in the editor and in exports.
#' @param id The loop's id (`loop_1`, `loop_2`, ...). `NULL`: numbered in
#'   order by [design()]. Give the ids when changing a design that was
#'   deployed: results refer to a loop by its id.
#' @return An `annotinder_item` (a list).
#' @export
unit_loop <- function(..., layout = NULL, label = NULL, id = NULL) {
  children <- list(...)
  if (length(children) == 0) cli::cli_abort("A unit loop needs at least one question.")
  children <- lapply(children, design_item, where = "unit loop")
  if (!is.null(layout)) children <- c(list(list(type = "layout", template = layout)), children)
  item <- list(type = "unit_loop", id = id, label = label, children = children)
  item <- Filter(Negate(is.null), item)
  structure(item, class = c("annotinder_item", "list"))
}

#' @export
print.annotinder_design <- function(x, ...) {
  cat("<annotinder design>")
  if (!is.null(x$public$title)) cat(":", x$public$title)
  cat("\n")
  if (!is.null(x$session$invite)) cat("Who codes:", x$session$invite$mode, "\n")
  print_items(x$items, indent = "  ")
  invisible(x)
}

print_items <- function(items, indent) {
  for (item in items) {
    if (identical(item$type, "question")) {
      cat(indent, "- ", item$name, " (", item$variable$type, "): ", one_line(item$variable$question), "\n", sep = "")
    } else if (identical(item$type, "unit_loop")) {
      cat(indent, "- unit loop ", item$id %||% "", if (!is.null(item$label)) paste0(" (", item$label, ")"), "\n", sep = "")
      print_items(item$children, paste0(indent, "    "))
    } else if (identical(item$type, "layout")) {
      cat(indent, "- layout: ", one_line(item$template), "\n", sep = "")
    } else {
      cat(indent, "- ", item$type %||% "?", if (!is.null(item$name)) paste0(" ", item$name), "\n", sep = "")
    }
  }
}

one_line <- function(x, width = 60) {
  x <- gsub("\\s+", " ", x %||% "")
  if (nchar(x) > width) paste0(substr(x, 1, width - 3), "...") else x
}

## ---- internals -------------------------------------------------------------

design_item <- function(item, where) {
  if (!is.list(item) || is.null(item$type)) {
    cli::cli_abort("Each item in a {where} must be a {.fn question}, {.fn unit_loop} or a list with a {.field type}.")
  }
  if (where == "unit loop" && identical(item$type, "unit_loop")) {
    cli::cli_abort("A unit loop can't contain another unit loop.")
  }
  if (where == "top level" && identical(item$type, "question") && !is.null(item$instruction)) {
    cli::cli_abort("Question {.val {item$name}}: instructions are for questions in a unit loop.")
  }
  unclass_item(item)
}

unclass_item <- function(item) {
  if (is.list(item)) {
    item <- unclass(item)
    item <- lapply(item, function(x) if (is.list(x) && !is.data.frame(x)) unclass_item(x) else x)
  }
  item
}

# Number the loops without an id after the highest id given
assign_loop_ids <- function(items) {
  is_loop <- vapply(items, function(i) identical(i$type, "unit_loop"), logical(1))
  given <- unlist(lapply(items[is_loop], function(i) i$id))
  numbers <- suppressWarnings(as.integer(sub("^loop_", "", given)))
  n <- max(c(0L, numbers), na.rm = TRUE)
  for (i in which(is_loop)) {
    if (is.null(items[[i]]$id)) {
      n <- n + 1L
      items[[i]] <- c(list(type = "unit_loop", id = paste0("loop_", n)), items[[i]][names(items[[i]]) != "type"])
    }
  }
  items
}

check_unique_names <- function(items) {
  names <- item_names(items)
  dup <- unique(names[duplicated(names)])
  if (length(dup)) cli::cli_abort("Question names must be unique; used twice: {.val {dup}}.")
}

item_names <- function(items) {
  unlist(lapply(items, function(i) c(i$name, if (!is.null(i$children)) item_names(i$children))))
}

check_name <- function(name, what) {
  if (!is.character(name) || length(name) != 1 || !grepl("^[A-Za-z][A-Za-z0-9_]*$", name) || nchar(name) > 64) {
    cli::cli_abort(
      "Invalid {what} {.val {name}}: use letters, digits and {.code _}, starting with a letter (at most 64 characters)."
    )
  }
}

as_options <- function(options, type) {
  if (is.data.frame(options)) {
    if (!"value" %in% names(options)) cli::cli_abort("A data frame of {.arg options} needs a {.field value} column.")
    rows <- lapply(seq_len(nrow(options)), function(i) as.list(options[i, , drop = FALSE]))
  } else if (is.list(options)) {
    rows <- options
  } else {
    labels <- as.character(options)
    values <- names(options)
    if (is.null(values)) {
      values <- if (type %in% c("ordinal", "scale")) seq_along(labels) else labels
    }
    rows <- Map(function(v, l) if (identical(as.character(v), l)) list(value = v) else list(value = v, label = l),
                values, labels)
  }
  rows <- lapply(unname(rows), function(r) {
    r <- Filter(function(x) !is.null(x) && !(length(x) == 1 && is.na(x)), r)
    if (type %in% c("ordinal", "scale")) {
      v <- suppressWarnings(as.numeric(r$value))
      if (is.na(v)) cli::cli_abort("Options of a {type} question have numbers as values, not {.val {r$value}}.")
      r$value <- v
    } else {
      r$value <- as.character(r$value)
    }
    r
  })
  rows
}

as_scale_items <- function(items) {
  if (is.list(items)) return(unname(items))
  labels <- as.character(items)
  names <- names(items) %||% labels
  Map(function(n, l) {
    check_name(n, "scale item name")
    if (identical(n, l)) list(name = n) else list(name = n, label = l)
  }, names, labels, USE.NAMES = FALSE)
}

as_invite <- function(invite) {
  if (is.list(invite)) return(invite)
  switch(invite,
    coders = list(mode = "coders", link = "per_coder"),
    crowd = list(mode = "crowd"),
    cli::cli_abort("{.arg invite} is {.val coders} or {.val crowd}, not {.val {invite}}.")
  )
}

# The design as the API takes it (a list); `design` is a design() or a list
as_design_body <- function(design) {
  if (inherits(design, "annotinder_design")) {
    body <- unclass(design)
  } else if (is.list(design) && !is.null(design$items)) {
    body <- design
  } else {
    cli::cli_abort("{.arg design} must be made with {.fn design}, or be a list with {.field items}.")
  }
  if (length(body$session) == 0) body$session <- NULL
  Filter(Negate(is.null), body)
}

# Add a layout showing all fields to unit loops that have none
add_default_layouts <- function(body, fields) {
  if (length(fields) == 0) return(body)
  template <- paste0("$unit.", fields, collapse = "\n\n")
  added <- FALSE
  body$items <- lapply(body$items, function(item) {
    if (!identical(item$type, "unit_loop")) return(item)
    has_layout <- any(vapply(item$children, function(c) identical(c$type, "layout"), logical(1)))
    if (has_layout) return(item)
    added <<- TRUE
    item$children <- c(list(list(type = "layout", template = template)), item$children)
    item
  })
  if (added) at_inform("Showing all unit fields in the unit loop ({.field {fields}}); give {.arg layout} in {.fn unit_loop} to choose.")
  body
}
