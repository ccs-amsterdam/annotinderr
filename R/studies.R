#' List studies
#'
#' The studies you have a role in (for an API key limited to some studies:
#' those it reaches).
#'
#' @param limit The most studies to return; `NULL` for all.
#' @return A tibble with one row per study: `id`, `publicId`, `name`,
#'   `archived`, `coderKind` (`"expert"`, `"crowd"`, or `NA` before the first
#'   deploy), `created`, and further fields the server sends.
#' @export
list_studies <- function(limit = NULL) {
  studies <- paginate("study", "studies", limit = limit)
  records_to_tibble(studies, dates = c("created", "suspendedAt"))
}

#' Get a study
#'
#' @param study The study's id.
#' @return The study, as a list.
#' @export
get_study <- function(study) {
  at_perform(at_request(c("study", study)))
}
