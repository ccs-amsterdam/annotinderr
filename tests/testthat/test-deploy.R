issue <- function(code, params, severity = "warning") list(code = code, severity = severity, params = params)

plan <- function(errors = list(), warnings = list()) {
  list(
    designVersionId = 7, errors = errors, warnings = warnings, links = 2,
    firstDeploy = list(coderKind = "expert", expertCodersDeleted = 0),
    changes = list(design = TRUE, units = list(added = 3, changed = 0, removed = 0, sets = TRUE)),
    reopenMinutes = NULL, newUnitsMessage = NULL,
    token = if (length(errors)) NULL else "tok"
  )
}

# A fake server: records the requests, answers the check with `the_plan`
mock_deploy <- function(the_plan, log) {
  function(req) {
    path <- httr2::url_parse(req$url)$path
    method <- req$method %||% if (is.null(req$body)) "GET" else "POST"
    log$calls <- c(log$calls, paste(method, path))
    if (grepl("/check$", path)) return(json_response(the_plan))
    if (grepl("/deployment$", path)) {
      log$body <- req$body$data
      return(json_response(list(studyId = 1, version = 1, active = TRUE)))
    }
    stop("unexpected request ", path)
  }
}

unassigned <- issue("units_unassigned", list(count = 2, by = list("coder")))

test_that("deploy checks first and deploys with the check's token", {
  local_fake_login()
  log <- new.env()
  httr2::local_mocked_responses(mock_deploy(plan(), log))
  expect_message(deploy(1, version = 7), "Deployed design version 7")
  expect_equal(log$calls, c("POST /api/study/1/deployment/check", "PUT /api/study/1/deployment"))
  expect_equal(log$body$confirm, "tok")
})

test_that("mode check deploys nothing and says how to go ahead", {
  local_fake_login()
  log <- new.env()
  httr2::local_mocked_responses(mock_deploy(plan(warnings = list(unassigned)), log))
  msg <- capture_messages(p <- deploy(1, version = 7, mode = "check"))
  expect_equal(log$calls, "POST /api/study/1/deployment/check")
  expect_match(paste(msg, collapse = ""), "nothing was deployed")
  expect_match(paste(msg, collapse = ""), "2 units are in no coder set")
  expect_match(paste(msg, collapse = ""), 'deploy(1, version = 7, mode = "force")', fixed = TRUE)
  expect_equal(p$token, "tok")
})

test_that("mode yes stops at warnings, force deploys anyway", {
  local_fake_login()
  log <- new.env()
  httr2::local_mocked_responses(mock_deploy(plan(warnings = list(unassigned)), log))
  expect_error(deploy(1, version = 7), class = "annotinder_deploy_warnings")
  expect_equal(log$calls, "POST /api/study/1/deployment/check")
  expect_message(deploy(1, version = 7, mode = "force"), "Deployed")
  expect_equal(log$calls[3], "PUT /api/study/1/deployment")
})

test_that("errors keep any mode from deploying; check reports them", {
  local_fake_login()
  log <- new.env()
  errs <- list(issue("no_coder_set", list(), "error"))
  httr2::local_mocked_responses(mock_deploy(plan(errors = errs), log))
  expect_error(deploy(1, version = 7, mode = "force"), "no coder_set column", class = "annotinder_deploy_errors")
  expect_message(deploy(1, version = 7, mode = "check"), "can't be deployed")
  expect_false(any(grepl("^PUT", log$calls)))
})

test_that("issue texts follow the server's", {
  t <- annotinderr:::deploy_issue_text
  expect_equal(t(unassigned), "2 units are in no coder set and aren't test units: no coder gets them.")
  expect_equal(
    t(issue("units_unassigned", list(count = 1, by = list("condition", "part")))),
    "1 unit is in no condition or part set a loop shows and isn't a test unit: no coder gets it."
  )
  expect_equal(t(issue("many_links", list(links = 600))), "This design makes 600 links.")
  expect_match(t(issue("some_new_code", list(a = 1))), "^some_new_code: ")
})

test_that("create_study checks by default and deploys nothing", {
  local_fake_login()
  log <- new.env()
  check <- mock_deploy(plan(), log)
  httr2::local_mocked_responses(function(req) {
    path <- httr2::url_parse(req$url)$path
    if (grepl("from-recipe$", path)) {
      log$recipe <- req$body$data
      return(json_response(list(id = 1, name = "s")))
    }
    if (grepl("/design$", path)) return(json_response(list(versions = list(list(id = 7)))))
    check(req)
  })
  d <- design(unit_loop(question("ok", "OK?", type = "confirm")))
  msg <- capture_messages(create_study("s", data.frame(id = "u1", text = "x"), d))
  expect_false(log$recipe$deploy)
  expect_false(any(grepl("^PUT", log$calls)))
  expect_match(paste(msg, collapse = ""), "as a draft")
  expect_match(paste(msg, collapse = ""), "deploy(1)", fixed = TRUE)
})
