to_json <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null", digits = NA))

test_that("units become records with typed values and nulls", {
  units <- data.frame(id = 1:2, text = c("a", NA), n = c(1.5, NA), flag = c(TRUE, NA),
                      day = as.Date(c("2026-01-01", NA)), f = factor(c("x", "y")), coder_set = "anna")
  r <- annotinderr:::units_to_records(units, "id")
  expect_equal(r[[1]]$id, "1")
  expect_equal(names(r[[1]]$data), c("text", "n", "flag", "day", "f"))
  expect_equal(to_json(r[[2]]$data), '{"text":null,"n":null,"flag":null,"day":null,"f":"y"}')
  expect_equal(to_json(r[[1]]$data), '{"text":"a","n":1.5,"flag":true,"day":"2026-01-01","f":"x"}')
})

test_that("units are checked", {
  expect_error(annotinderr:::units_to_records(data.frame(x = 1), "id"), "no column")
  expect_error(annotinderr:::units_to_records(data.frame(id = c(1, 1), x = 1), "id"), "unique")
  expect_error(annotinderr:::units_to_records(data.frame(id = 1, `a b` = 1, check.names = FALSE), "id"), "rename")
})

test_that("role columns become sets, split on ;", {
  sets <- annotinderr:::role_sets(c("u1", "u2", "u3"), c("anna", "anna; bob", NA))
  expect_equal(to_json(sets), '[{"name":"anna","units":["u1","u2"]},{"name":"bob","units":["u2"]}]')
})

test_that("a study with coders gives every coder every unit", {
  units <- data.frame(id = c("u1", "u2"), headline = c("A", "B"), text = c("x", "y"))
  d <- design(unit_loop(question("ok", "OK?", type = "confirm")))
  expect_message(r <- annotinderr:::study_recipe("job", units, d, coders = c("anna", "bob")), "Showing all unit fields")
  expect_equal(r$design$session$invite, list(mode = "coders", link = "per_coder"))
  expect_equal(r$coders, list(list(name = "anna"), list(name = "bob")))
  expect_equal(to_json(r$sets), paste0(
    '[{"column":"coder_set","sets":[{"name":"anna","units":["u1","u2"]},{"name":"bob","units":["u1","u2"]}]}]'
  ))
  expect_equal(r$design$items[[1]]$children[[1]]$template, "$unit.headline\n\n$unit.text")
  expect_equal(r$units[[1]], list(id = "u1", data = list(headline = "A", text = "x")))
})

test_that("a study keeps a coder_set column and a single unit stays an array", {
  units <- data.frame(id = c("u1", "u2"), text = c("x", "y"), coder_set = c("anna", "bob"))
  d <- design(unit_loop(question("ok", "OK?", type = "confirm"), layout = "$unit.text"))
  r <- annotinderr:::study_recipe("job", units, d, coders = c("anna", "bob"))
  expect_equal(to_json(r$sets), '[{"column":"coder_set","sets":[{"name":"anna","units":["u1"]},{"name":"bob","units":["u2"]}]}]')
  expect_false("coder_set" %in% names(r$units[[1]]$data))
})

test_that("a study without coders is for a crowd; expert coders need coders", {
  d <- design(question("ok", "OK?", type = "confirm"))
  r <- annotinderr:::study_recipe("survey", NULL, d)
  expect_equal(r$design$session$invite, list(mode = "crowd"))
  expect_equal(to_json(r$units), "[]")
  expect_error(annotinderr:::study_recipe("x", NULL, design(question("ok", "?", type = "confirm"), invite = "coders")), "give .*coders")
})

test_that("a study with units but no design is a draft without invitation", {
  r <- annotinderr:::study_recipe("units only", data.frame(id = "u1", text = "x"))
  expect_equal(to_json(r$design), '{"items":[]}')
  expect_false(r$deploy)
})

test_that("create_study with only a name makes an empty study; without design no deploy", {
  local_fake_login()
  httr2::local_mocked_responses(function(req) {
    expect_equal(req$url, "http://annotinder.test/api/study")
    json_response(list(id = 3, name = "empty"))
  })
  expect_message(s <- create_study("empty"), "Created study")
  expect_equal(s$id, 3)
  expect_error(create_study("x", units = data.frame(id = "u1", text = "x"), deploy = TRUE), "without a design")
  expect_error(create_study("x", units = data.frame(id = "u1", text = "x"), deploy = "force"), "without a design")
})
