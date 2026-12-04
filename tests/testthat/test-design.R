to_json <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null"))

test_that("question converts options", {
  q <- question("sentiment", "Good or bad?", options = c(neg = "Negative", pos = "Positive"))
  expect_equal(q$variable$options, list(list(value = "neg", label = "Negative"), list(value = "pos", label = "Positive")))

  q <- question("topic", "Topic?", options = c("economy", "health"))
  expect_equal(q$variable$options, list(list(value = "economy"), list(value = "health")))

  q <- question("freq", "How often?", type = "ordinal", options = c("never", "sometimes", "often"))
  expect_equal(vapply(q$variable$options, `[[`, numeric(1), "value"), c(1, 2, 3))
  expect_equal(q$variable$options[[3]]$label, "often")

  q <- question("c", "Color?", options = data.frame(value = c("a", "b"), label = c("A", "B"), color = c("red", NA)))
  expect_equal(q$variable$options[[1]], list(value = "a", label = "A", color = "red"))
  expect_equal(q$variable$options[[2]], list(value = "b", label = "B"))
})

test_that("question checks its input", {
  expect_error(question("1abc", "x", type = "text"), "Invalid question name")
  expect_error(question("q", "x", type = "nominal"), "needs .*options")
  expect_error(question("q", "x", type = "ordinal", options = c(a = "A")), "numbers as values")
  expect_error(question("q", "x", type = "scale", options = c("a", "b")), "needs .*items")
})

test_that("question passes further settings to the variable", {
  q <- question("age", "Age?", type = "numeric", min = 0, max = 120)
  expect_equal(q$variable, list(type = "numeric", question = "Age?", min = 0, max = 120))
  q <- question("trust", "Trust?", type = "scale", items = c(tv = "Television", radio = "Radio"), options = c("low", "high"))
  expect_equal(q$variable$items, list(list(name = "tv", label = "Television"), list(name = "radio", label = "Radio")))
})

test_that("design numbers loops and checks names", {
  d <- design(
    question("age", "Age?", type = "numeric"),
    unit_loop(question("a", "A?", type = "confirm"), layout = "$unit.text"),
    unit_loop(question("b", "B?", type = "confirm")),
    unit_loop(question("c", "C?", type = "confirm"), id = "loop_7")
  )
  ids <- vapply(d$items[-1], `[[`, character(1), "id")
  expect_equal(ids, c("loop_8", "loop_9", "loop_7"))
  expect_equal(d$items[[2]]$children[[1]], list(type = "layout", template = "$unit.text"))
  expect_s3_class(d, "annotinder_design")
  expect_output(print(d), "unit loop loop_8")

  expect_error(design(question("a", "?", type = "confirm"), unit_loop(question("a", "?", type = "confirm"))), "unique")
  expect_error(design(unit_loop(unit_loop(question("a", "?", type = "confirm")))), "can't contain another")
  expect_error(design(question("a", "?", type = "confirm", instruction = "x")), "instructions are for")
})

test_that("a design becomes the JSON the API takes", {
  d <- design(question("ok", "Fine?", type = "confirm"), title = "T", invite = "crowd")
  json <- to_json(as_design_body(d))
  expect_equal(json, paste0(
    '{"public":{"title":"T"},"session":{"invite":{"mode":"crowd"}},',
    '"items":[{"type":"question","name":"ok","variable":{"type":"confirm","question":"Fine?"}}]}'
  ))
})
