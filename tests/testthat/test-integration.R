# Against a real (development) server: run `pnpm dev` in the annotinder
# repository, make a key with
#   pnpm --filter @annotinder/server keys create --email a@uni.nl --label "R tests" --role researcher
# and set ANNOTINDER_TEST_SERVER (e.g. http://localhost:8787) and ANNOTINDER_TEST_KEY.

skip_if_no_test_server <- function() {
  skip_if(Sys.getenv("ANNOTINDER_TEST_SERVER") == "", "ANNOTINDER_TEST_SERVER not set")
  skip_if(Sys.getenv("ANNOTINDER_TEST_KEY") == "", "ANNOTINDER_TEST_KEY not set")
}

local_test_login <- function(env = parent.frame()) {
  withr::local_envvar(ANNOTINDER_SERVER = NA, ANNOTINDER_KEY = NA, .local_envir = env)
  suppressMessages(annotinder_login(Sys.getenv("ANNOTINDER_TEST_SERVER"), Sys.getenv("ANNOTINDER_TEST_KEY")))
}

test_that("login, list and create studies against a server", {
  skip_if_no_test_server()
  account <- local_test_login()
  expect_type(account$email, "character")

  name <- paste("annotinder-r test", format(Sys.time(), "%Y%m%d-%H%M%OS3"))
  expect_message(study <- create_study(name), "Created study")
  expect_equal(study$name, name)
  expect_equal(get_study(study$id)$name, name)

  studies <- list_studies()
  expect_s3_class(studies, "tbl_df")
  expect_true(study$id %in% studies$id)
  expect_s3_class(studies$created, "POSIXct")
})

test_that("a wrong key gives a 401", {
  skip_if_no_test_server()
  withr::local_envvar(ANNOTINDER_SERVER = Sys.getenv("ANNOTINDER_TEST_SERVER"), ANNOTINDER_KEY = "atk_wrong")
  expect_error(me(), class = "annotinder_http_401")
})

test_that("create_study makes a deployed study with a link per coder", {
  skip_if_no_test_server()
  local_test_login()
  units <- data.frame(
    id = paste0("u", 1:3),
    headline = c("Good news", "Bad news", "Some news"),
    n = c(1, NA, 3)
  )
  d <- design(
    question("age", "How old are you?", type = "numeric", min = 0, max = 120),
    unit_loop(
      question("sentiment", "Is $unit.headline good or bad news?", options = c(bad = "Bad", good = "Good")),
      question("relevant", "Is it relevant?", type = "ordinal", options = c("no", "somewhat", "yes")),
      layout = "## $unit.headline"
    ),
    title = "R test job"
  )
  name <- paste("annotinder-r job", format(Sys.time(), "%Y%m%d-%H%M%OS3"))
  expect_message(create_study(name, units, d, coders = c("anna", "bob")), "nothing was deployed")
  study <- suppressMessages(create_study(name, units, d, coders = c("anna", "bob"), deploy = "yes"))
  expect_equal(study$coderKind, "expert")

  expect_equal(sort(list_units(study$id)$externalId), units$id)
  links <- list_links(study$id)
  # Names with a key that has coders:details, else pseudonyms
  expect_length(links$coder, 2)
  expect_false(any(is.na(links$coder)))
  expect_true(all(grepl("/code/.+\\?link=", links$url)))

  versions <- list_designs(study$id)
  expect_equal(nrow(versions), 1)
  expect_true(versions$valid)
})

test_that("upload_units, upload_design and deploy for a crowd", {
  skip_if_no_test_server()
  local_test_login()
  study <- suppressMessages(create_study(paste("annotinder-r crowd", format(Sys.time(), "%Y%m%d-%H%M%OS3"))))
  units <- data.frame(id = paste0("u", 1:250), text = paste("Text", 1:250))
  expect_message(upload_units(study$id, units), "Uploaded 250 units")
  expect_equal(nrow(list_units(study$id)), 250)
  expect_error(suppressMessages(upload_units(study$id, units[1:2, ])), class = "annotinder_http_409")
  expect_message(upload_units(study$id, units[1:2, ], overwrite = TRUE), "Uploaded 2 units")

  d <- design(unit_loop(question("ok", "OK?", type = "confirm"), layout = "$unit.text"), invite = "crowd")
  version <- suppressMessages(upload_design(study$id, d, note = "from R"))
  expect_true(version$valid)
  suppressMessages(deploy(study$id))
  expect_equal(nrow(list_links(study$id)), 1)
})

test_that("download_annotations and download_unit_versions get an example study's answers", {
  skip_if_no_test_server()
  local_test_login()
  from_example <- function(example) {
    annotinderr:::at_perform(annotinderr:::at_request(c("study", "from-example"), body = list(example = example)))
  }

  study <- from_example("swipe-sentiment")
  a <- download_annotations(study$id)
  expect_gt(nrow(a), 0)
  expect_true(all(a$variable == "sentiment"))
  expect_true(all(a$value %in% c("positive", "neutral", "negative")))
  expect_equal(nrow(download_annotations_raw(study$id)), length(unique(a$id)))
  expect_equal(download_annotations(study$id, after = max(a$id) - 1)$id, max(a$id))
  expect_equal(nrow(download_annotations(study$id, limit = 3)), 3)
  one <- download_annotations(study$id, units = "news-01")
  expect_true(all(one$externalId == "news-01"))

  u <- download_unit_versions(study$id)
  expect_true(all(a$unitVersionId %in% u$id))

  spans <- download_annotations(from_example("actor-spans")$id)
  expect_gt(nrow(spans), 0)
  expect_true("Anna de Wit" %in% spans$text)
})
