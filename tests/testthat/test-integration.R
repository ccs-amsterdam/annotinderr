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
