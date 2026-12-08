test_data <- test_data("input3_move2loc_LatLon.rds")

# the App writes its artifacts into a fresh directory per test
local_artifacts_dir <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  withr::local_envvar(APP_ARTIFACTS_DIR = paste0(dir, "/"), .local_envir = env)
  dir
}

# condition on `argos_nb_mes` (integer, 4..15 in the test data); no csv/html, they are not under test
run_app <- function(valu, variab = "argos_nb_mes") {
  rFunction(data = test_data, variab = variab, rel = ">", valu = valu, emailtext = "HIGH COUNT",
            csvcentroids = FALSE, csvall = FALSE, plotl = FALSE)
}

test_that("writes the alert text when the condition is met", {
  # arrange
  dir <- local_artifacts_dir()

  # act
  run_app(valu = "10")

  # assert
  actual <- readLines(file.path(dir, "email_alert_text.txt"))
  expect_equal(actual[1], "HIGH COUNT")
  expect_match(actual[2], "argos_nb_mes > 10", fixed = TRUE)
})

test_that("writes no alert text when the condition is not met", {
  # arrange
  dir <- local_artifacts_dir()

  # act
  run_app(valu = "1000")

  # assert
  expect_false(file.exists(file.path(dir, "email_alert_text.txt")))
})

test_that("writes no alert text without a property", {
  # arrange
  dir <- local_artifacts_dir()

  # act
  run_app(valu = "10", variab = NULL)

  # assert
  expect_false(file.exists(file.path(dir, "email_alert_text.txt")))
})

test_that("passes the input on unchanged", {
  # arrange
  local_artifacts_dir()

  # act
  actual <- run_app(valu = "10")

  # assert
  expect_identical(actual, test_data)
})
