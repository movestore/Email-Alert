test_data <- test_data("input3_move2loc_LatLon.rds")

# the App writes its artifacts into a fresh directory per test
local_artifacts_dir <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  withr::local_envvar(APP_ARTIFACTS_DIR = paste0(dir, "/"), .local_envir = env)
  dir
}

# records the text of moveapps::alert(); `text` stays NULL without a call
local_alert_recorder <- function(env = parent.frame()) {
  recorder <- new.env()
  local_mocked_bindings(alert = function(text) recorder$text <- text, .package = "moveapps", .env = env)
  recorder
}

# condition on `argos_nb_mes` (integer, 4..15 in the test data); no csv/html, they are not under test
run_app <- function(valu, variab = "argos_nb_mes") {
  rFunction(data = test_data, variab = variab, rel = ">", valu = valu, emailtext = "HIGH COUNT",
            csvcentroids = FALSE, csvall = FALSE, plotl = FALSE)
}

test_that("alerts with the e-mail text, the condition and the centroids when met", {
  # arrange
  local_artifacts_dir()
  alerts <- local_alert_recorder()

  # act
  run_app(valu = "10")

  # assert
  actual <- strsplit(alerts$text, "\n")[[1]]
  expect_equal(actual[1], "HIGH COUNT")
  expect_match(actual[2], "argos_nb_mes > 10", fixed = TRUE)
  expect_match(alerts$text, "individual_name_deployment_id", fixed = TRUE)
})

test_that("no alert when the condition is not met", {
  # arrange
  local_artifacts_dir()
  alerts <- local_alert_recorder()

  # act
  run_app(valu = "1000")

  # assert
  expect_null(alerts$text)
})

test_that("no alert without a property", {
  # arrange
  local_artifacts_dir()
  alerts <- local_alert_recorder()

  # act
  run_app(valu = "10", variab = NULL)

  # assert
  expect_null(alerts$text)
})

# the platform mails the alert; the legacy file would only be attached once more
test_that("writes no alert text file", {
  # arrange
  dir <- local_artifacts_dir()
  local_alert_recorder()

  # act
  run_app(valu = "10")

  # assert
  expect_false(file.exists(file.path(dir, "email_alert_text.txt")))
})

test_that("passes the input on unchanged", {
  # arrange
  local_artifacts_dir()
  local_alert_recorder()

  # act
  actual <- run_app(valu = "10")

  # assert
  expect_identical(actual, test_data)
})
