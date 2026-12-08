Sys.setenv("USER_APP_FILE_HOME_DIR" = "../../data/auxiliary/user-files")
# Draft only: SDK branch with alert(); replaced by the release v1.4.0 before merge.
remotes::install_github("movestore/moveapps-sdk-r-package", ref = "feature/1341-alert")
moveapps::logger.init()

moveapps::clearRecentOutput()
# the system under test (sut)
source(file.path("..", "..", "./RFunction.R"))