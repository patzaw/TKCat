## These tests write in a ClickHouse database. They are skipped unless
## a test instance is explicitly configured with the following environment
## variables:
## - TKCAT_TEST_CH_HOST: host of the ClickHouse test instance
## - TKCAT_TEST_CH_PORT: http port (default: 8123)
## - TKCAT_TEST_CH_USER: a user allowed to create chMDB (default: "default")
## - TKCAT_TEST_CH_PASSWORD: password of the user (default: "")
## The test MDBs are removed at the end of the tests.

skip_if_no_test_chTKCat <- function() {
  testthat::skip_if(
    Sys.getenv("TKCAT_TEST_CH_HOST") == "",
    "No ClickHouse test instance configured (TKCAT_TEST_CH_HOST)"
  )
}

test_chTKCat <- function() {
  chTKCat(
    host = Sys.getenv("TKCAT_TEST_CH_HOST"),
    port = as.integer(Sys.getenv("TKCAT_TEST_CH_PORT", "8123")),
    user = Sys.getenv("TKCAT_TEST_CH_USER", "default"),
    password = Sys.getenv("TKCAT_TEST_CH_PASSWORD", "")
  )
}
