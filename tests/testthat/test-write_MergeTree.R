## A DBI connection which is never used: statements are captured by mocks
setClass("MockChCon", contains = "DBIConnection")

## Returns the CREATE TABLE statement sent by write_MergeTree()
create_statement <- function(...) {
  statements <- character()
  local_mocked_bindings(
    ch_insert = function(con, dbName, tableName, value, by = 10^7) {
      invisible()
    }
  )
  local_mocked_bindings(
    dbSendQuery = function(conn, statement, ...) {
      statements <<- c(statements, statement)
      invisible()
    },
    .package = "DBI"
  )
  write_MergeTree(con = new("MockChCon"), dbName = "db", tableName = "t", ...)
  statements
}

ijx <- dplyr::tibble(i = integer(), j = integer(), x = numeric())

test_that("codecs are added to the definition of the listed columns only", {
  st <- create_statement(
    value = ijx,
    codecs = c(i = "Delta, Default", j = "Delta, ZSTD(1)"),
    sortKey = c("i", "j")
  )
  expect_length(st, 1)
  expect_match(st, "`i` Int32 CODEC(Delta, Default),", fixed = TRUE)
  expect_match(st, "`j` Int32 CODEC(Delta, ZSTD(1)),", fixed = TRUE)
  expect_match(st, "`x` Float64\n", fixed = TRUE)
  expect_match(st, "ORDER BY (`i`, `j`)", fixed = TRUE)
})

test_that("no codec is set by default", {
  st <- create_statement(value = ijx, sortKey = c("i", "j"))
  expect_no_match(st, "CODEC", fixed = TRUE)
})

test_that("codecs of matrix values apply to i and j", {
  st <- create_statement(
    value = ijx,
    codecs = CH_IJ_CODECS,
    sortKey = c("i", "j")
  )
  expect_match(st, "`i` Int32 CODEC(Delta, Default),", fixed = TRUE)
  expect_match(st, "`j` Int32 CODEC(Delta, Default),", fixed = TRUE)
  expect_match(st, "`x` Float64\n", fixed = TRUE)
})

test_that("codecs must be named after existing columns", {
  expect_error(create_statement(value = ijx, codecs = c(k = "Delta, Default")))
  expect_error(create_statement(value = ijx, codecs = "Delta, Default"))
  expect_error(create_statement(value = ijx, codecs = c(i = NA_character_)))
})
