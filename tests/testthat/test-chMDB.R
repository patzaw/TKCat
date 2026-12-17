test_that("a parquetMDB is pushed to and pulled from ClickHouse", {
  skip_if_no_test_chTKCat()
  k <- test_chTKCat()
  d <- local_dir()
  mdb <- build_test_mdb(name = "tkcat_parquet_test")
  dbName <- db_info(mdb)$name
  for (maxCol in c(1000, 5)) {
    p <- as_parquetMDB(
      mdb,
      file.path(d, paste0("pq-", maxCol)),
      htmlModel = FALSE,
      maxCol = maxCol
    )
    if (!dbName %in% list_MDBs(k, withInfo = FALSE)) {
      create_chMDB(k, dbName, public = FALSE)
    }
    withr::defer(
      try(drop_chMDB(test_chTKCat(), dbName), silent = TRUE)
    )

    ## parquetMDB --> chMDB: no fallback expected for direct insertions
    expect_no_message(
      ## timestamp = NA: the instance is overwritten at each iteration
      ## (2 timestamps must be separated by more than 60 seconds)
      chm <- as_chMDB(p, k, timestamp = NA, overwrite = TRUE),
      message = "cannot be directly inserted"
    )
    expect_s3_class(chm, "chMDB")
    expect_same_tables(chm, mdb, sorted = TRUE)
    expect_equal(
      count_records(chm)[sort(names(mdb))],
      count_records(mdb)[sort(names(mdb))]
    )

    ## chMDB --> parquetMDB
    p2 <- as_parquetMDB(
      chm,
      file.path(d, paste0("back-", maxCol)),
      htmlModel = FALSE,
      maxCol = maxCol,
      by = 50
    )
    expect_s3_class(p2, "parquetMDB")
    expect_same_tables(p2, mdb, sorted = TRUE)
    expect_s4_class(p2$sm, "dgCMatrix")
  }
})

## The following test does not require any ClickHouse instance:
## the functions writing in ClickHouse are replaced by recorders to check
## how the tables of a parquetMDB are dispatched.
test_that("tables of a parquetMDB are dispatched to ClickHouse writers", {
  mdb <- build_test_mdb()
  d <- local_dir()
  posted <- list()
  inserted <- list()
  created <- list()
  truncated <- character()
  failPost <- FALSE
  ## Waits for the end of queries and statements sent to ClickHouse, in order
  events <- character()
  waited <- character()
  ## Number of records found in ClickHouse after a failed direct insertion
  found <- function(tableName) 0
  local_mocked_bindings(
    .pq_ch_post = function(con, dbName, tableName, file, queryId, ...) {
      if (failPost) {
        stop("Type not supported")
      }
      posted[[tableName]] <<- file
      invisible(TRUE)
    },
    .ch_count_rows = function(con, dbName, tableName) {
      found(tableName)
    },
    ch_insert = function(con, dbName, tableName, value, by = 10^7) {
      inserted[[tableName]] <<- dplyr::bind_rows(inserted[[tableName]], value)
      invisible()
    },
    write_MergeTree = function(
      con,
      dbName,
      tableName,
      value,
      rtypes = NULL,
      ...
    ) {
      created[[tableName]] <<- rtypes
      inserted[[tableName]] <<- dplyr::bind_rows(inserted[[tableName]], value)
      invisible()
    }
  )
  local_mocked_bindings(
    dbSendQuery = function(conn, statement, ...) {
      truncated <<- c(truncated, statement)
      events <<- c(events, "statement")
      invisible()
    },
    .package = "DBI"
  )
  local_mocked_bindings(
    ch_wait_query = function(conn, query_id, ...) {
      waited <<- c(waited, query_id)
      events <<- c(events, "wait")
      invisible(TRUE)
    },
    .package = "ClickHouseHTTP"
  )
  writeTables <- function(p) {
    posted <<- inserted <<- created <<- list()
    truncated <<- waited <<- events <<- character()
    suppressMessages(
      TKCat:::.write_chTables.parquetMDB(p, con = NULL, dbName = "db")
    )
  }

  ## Wide matrix ----
  p <- as_parquetMDB(mdb, file.path(d, "wide"), htmlModel = FALSE)
  files <- data_files(p)$dataFiles
  writeTables(p)

  ## Tables without base64 fields are directly posted
  expect_equal(posted$samples, files[["samples"]])
  expect_equal(posted$genes, files[["genes"]])
  expect_null(inserted$samples)
  ## Tables with base64 fields are inserted by batches with split documents
  expect_null(posted$docs)
  expect_type(inserted$docs$file, "list")
  expect_equal(
    vapply(
      inserted$docs$file,
      function(x) {
        if (length(x) == 0) NA_character_ else paste(x, collapse = "")
      },
      character(1)
    ),
    mdb$docs$file
  )
  ## Wide matrix: one sub-table with sorted columns
  expect_equal(inserted$expr$info, "values")
  st <- inserted$expr$table
  expect_equal(
    names(created[[st]]),
    c("___ROWNAMES___", sort(colnames(mdb$expr)))
  )
  expect_equal(inserted[[st]]$`___ROWNAMES___`, rownames(mdb$expr))
  expect_equal(inserted[[st]]$s3, unname(mdb$expr[, "s3"]))
  ## Sparse matrix: rows, columns and directly posted values
  expect_setequal(inserted$sm$info, c("rows", "columns", "values"))
  tn <- rlang::set_names(inserted$sm$table, inserted$sm$info)
  expect_equal(inserted[[tn[["rows"]]]]$name, rownames(mdb$sm))
  expect_equal(inserted[[tn[["columns"]]]]$name, colnames(mdb$sm))
  expect_equal(created[[tn[["values"]]]][["x"]], "numeric")
  expect_equal(
    posted[[tn[["values"]]]],
    file.path(files[["sm"]], "values.parquet")
  )
  expect_length(truncated, 0)
  expect_length(waited, 0)

  ## Long matrix ----
  p <- as_parquetMDB(mdb, file.path(d, "long"), htmlModel = FALSE, maxCol = 5)
  files <- data_files(p)$dataFiles
  writeTables(p)
  expect_setequal(inserted$expr$info, c("rows", "columns", "all_values"))
  tn <- rlang::set_names(inserted$expr$table, inserted$expr$info)
  expect_equal(
    posted[[tn[["all_values"]]]],
    file.path(files[["expr"]], "all_values.parquet")
  )
  expect_equal(inserted[[tn[["rows"]]]]$name, rownames(mdb$expr))

  ## Direct insertion not possible: tables are emptied and read by batches
  failPost <- TRUE
  expect_message(
    TKCat:::.write_chTables.parquetMDB(p["samples"], con = NULL, dbName = "db"),
    "cannot be directly inserted"
  )
  writeTables(p)
  expect_length(posted, 0)
  ## The end of each failed query is awaited before emptying the table
  expect_gte(length(waited), 3)
  expect_equal(sum(duplicated(waited)), 0)
  expect_length(truncated, length(waited))
  expect_true(all(grepl("^TRUNCATE TABLE", truncated)))
  expect_equal(events, rep(c("wait", "statement"), length(waited)))
  expect_true(any(grepl("TRUNCATE TABLE `db`.`samples`", truncated)))
  expect_equal(as.data.frame(inserted$samples), as.data.frame(mdb$samples))
  expect_equal(as.data.frame(inserted$genes), as.data.frame(mdb$genes))
  tn <- rlang::set_names(inserted$expr$table, inserted$expr$info)
  v <- inserted[[tn[["all_values"]]]]
  expect_equal(nrow(v), 160)
  m <- matrix(NA_real_, 20, 8, dimnames = dimnames(mdb$expr))
  m[cbind(v$i, v$j)] <- v$x
  expect_equal(m, mdb$expr)
})

## The following test completes the former one: the request failed on client
## side but all the records are found in ClickHouse.
test_that("a direct insertion completed in ClickHouse is accepted", {
  d <- local_dir()
  f <- file.path(d, "tn.parquet")
  arrow::write_parquet(dplyr::tibble(a = 1:6), f)
  events <- character()
  found <- 6
  local_mocked_bindings(
    .pq_ch_post = function(...) {
      stop("Timeout was reached")
    },
    .ch_count_rows = function(con, dbName, tableName) {
      events <<- c(events, "count")
      found
    },
    .ch_empty_table = function(con, dbName, tableName) {
      events <<- c(events, "empty")
      invisible()
    }
  )
  waitFails <- FALSE
  local_mocked_bindings(
    ch_wait_query = function(conn, query_id, ...) {
      events <<- c(events, "wait")
      if (waitFails) {
        stop("Cannot wait")
      }
      invisible(TRUE)
    },
    .package = "ClickHouseHTTP"
  )
  fallback <- function() {
    events <<- c(events, "fallback")
  }
  insertFile <- function() {
    events <<- character()
    TKCat:::.pq_ch_insert_file(NULL, "db", "tn", f, fallback)
  }

  ## All the records are in ClickHouse
  expect_message(
    expect_message(
      insertFile(),
      "Direct insertion of tn.parquet in ClickHouse failed"
    ),
    "the insertion was completed"
  )
  expect_equal(events, c("wait", "count"))

  ## Some records are missing
  found <- 4
  expect_message(
    expect_message(
      insertFile(),
      "Direct insertion of tn.parquet in ClickHouse failed"
    ),
    "cannot be directly inserted"
  )
  expect_equal(events, c("wait", "count", "empty", "fallback"))

  ## The state of the query is unknown: the table is not modified
  waitFails <- TRUE
  expect_error(suppressMessages(insertFile()), "Cannot wait")
  expect_equal(events, "wait")
})

test_that("a table is emptied when truncating is not allowed", {
  statements <- character()
  local_mocked_bindings(
    dbSendQuery = function(conn, statement, ...) {
      statements <<- c(statements, statement)
      if (grepl("^TRUNCATE", statement)) {
        stop("Not enough privileges")
      }
      invisible()
    },
    .package = "DBI"
  )
  TKCat:::.ch_empty_table(NULL, "db", "tn")
  expect_length(statements, 2)
  expect_match(statements[2], "ALTER TABLE `db`.`tn` DELETE WHERE 1")
  expect_match(statements[2], "mutations_sync = 1")
})

## A failure of the direct insertion of a parquet file reported to the client
## does not mean that the insertion is not running or even completed in
## ClickHouse: records must not be duplicated by the insertion by batches.
test_that("a direct insertion failing on client side is not duplicated", {
  skip_if_no_test_chTKCat()
  k <- test_chTKCat()
  dbName <- "tkcat_direct_insert_test"
  if (!dbName %in% list_MDBs(k, withInfo = FALSE)) {
    create_chMDB(k, dbName, public = FALSE)
  }
  withr::defer(
    try(drop_chMDB(test_chTKCat(), dbName), silent = TRUE)
  )
  ## A table in which the insertion of each record takes 1 second
  DBI::dbSendQuery(
    k$chcon,
    sprintf(
      paste(
        "CREATE TABLE `%s`.`slow`",
        "(a Int32, s UInt8 MATERIALIZED sleepEachRow(1))",
        "ENGINE = MergeTree() ORDER BY a"
      ),
      dbName
    )
  )
  con <- k$chcon
  con@settings <- paste(
    c(
      con@settings,
      "function_sleep_max_microseconds_per_block=0",
      "max_insert_block_size=1",
      "min_insert_block_size_rows=1",
      "min_insert_block_size_bytes=1",
      "input_format_parquet_max_block_size=1",
      "input_format_parallel_parsing=0",
      "max_threads=1"
    ),
    collapse = "&"
  )
  d <- local_dir()
  f <- file.path(d, "slow.parquet")
  arrow::write_parquet(dplyr::tibble(a = 1:6), f)
  count <- function() {
    TKCat:::.ch_count_rows(k$chcon, dbName, "slow")
  }
  fallbacks <- 0
  fallback <- function() {
    fallbacks <<- fallbacks + 1
    ## The former query is not running anymore and the table is empty
    expect_equal(count(), 0)
    DBI::dbSendQuery(
      con,
      sprintf("INSERT INTO `%s`.`slow` (a) VALUES (1), (2)", dbName)
    )
  }

  ## No timeout: direct insertion
  expect_no_message(
    TKCat:::.pq_ch_insert_file(con, dbName, "slow", f, fallback)
  )
  expect_equal(count(), 6)
  expect_equal(fallbacks, 0)
  TKCat:::.ch_empty_table(k$chcon, dbName, "slow")
  expect_equal(count(), 0)

  ## The client stops after 2 seconds. Depending on the version of ClickHouse,
  ## the insertion is then completed or cancelled when waiting for its end:
  ## in both cases records must be neither duplicated nor added afterwards.
  msgs <- testthat::capture_messages(
    TKCat:::.pq_ch_insert_file(con, dbName, "slow", f, fallback, timeout = 2)
  )
  expect_match(
    msgs,
    "Direct insertion of slow.parquet in ClickHouse failed",
    all = FALSE
  )
  if (any(grepl("the insertion was completed", msgs))) {
    expect_equal(fallbacks, 0)
    expect_equal(count(), 6)
  } else {
    expect_match(msgs, "cannot be directly inserted", all = FALSE)
    expect_equal(fallbacks, 1)
    expect_equal(count(), 2)
  }
  n_after <- count()
  Sys.sleep(8)
  expect_equal(count(), n_after)
  TKCat:::.ch_empty_table(k$chcon, dbName, "slow")
  fallbacks <- 0

  ## Incomplete insertion: the table is emptied before inserting by batches
  f2 <- file.path(d, "slow2.parquet")
  arrow::write_parquet(dplyr::tibble(a = 1:6), f2)
  local_mocked_bindings(.pq_nrow = function(f) 7)
  expect_message(
    expect_message(
      TKCat:::.pq_ch_insert_file(
        con,
        dbName,
        "slow",
        f2,
        fallback,
        timeout = 2
      ),
      "Direct insertion of slow2.parquet in ClickHouse failed"
    ),
    "cannot be directly inserted"
  )
  expect_equal(fallbacks, 1)
  Sys.sleep(8)
  expect_equal(count(), 2)
})
