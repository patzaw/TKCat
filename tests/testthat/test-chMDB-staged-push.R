## Staged push of a new instance of a chMDB: see as_chMDB(), check_chMDB()
## and repair_chMDB(). These tests require a ClickHouse test instance
## (see helper-chTKCat.R).

T1 <- as.POSIXct("2026-01-01 10:00:00", tz = "UTC")
T2 <- as.POSIXct("2026-02-01 10:00:00", tz = "UTC")

## A second version of the test MDB: the "samples" table is modified,
## the "expr" matrix is removed and a "notes" table is added
build_test_mdb_v2 <- function(mdb) {
  dt <- data_tables(mdb)
  dt$samples <- dt$samples[1:4, ]
  notes <- dplyr::tibble(id = 1:3, note = c("a", "b", "c"))
  dt$notes <- notes
  kept <- c("samples", "genes", "sm", "docs")
  dm <- c(
    data_model(mdb)[kept, rmForeignKeys = TRUE],
    ReDaMoR::df_to_model(notes, envir = environment())
  )
  memoMDB(
    dataTables = dt[names(dm)],
    dataModel = dm,
    dbInfo = db_info(mdb),
    check = FALSE
  )
}

## Create a chMDB with a first instance at T1. It is dropped at the end
## of the test.
local_pushed_chMDB <- function(k, name, timestamp = T1, env = parent.frame()) {
  mdb <- build_test_mdb(name = name)
  if (name %in% list_MDBs(k, withInfo = FALSE)) {
    drop_chMDB(k, name)
  }
  create_chMDB(k, name, public = FALSE)
  withr::defer(
    try(drop_chMDB(test_chTKCat(), name), silent = TRUE),
    envir = env
  )
  suppressMessages(as_chMDB(mdb, k, timestamp = timestamp))
  return(mdb)
}

ch_tables <- function(k, name) {
  sort(list_tables(k$chcon, name)$name)
}

## Stop an expression like if the R session was killed: handlers of errors
## and of interruptions are not called.
killed <- function() {
  signalCondition(structure(
    class = c("killed", "condition"),
    list(message = "killed", call = NULL)
  ))
}
until_killed <- function(expr) {
  tryCatch(
    {
      suppressMessages(expr)
      FALSE
    },
    killed = function(cond) TRUE
  )
}

expect_first_instance <- function(k, name, mdb, tables) {
  ts <- get_chMDB_timestamps(k, name)
  expect_equal(nrow(ts), 1)
  expect_true(ts$current)
  expect_equal(as.numeric(ts$timestamp), as.numeric(T1))
  expect_same_tables(get_MDB(k, name), mdb, sorted = TRUE)
  expect_equal(ch_tables(k, name), tables)
  chk <- check_chMDB(k, name, verbose = FALSE)
  expect_true(chk$ok)
}

expect_second_instance <- function(k, name, mdb, mdb2) {
  ts <- get_chMDB_timestamps(k, name)
  expect_equal(as.numeric(ts$timestamp), as.numeric(c(T2, T1)))
  expect_equal(ts$current, c(TRUE, FALSE))
  expect_same_tables(get_MDB(k, name), mdb2, sorted = TRUE)
  expect_same_tables(get_MDB(k, name, timestamp = T1), mdb, sorted = TRUE)
  expect_false(TKCat:::PUSH_TABLE %in% ch_tables(k, name))
  chk <- check_chMDB(k, name, verbose = FALSE)
  expect_true(chk$ok)
  expect_null(chk$pending)
  expect_length(chk$orphans, 0)
}

test_that("a new instance is staged and swapped with the current one", {
  skip_if_no_test_chTKCat()
  k <- test_chTKCat()
  name <- "tkcat_staged_test_1"
  mdb <- local_pushed_chMDB(k, name)
  mdb2 <- build_test_mdb_v2(mdb)
  expect_true(check_chMDB(k, name, verbose = FALSE)$ok)

  ## The current instance is available until the end of the upload
  real_write <- TKCat:::.write_chTables
  during <- NULL
  local_mocked_bindings(
    .write_chTables = function(x, con, dbName, by, ...) {
      real_write(x, con, dbName, by, ...)
      during <<- list(
        mdb = get_MDB(k, name),
        tables = data_tables(get_MDB(k, name)),
        check = check_chMDB(k, name, verbose = FALSE)
      )
    }
  )
  chm <- suppressMessages(as_chMDB(mdb2, k, timestamp = T2))
  expect_s3_class(chm, "chMDB")
  expect_same_tables(during$tables, mdb, sorted = TRUE)
  expect_equal(as.numeric(db_info(during$mdb)$timestamp), as.numeric(T1))
  expect_false(during$check$ok)
  expect_false(during$check$pending$uploaded)
  expect_equal(during$check$pending$actions, "rollback")
  expect_length(during$check$orphans, 0)

  expect_second_instance(k, name, mdb, mdb2)
})

test_that("a failed upload does not modify the current instance", {
  skip_if_no_test_chTKCat()
  k <- test_chTKCat()
  name <- "tkcat_staged_test_2"
  mdb <- local_pushed_chMDB(k, name)
  mdb2 <- build_test_mdb_v2(mdb)
  tables <- ch_tables(k, name)

  real_write <- TKCat:::.write_chTables
  local_mocked_bindings(
    .write_chTables = function(x, con, dbName, by, ...) {
      real_write(x[1:2], con, dbName, by, ...)
      stop("Upload failure")
    }
  )
  expect_error(
    suppressMessages(as_chMDB(mdb2, k, timestamp = T2)),
    "Upload failure"
  )
  expect_first_instance(k, name, mdb, tables)
})

test_that("a killed upload can be rolled back", {
  skip_if_no_test_chTKCat()
  k <- test_chTKCat()
  name <- "tkcat_staged_test_3"
  mdb <- local_pushed_chMDB(k, name)
  mdb2 <- build_test_mdb_v2(mdb)
  tables <- ch_tables(k, name)

  ## The session is killed after the upload of 2 tables and while writing
  ## a table which is not referenced yet
  real_write <- TKCat:::.write_chTables
  with_mocked_bindings(
    expect_true(until_killed(as_chMDB(mdb2, k, timestamp = T2))),
    .write_chTables = function(x, con, dbName, by, ...) {
      real_write(x[1:2], con, dbName, by, ...)
      write_MergeTree(con, dbName, "not-referenced", dplyr::tibble(a = 1:3))
      killed()
    }
  )

  ## The current instance is still available
  expect_same_tables(get_MDB(k, name), mdb, sorted = TRUE)
  chk <- check_chMDB(k, name, verbose = FALSE)
  expect_false(chk$ok)
  expect_false(chk$pending$uploaded)
  expect_equal(chk$pending$timestamps, "untouched")
  expect_equal(chk$pending$actions, "rollback")
  expect_true(all(chk$pending$tables$state %in% c("not swapped", "not staged")))
  expect_equal(chk$orphans, "not-referenced")

  ## No new push is accepted and the pending push cannot be completed
  expect_error(
    suppressMessages(as_chMDB(mdb2, k, timestamp = T2)),
    "push is pending"
  )
  expect_error(suppressMessages(repair_chMDB(k, name)), "Choose an action")
  expect_error(
    suppressMessages(repair_chMDB(k, name, action = "complete", force = TRUE)),
    "cannot be applied"
  )
  ## The push might be still running
  expect_error(
    suppressMessages(repair_chMDB(k, name, action = "rollback")),
    "might still be running"
  )
  expect_equal(
    check_chMDB(k, name, verbose = FALSE)$pending$tables,
    chk$pending$tables
  )

  ## Rollback: orphan tables are kept by default
  chk <- suppressMessages(
    repair_chMDB(k, name, action = "rollback", force = TRUE)
  )
  expect_null(chk$pending)
  expect_equal(chk$orphans, "not-referenced")
  expect_equal(ch_tables(k, name), sort(c(tables, "not-referenced")))
  expect_error(
    suppressMessages(repair_chMDB(k, name, action = "rollback")),
    "no pending push"
  )
  expect_error(
    suppressMessages(repair_chMDB(k, name, dropOrphans = TRUE)),
    "might still be running"
  )
  suppressMessages(repair_chMDB(k, name, dropOrphans = TRUE, force = TRUE))
  expect_first_instance(k, name, mdb, tables)

  ## A new push is accepted again
  suppressMessages(as_chMDB(mdb2, k, timestamp = T2))
  expect_second_instance(k, name, mdb, mdb2)
})

test_that("an interrupted swap can be completed or rolled back", {
  skip_if_no_test_chTKCat()
  k <- test_chTKCat()
  real_rename <- TKCat:::.rename_chTables
  nbRenames <- 0
  ## The different steps at which the swap is interrupted, with the expected
  ## state of the timestamps
  interruptions <- list(
    "renames" = list(
      mock = list(
        .rename_chTables = function(x, name, from, to) {
          nbRenames <<- nbRenames + 1
          if (nbRenames > 3) {
            killed()
          }
          real_rename(x, name, from, to)
        }
      ),
      timestamps = "untouched"
    ),
    "half rename" = list(
      mock = list(
        .rename_chTables = function(x, name, from, to) {
          nbRenames <<- nbRenames + 1
          if (nbRenames > 3 && length(from) == 2) {
            ## Only the first renaming of the statement is done
            real_rename(x, name, from[1], to[1])
            killed()
          }
          real_rename(x, name, from, to)
        }
      ),
      timestamps = "untouched"
    ),
    "archive records" = list(
      mock = list(.swap_step_archive_rows = function(...) killed()),
      timestamps = "untouched"
    ),
    "former records" = list(
      mock = list(.swap_step_delete_rows = function(...) killed()),
      timestamps = "archive records inserted"
    ),
    "registration" = list(
      mock = list(.swap_step_register = function(...) killed()),
      timestamps = "former records deleted"
    ),
    "journal" = list(
      mock = list(.drop_push_journal = function(...) killed()),
      timestamps = "new instance registered"
    )
  )
  i <- 0
  for (step in names(interruptions)) {
    for (action in c("complete", "rollback")) {
      i <- i + 1
      name <- paste0("tkcat_staged_test_4_", i)
      mdb <- local_pushed_chMDB(k, name)
      mdb2 <- build_test_mdb_v2(mdb)
      tables <- ch_tables(k, name)
      nbRenames <- 0
      do.call(
        with_mocked_bindings,
        c(
          list(quote(
            expect_true(until_killed(as_chMDB(mdb2, k, timestamp = T2)))
          )),
          interruptions[[step]]$mock
        )
      )

      chk <- check_chMDB(k, name, verbose = FALSE)
      expect_false(chk$ok, label = step)
      expect_true(chk$pending$uploaded, label = step)
      expect_equal(
        chk$pending$timestamps,
        interruptions[[step]]$timestamps,
        label = step
      )
      expect_length(chk$orphans, 0)
      states <- chk$pending$tables$state
      if (step == "renames") {
        expect_equal(sum(states == "swapped"), 3)
        expect_equal(sum(states == "not swapped"), length(states) - 3)
      } else if (step == "half rename") {
        expect_gte(sum(states == "swapped"), 3)
        expect_equal(sum(states == "half swapped"), 1)
        expect_true(
          all(states %in% c("swapped", "half swapped", "not swapped"))
        )
        ## The table is not available under its natural name
        half <- chk$pending$tables$table[which(states == "half swapped")]
        expect_false(half %in% ch_tables(k, name))
      } else {
        expect_true(all(states == "swapped"), label = step)
      }

      if (step == "journal") {
        ## The push was successful: it cannot be rolled back
        expect_equal(chk$pending$actions, "complete")
        expect_error(
          suppressMessages(
            repair_chMDB(k, name, action = "rollback", force = TRUE)
          ),
          "cannot be applied"
        )
        suppressMessages(
          repair_chMDB(k, name, action = "complete", force = TRUE)
        )
        expect_second_instance(k, name, mdb, mdb2)
      } else {
        expect_equal(chk$pending$actions, c("rollback", "complete"))
        suppressMessages(repair_chMDB(k, name, action = action, force = TRUE))
        if (action == "complete") {
          expect_second_instance(k, name, mdb, mdb2)
        } else {
          expect_first_instance(k, name, mdb, tables)
        }
      }
      drop_chMDB(k, name)
    }
  }
})

test_that("an error during the swap does not drop anything", {
  skip_if_no_test_chTKCat()
  k <- test_chTKCat()
  name <- "tkcat_staged_test_5"
  mdb <- local_pushed_chMDB(k, name)
  mdb2 <- build_test_mdb_v2(mdb)
  tables <- ch_tables(k, name)
  with_mocked_bindings(
    expect_error(
      suppressMessages(as_chMDB(mdb2, k, timestamp = T2)),
      "No data has been dropped"
    ),
    .swap_step_register = function(...) stop("Swap failure")
  )
  chk <- check_chMDB(k, name, verbose = FALSE)
  expect_equal(chk$pending$actions, c("rollback", "complete"))
  expect_true(all(tables %in% c(ch_tables(k, name), "expr")))
  suppressMessages(repair_chMDB(k, name, action = "rollback", force = TRUE))
  expect_first_instance(k, name, mdb, tables)
})

test_that("tables already in ClickHouse are shared by instances", {
  skip_if_no_test_chTKCat()
  k <- test_chTKCat()
  name <- "tkcat_staged_test_6"
  mdb <- local_pushed_chMDB(k, name)
  tables <- ch_tables(k, name)
  chm <- get_MDB(k, name)
  db_info(chm)$title <- "New title"
  chm2 <- suppressMessages(as_chMDB(chm, k, timestamp = T2))
  expect_equal(db_info(chm2)$title, "New title")
  expect_equal(db_info(get_MDB(k, name, timestamp = T1))$title, "Test MDB")
  expect_same_tables(chm2, mdb, sorted = TRUE)
  expect_same_tables(get_MDB(k, name, timestamp = T1), mdb, sorted = TRUE)
  ## Only the tables describing the MDB are duplicated
  nmeta <- length(setdiff(names(TKCat:::CHMDB_DATA_MODEL), TKCat:::MGT_TABLES))
  expect_equal(length(ch_tables(k, name)), length(tables) + nmeta)
  expect_true(check_chMDB(k, name, verbose = FALSE)$ok)
})

test_that("an instance without timestamp is archived with a default one", {
  skip_if_no_test_chTKCat()
  k <- test_chTKCat()
  name <- "tkcat_staged_test_7"
  mdb <- local_pushed_chMDB(k, name, timestamp = NA)
  mdb2 <- build_test_mdb_v2(mdb)
  expect_equal(nrow(get_chMDB_timestamps(k, name)), 0)
  suppressMessages(as_chMDB(mdb2, k, timestamp = T2))
  ts <- get_chMDB_timestamps(k, name)
  expect_equal(as.numeric(ts$timestamp), c(as.numeric(T2), 0))
  expect_equal(ts$current, c(TRUE, FALSE))
  expect_same_tables(get_MDB(k, name), mdb2, sorted = TRUE)
  expect_same_tables(
    get_MDB(k, name, timestamp = ts$timestamp[2]),
    mdb,
    sorted = TRUE
  )
  expect_true(check_chMDB(k, name, verbose = FALSE)$ok)
})

test_that("orphan tables are reported and dropped only on request", {
  skip_if_no_test_chTKCat()
  k <- test_chTKCat()
  name <- "tkcat_staged_test_8"
  mdb <- local_pushed_chMDB(k, name)
  mdb2 <- build_test_mdb_v2(mdb)
  suppressMessages(as_chMDB(mdb2, k, timestamp = T2))
  tables <- ch_tables(k, name)
  write_MergeTree(k$chcon, name, "stray", dplyr::tibble(a = 1:3))
  chk <- check_chMDB(k, name, verbose = FALSE)
  expect_false(chk$ok)
  ## Archived tables and sub-tables of matrices are not orphan tables
  expect_equal(chk$orphans, "stray")
  chk <- suppressMessages(repair_chMDB(k, name, force = TRUE))
  expect_equal(chk$orphans, "stray")
  chk <- suppressMessages(
    repair_chMDB(k, name, dropOrphans = TRUE, force = TRUE)
  )
  expect_true(chk$ok)
  expect_equal(ch_tables(k, name), tables)
  expect_second_instance(k, name, mdb, mdb2)
})
