# Check the consistency of a chMDB in a [chTKCat](https://patzaw.github.io/TKCat/reference/chTKCat.md)

This function does not modify the database. It reports:

## Usage

``` r
check_chMDB(x, name, verbose = TRUE)
```

## Arguments

- x:

  a [chTKCat](https://patzaw.github.io/TKCat/reference/chTKCat.md)
  object

- name:

  the name of the database to check

- verbose:

  if TRUE (default) a summary of the checks is displayed

## Value

An invisible list with the following elements:

- **name**: the name of the database

- **ok**: a logical indicating if the database is consistent

- **pending**: NULL or a list describing the pending push: the
  "timestamp" of the new instance, when it "started", the "user" who
  started it, if data are "uploaded", the state of the "tables" and of
  the "timestamps", if the new instance is "registered" as the current
  one, the number of seconds since the "last_write" (NA if unknown) and
  the "actions" which can be applied with
  [`repair_chMDB()`](https://patzaw.github.io/TKCat/reference/repair_chMDB.md).

- **issues**: a tibble with the "type" of issue, the "table" and a
  "detail". Issues of type "info" are not inconsistencies.

- **orphans**: the names of the orphan tables

## Details

- a pending push: when a new instance of an MDB is pushed with a
  timestamp (see
  [`as_chMDB()`](https://patzaw.github.io/TKCat/reference/as_chMDB.md)),
  the data are uploaded in staging tables before being swapped with the
  current instance. If this operation has been interrupted (e.g. the R
  session has been killed), the push is still pending and it must be
  either rolled back or completed with
  [`repair_chMDB()`](https://patzaw.github.io/TKCat/reference/repair_chMDB.md).

- inconsistencies between recorded timestamps and existing tables

- missing tables in the current instance

- orphan tables: tables which are not referenced by any instance of the
  MDB.

## See also

[`repair_chMDB()`](https://patzaw.github.io/TKCat/reference/repair_chMDB.md)
