# Push an [MDB](https://patzaw.github.io/TKCat/reference/MDB.md) object in a ClickHouse database

Push an [MDB](https://patzaw.github.io/TKCat/reference/MDB.md) object in
a ClickHouse database

## Usage

``` r
as_chMDB(
  x,
  tkcon,
  timestamp = Sys.time(),
  overwrite = FALSE,
  by = 10^7,
  materializeProjections = TRUE
)
```

## Arguments

- x:

  an [MDB](https://patzaw.github.io/TKCat/reference/MDB.md) object

- tkcon:

  a [chTKCat](https://patzaw.github.io/TKCat/reference/chTKCat.md)
  object

- timestamp:

  a single POSIXct value as a timestamp for the chMDB instance. The
  default value is the current system time. If this value is smaller or
  equal to the chMDB current value, an error is thrown. If NA, the
  current instance is overwritten (if the overwrite parameter is set to
  TRUE) without changing the existing timestamp.

- overwrite:

  a logical indicating if existing data should be overwritten (default:
  FALSE)

- by:

  the size of the batch: number of records to write together (default:
  10^7)

- materializeProjections:

  a logical indicating if projections should be materialize (default:
  TRUE)

## Value

A [chMDB](https://patzaw.github.io/TKCat/reference/chMDB.md) object.

## Details

When a timestamp is provided and the database is already populated (and
`overwrite` is FALSE), the current instance is archived and `x` becomes
the current instance. In this case the push is *staged*: data are first
uploaded in staging tables, next to the current instance which remains
available during the whole upload. Then the current instance is archived
and the staging tables take its place: this swap only relies on table
renaming and takes a few seconds, during which queries on the database
can fail or return a mix of the former and of the new instance.

If the upload fails, the staging tables are dropped and the current
instance is not modified. If the R session is killed during a staged
push, or if the swap fails, the push remains *pending*: staging tables
and a journal table (`___Push___`) are left in the database and no new
push is accepted. Use
[`check_chMDB()`](https://patzaw.github.io/TKCat/reference/check_chMDB.md)
to get the state of the database and
[`repair_chMDB()`](https://patzaw.github.io/TKCat/reference/repair_chMDB.md)
to roll back or to complete the pending push.

In all the other cases (database not populated yet, or `overwrite` set
to TRUE), data are directly written in the current instance.
