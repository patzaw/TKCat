# Repair a chMDB in a [chTKCat](https://patzaw.github.io/TKCat/reference/chTKCat.md)

This function corrects the inconsistencies identified by
[`check_chMDB()`](https://patzaw.github.io/TKCat/reference/check_chMDB.md)
which can be safely corrected: an interrupted push (see
[`as_chMDB()`](https://patzaw.github.io/TKCat/reference/as_chMDB.md))
and orphan tables. Other issues are only reported because the way to
correct them depends on what should be kept: see
[`empty_chMDB()`](https://patzaw.github.io/TKCat/reference/empty_chMDB.md),
[`unarchive_chMDB()`](https://patzaw.github.io/TKCat/reference/unarchive_chMDB.md)
or push the MDB again.

## Usage

``` r
repair_chMDB(x, name, action, dropOrphans = FALSE, force = FALSE)
```

## Arguments

- x:

  a [chTKCat](https://patzaw.github.io/TKCat/reference/chTKCat.md)
  object

- name:

  the name of the database to repair

- action:

  the action to apply to a pending push: there is no default value and
  it must be provided only if a push is pending.

  - "rollback": the former instance is restored as the current one and
    the staging tables are dropped.

  - "complete": the former instance is archived and the new instance
    becomes the current one. This action is available only if the upload
    was finished.

- dropOrphans:

  if TRUE, tables which are not referenced by any instance of the MDB
  are dropped (default: FALSE)

- force:

  by default (FALSE), nothing is done if the tables to modify have been
  written during the last 10 minutes, because a push might still be
  running in another session. It is also the case when the time of the
  last write cannot be determined: it requires to be allowed to query
  the "system.parts" table of ClickHouse. Set to TRUE to proceed anyway,
  after having checked that no push is running.

## Value

The invisible result of
[`check_chMDB()`](https://patzaw.github.io/TKCat/reference/check_chMDB.md)
after repair.

## See also

[`check_chMDB()`](https://patzaw.github.io/TKCat/reference/check_chMDB.md)
