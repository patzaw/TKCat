# Changelog

## Version 1.5.3

- [`as_parquetMDB()`](https://patzaw.github.io/TKCat/reference/as_parquetMDB.md):
  the default compression (`compression = NULL`) now depends on the
  codecs available in the installed *arrow* package: “zstd” if
  available, “snappy” otherwise, or no compression if none of them is
  available. The “zstd” codec is not provided by all the builds of
  *arrow* and the former default (`compression = "zstd"`) raised an
  error in such cases.

## Version 1.5.2

- R \>= 4.2 is now required (requirement of the arrow package).
- [`write_MergeTree()`](https://patzaw.github.io/TKCat/reference/write_MergeTree.md):
  new `codecs` argument to set the ClickHouse compression codecs of some
  columns.
- [`as_chMDB()`](https://patzaw.github.io/TKCat/reference/as_chMDB.md):
  the tables storing the values of matrices in a long format (sparse
  matrices and matrices with many columns) are now created with a
  `Delta` codec on their `i` and `j` columns, whatever the MDB
  implementation. These tables are sorted by `(i, j)` and the default
  compression of ClickHouse was not efficient on such incrementing
  integers: `j` could take more space than the values themselves. The
  compression applied after the delta is still the default one of the
  server. Tables already in ClickHouse are not modified: a chMDB
  benefits from the codec when it is pushed again.

## Version 1.5.1

- Version 1.2.0 or later of the *ClickHouseHTTP* package is now
  required. With this version, a request sending data to ClickHouse is
  not aborted anymore when ClickHouse needs more than 600 seconds to
  process them (“Operation too slow” error). It applies to all the
  uploads done by
  [`as_chMDB()`](https://patzaw.github.io/TKCat/reference/as_chMDB.md),
  whatever the MDB implementation.
- Direct insertion of parquet files in ClickHouse
  ([`as_chMDB()`](https://patzaw.github.io/TKCat/reference/as_chMDB.md)
  applied to a parquetMDB), when the request fails on the client side:
  - The end of the insertion in ClickHouse is now awaited before going
    further: the insertion could still be running and its records were
    then duplicated by the insertion by batches in R.
  - If all the records of the file are finally in ClickHouse, the
    insertion is considered as successful and data are not inserted
    again by batches.
  - Before the insertion by batches, the table is emptied by deleting
    its records when the user is not allowed to truncate it
    (e.g. administrators of the chMDB who are not administrators of the
    chTKCat instance): the insertion by batches failed in this case.

## Version 1.5.0

- [`as_chMDB()`](https://patzaw.github.io/TKCat/reference/as_chMDB.md):
  when a new instance of a populated chMDB is pushed with a timestamp,
  data are now uploaded in staging tables before the current instance is
  archived. The current instance remains available during the whole
  upload (it was not available before) and it is not modified if the
  upload fails (it was left archived before). The archiving of the
  current instance and the promotion of the new one only rely on table
  renaming at the end of the upload.
- During such a push, a journal table (`___Push___`) and staging tables
  are visible in the database. If the R session is killed during the
  push, they are left in the database and
  [`as_chMDB()`](https://patzaw.github.io/TKCat/reference/as_chMDB.md)
  does not accept any new push until the pending one is repaired.
- New
  [`check_chMDB()`](https://patzaw.github.io/TKCat/reference/check_chMDB.md)
  function: reports a pending push, inconsistencies between timestamps
  and tables, missing tables and orphan tables of a chMDB.
- New
  [`repair_chMDB()`](https://patzaw.github.io/TKCat/reference/repair_chMDB.md)
  function: rolls back or completes a pending push and drops orphan
  tables on request.
- The storage of chMDBs in ClickHouse is not modified: no migration is
  required and former versions of the package can still read them.
  However, former versions of the package should not be used to push
  data in a chMDB with a pending push.

## Version 1.4.2

- The number of rows of parquet files with more than 2^31 - 1 rows is
  now correctly read: it was `NA`, making
  [`as_chMDB()`](https://patzaw.github.io/TKCat/reference/as_chMDB.md)
  fail and [`dims()`](https://patzaw.github.io/TKCat/reference/dims.md)
  and
  [`as_fileMDB()`](https://patzaw.github.io/TKCat/reference/as_fileMDB.md)
  return wrong information.

## Version 1.4.1

- Parquet files are not memory mapped anymore when read: on Windows,
  mapped files could not be overwritten, moved or removed, making
  [`as_parquetMDB()`](https://patzaw.github.io/TKCat/reference/as_parquetMDB.md)
  fail on metaMDB.
- The *promises* and *markdown* packages are not imported anymore:
  *promises* was not used directly and markdown texts are now rendered
  with
  [`shiny::markdown()`](https://rdrr.io/pkg/shiny/man/markdown.html).

## Version 1.4.0

- New MDB implementation relying on
  [parquet](https://parquet.apache.org/) files:
  [`parquetMDB()`](https://patzaw.github.io/TKCat/reference/parquetMDB.md)
  and
  [`read_parquetMDB()`](https://patzaw.github.io/TKCat/reference/read_parquetMDB.md).
  A parquetMDB is similar to a fileMDB but columns are typed according
  to the data model, the exact dimensions of the tables are read from
  the metadata of the files
  ([`dims()`](https://patzaw.github.io/TKCat/reference/dims.md)) and
  filters are applied when reading the files
  ([`filter()`](https://dplyr.tidyverse.org/reference/filter.html),
  [`filter_with_tables()`](https://patzaw.github.io/TKCat/reference/filter_with_tables.md),
  [`filter_mdb_matrix()`](https://patzaw.github.io/TKCat/reference/filter_mdb_matrix.md)).
- New
  [`as_parquetMDB()`](https://patzaw.github.io/TKCat/reference/as_parquetMDB.md)
  function to write any MDB in parquet files. Text files of a fileMDB
  are converted without loading the data in R. A parquetMDB can be
  converted with
  [`as_fileMDB()`](https://patzaw.github.io/TKCat/reference/as_fileMDB.md),
  [`as_memoMDB()`](https://patzaw.github.io/TKCat/reference/as_memoMDB.md)
  and
  [`as_chMDB()`](https://patzaw.github.io/TKCat/reference/as_chMDB.md).
- New
  [`scan_MDBs()`](https://patzaw.github.io/TKCat/reference/scan_MDBs.md)
  function scanning a directory for fileMDB and parquetMDB.
  [`scan_fileMDBs()`](https://patzaw.github.io/TKCat/reference/scan_fileMDBs.md)
  is deprecated.
- [`read_KMR()`](https://patzaw.github.io/TKCat/reference/read_KMR.md)
  reads KMR written in text or parquet files.
- [`data_files()`](https://patzaw.github.io/TKCat/reference/data_files.md)
  and
  [`data_file_size()`](https://patzaw.github.io/TKCat/reference/data_file_size.md)
  also support parquetMDB.
- The [arrow](https://arrow.apache.org/docs/r/) package is now imported.
- Tests relying on the testthat package have been added.
- Vignettes: parquetMDB are described in
  [`vignette("TKCat")`](https://patzaw.github.io/TKCat/articles/TKCat.md).
- Bug fixes:
  - Matrices without any value, row or column are now correctly read
    from text files (fileMDB):
    [`data_tables()`](https://patzaw.github.io/TKCat/reference/data_tables.md),
    [`heads()`](https://patzaw.github.io/TKCat/reference/heads.md),
    [`filter_mdb_matrix()`](https://patzaw.github.io/TKCat/reference/filter_mdb_matrix.md),
    [`filter_with_tables()`](https://patzaw.github.io/TKCat/reference/filter_with_tables.md)
    and
    [`as_fileMDB()`](https://patzaw.github.io/TKCat/reference/as_fileMDB.md).
  - Sparse matrices read from text files keep the last rows and columns
    when they do not have any value.
  - [`as_fileMDB()`](https://patzaw.github.io/TKCat/reference/as_fileMDB.md)
    supports MDB without any table and therefore metaMDB without
    relational table.
  - [`filter_mdb_matrix()`](https://patzaw.github.io/TKCat/reference/filter_mdb_matrix.md)
    keeps the dimensions of sparse matrices without any row or column.
  - [`dims()`](https://patzaw.github.io/TKCat/reference/dims.md) returns
    the “bytes” column for chMDB without any table.
  - [`as_fileMDB()`](https://patzaw.github.io/TKCat/reference/as_fileMDB.md)
    on a chMDB does not reduce the size of the batch after each table
    anymore.
  - `$.chMDB` is documented with chMDB instead of fileMDB.
- When creating a fileMDB, the first records confronted to the data
  model are now read by TKCat the same way as when getting the data.
- **Authorship**: the parquetMDB implementation, the related conversion
  functions,
  [`scan_MDBs()`](https://patzaw.github.io/TKCat/reference/scan_MDBs.md),
  their documentation and the tests added in this version were written
  by Claude (Anthropic’s AI model, Claude Code), under the supervision
  of the package maintainer.

## Version 1.3.1

- [`list_chMDB_timestamps()`](https://patzaw.github.io/TKCat/reference/list_chMDB_timestamps.md)
  now warns when several current timestamps are recorded for an MDB and
  keeps the most recent one as the “current” attribute.
- Vignettes: add a “References” section to
  [`vignette("TKCat-EndToEnd")`](https://patzaw.github.io/TKCat/articles/TKCat-EndToEnd.md).

## Version 1.3.0

CRAN release: 2026-10-20

- New
  [`chTKCat_mcp_server()`](https://patzaw.github.io/TKCat/reference/chTKCat_mcp_server.md)
  function: a read-only [MCP](https://modelcontextprotocol.io) server
  giving AI assistants (e.g. Claude Code, Claude Desktop) access to the
  MDBs of a chTKCat instance, their descriptions and their data models
  (see
  [`vignette("TKCat-MCP")`](https://patzaw.github.io/TKCat/articles/TKCat-MCP.md)).
- New
  [`chTKCat_mcp_http_server()`](https://patzaw.github.io/TKCat/reference/chTKCat_mcp_http_server.md)
  function: the same MCP server available to remote clients through HTTP
  (Streamable HTTP transport), with users authenticated by their chTKCat
  credentials. The vignette documents its deployment behind nginx.
- Bug correction: single quotes and backslashes in search terms are now
  escaped in
  [`search_MDB_tables()`](https://patzaw.github.io/TKCat/reference/search_MDB_tables.md)
  and
  [`search_MDB_fields()`](https://patzaw.github.io/TKCat/reference/search_MDB_fields.md)
  for chTKCat.

## Version 1.2.3

CRAN release: 2026-08-20

- Bug correction: order of index from datamodel in clickhouse now
  preserved

## Version 1.2.2

CRAN release: 2026-06-29

- Export
  [`ch_join_query()`](https://patzaw.github.io/TKCat/reference/ch_join_query.md)
  and
  [`ch_union_query()`](https://patzaw.github.io/TKCat/reference/ch_union_query.md)
  helpers for building ClickHouse `JOIN` and `UNION` queries from
  sub-queries (with roxygen2 documentation).

## Version 1.2.1

CRAN release: 2026-05-19

- Remove dependency to {base64enc} library.
- Remove dependency to {magrittr}: replace `%>%` with the native R pipe
  `|>` (requires R \>= 4.1).

## Version 1.2.0

- Move from {getPass} to {askpass} package to get input masked in
  positron.

### Changes in ClickHouse table creation

- LowCardinality: information taken from field comment containing
  ‘{ch_LowCardinality}’. It only applies to character data.

- ORDER BY:

  - The first index in the table data model
  - if no index, order by primary key
  - if no primary key, order by foreign keys
  - if none of the above take the first column
  - Matrices and Sparse Matrices are ordered as before on rows and/or
    columns

- INDEX:

  - Use all the indexes but the first one
  - character: TYPE bloom_filter(0.01) GRANULARITY 1
  - numeric or integer: TYPE minmax GRANULARITY 1
  - other data type: skip

- PROJECTION:

  - Projections are created with
    [`materialize_chMDB_projections()`](https://patzaw.github.io/TKCat/reference/materialize_chMDB_projections.md)
  - Projections are identifed in the comment of the table data model:
    ‘{ch_Projection:field1,field2…}’

- Large matrices (with more than 1000 columns) are now stored as a long
  pivoted table in ClickHouse: filtering is much more efficient this
  way.

## Version 1.1.15

- Correction of GRANTS

## Version 1.1.14

CRAN release: 2025-06-05

- Update queries for compatibility with ClickHouseHTTP version \>= 0.3.4
- Better handling of Rstudio hidden calls to `as.list` and `$`

## Version 1.1.13

- Avoid some nested joins in ClickHouse
- Correct query for listing MDBs
- Correct shiny explorer error with not populated MDB
- Update shiny explorer to show host_path in system tab
- Simplification of ClickHouse instantiation

## Version 1.1.12

CRAN release: 2025-03-17

- In RStudio, avoid calls to `as.list` during autocompletion on `chMDB`
  and `fileMDB` objects

## Version 1.1.11

CRAN release: 2024-07-03

- Fix of missing package anchors in doc

## Version 1.1.10

- Correct a bug in nullable sparse matrix in ClickHouse

## Version 1.1.9

- Correct a bug in
  [`manage_chTKCat_users()`](https://patzaw.github.io/TKCat/reference/manage_chTKCat_users.md)

## Version 1.1.8

CRAN release: 2024-05-23

- Correct a bug in time comparison in
  [`as_chMDB()`](https://patzaw.github.io/TKCat/reference/as_chMDB.md)
  function

## Version 1.1.7

CRAN release: 2024-05-08

- Documentation of knowledge management tools

## Version 1.1.6

- Consider timestamps equal when there are less than 60 seconds between
  them

## Version 1.1.5

- Format size in GB to avoid issue with JS render in DT \>= 0.32

## Version 1.1.4

- allow “’” character in login

## Version 1.1.3

- Correction of
  [`add_collection_member()`](https://patzaw.github.io/TKCat/reference/add_collection_member.md)

## Version 1.1.2

- [`has_km_spec()`](https://patzaw.github.io/TKCat/reference/has_km_spec.md)
  function
- [`db_reconnect()`](https://patzaw.github.io/TKCat/reference/db_reconnect.md)
  for knowledge: checks and improvements

## Version 1.1.1

- Debug column and row counts for matrices

## Version 1.1.0

- Implementation of knowledge management tools

## Version 1.0.9

- chMDBs size in bytes
- Improved [`dims()`](https://patzaw.github.io/TKCat/reference/dims.md)
  and size information

## Version 1.0.8

- Getting chMDB data model only
- Allow additional parameters in
  [`db_reconnect()`](https://patzaw.github.io/TKCat/reference/db_reconnect.md)
- Improved
  [`format.chTKCat()`](https://patzaw.github.io/TKCat/reference/format.chTKCat.md)

## Version 1.0.7

CRAN release: 2023-02-16

- Allow valid email as login in chTKCat

## Version 1.0.6

CRAN release: 2022-10-21

- Fix notes and warning from CRAN
- Fix overflow in sidebar of the explorer when the MDB name is too long
- Better management of indirect igraph suggest dependency in vignettes

## Version 1.0.5

- Alignment on ReDaMoR 0.7.0 changes
  ([\#2](https://github.com/patzaw/ReDaMoR/issues/2) fix)

## Version 1.0.4

### Corrections

- Fix warnings when calling icon()

## Version 1.0.3

CRAN release: 2022-06-07

### Corrections

- Bug fix in
  [`add_collection_member()`](https://patzaw.github.io/TKCat/reference/add_collection_member.md)
- Fix documentation in
  [`explore_MDBs()`](https://patzaw.github.io/TKCat/reference/explore_MDBs.md)

## Version 1.0.2

### New features

- `show_collection_members()` provides useful information about how to
  document collection members with the
  [`add_collection_member()`](https://patzaw.github.io/TKCat/reference/add_collection_member.md)
  function.

## Version 1.0.1

### Implementation changes

- Post-process data from ClickHouseHTTP to speed-up a little their
  access

## Version 1.0.0

### New features

- Change default DBI backend to ClickhouseHTTP.
- Allow selecting alternative driver. The 2 following are supported:
  `ClickhouseHTTP::ClickhouseHTTP()` and
  [`RClickhouse::clickhouse()`](https://rdrr.io/pkg/RClickhouse/man/ClickhouseDriver-class.html)

## Version 0.8.1

### Implementation hanges

- Avoid unnecessary data type conversions

## Version 0.8.0

### New features

- Expanding matrix support to the Matrix class from the Matrix package
  to support sparse matrices.

## Version 0.7.1

CRAN release: 2022-01-17

### New features

- Checks can be bypassed when creating memoMDB, fileMDB, chMDB and
  metaMDB (check=FALSE): it make the creation of the object faster but
  it should be used only when the user knows what she/he is doing with
  the data and the model.

### Implementation changes

- Display in
  [`explore_MDBs()`](https://patzaw.github.io/TKCat/reference/explore_MDBs.md):

  - maintainer is displayed in MDB table
  - markdown tags maintainer and title are rendered in MDB table

- `list_MDB.chTKCat()` filters DB based on ****MDB**** and
  ****Public**** tables

## Version 0.7.0

### New features

- Support versioning of tables in chMDB using timestamps.
- Support base64 data type.

## Version 0.6.2

### New features

- [`filter_mdb_matrix()`](https://patzaw.github.io/TKCat/reference/filter_mdb_matrix.md):
  Filter a matrix stored in an MDB

## Version 0.6.1

### New features

- Supporting matrix (ReDaMoR \>= 0.5.0)

## Version 0.6.0

### New features

- A user can be a data consumer (default) or a data provider (set the
  “provider” setting to TRUE). A data provider can create and manage a
  database.

## Version 0.5.6

- Correcting bug in setting chMDB collections
- More generic implementation of
  [`list_MDBs.chTKCat()`](https://patzaw.github.io/TKCat/reference/list_MDBs.md)
  and
  [`list_chMDB_users()`](https://patzaw.github.io/TKCat/reference/list_chMDB_users.md)
- Update user information
- Better management of GRANTs
- settings management when connecting and re-connecting
- Installation and initialization of ClickHouse is easier
- Shiny interface for user settings (contact and password)

## Version 0.5.5

- Correcting bug during initialization of collections in chTKCat
- Use
  [`DBI::dbAppendTable()`](https://dbi.r-dbi.org/reference/dbAppendTable.html)
  instead of
  [`DBI::dbWriteTable()`](https://dbi.r-dbi.org/reference/dbWriteTable.html)
- Better display of access rights in
  [`explore_MDBs()`](https://patzaw.github.io/TKCat/reference/explore_MDBs.md)
- Tested with Clickhouse 21.4.6

## Version 0.5.4

CRAN release: 2021-03-04

Corrections for CRAN

## Version 0.5.1

- `verbose` option in
  [`read_fileMDB()`](https://patzaw.github.io/TKCat/reference/read_fileMDB.md)
- Mentioning
  [`get_confrontation_report()`](https://patzaw.github.io/TKCat/reference/get_confrontation_report.md)
  in man pages.

## Version 0.5.0

### R

- Complete refactoring of code to make it more generic and flexible

### DESCRIPTION.json file

- [`readr::read_delim()`](https://readr.tidyverse.org/reference/read_delim.html)
  parameters are now provided within this file and named accordingly. A
  few default values are handled:
  - **delim delimiter**: `"\\t"`
  - **quoted_na**: `FALSE`

### Built-in collections

- BE-Collection.json has been updated:
  - **“\$schema”** is now required: `"TKCat_BE_collection_1.0"`
  - **\$id”** is now required
- Condition_Collection.json has been updated
  - **“\$schema”** is now required: `"TKCat_Condition_collection_1.0"`
  - **“\$id”** is now required
  - **“condition”** is now a required property of **“fields”** (in
    addition to “source” and “identifier”)
