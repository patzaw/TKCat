## Data models ----
DEFAULT_DATA_MODEL <- ReDaMoR::read_json_data_model(
  system.file(
    "ClickHouse",
    "Data-Model",
    "chTKCat-default-data-model.json",
    package = "TKCat"
  )
)

CHMDB_DATA_MODEL <- ReDaMoR::read_json_data_model(
  system.file(
    "ClickHouse",
    "Data-Model",
    "chTKCat-MDB-data-model.json",
    package = "TKCat"
  )
)

## Journal of a staged push: this table is not part of CHMDB_DATA_MODEL and
## exists in a chMDB only while a staged push is pending (see as_chMDB())
PUSH_TABLE <- "___Push___"

MGT_TABLES <- c(
  "___Timestamps___",
  "___Public___",
  "___MDBUsers___",
  PUSH_TABLE
)
