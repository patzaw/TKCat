###############################################################################@
#### chTKCat object ####
###############################################################################@

###############################################################################@
#' Connect to a ClickHouse TKCat instance
#'
#' @param host a character string specifying the host heberging the
#' database (default: localhost)
#' @param port an integer specifying the port on which the
#' database is listening (default: 9111)
#' @param user user name
#' @param password user password
#' @param settings list of
#' [Clickhouse
#' settings](https://clickhouse.com/docs/en/operations/settings/settings/)
#' @param ports a named list of available ports for accessing ClickHouse
#' (default: NULL; example: `c(Native=9101, HTTP=9111)`)
#' @param drv a DBI driver for connecting to ClickHouse
#' (default: [ClickHouseHTTP::ClickHouseHTTP()];
#' other supported driver: [RClickhouse::clickhouse()])
#' @param ... additional parameters for connection
#' (see [ClickHouseHTTP::dbConnect,ClickHouseHTTPDriver-method]
#' for the default driver)
#'
#' @return a chTKCat object
#'
#' @seealso [check_chTKCat()], [db_disconnect()], [db_reconnect()]
#'
#' @export
#'
chTKCat <- function(
  host = "localhost",
  port = 9111L,
  user = "default",
  password,
  settings = list(
    # Which part of the query can be read into RAM for parsing
    # (the remaining data for INSERT, if any, is read later)
    "max_query_size" = 1073741824,
    # Whether to use the cache of uncompressed blocks. Zero means FALSE.
    "use_uncompressed_cache" = 0,
    # Which replicas (among healthy replicas) to preferably send
    # a query to (on the first attempt) for distributed processing.
    "load_balancing" = "random",
    # Maximum memory usage for processing of single query.
    # Zero means unlimited.
    "max_memory_usage" = 0,
    # Enabling introspection functions for GRANT access. Zero means FALSE.
    "allow_introspection_functions" = 1,
    # Force joined subqueries and table functions to have aliases for correct
    # name qualification. Zero means FALSE.
    "joined_subquery_requires_alias" = 0,
    # Restriction on deleting tables in query time. The value 0 means that
    # you can delete all tables without any restrictions.
    "max_table_size_to_drop" = 0
  ),
  ports = NULL,
  drv = ClickHouseHTTP::ClickHouseHTTP(),
  ...
) {
  if (!class(drv) %in% c("ClickhouseDriver", "ClickHouseHTTPDriver")) {
    stop(
      "Only ClickhouseDriver from RClickhouse package",
      " and ClickHouseHTTPDriver from ClickHouseHTTP package",
      " are supported."
    )
  }

  if (missing(password)) {
    password <- askpass::askpass(
      sprintf("%s password (press escape or cancel if no password)", user)
    )
    if (is.null(password)) {
      password <- ""
    }
  }

  chcon <- DBI::dbConnect(
    drv = drv,
    host = host,
    port = port,
    user = user,
    password = ifelse(is.na(password), "", password),
    settings = settings,
    ...
  )

  if (!inherits(chcon, "ClickHouseHTTPConnection")) {
    for (s in names(settings)) {
      DBI::dbSendQuery(chcon, sprintf("SET %s='%s'", s, settings[[s]]))
    }
  }

  toRet <- list(
    chcon = chcon,
    settings = settings,
    ports = ports,
    drv = drv,
    cpar = list(...)
  )
  class(toRet) <- "chTKCat"

  toRet <- check_chTKCat(toRet, verbose = TRUE)

  return(toRet)
}


###############################################################################@
#' Check a [chTKCat] object
#'
#' @param x a [chTKCat] object
#' @param verbose a logical indicating if information messages should be
#' displayed.
#'
#' @return Invisible result: [chTKCat] object
#'
#' @export
#'
check_chTKCat <- function(x, verbose = FALSE) {
  stopifnot(is.chTKCat(x))
  toRet <- x
  con <- x$chcon

  ## Available tables in the default database ----
  defaultTables <- DBI::dbGetQuery(
    con,
    "SELECT name FROM system.tables WHERE database='default'",
    format = "TabSeparatedWithNamesAndTypes"
  )$name

  ## Available databases ----
  chMDBs <- list_MDBs(x, withInfo = FALSE)

  if (length(defaultTables) == 0 & length(chMDBs) == 0) {
    ## Not initialized
    toRet$init <- FALSE
    if (verbose) {
      message("Empty ClickHouse instance. Ready to be initialized.")
    }
  } else {
    ## Not a chTKCat
    if (
      any(
        !names(DEFAULT_DATA_MODEL) %in% defaultTables
      )
    ) {
      stop('Non-empty Clickhouse database and not a chTKCat')
    }

    ## User permissions
    ui <- try(
      DBI::dbGetQuery(
        con,
        sprintf(
          "SELECT admin, provider FROM default.Users WHERE login='%s'",
          con@user
        ),
        format = "TabSeparatedWithNamesAndTypes"
      ),
      silent = TRUE
    )
    if (inherits(ui, "try-error")) {
      ui <- DBI::dbGetQuery(
        con,
        sprintf(
          "SELECT admin FROM default.Users WHERE login='%s'",
          con@user
        ),
        format = "TabSeparatedWithNamesAndTypes"
      )
    }
    admin <- as.logical(ui$admin)
    if ("provider" %in% colnames(ui)) {
      provider <- as.logical(ui$provider)
    } else {
      provider <- as.logical(NA)
    }

    ## System information
    dbSys <- DBI::dbGetQuery(
      con,
      sprintf(
        "SELECT %s FROM default.System",
        ifelse(
          admin,
          "*",
          "name, instance, version, contact"
        )
      ),
      format = "Arrow"
    )
    if (
      any(
        !c("name", "instance", "version", "contact") %in% colnames(dbSys)
      ) ||
        nrow(dbSys) != 1
    ) {
      stop("Wrong System table in connected DB")
    }
    if (dbSys$name != "chTKCat") {
      stop("Not a chTKCat")
    }
    toRet$init <- TRUE
    toRet$instance <- dbSys[["instance"]]
    toRet$version <- dbSys[["version"]]
    toRet$contact <- dbSys[["contact"]]
    toRet$path <- dbSys[["path"]]
    toRet$admin <- admin
    toRet$provider <- provider
  }
  for (i in setdiff(
    intersect(names(x), names(toRet)),
    c("path", "admin", "provider")
  )) {
    if (!identical(x[[i]], toRet[[i]])) {
      print(toRet)
      stop(sprintf('Incoherent "%s" information', i))
    }
  }

  ## Check collection consistency ----
  rcols <- list_chTKCat_collections(x, withJson = TRUE)
  lcols <- list_local_collections(withJson = TRUE)
  for (col in rcols$title) {
    if (col %in% lcols$title) {
      lcol <- get_local_collection(title = col) |>
        jsonlite::fromJSON(simplifyVector = FALSE)
      rcol <- rcols |>
        dplyr::filter(.data$title == !!col) |>
        dplyr::pull("json") |>
        jsonlite::fromJSON(simplifyVector = FALSE)
      if (!identical(lcol, rcol)) {
        warning(
          sprintf(
            "Remote %s collection is different from the local version.",
            col
          ),
          " Be careful when manipulating members of this collection."
        )
      }
    } else {
      rcol <- rcols |>
        dplyr::filter(.data$title == !!col) |>
        dplyr::pull("json")
      import_local_collection(rcol)
    }
  }
  return(toRet)
}


###############################################################################@
#' Check the object is  a [chTKCat] object
#'
#' @param x any object
#'
#' @return A single logical: TRUE if x is a [chTKCat] object
#'
#' @export
#'
is.chTKCat <- function(x) {
  inherits(x, "chTKCat")
}


###############################################################################@
#' Format a [chTKCat] object for printing
#'
#' @param x a [chTKCat] object
#' @param ... not used
#'
#' @return A single character
#'
#' @export
#'
format.chTKCat <- function(x, ...) {
  toRet <- sprintf(
    "chTKCat on %s:%s",
    x$chcon@host,
    x$chcon@port
  )
  toRet <- paste(
    toRet,
    sprintf(
      "   - ClickHouse: %s",
      get_query(
        x,
        paste(
          "SELECT value FROM system.build_options ",
          "WHERE name='VERSION_DESCRIBE'"
        ),
        format = "TabSeparatedWithNamesAndTypes"
      )$value
    ),
    sep = "\n"
  )
  if (x$init) {
    toRet <- do.call(
      paste,
      c(
        list(
          toRet,
          sprintf("   - Instance: %s", x$instance),
          sprintf("   - Version: %s", x$version),
          sprintf("   - Instance contact: %s", x$contact),
          sprintf("   - User: %s", x$chcon@user),
          "",
          sprintf(
            "   - R DBI Driver: %s%s",
            class(x$drv),
            ifelse(
              is.null(attr(class(x$drv), "package")),
              "",
              sprintf(" (%s package)", attr(class(x$drv), "package"))
            )
          )
        ),
        lapply(names(x$cpar), function(p) {
          sprintf(
            "      + %s: %s",
            p,
            ifelse(
              (nchar(x$cpar[[p]]) + nchar(p)) > 72,
              paste0(substr(x$cpar[[p]], 1, 69 - nchar(p)), "..."),
              x$cpar[[p]]
            )
          )
        }),
        list(
          sep = "\n"
        )
      )
    )
    if (x$admin) {
      toRet <- paste(toRet, "ADMIN MODE", sep = "\n")
    }
  }
  return(toRet)
}


###############################################################################@
#' @export
#'
print.chTKCat <- function(x, ...) {
  cat(format(x, ...), "\n")
  invisible()
}


###############################################################################@
#'
#' @rdname db_disconnect
#' @method db_disconnect chTKCat
#'
#' @export
#'
db_disconnect.chTKCat <- function(x) {
  DBI::dbDisconnect(x[["chcon"]])
  invisible()
}

###############################################################################@
#'
#' @rdname db_reconnect
#' @method db_reconnect chTKCat
#'
#' @export
#'
db_reconnect.chTKCat <- function(x, user, password, ntries = 3, ...) {
  xn <- deparse(substitute(x))
  con <- x$chcon
  newPar <- list(...)
  newPar <- c(x$cpar[setdiff(names(x$cpar), names(newPar))], newPar)

  if (missing(user)) {
    user <- con@user
  }
  suppressWarnings(try(DBI::dbDisconnect(con), silent = TRUE))
  if (missing(password)) {
    ncon <- try(
      do.call(
        DBI::dbConnect,
        c(
          list(
            drv = x$drv,
            host = con@host,
            port = con@port,
            user = user,
            password = "",
            settings = x$settings
          ),
          newPar
        )
      ),
      silent = TRUE
    )
    n <- 0
    while (inherits(ncon, "try-error") & n < ntries) {
      password <- askpass::askpass(
        prompt = paste0(user, " password on ", con@host, ":", con@port)
      )
      if (is.null(password)) {
        stop("Canceled by the user")
      }
      ncon <- try(
        do.call(
          DBI::dbConnect,
          c(
            list(
              drv = x$drv,
              host = con@host,
              port = con@port,
              user = user,
              password = password,
              settings = x$settings
            ),
            newPar
          )
        ),
        silent = TRUE
      )
      n <- n + 1
    }
    if (inherits(ncon, "try-error")) {
      stop(as.character(ncon))
    }
  } else {
    ncon <- try(
      do.call(
        DBI::dbConnect,
        c(
          list(
            drv = x$drv,
            host = con@host,
            port = con@port,
            user = user,
            password = password,
            settings = x$settings
          ),
          newPar
        )
      ),
      silent = TRUE
    )
  }
  if (!inherits(ncon, "ClickHouseHTTPConnection")) {
    for (s in names(x$settings)) {
      DBI::dbSendQuery(ncon, sprintf("SET %s='%s'", s, x$settings[[s]]))
    }
  }

  nv <- x
  nv$chcon <- ncon
  nv$cpar <- newPar
  nv <- check_chTKCat(nv)
  assign(xn, nv, envir = parent.frame(n = 1))
  invisible(nv)
}


###############################################################################@
#'
#' @rdname get_hosts
#' @method get_hosts chTKCat
#'
#' @export
#'
get_hosts.chTKCat <- function(x, ...) {
  get_hosts(x$chcon)
}


###############################################################################@
#'
#' @param ... Additional parameters for [dbGetQuery()] function.
#' For the ClickHouseHTTP DBI, `format` can be set to "Arrow" (default) or
#' "TabSeparatedWithNamesAndTypes"
#' (see [ClickHouseHTTP::dbSendQuery,ClickHouseHTTPConnection,character-method])
#'
#' @rdname get_query
#' @method get_query chTKCat
#'
#' @export
#'
get_query.chTKCat <- function(x, query, ...) {
  DBI::dbGetQuery(x$chcon, query, ...) |>
    dplyr::as_tibble()
}


###############################################################################@
#'
#' @param dbNames the name of databases to focus on (default NULL ==> all)
#'
#' @rdname list_tables
#' @method list_tables chTKCat
#'
#' @export
#'
list_tables.chTKCat <- function(
  x,
  dbNames = NULL,
  ...
) {
  list_tables(x$chcon, dbNames = dbNames, ...)
}


###############################################################################@
#### DATABASE MANAGEMENT ####
###############################################################################@

.create_password <- function(login) {
  pw1 <- askpass::askpass(sprintf("Set %s password", login))
  if (is.null(pw1)) {
    stop("Canceled by the user")
  }
  if (pw1 == "") {
    stop("Password cannot be empty")
  }
  pw2 <- askpass::askpass(sprintf("Confirm %s password", login))
  if (is.null(pw2) || pw2 == "") {
    stop("Canceled by the user")
  }
  if (pw1 != pw2) {
    stop("Provided passwords are different")
  }
  return(pw1)
}

###############################################################################@
#' Initialize a chTKCat database
#'
#' The initialization can only be done locally (host="localhost")
#'
#' @param x a [chTKCat] object
#' @param instance instance name of the database
#' @param version version name of the database
#' @param path path to ClickHouse folder
#' @param login login of the primary administrator of the database
#' @param password password for the primary administrator of the database
#' @param contact contact information for the primary administrator of
#' the database
#'
#' @return a [chTKCat]
#'
#' @export
#'
init_chTKCat <- function(
  x,
  instance,
  version,
  path,
  login,
  password,
  contact
) {
  con <- x$chcon
  ## Check that ClickHouse is empty and ready for initialization ----
  check_chTKCat(x)
  if (con@host != "localhost") {
    stop("Initialisation can only be done for localhost instances")
  }
  defaultTables <- DBI::dbGetQuery(
    con,
    "SELECT name from system.tables WHERE database='default'",
    format = "TabSeparatedWithNamesAndTypes"
  )$name
  if ("System" %in% defaultTables) {
    stop("chTKCat already initialized")
  }
  stopifnot(
    is.character(instance),
    length(instance) == 1,
    !is.na(instance),
    is.character(version),
    length(version) == 1,
    !is.na(version),
    is.character(path),
    length(path) == 1,
    !is.na(path),
    is.character(contact),
    length(contact) == 1,
    !is.na(contact),
    is.character(login),
    length(login) == 1,
    !is.na(login),
    length(grep("[^[:alnum:]_]", login)) == 0
  )
  TKCAT_USERS <- file.path(path, "conf/users.xml")
  if (!file.exists(TKCAT_USERS)) {
    stop(sprintf("%s does not exist", TKCAT_USERS))
  }
  if (missing(password)) {
    password <- .create_password(login)
  }
  stopifnot(
    is.character(password),
    length(password) == 1
  )

  ## Create default tables ----
  mergeTrees_from_RelDataModel(
    con,
    "default",
    DEFAULT_DATA_MODEL
  )
  ch_insert(
    con,
    "default",
    "System",
    value = dplyr::tibble(
      name = "chTKCat",
      instance = as.character(instance),
      version = as.character(version),
      contact = as.character(contact),
      path = as.character(path)
    )
  )
  x$init <- TRUE
  x$admin <- TRUE

  ## Create admin user ----
  create_chTKCat_user(
    x,
    login = login,
    password = password,
    contact = contact,
    admin = TRUE
  )
  db_disconnect(x)
  uf <- xml2::read_xml(TKCAT_USERS)
  users <- xml2::xml_children(uf)[which(
    xml2::xml_name(xml2::xml_children(uf)) == "users"
  )]
  if (length(users) != 1) {
    stop("Cannot find <users> in users.xml config")
  }
  xml2::xml_replace(users, xml2::read_xml("<users></users>"))
  xml2::write_xml(uf, file = TKCAT_USERS)
  Sys.sleep(3)
  x <- do.call(
    chTKCat,
    c(
      list(
        host = con@host,
        port = con@port,
        user = login,
        password = password,
        settings = x$settings,
        ports = x$ports,
        drv = x$drv
      ),
      x$cpar
    )
  )
  con <- x$chcon

  ## Create default user ----
  create_chTKCat_user(
    x,
    login = "default",
    password = NA,
    contact = NA,
    admin = FALSE
  )

  ## Finalize ----
  return(check_chTKCat(x))
}


###############################################################################@
#' List [chTKCat] user
#'
#' @param x a [chTKCat] object
#'
#' @return A tibble with 3 columns:
#' - login: user login
#' - contact: user contact information
#' - admin: if the user is an admin of the chTKCat object
#'
#' @export
#'
list_chTKCat_users <- function(x) {
  stopifnot(
    is.chTKCat(x)
  )
  con <- x$chcon
  uf <- DBI::dbGetQuery(
    con,
    paste(
      "SELECT name FROM system.columns",
      "WHERE database='default' AND table='Users'"
    ),
    format = "TabSeparatedWithNamesAndTypes"
  ) |>
    dplyr::pull("name")
  toRet <- DBI::dbGetQuery(
    con,
    sprintf(
      "SELECT %s FROM default.Users",
      ifelse(
        x$admin,
        "*",
        paste(intersect(uf, c("login", "admin", "provider")), collapse = ", ")
      )
    ),
    format = "Arrow"
  ) |>
    dplyr::as_tibble()
  if ("admin" %in% colnames(toRet)) {
    toRet$admin <- as.logical(toRet$admin)
  }
  if ("provider" %in% colnames(toRet)) {
    toRet$provider <- as.logical(toRet$provider)
  }
  return(toRet)
}


###############################################################################@
#' Create a chTKCat user
#'
#' @param x a [chTKCat] object
#' @param login user login
#' @param password user password (NA ==> no password)
#' @param contact contact information (can be NA)
#' @param admin a logical indicating if the user is an admin of the chTKCat
#' instance
#' @param admin a logical indicating if the user is an admin of the chTKCat
#' instance (default: TRUE)
#' @param provider a logical indicating if the user is data provider (TRUE)
#' or a data consumer (FALSE: default). If admin
#' is set to TRUE provider will be set to TRUE
#'
#' @return No return value, called for side effects
#'
#' @export
create_chTKCat_user <- function(
  x,
  login,
  password,
  contact,
  admin = FALSE,
  provider = admin
) {
  contact <- as.character(contact)
  valid_email <- function(x) {
    toRet <- rep(FALSE, length(x))
    toRet[grep(
      "^[[:alnum:].!#$%&'*+/=?^_`{|}~-]+@[[:alnum:]-]+(?:[.][[:alnum:]-]+)*$",
      x
    )] <- TRUE
    return(toRet)
  }
  stopifnot(
    is.chTKCat(x),
    is.character(login),
    length(login) == 1,
    !is.na(login),
    valid_email(login) || length(grep("[^[:alnum:]_]", login)) == 0,
    is.character(contact),
    length(contact) == 1,
    is.logical(admin),
    length(admin) == 1,
    !is.na(admin),
    is.logical(provider),
    length(provider) == 1,
    !is.na(provider)
  )
  if (!x$admin) {
    stop("Only chTKCat admin can add users")
  }
  if (missing(password)) {
    password <- .create_password(login)
  }
  password <- as.character(password)
  stopifnot(
    is.character(password),
    length(password) == 1
  )
  con <- x$chcon
  ## Create the user in ClickHouse ----
  elogin <- gsub("'", "\\\\'", login)
  DBI::dbSendQuery(
    con,
    sprintf(
      "CREATE USER '%s' %s",
      elogin,
      ifelse(
        is.na(password),
        "IDENTIFIED WITH no_password",
        sprintf("IDENTIFIED BY '%s'", password)
      )
    )
  )

  ## Register the user ----
  if (admin) {
    provider <- TRUE
  }
  ch_insert(
    con,
    "default",
    "Users",
    dplyr::tibble(
      login = login,
      contact = as.character(contact),
      admin = admin,
      provider = provider
    )
  )

  ## Grant access ----
  if (admin) {
    DBI::dbSendQuery(
      con,
      sprintf(
        "GRANT ALL ON *.* TO '%s' WITH GRANT OPTION",
        elogin
      )
    )
  } else {
    DBI::dbSendQuery(
      con,
      sprintf(
        "REVOKE ALL ON *.* FROM '%s'",
        elogin
      )
    )

    if (provider) {
      DBI::dbSendQuery(
        con,
        sprintf(
          paste(
            "GRANT SELECT,",
            " CREATE DATABASE, CREATE TABLE, DROP TABLE, ALTER, INSERT",
            " ON *.* TO '%s' WITH GRANT OPTION"
          ),
          elogin
        )
      )

      DBI::dbSendQuery(
        con,
        sprintf(
          "REVOKE ALL ON default.* FROM '%s'",
          elogin
        )
      )
      DBI::dbSendQuery(
        con,
        sprintf(
          "REVOKE ALL ON system.* FROM '%s'",
          elogin
        )
      )
    }

    DBI::dbSendQuery(
      con,
      sprintf("GRANT SHOW DATABASES ON *.* TO '%s'", elogin)
    )
    DBI::dbSendQuery(
      con,
      sprintf("GRANT SHOW TABLES ON *.* TO '%s'", elogin)
    )
    DBI::dbSendQuery(
      con,
      sprintf("GRANT SHOW COLUMNS ON *.* TO '%s'", elogin)
    )
    DBI::dbSendQuery(
      con,
      sprintf(
        paste(
          "GRANT SELECT(name, instance, version, contact)",
          "ON default.System TO '%s'"
        ),
        elogin
      )
    )
    DBI::dbSendQuery(
      con,
      sprintf("GRANT SELECT ON default.Collections TO '%s'", elogin)
    )
    DBI::dbSendQuery(
      con,
      sprintf(
        "GRANT SELECT(login, admin, provider) ON default.Users TO '%s'",
        elogin
      )
    )
    DBI::dbSendQuery(
      con,
      sprintf(
        "GRANT SELECT(value, name) ON system.build_options TO '%s'",
        elogin
      )
    )
  }
  for (db in list_MDBs(x, withInfo = TRUE)$name) {
    update_chMDB_grants(x, db)
  }

  invisible()
}

###############################################################################@
#' Change chTKCat password
#'
#' @param x a [chTKCat] object
#' @param login user login
#' @param password new user password
#'
#' @return No return value, called for side effects
#'
#' @export
change_chTKCat_password <- function(
  x,
  login,
  password
) {
  stopifnot(
    is.chTKCat(x),
    is.character(login),
    length(login) == 1,
    !is.na(login)
  )
  if (!x$admin) {
    stop("Only chTKCat admin can change user information")
  }
  if (!login %in% list_chTKCat_users(x)$login) {
    stop("The user does not exist")
  }

  if (missing(password)) {
    password <- .create_password(login)
  }
  password <- as.character(password)
  stopifnot(
    is.character(password),
    length(password) == 1
  )
  con <- x$chcon
  ## Alter the user in ClickHouse ----
  elogin <- gsub("'", "\\\\'", login)
  DBI::dbSendQuery(
    con,
    sprintf(
      "ALTER USER '%s' %s",
      elogin,
      ifelse(
        is.na(password),
        "IDENTIFIED WITH no_password",
        sprintf("IDENTIFIED BY '%s'", password)
      )
    )
  )

  invisible()
}

###############################################################################@
#' Update a chTKCat user information
#'
#' @param x a [chTKCat] object
#' @param login user login
#' @param contact contact information (can be NA)
#' @param admin a logical indicating if the user is an admin of the chTKCat
#' instance
#' @param provider a logical indicating if the user is data provider (TRUE)
#' or a data consumer (FALSE: default)
#'
#' @return No return value, called for side effects
#'
#' @export
update_chTKCat_user <- function(
  x,
  login,
  contact,
  admin,
  provider
) {
  stopifnot(
    is.chTKCat(x),
    is.character(login),
    length(login) == 1,
    !is.na(login)
  )
  if (!x$admin) {
    stop("Only chTKCat admin can change user information")
  }
  if (!login %in% list_chTKCat_users(x)$login) {
    stop("The user does not exist")
  }

  if (!missing(contact) || !missing(admin) || !missing(provider)) {
    con <- x$chcon

    new_val <- get_query(
      x,
      sprintf("SELECT * FROM default.Users WHERE login='%s'", login),
      format = "Arrow"
    )
    new_val$admin <- as.logical(new_val$admin)
    new_val$provider <- as.logical(new_val$provider)

    ## Contact information ----
    if (!missing(contact)) {
      contact <- as.character(contact)
      stopifnot(is.character(contact), length(contact) == 1)
      new_val$contact <- contact
    }

    ## Admin right ----
    updateGrants <- FALSE
    if (!missing(provider)) {
      stopifnot(is.logical(provider), length(provider) == 1, !is.na(provider))
      new_val$provider <- provider
      updateGrants <- TRUE
    }
    if (!missing(admin)) {
      stopifnot(is.logical(admin), length(admin) == 1, !is.na(admin))
      new_val$admin <- admin
      if (admin) {
        new_val$provider <- TRUE
      }
      updateGrants <- TRUE
    }
    provider <- new_val$provider
    admin <- new_val$admin

    ## Update the value in 2 steps because of issues with Clickhouse UPDATE
    DBI::dbSendQuery(
      con,
      sprintf(
        "ALTER TABLE default.Users DELETE WHERE login='%s'",
        login
      )
    )
    ch_insert(con, "default", "Users", new_val)

    ## Update GRANTs if necessary ----
    elogin <- gsub("'", "\\\\'", login)
    if (updateGrants) {
      if (admin) {
        DBI::dbSendQuery(
          con,
          sprintf(
            "GRANT ALL ON *.* TO '%s' WITH GRANT OPTION",
            elogin
          )
        )
      } else {
        DBI::dbSendQuery(
          con,
          sprintf(
            "REVOKE ALL ON *.* FROM '%s'",
            elogin
          )
        )

        if (provider) {
          DBI::dbSendQuery(
            con,
            sprintf(
              paste(
                "GRANT SELECT,",
                " CREATE DATABASE, CREATE TABLE, DROP TABLE,",
                " ALTER, INSERT",
                " ON *.* TO '%s' WITH GRANT OPTION"
              ),
              elogin
            )
          )

          DBI::dbSendQuery(
            con,
            sprintf(
              "REVOKE ALL ON default.* FROM '%s'",
              elogin
            )
          )
          DBI::dbSendQuery(
            con,
            sprintf(
              "REVOKE ALL ON system.* FROM '%s'",
              elogin
            )
          )
        }

        DBI::dbSendQuery(
          con,
          sprintf("GRANT SHOW DATABASES ON *.* TO '%s'", elogin)
        )
        DBI::dbSendQuery(
          con,
          sprintf("GRANT SHOW TABLES ON *.* TO '%s'", elogin)
        )
        DBI::dbSendQuery(
          con,
          sprintf("GRANT SHOW COLUMNS ON *.* TO '%s'", elogin)
        )
        DBI::dbSendQuery(
          con,
          sprintf(
            paste(
              "GRANT SELECT(name, instance, version, contact)",
              "ON default.System TO '%s'"
            ),
            elogin
          )
        )
        DBI::dbSendQuery(
          con,
          sprintf("GRANT SELECT ON default.Collections TO '%s'", elogin)
        )
        DBI::dbSendQuery(
          con,
          sprintf(
            "GRANT SELECT(login, admin, provider) ON default.Users TO '%s'",
            elogin
          )
        )
        DBI::dbSendQuery(
          con,
          sprintf(
            "GRANT SELECT(value, name) ON system.build_options TO '%s'",
            elogin
          )
        )
      }
      for (db in list_MDBs(x, withInfo = TRUE)$name) {
        update_chMDB_grants(x, db)
      }
    }
  }

  invisible()
}

###############################################################################@
#' Drop a user from a [chTKCat] object
#'
#' @param x a [chTKCat] object
#' @param login login of the user to drop
#'
#' @return No return value, called for side effects
#'
#' @export
#'
drop_chTKCat_user <- function(x, login) {
  stopifnot(
    is.chTKCat(x),
    is.character(login),
    length(login) == 1,
    !is.na(login)
  )
  if (!x$admin) {
    stop("Only chTKCat admin can drop users")
  }
  if (!login %in% list_chTKCat_users(x)$login) {
    stop("The user does not exist")
  }
  con <- x$chcon
  if (login == con@user) {
    stop("You cannot drop yourself")
  }
  allDb <- list_MDBs(x, withInfo = FALSE)
  for (mdb in allDb) {
    remove_chMDB_user(x = x, login = login, mdb = mdb)
  }
  elogin <- gsub("'", "\\\\'", login)
  DBI::dbSendQuery(
    con,
    sprintf("ALTER TABLE default.Users DELETE WHERE login='%s'", elogin)
  )
  DBI::dbSendQuery(
    con,
    sprintf("DROP USER '%s'", elogin)
  )
  invisible()
}


###############################################################################@
#### chMDB MANAGEMENT ####
###############################################################################@

###############################################################################@
#'
#' @rdname list_MDBs
#' @method list_MDBs chTKCat
#'
#' @export
#'
list_MDBs.chTKCat <- function(x, withInfo = TRUE) {
  stopifnot(is.chTKCat(x))
  con <- x$chcon
  dbNames <- DBI::dbGetQuery(
    con,
    sprintf(
      "SELECT name, database FROM system.tables WHERE name IN ('%s')",
      paste(c("___MDB___", "___Public___"), collapse = "', '")
    ),
    format = "TabSeparatedWithNamesAndTypes"
  )
  if (nrow(dbNames) > 0) {
    dbNames <- dbNames |>
      dplyr::group_by(.data$database) |>
      dplyr::summarise(n = n()) |>
      dplyr::ungroup() |>
      dplyr::filter(.data$n == 2) |>
      dplyr::pull("database") |>
      setdiff(CH_RESERVED_DB)
  } else {
    dbNames <- character(0)
  }
  if (!withInfo) {
    return(dbNames)
  } else {
    accessLevels <- c("none", "read only", "write and read")
    if (length(dbNames) == 0) {
      toRet <- dplyr::tibble(
        name = character(),
        title = character(),
        description = character(),
        url = character(),
        version = character(),
        maintainer = character(),
        public = logical(),
        populated = logical(),
        access = factor(c(), levels = accessLevels),
        bytes = numeric(),
        total_size = character()
      )
    } else {
      dbSize <- list_tables(x) |>
        dplyr::filter(!is.na(.data$total_bytes)) |>
        dplyr::group_by(.data$database) |>
        dplyr::summarize(total_size = sum(.data$total_bytes))
      mdbDesc <- DBI::dbGetQuery(
        con,
        paste(
          'SELECT * FROM (',
          paste(
            sprintf(
              paste(
                "SELECT *, '%s' AS db FROM `%s`.___MDB___ ",
                " CROSS JOIN ",
                " (SELECT * FROM `%s`.___Public___) AS q12"
              ),
              dbNames,
              dbNames,
              dbNames
            ),
            collapse = " UNION ALL "
          ),
          ") AS q1 FULL JOIN ",
          " (SELECT database AS db, total_rows FROM system.tables ",
          " WHERE name='___Timestamps___') AS q2 USING db"
        ),
        format = "Arrow"
      ) |>
        dplyr::as_tibble() |>
        dplyr::mutate(
          public = as.logical(.data$public),
          populated = ifelse(
            is.na(.data$name),
            FALSE,
            .data$name == .data$db
          ),
          timestamps = ifelse(
            is.na(.data$total_rows),
            FALSE,
            .data$total_rows > 0
          )
        ) |>
        dplyr::select(-"name", -"total_rows") |>
        dplyr::rename("name" = "db") |>
        dplyr::arrange(.data$name)

      withTs <- mdbDesc$name[which(mdbDesc$timestamps)]
      if (length(withTs) > 0) {
        latestTS <- DBI::dbGetQuery(
          con,
          paste(
            sprintf(
              paste(
                "SELECT '%s' AS name, timestamp",
                " FROM `%s`.___Timestamps___",
                " ORDER BY timestamp DESC LIMIT 1"
              ),
              withTs,
              withTs
            ),
            collapse = " UNION ALL "
          ),
          format = "TabSeparatedWithNamesAndTypes"
        )
        mdbDesc <- dplyr::left_join(mdbDesc, latestTS, by = "name")
      } else {
        mdbDesc$latest <- NA
      }

      mdbUsers <- list_chMDB_users(x) |>
        dplyr::filter(.data$login == con@user)
      notInit <- setdiff(dbNames, mdbDesc$name)
      if (length(notInit) > 0) {
        mdbDesc <- dplyr::bind_rows(
          mdbDesc,
          dplyr::tibble(
            name = notInit,
            title = as.character(NA),
            description = as.character(NA),
            url = as.character(NA),
            version = as.character(NA),
            maintainer = as.character(NA),
            public = as.logical(NA),
            populated = FALSE
          )
        )
      }
      toRet <- mdbDesc |>
        dplyr::mutate(
          access = dplyr::case_when(
            !!x$admin ~ "write and read",
            .data$name %in% !!mdbUsers$db[which(!!mdbUsers$admin)] ~
              "write and read",
            .data$name %in% !!mdbUsers$db ~ "read only",
            !is.na(.data$public) & .data$public ~ "read only",
            is.na(.data$public) ~ as.character(NA),
            TRUE ~ "none"
          ) |>
            factor(levels = accessLevels)
        )
      toRet <- dplyr::left_join(toRet, dbSize, by = c("name" = "database"))
    }
    return(toRet)
  }
}


###############################################################################@
#'
#' @rdname search_MDB_tables
#' @method search_MDB_tables chTKCat
#'
#' @export
#'
search_MDB_tables.chTKCat <- function(x, searchTerm) {
  searchTerm <- .ch_escape_string(searchTerm)
  mdbs <- list_MDBs(x)
  selQueries <- paste(
    sprintf(
      "SELECT '%s' as resource, name, comment,",
      mdbs$name
    ),
    sprintf(
      "positionCaseInsensitive(name, '%s')>0 as s1,",
      searchTerm
    ),
    if (nchar(searchTerm) > 4) {
      sprintf(
        "ngramSearchCaseInsensitive(name, '%s') as s2,",
        searchTerm
      )
    } else {
      "0 as s2,"
    },
    sprintf(
      paste(
        "if(isNull(comment), 0, positionCaseInsensitive(comment, '%s')>0)",
        " as s3,"
      ),
      searchTerm
    ),
    if (nchar(searchTerm) > 4) {
      sprintf(
        paste(
          "if(",
          "isNull(comment), 0, ngramSearchCaseInsensitive(comment, '%s')",
          ")",
          " as s4,"
        ),
        searchTerm
      )
    } else {
      "0 as s4,"
    },
    "greatest(s4, greatest(s3, greatest(s2, s1))) as ms",
    sprintf("FROM `%s`.`___Tables___`", mdbs$name),
    "WHERE ms > 0"
  )
  query <- paste(selQueries, collapse = " UNION ALL ")
  toRet <- get_query(x, query, format = "Arrow") |>
    dplyr::arrange(dplyr::desc(.data$ms)) |>
    dplyr::select("resource", "name", "comment")
  return(toRet)
}


###############################################################################@
#'
#' @rdname search_MDB_fields
#' @method search_MDB_fields chTKCat
#'
#' @export
#'
search_MDB_fields.chTKCat <- function(x, searchTerm) {
  searchTerm <- .ch_escape_string(searchTerm)
  mdbs <- list_MDBs(x)
  selQueries <- paste(
    sprintf(
      paste(
        "SELECT '%s' as resource,",
        " table, name, type, nullable, unique, comment,"
      ),
      mdbs$name
    ),
    sprintf(
      "positionCaseInsensitive(name, '%s')>0 as s1,",
      searchTerm
    ),
    if (nchar(searchTerm) > 4) {
      sprintf(
        "ngramSearchCaseInsensitive(name, '%s') as s2,",
        searchTerm
      )
    } else {
      "0 as s2,"
    },
    sprintf(
      paste(
        "if(isNull(comment), 0, positionCaseInsensitive(comment, '%s')>0)",
        " as s3,"
      ),
      searchTerm
    ),
    if (nchar(searchTerm) > 4) {
      sprintf(
        paste(
          "if(",
          "isNull(comment), 0, ngramSearchCaseInsensitive(comment, '%s')",
          ")",
          " as s4,"
        ),
        searchTerm
      )
    } else {
      "0 as s4,"
    },
    "greatest(s4, greatest(s3, greatest(s2, s1))) as ms",
    sprintf("FROM `%s`.`___Fields___`", mdbs$name),
    "WHERE ms > 0"
  )
  query <- paste(selQueries, collapse = " UNION ALL ")
  toRet <- get_query(x, query, format = "Arrow") |>
    dplyr::arrange(dplyr::desc(.data$ms)) |>
    dplyr::select(
      "resource",
      "table",
      "name",
      "comment",
      "type",
      "nullable",
      "unique"
    ) |>
    dplyr::mutate(
      nullable = as.logical(.data$nullable),
      unique = as.logical(.data$unique)
    )
  return(toRet)
}


###############################################################################@
#' Create a database in a [chTKCat]
#'
#' @param x a [chTKCat] object
#' @param name the name of the new database
#' @param public if the database data are accessible to any user (default:FALSE)
#'
#' @return No return value, called for side effects
#'
#' @export
#'
create_chMDB <- function(x, name, public = FALSE) {
  stopifnot(
    is.chTKCat(x),
    is.character(name),
    length(name) == 1,
    !is.na(name)
  )
  if (!is.na(x$provider)) {
    if (!x$provider && !x$admin) {
      stop(paste(
        "Only chTKCat admin or data provider",
        "can create an MDB in ClickHouse"
      ))
    }
  } else {
    if (!x$admin) {
      stop("Only chTKCat admin can create an MDB in ClickHouse")
    }
  }
  if (name %in% list_MDBs(x, withInfo = FALSE)) {
    stop("The database exists already")
  }
  con <- x$chcon
  DBI::dbSendQuery(con, sprintf("CREATE DATABASE `%s`", name))
  mergeTrees_from_RelDataModel(
    con,
    name,
    CHMDB_DATA_MODEL
  )
  users <- list_chTKCat_users(x) |> dplyr::pull("login")
  add_chMDB_user(x, name, x$chcon@user, admin = TRUE)
  set_chMDB_access(x, name, public = public)
  invisible()
}


###############################################################################@
#' Drop a database from a [chTKCat]
#'
#' @param x a [chTKCat] object
#' @param name the name of the database to remove
#'
#' @return No return value, called for side effects
#'
#' @export
#'
drop_chMDB <- function(x, name) {
  stopifnot(
    is.chTKCat(x),
    is.character(name),
    length(name) == 1,
    !is.na(name)
  )
  if (!name %in% list_MDBs(x, withInfo = FALSE)) {
    stop("The database does not exist")
  }
  if (!x$admin) {
    stop("Only chTKCat admin can drop an MDB from ClickHouse")
  }
  con <- x$chcon
  DBI::dbSendQuery(con, sprintf("DROP DATABASE `%s`", name))
  ul <- list_chTKCat_users(x) |>
    dplyr::filter(!.data$admin)
  if ("provider" %in% colnames(ul)) {
    pl <- ul$login[which(ul$provider)]
    if (length(pl) > 0) {
      epl <- gsub("'", "\\\\'", pl)
      DBI::dbSendQuery(
        con,
        sprintf(
          paste(
            "GRANT SELECT,",
            " CREATE DATABASE, CREATE TABLE, DROP TABLE,",
            " ALTER, INSERT",
            " ON `%s`.* TO '%s' WITH GRANT OPTION"
          ),
          name,
          paste(epl, collapse = "', '")
        )
      )
    }
    cl <- ul$login[which(!ul$provider)]
  } else {
    cl <- ul$login
  }
  if (length(cl) > 0) {
    ecl <- gsub("'", "\\\\'", cl)
    DBI::dbSendQuery(
      con,
      sprintf(
        "REVOKE %s ON `%s`.* FROM '%s'",
        paste(CH_DB_STATEMENTS, collapse = ", "),
        name,
        paste(ecl, collapse = "', '")
      )
    )
  }
  invisible()
}

###############################################################################@
#' Update grants on tables in an MDB of a [chTKCat] object
#'
#' The update is done automatically based on user access.
#'
#' @param x a [chTKCat] object
#' @param mdb name of the modeled database
#'
#' @return No return value, called for side effects
#'
#' @export
#'
update_chMDB_grants <- function(x, mdb) {
  stopifnot(
    is.chTKCat(x),
    is.character(mdb),
    length(mdb) == 1,
    !is.na(mdb)
  )
  managedMdbs <- list_MDBs(x, withInfo = TRUE) |>
    dplyr::filter(.data$access == "write and read" & .data$name == !!mdb)
  if (!mdb %in% managedMdbs$name) {
    stop(sprintf("No admin permission on '%s' database", mdb))
  }
  con <- x$chcon

  ## User groups ----
  tkcUsers <- list_chTKCat_users(x)
  mdbUsers <- list_chMDB_users(x, mdb)
  adminUsers <- c(
    tkcUsers |> dplyr::filter(.data$admin) |> dplyr::pull("login"),
    mdbUsers |> dplyr::filter(.data$admin) |> dplyr::pull("login")
  ) |>
    unique()
  readUsers <- mdbUsers$login
  if (!is.na(managedMdbs$public) && managedMdbs$public) {
    readUsers <- c(readUsers, tkcUsers$login)
  }
  readUsers <- setdiff(unique(readUsers), adminUsers)
  others <- setdiff(tkcUsers$login, c(readUsers, adminUsers))

  eothers <- gsub("'", "\\\\'", others)
  ereadUsers <- gsub("'", "\\\\'", readUsers)
  eadminUsers <- gsub("'", "\\\\'", adminUsers)

  ## Revoke read access ----
  if (length(others) > 0) {
    DBI::dbSendQuery(
      con,
      sprintf(
        "REVOKE SELECT ON `%s`.* FROM '%s'",
        mdb,
        paste(eothers, collapse = "', '")
      )
    )
    modelTables <- names(CHMDB_DATA_MODEL)
    for (tn in modelTables) {
      DBI::dbSendQuery(
        con,
        sprintf(
          "GRANT SELECT ON `%s`.`%s` TO '%s'",
          mdb,
          tn,
          paste(eothers, collapse = "', '")
        )
      )
    }
  }

  ## Grant read access ----
  DBI::dbSendQuery(
    con,
    sprintf(
      "GRANT SELECT ON `%s`.* TO '%s'",
      mdb,
      paste(c(ereadUsers, eadminUsers), collapse = "', '")
    )
  )

  ## Revoke write access ----
  if (length(c(readUsers, others)) > 0) {
    DBI::dbSendQuery(
      con,
      sprintf(
        paste(
          "REVOKE CREATE TABLE, DROP TABLE, ALTER, INSERT",
          " ON `%s`.* FROM '%s'"
        ),
        mdb,
        paste(c(ereadUsers, eothers), collapse = "', '")
      )
    )
  }

  ## Grant write access ----
  DBI::dbSendQuery(
    con,
    sprintf(
      paste(
        "GRANT SELECT, CREATE TABLE, DROP TABLE, ALTER, INSERT",
        " ON `%s`.* TO '%s' WITH GRANT OPTION"
      ),
      mdb,
      paste(eadminUsers, collapse = "', '")
    )
  )

  invisible()
}


###############################################################################@
#' List instance timestamps of an MDB in [chTKCat]
#'
#' @param x a [chTKCat] object
#' @param name the name of the database
#'
#' @return A tibble with the instance of each table at each timestamp.
#' The "current" attribute indicate the current timestamp instance.
#' If there is no recorded timestamp, the function returns NULL.
#'
#' @export
#'
list_chMDB_timestamps <- function(x, name) {
  stopifnot(
    is.chTKCat(x),
    is.character(name),
    length(name) == 1,
    !is.na(name)
  )
  if (!name %in% list_MDBs(x, withInfo = FALSE)) {
    stop("The database does not exist")
  }
  allTables <- list_tables(x$chcon, dbNames = name)
  if (!"___Timestamps___" %in% allTables$name) {
    return(NULL)
  }
  toRet <- get_query(
    x,
    sprintf("SELECT * FROM `%s`.`___Timestamps___`", name),
    format = "TabSeparatedWithNamesAndTypes"
  )
  current <- toRet |>
    dplyr::filter(
      .data$instance == "___MDB___" & .data$table == "___MDB___"
    ) |>
    dplyr::pull("timestamp")
  if (length(current) == 0) {
    current <- NA
  }
  if (length(current) > 1) {
    warning("Several current timestamps. Check ClickHouse operations")
    current <- max(current, na.rm = TRUE)
  }
  attr(toRet, "current") <- current
  return(toRet)
}

###############################################################################@
#' Get instance timestamps of an MDB in [chTKCat]
#'
#' @param x a [chTKCat] object
#' @param name the name of the database
#'
#' @return A tibble with the instance "timestamp" and a logical indicating if
#' it's the "current" one or not.
#'
#' @export
#'
get_chMDB_timestamps <- function(x, name) {
  ts <- list_chMDB_timestamps(x, name)
  if (is.null(ts)) {
    return(NULL)
  }
  toRet <- dplyr::distinct(ts, .data$timestamp)
  if (is.na(attr(ts, "current"))) {
    toRet$current <- FALSE
  } else {
    toRet$current <- toRet$timestamp == attr(ts, "current")
  }
  toRet <- dplyr::arrange(toRet, dplyr::desc(.data$timestamp))
  return(toRet)
}


###############################################################################@
#' Set timestamp of the current version of an MDB in [chTKCat]
#'
#' @param x a [chTKCat] object
#' @param name the name of the database to affect
#' @param timestamp a single POSIXct value as a timestamp for
#' the chMDB instance.
#'
#' @return No return value, called for side effects
#'
#' @export
#'
set_chMDB_timestamp <- function(x, name, timestamp) {
  timestamp <- as.POSIXct(timestamp)
  stopifnot(
    is.chTKCat(x),
    inherits(timestamp, "POSIXct"),
    length(timestamp) == 1,
    !is.na(timestamp),
    is.character(name),
    length(name) == 1,
    !is.na(name)
  )
  dbl <- list_MDBs(x) |>
    dplyr::filter(.data$populated)
  if (!is.data.frame(dbl) || !name %in% dbl$name) {
    stop(sprintf(
      "%s does not exist in the provided chTKCat or is not populated",
      name
    ))
  }
  mdbTables <- c(
    setdiff(
      names(CHMDB_DATA_MODEL),
      MGT_TABLES
    ),
    get_query(
      x,
      sprintf("SELECT name FROM `%s`.`___Tables___`", name),
      format = "TabSeparatedWithNamesAndTypes"
    )$name
  )
  ntst <- dplyr::tibble(
    timestamp = timestamp,
    table = mdbTables,
    instance = mdbTables
  )

  ### Sub-tables ----
  sdtables <- get_query(
    x,
    sprintf(
      "SELECT table FROM `%s`.`___Fields___` WHERE type='row'",
      name
    ),
    format = "TabSeparatedWithNamesAndTypes"
  )$table |>
    unique()
  if (length(sdtables) > 0) {
    stables <- get_query(
      x,
      paste(
        sprintf(
          "SELECT '%s' as ref, table as subtab FROM `%s`.`%s`",
          sdtables,
          name,
          sdtables
        ),
        collapse = " UNION ALL "
      ),
      format = "TabSeparatedWithNamesAndTypes"
    )$subtab
    if (length(stables) > 0) {
      ntst <- rbind(
        ntst,
        dplyr::tibble(
          timestamp = timestamp,
          table = stables,
          instance = stables
        )
      )
    }
  }

  tst <- list_chMDB_timestamps(x, name)
  if (is.null(tst)) {
    mergeTree_from_RelTableModel(
      con = x$chcon,
      dbName = name,
      tm = CHMDB_DATA_MODEL$"___Timestamps___"
    )
    tst <- list_chMDB_timestamps(x, name)
  }
  current <- attr(tst, "current")
  if (!is.na(current)) {
    if (timestamp < current) {
      stop("Cannot set a timestamp earlier than the current one.")
    }
    toRm <- get_query(
      x,
      sprintf(
        "SELECT * FROM `%s`.`___Timestamps___` WHERE timestamp=%s",
        name,
        as.numeric(current)
      ),
      format = "TabSeparatedWithNamesAndTypes"
    )
    if (nrow(toRm) == 0) {
      stop("Error in timestamp encoding. Contact chTKCat admin.")
    }
    get_query(
      x,
      sprintf(
        "ALTER TABLE `%s`.`___Timestamps___` DELETE WHERE timestamp=%s",
        name,
        as.numeric(current)
      )
    )
  }
  ch_insert(
    con = x$chcon,
    dbName = name,
    tableName = "___Timestamps___",
    value = ntst
  )

  ## Update grants ----
  update_chMDB_grants(x, name)
}


###############################################################################@
#' Empty a chMDB in a [chTKCat]
#'
#' @param x a [chTKCat] object
#' @param name the name of the database to empty
#' @param timestamp timestamp of the instance to empty. If NA (default)
#' the current instance is emptied.
#'
#' @return No return value, called for side effects
#'
#' @export
#'
empty_chMDB <- function(
  x,
  name,
  timestamp = NA
) {
  .empty_chMDB(x = x, name = name, timestamp = timestamp)
}

.empty_chMDB <- function(
  x,
  name,
  timestamp = NA,
  .toKeep = character() ## For internal use only. A character vector
  ## indicating the tables to not drop
  ## (default: `character()`)
) {
  timestamp <- as.POSIXct(timestamp)
  stopifnot(
    is.chTKCat(x),
    is.character(name),
    length(name) == 1,
    !is.na(name),
    is.character(.toKeep),
    is.na(timestamp) || inherits(timestamp, "POSIXct"),
    length(timestamp) == 1
  )
  if (any(.toKeep %in% names(CHMDB_DATA_MODEL))) {
    stop("Cannot keep data model tables: don't put them in the .toKeep param")
  }
  if (!name %in% list_MDBs(x, withInfo = FALSE)) {
    stop("The database does not exist")
  }
  con <- x$chcon

  ## Matrix tables ----
  matTables <- get_query(
    x,
    sprintf(
      "SELECT DISTINCT table FROM `%s`.___Fields___ WHERE type='column'",
      name
    ),
    format = "TabSeparatedWithNamesAndTypes"
  )$table
  get_submat_tn <- function(n) {
    n <- intersect(n, matTables)
    if (length(n) == 0) {
      return(character())
    } else {
      return(
        get_query(
          x,
          paste(
            sprintf(
              "SELECT DISTINCT table FROM `%s`.`%s`",
              name,
              n
            ),
            collapse = " UNION ALL "
          ),
          format = "TabSeparatedWithNamesAndTypes"
        )$table
      )
    }
  }

  ## Identify tables to drop and tables to empty ----
  allTabInstances <- list_tables(con, name)$name
  tst <- list_chMDB_timestamps(x, name)
  if (is.null(tst) || nrow(tst) == 0) {
    if (!is.na(timestamp)) {
      stop("No timestamp available for this database")
    }
    toDrop <- setdiff(
      allTabInstances,
      MGT_TABLES
    )
    ### Keep tables to keep
    .toKeep <- unique(c(.toKeep, get_submat_tn(.toKeep)))
    toDrop <- setdiff(toDrop, .toKeep)
    reinit <- TRUE
  } else {
    if (is.na(timestamp) && is.na(attr(tst, "current"))) {
      toDrop <- setdiff(
        allTabInstances,
        c(tst$instance, MGT_TABLES)
      )
      ### Keep tables to keep
      .toKeep <- unique(c(.toKeep, get_submat_tn(.toKeep)))
      toDrop <- setdiff(toDrop, .toKeep)
      reinit <- TRUE
    } else {
      if (is.na(timestamp)) {
        timestamp <- attr(tst, "current")
      }
      if (!timestamp %in% tst$timestamp) {
        stop("The selected timestamp does not exist")
      }
      toDrop <- tst |>
        dplyr::filter(
          .data$timestamp == !!timestamp
        ) |>
        dplyr::pull("instance")
      .toKeep <- unique(c(
        .toKeep,
        tst$instance[which(tst$timestamp != timestamp)]
      ))
      ### Keep tables to keep
      .toKeep <- unique(c(.toKeep, get_submat_tn(.toKeep)))
      toDrop <- setdiff(toDrop, .toKeep)

      ### Clean timestamps ----
      get_query(
        x,
        sprintf(
          "ALTER TABLE `%s`.`___Timestamps___` DELETE WHERE timestamp=%s",
          name,
          as.numeric(timestamp)
        )
      )

      if (timestamp == attr(tst, "current")) {
        reinit <- TRUE
      } else {
        reinit <- FALSE
      }
    }
  }

  ## Remove tables and re-initialize if necessary ----
  for (tn in toDrop) {
    DBI::dbSendQuery(
      x$chcon,
      sprintf("DROP TABLE `%s`.`%s`", name, tn)
    )
  }
  if (reinit) {
    mergeTrees_from_RelDataModel(
      con,
      name,
      CHMDB_DATA_MODEL[setdiff(names(CHMDB_DATA_MODEL), MGT_TABLES)]
    )
  }

  ## Update grants ----
  update_chMDB_grants(x, name)

  Sys.sleep(5)
  invisible()
}


###############################################################################@
#' Archive a chMDB in a [chTKCat]
#'
#' @param x a [chTKCat] object
#' @param name the name of the database to archive
#' @param defaultTS a default timestamp value to use when not existing in
#' the DB (default: `as.POSIXct("1970-01-01 00:00.0", tz="UTC")`)
#'
#' @return No return value, called for side effects
#'
#' @export
#'
archive_chMDB <- function(
  x,
  name,
  defaultTS = as.POSIXct("1970-01-01 00:00.0", tz = "UTC")
) {
  .archive_chMDB(x = x, name = name, defaultTS = defaultTS)
}

.archive_chMDB <- function(
  x,
  name,
  defaultTS = as.POSIXct("1970-01-01 00:00.0", tz = "UTC"),
  .toKeep = character() ## A character vector indicating the
  ## tables to not archive (default: `character()`)
) {
  defaultTS <- as.POSIXct(defaultTS)
  stopifnot(
    is.chTKCat(x),
    is.character(name),
    length(name) == 1,
    !is.na(name),
    is.character(.toKeep),
    !is.na(defaultTS),
    inherits(defaultTS, "POSIXct"),
    length(defaultTS) == 1
  )
  if (any(.toKeep %in% names(CHMDB_DATA_MODEL))) {
    stop("Cannot keep data model tables: don't put them in the .toKeep param")
  }
  mdbl <- list_MDBs(x, withInfo = TRUE)
  if (!name %in% mdbl$name) {
    stop("The database does not exist")
  }
  con <- x$chcon
  if (!name %in% dplyr::pull(dplyr::filter(mdbl, .data$populated), "name")) {
    stop(sprintf("%s is not filled or has no current state", name))
  }

  ## Set timestamp when not existing ----
  tst <- list_chMDB_timestamps(x, name)
  if (is.null(tst) || is.na(attr(tst, "current"))) {
    set_chMDB_timestamp(x, name, defaultTS)
    tst <- list_chMDB_timestamps(x, name)
  }

  ## Archive tables ----
  toArchive <- c(
    names(CHMDB_DATA_MODEL),
    get_query(
      x,
      sprintf("SELECT name FROM `%s`.`___Tables___`", name),
      format = "TabSeparatedWithNamesAndTypes"
    )$name
  )
  toArchive <- tst |>
    dplyr::filter(
      .data$timestamp == attr(tst, "current"),
      .data$table %in% toArchive
    )
  toArchive$newInstance <- uuid::UUIDgenerate(n = nrow(toArchive))
  toArchive$newInstance <- ifelse(
    toArchive$table %in% .toKeep,
    toArchive$instance,
    toArchive$newInstance
  )
  toUpdate <- tst |>
    dplyr::filter(.data$instance %in% toArchive$instance) |>
    dplyr::left_join(
      toArchive[, c("instance", "newInstance")],
      by = "instance"
    ) |>
    dplyr::select("timestamp", "table", "instance" = "newInstance")
  if (nrow(toArchive) > 0) {
    get_query(
      x,
      sprintf(
        "ALTER TABLE `%s`.`___Timestamps___` DELETE WHERE instance IN (%s)",
        name,
        paste0("'", paste(unique(toArchive$instance), collapse = "', '"), "'")
      )
    )
    ch_insert(
      con = x$chcon,
      dbName = name,
      tableName = "___Timestamps___",
      value = toUpdate
    )
    for (i in 1:nrow(toArchive)) {
      if (toArchive$instance[i] != toArchive$newInstance[i]) {
        get_query(
          x,
          sprintf(
            "RENAME TABLE `%s`.`%s` TO `%s`.`%s`",
            name,
            toArchive$instance[i],
            name,
            toArchive$newInstance[i]
          )
        )
      }
    }
  }

  ## Prepare new instance ----
  mergeTrees_from_RelDataModel(
    con,
    name,
    CHMDB_DATA_MODEL[setdiff(
      names(CHMDB_DATA_MODEL),
      MGT_TABLES
    )]
  )

  ## Update grants ----
  update_chMDB_grants(x, name)

  Sys.sleep(5)
  invisible()
}

###############################################################################@
#' Unarchive a chMDB in a [chTKCat]
#'
#' @param x a [chTKCat] object
#' @param name the name of the database to archive
#'
#' @return No return value, called for side effects
#'
#' @export
#'
unarchive_chMDB <- function(x, name) {
  stopifnot(
    is.chTKCat(x),
    is.character(name),
    length(name) == 1,
    !is.na(name)
  )
  mdbl <- list_MDBs(x, withInfo = TRUE)
  if (!name %in% mdbl$name) {
    stop("The database does not exist")
  }
  con <- x$chcon

  if (name %in% dplyr::pull(dplyr::filter(mdbl, .data$populated), "name")) {
    stop(sprintf("%s is already unarchived", name))
  }
  tst <- list_chMDB_timestamps(x, name)
  if (is.null(tst)) {
    stop(sprintf("There is no available archive for %s", name))
  }
  if (!is.na(attr(tst, "current"))) {
    stop(sprintf("%s is already unarchived", name))
  }

  current <- max(tst$timestamp)
  toUnarchive <- tst |>
    dplyr::filter(.data$timestamp == current)
  toUnarchive$newInstance <- toUnarchive$table
  toUpdate <- tst |>
    dplyr::filter(.data$instance %in% toUnarchive$instance) |>
    dplyr::left_join(
      toUnarchive[, c("instance", "newInstance")],
      by = "instance"
    ) |>
    dplyr::select("timestamp", "table", "instance" = "newInstance")

  if (nrow(toUnarchive) > 0) {
    get_query(
      x,
      sprintf(
        "ALTER TABLE `%s`.`___Timestamps___` DELETE WHERE instance IN (%s)",
        name,
        paste0(
          "'",
          paste(unique(toUnarchive$instance), collapse = "', '"),
          "'"
        )
      )
    )
    ch_insert(
      con = x$chcon,
      dbName = name,
      tableName = "___Timestamps___",
      value = toUpdate
    )
    for (tn in setdiff(names(CHMDB_DATA_MODEL), MGT_TABLES)) {
      get_query(x, sprintf("DROP TABLE `%s`.`%s`", name, tn))
    }
    for (i in 1:nrow(toUnarchive)) {
      if (toUnarchive$instance[i] != toUnarchive$newInstance[i]) {
        get_query(
          x,
          sprintf(
            "RENAME TABLE `%s`.`%s` TO `%s`.`%s`",
            name,
            toUnarchive$instance[i],
            name,
            toUnarchive$newInstance[i]
          )
        )
      }
    }
  }

  ## Update grants ----
  update_chMDB_grants(x, name)

  Sys.sleep(5)
  invisible()
}


###############################################################################@
## Staged push ----
##
## When a new instance of a populated chMDB is pushed with a timestamp
## (see as_chMDB()), the data are first uploaded in staging tables. Then the
## current instance is archived and the staging tables are promoted: this swap
## relies only on table renaming and on the update of the ___Timestamps___
## table. The whole operation is planned in a journal table (PUSH_TABLE)
## existing only during the push. Each table of the plan has 3 distinct names:
## its natural name, its staging name and its archive name. Therefore the
## state of each table can be derived from the existing table names and an
## interrupted push can be either completed or rolled back.

### Journal ----

.push_journal_exists <- function(x, name) {
  PUSH_TABLE %in% list_tables(x$chcon, dbNames = name)$name
}

.write_push_journal <- function(x, name, plan) {
  write_MergeTree(
    con = x$chcon,
    dbName = name,
    tableName = PUSH_TABLE,
    value = plan,
    rtypes = c(
      "timestamp" = "POSIXct",
      "started" = "POSIXct",
      "user" = "character",
      "table" = "character",
      "instance" = "character",
      "archive" = "character",
      "status" = "character"
    ),
    sortKey = "table"
  )
}

.mark_push_uploaded <- function(x, name) {
  j <- .read_push_journal(x, name)
  ch_insert(
    con = x$chcon,
    dbName = name,
    tableName = PUSH_TABLE,
    value = dplyr::tibble(
      timestamp = j$timestamp[1],
      started = j$started[1],
      user = j$user[1],
      table = "",
      instance = "",
      archive = "",
      status = "uploaded"
    )
  )
}

.read_push_journal <- function(x, name) {
  get_query(
    x,
    sprintf("SELECT * FROM `%s`.`%s`", name, PUSH_TABLE),
    format = "TabSeparatedWithNamesAndTypes"
  )
}

.drop_push_journal <- function(x, name) {
  get_query(
    x,
    sprintf("DROP TABLE IF EXISTS `%s`.`%s`", name, PUSH_TABLE)
  )
  invisible()
}

.push_plan <- function(x, name) {
  j <- .read_push_journal(x, name)
  list(
    plan = j[which(j$status == "planned"), ],
    uploaded = any(j$status == "uploaded"),
    timestamp = j$timestamp[1],
    started = j$started[1],
    user = j$user[1]
  )
}

## State of each table of a plan according to existing tables
.push_table_states <- function(plan, existing) {
  hasS <- plan$instance != ""
  hasA <- plan$archive != ""
  nat <- plan$table %in% existing
  stg <- hasS & plan$instance %in% existing
  arc <- hasA & plan$archive %in% existing
  dplyr::case_when(
    ## Table in the old and in the new instance
    hasS & hasA & nat & stg & !arc ~ "not swapped",
    hasS & hasA & !nat & stg & arc ~ "half swapped",
    hasS & hasA & nat & !stg & arc ~ "swapped",
    hasS & hasA & nat & !stg & !arc ~ "not staged",
    ## Table only in the new instance
    hasS & !hasA & !nat & stg ~ "not swapped",
    hasS & !hasA & nat & !stg ~ "swapped",
    hasS & !hasA & !nat & !stg ~ "not staged",
    ## Table only in the old instance
    !hasS & hasA & nat & !arc ~ "not swapped",
    !hasS & hasA & !nat & arc ~ "swapped",
    TRUE ~ "inconsistent"
  )
}

### Helpers ----

.sql_in <- function(v) {
  paste0("'", paste(unique(v), collapse = "', '"), "'")
}

.ts_num <- function(ts) {
  sprintf("%.0f", as.numeric(ts))
}

.rename_chTables <- function(x, name, from, to) {
  get_query(
    x,
    paste(
      "RENAME TABLE",
      paste(
        sprintf("`%s`.`%s` TO `%s`.`%s`", name, from, name, to),
        collapse = ", "
      )
    )
  )
  invisible()
}

## Synchronous deletion of records in the ___Timestamps___ table: the
## mutation must be finished before any other modification of this table.
.delete_chMDB_timestamps <- function(x, name, where) {
  get_query(
    x,
    sprintf(
      paste(
        "ALTER TABLE `%s`.`___Timestamps___` DELETE WHERE %s",
        "SETTINGS mutations_sync = 1"
      ),
      name,
      where
    )
  )
  invisible()
}

.get_chMDB_tst <- function(x, name) {
  tst <- suppressWarnings(list_chMDB_timestamps(x, name))
  if (is.null(tst)) {
    tst <- dplyr::tibble(
      timestamp = as.POSIXct(character()),
      table = character(),
      instance = character()
    )
    attr(tst, "current") <- as.POSIXct(NA)
  }
  return(tst)
}

## Sub-tables referenced by matrix tables.
## - fieldsInstance: the instance of the ___Fields___ table to consider
## - instMap: a named vector providing the instance of each table
.chMDB_subtables <- function(x, name, fieldsInstance, instMap, existing) {
  if (
    length(fieldsInstance) != 1 ||
      is.na(fieldsInstance) ||
      !fieldsInstance %in% existing
  ) {
    return(character())
  }
  mt <- get_query(
    x,
    sprintf(
      "SELECT DISTINCT table FROM `%s`.`%s` WHERE type='column'",
      name,
      fieldsInstance
    ),
    format = "TabSeparatedWithNamesAndTypes"
  )$table
  mi <- as.character(instMap[mt])
  mi <- mi[which(!is.na(mi) & mi %in% existing)]
  toRet <- character()
  for (i in mi) {
    st <- try(
      get_query(
        x,
        sprintf("SELECT DISTINCT table FROM `%s`.`%s`", name, i),
        format = "TabSeparatedWithNamesAndTypes"
      )$table,
      silent = TRUE
    )
    if (!inherits(st, "try-error")) {
      toRet <- c(toRet, st)
    }
  }
  return(unique(as.character(toRet)))
}

## All the tables referenced in a chMDB
.chMDB_table_refs <- function(x, name) {
  existing <- list_tables(x$chcon, dbNames = name)$name
  tst <- .get_chMDB_tst(x, name)

  ## Current instance: natural names
  natural <- character()
  if ("___Tables___" %in% existing) {
    natural <- get_query(
      x,
      sprintf("SELECT name FROM `%s`.`___Tables___`", name),
      format = "TabSeparatedWithNamesAndTypes"
    )$name
  }
  naturalSub <- .chMDB_subtables(
    x,
    name,
    "___Fields___",
    rlang::set_names(natural),
    existing
  )

  ## Timestamped instances
  instances <- unique(tst$instance)
  instancesSub <- character()
  uts <- unique(tst$timestamp)
  for (i in seq_along(uts)) {
    tsi <- tst[which(tst$timestamp == uts[i]), ]
    instancesSub <- c(
      instancesSub,
      .chMDB_subtables(
        x,
        name,
        tsi$instance[match("___Fields___", tsi$table)],
        rlang::set_names(tsi$instance, tsi$table),
        existing
      )
    )
  }

  ## Pending push
  pending <- pendingSub <- character()
  if (PUSH_TABLE %in% existing) {
    plan <- .push_plan(x, name)$plan
    pending <- setdiff(c(plan$table, plan$instance, plan$archive), "")
    staged <- plan[which(plan$instance != ""), ]
    pendingSub <- .chMDB_subtables(
      x,
      name,
      staged$instance[match("___Fields___", staged$table)],
      rlang::set_names(staged$instance, staged$table),
      existing
    )
  }

  list(
    existing = existing,
    tst = tst,
    natural = natural,
    naturalSub = naturalSub,
    instances = instances,
    instancesSub = unique(instancesSub),
    pending = pending,
    pendingSub = pendingSub
  )
}

## Number of seconds since the last modification of tables.
## NA is returned when it cannot be determined, for example when the user
## is not allowed to query the system.parts table.
.chMDB_last_write <- function(x, name, tables) {
  if (length(tables) == 0) {
    return(as.numeric(NA))
  }
  ages <- try(
    get_query(
      x,
      sprintf(
        paste(
          "SELECT count() AS n,",
          " dateDiff('second', max(modification_time), now()) AS age",
          " FROM system.parts WHERE database='%s' AND table IN (%s)",
          " UNION ALL ",
          "SELECT count() AS n,",
          " dateDiff('second', max(metadata_modification_time), now()) AS age",
          " FROM system.tables WHERE database='%s' AND name IN (%s)"
        ),
        name,
        .sql_in(tables),
        name,
        .sql_in(tables)
      ),
      format = "TabSeparatedWithNamesAndTypes"
    ),
    silent = TRUE
  )
  if (inherits(ages, "try-error")) {
    return(as.numeric(NA))
  }
  ages <- as.numeric(ages$age[which(ages$n > 0)])
  if (length(ages) == 0) {
    return(as.numeric(NA))
  }
  return(min(ages))
}

### Swap ----

## Archive the current instance and promote the staging tables of a pending
## push. Every step checks the state of the database and skips what is
## already done: the function can be called again after an interruption.
.swap_chMDB_instance <- function(
  x,
  name,
  defaultTS = as.POSIXct("1970-01-01 00:00.0", tz = "UTC")
) {
  pp <- .push_plan(x, name)
  if (!pp$uploaded) {
    stop("The upload of the pending push is not finished: it cannot be swapped")
  }
  plan <- pp$plan
  newTS <- pp$timestamp

  .swap_step_default_ts(x, name, plan, defaultTS)
  .swap_step_renames(x, name, plan)
  current <- attr(.get_chMDB_tst(x, name), "current")
  if (is.na(current) || current != newTS) {
    .swap_step_archive_rows(x, name, plan, newTS)
    .swap_step_delete_rows(x, name, plan, newTS)
    .swap_step_register(x, name, newTS)
  }
  update_chMDB_grants(x, name)
  .drop_push_journal(x, name)
  invisible()
}

## Step 1: set a default timestamp when the current instance does not have any
.swap_step_default_ts <- function(x, name, plan, defaultTS) {
  tst <- .get_chMDB_tst(x, name)
  existing <- list_tables(x$chcon, dbNames = name)$name
  states <- .push_table_states(plan, existing)
  if (
    is.na(attr(tst, "current")) &&
      all(states == "not swapped") &&
      !any(tst$instance %in% setdiff(plan$archive, ""))
  ) {
    set_chMDB_timestamp(x, name, defaultTS)
  }
  invisible()
}

## Step 2: rename the tables (data tables first)
.swap_step_renames <- function(x, name, plan) {
  existing <- list_tables(x$chcon, dbNames = name)$name
  plan$state <- .push_table_states(plan, existing)
  wrong <- plan$table[which(
    !plan$state %in% c("not swapped", "half swapped", "swapped")
  )]
  if (length(wrong) > 0) {
    stop(
      "Unexpected state of the following tables: ",
      paste(wrong, collapse = ", ")
    )
  }
  plan <- plan[order(plan$table %in% names(CHMDB_DATA_MODEL)), ]
  for (i in seq_len(nrow(plan))) {
    tn <- plan$table[i]
    sn <- plan$instance[i]
    an <- plan$archive[i]
    from <- to <- character()
    if (plan$state[i] == "not swapped") {
      if (an != "") {
        from <- c(from, tn)
        to <- c(to, an)
      }
      if (sn != "") {
        from <- c(from, sn)
        to <- c(to, tn)
      }
    }
    if (plan$state[i] == "half swapped") {
      from <- sn
      to <- tn
    }
    if (length(from) > 0) {
      .rename_chTables(x, name, from, to)
    }
  }
  invisible()
}

## Step 3: make the timestamps of the archived tables point to archive names.
## The former records are kept until step 4.
.swap_step_archive_rows <- function(x, name, plan, newTS) {
  tst <- .get_chMDB_tst(x, name) |>
    dplyr::select("timestamp", "table", "instance")
  arch <- plan[which(plan$archive != ""), ]
  toAdd <- tst |>
    dplyr::filter(
      .data$instance %in% arch$table,
      .data$timestamp != !!newTS
    ) |>
    dplyr::mutate(
      instance = arch$archive[match(.data$instance, arch$table)]
    ) |>
    dplyr::anti_join(tst, by = c("timestamp", "table", "instance"))
  if (nrow(toAdd) > 0) {
    ch_insert(
      con = x$chcon,
      dbName = name,
      tableName = "___Timestamps___",
      value = toAdd
    )
  }
  invisible()
}

## Step 4: remove the former timestamps records of the archived tables
.swap_step_delete_rows <- function(x, name, plan, newTS) {
  tst <- .get_chMDB_tst(x, name) |>
    dplyr::select("timestamp", "table", "instance")
  arch <- plan[which(plan$archive != ""), ]
  toRm <- tst |>
    dplyr::filter(
      .data$instance %in% arch$table,
      .data$timestamp != !!newTS
    )
  if (nrow(toRm) > 0) {
    ## Each record to remove must have been replaced first
    expected <- toRm |>
      dplyr::mutate(
        instance = arch$archive[match(.data$instance, arch$table)]
      ) |>
      dplyr::anti_join(tst, by = c("timestamp", "table", "instance"))
    if (nrow(expected) > 0) {
      stop("Archive timestamps are missing: timestamps are not modified")
    }
    .delete_chMDB_timestamps(
      x,
      name,
      sprintf(
        "instance IN (%s) AND timestamp != %s",
        .sql_in(arch$table),
        .ts_num(newTS)
      )
    )
  }
  current <- attr(.get_chMDB_tst(x, name), "current")
  if (!is.na(current)) {
    stop("The former instance is still referenced as the current one")
  }
  invisible()
}

## Step 5: register the new instance as the current one
.swap_step_register <- function(x, name, newTS) {
  set_chMDB_timestamp(x, name, newTS)
  invisible()
}

### Rollback ----

## Undo a pending push: restore the former instance as the current one and
## drop the staging tables. Like the swap, the function can be called again
## after an interruption.
.rollback_chMDB_push <- function(x, name) {
  pp <- .push_plan(x, name)
  plan <- pp$plan
  newTS <- pp$timestamp
  arch <- plan[which(plan$archive != ""), ]

  ## Timestamps ----
  tst <- .get_chMDB_tst(x, name)
  current <- attr(tst, "current")
  if (!is.na(current) && current == newTS) {
    stop(
      "The new instance is already registered as the current one:",
      " the push cannot be rolled back. Use the 'complete' action."
    )
  }
  tst <- dplyr::select(tst, "timestamp", "table", "instance")
  if (any(tst$timestamp == newTS)) {
    .delete_chMDB_timestamps(
      x,
      name,
      sprintf("timestamp = %s", .ts_num(newTS))
    )
  }
  toAdd <- tst |>
    dplyr::filter(.data$instance %in% arch$archive) |>
    dplyr::mutate(
      instance = arch$table[match(.data$instance, arch$archive)]
    ) |>
    dplyr::anti_join(tst, by = c("timestamp", "table", "instance"))
  if (nrow(toAdd) > 0) {
    ch_insert(
      con = x$chcon,
      dbName = name,
      tableName = "___Timestamps___",
      value = toAdd
    )
  }
  if (any(tst$instance %in% arch$archive)) {
    .delete_chMDB_timestamps(
      x,
      name,
      sprintf("instance IN (%s)", .sql_in(arch$archive))
    )
  }

  ## Tables ----
  existing <- list_tables(x$chcon, dbNames = name)$name
  plan$state <- .push_table_states(plan, existing)
  wrong <- plan$table[which(plan$state == "inconsistent")]
  if (length(wrong) > 0) {
    stop(
      "Unexpected state of the following tables: ",
      paste(wrong, collapse = ", ")
    )
  }
  for (i in seq_len(nrow(plan))) {
    tn <- plan$table[i]
    sn <- plan$instance[i]
    an <- plan$archive[i]
    from <- to <- character()
    if (plan$state[i] == "swapped") {
      if (sn != "") {
        from <- c(from, tn)
        to <- c(to, sn)
      }
      if (an != "") {
        from <- c(from, an)
        to <- c(to, tn)
      }
    }
    if (plan$state[i] == "half swapped") {
      from <- an
      to <- tn
    }
    if (length(from) > 0) {
      .rename_chTables(x, name, from, to)
    }
  }

  ## Drop staging tables ----
  refs <- .chMDB_table_refs(x, name)
  toDrop <- c(setdiff(plan$instance, ""), refs$pendingSub) |>
    intersect(refs$existing) |>
    setdiff(c(
      MGT_TABLES,
      names(CHMDB_DATA_MODEL),
      refs$natural,
      refs$naturalSub,
      refs$instances,
      refs$instancesSub
    ))
  for (tn in toDrop) {
    get_query(x, sprintf("DROP TABLE `%s`.`%s`", name, tn))
  }
  .drop_push_journal(x, name)
  invisible()
}

###############################################################################@
#' Check the consistency of a chMDB in a [chTKCat]
#'
#' This function does not modify the database. It reports:
#'
#' - a pending push: when a new instance of an MDB is pushed with a timestamp
#' (see [as_chMDB()]), the data are uploaded in staging tables before being
#' swapped with the current instance. If this operation has been interrupted
#' (e.g. the R session has been killed), the push is still pending and it must
#' be either rolled back or completed with [repair_chMDB()].
#' - inconsistencies between recorded timestamps and existing tables
#' - missing tables in the current instance
#' - orphan tables: tables which are not referenced by any instance of the MDB.
#'
#' @param x a [chTKCat] object
#' @param name the name of the database to check
#' @param verbose if TRUE (default) a summary of the checks is displayed
#'
#' @return An invisible list with the following elements:
#' - **name**: the name of the database
#' - **ok**: a logical indicating if the database is consistent
#' - **pending**: NULL or a list describing the pending push:
#' the "timestamp" of the new instance,
#' when it "started", the "user" who started it, if data are "uploaded",
#' the state of the "tables" and of the "timestamps", if the new instance is
#' "registered" as the current one, the number of seconds since the "last_write"
#' (NA if unknown) and the "actions" which can be applied with [repair_chMDB()].
#' - **issues**: a tibble with the "type" of issue, the "table" and a "detail".
#' Issues of type "info" are not inconsistencies.
#' - **orphans**: the names of the orphan tables
#'
#' @seealso [repair_chMDB()]
#'
#' @export
#'
check_chMDB <- function(x, name, verbose = TRUE) {
  stopifnot(
    is.chTKCat(x),
    is.character(name),
    length(name) == 1,
    !is.na(name)
  )
  if (!name %in% list_MDBs(x, withInfo = FALSE)) {
    stop("The database does not exist")
  }
  refs <- .chMDB_table_refs(x, name)
  existing <- refs$existing
  tst <- refs$tst
  current <- attr(tst, "current")
  issues <- dplyr::tibble(
    type = character(),
    table = character(),
    detail = character()
  )
  add_issues <- function(type, table, detail) {
    if (length(table) > 0) {
      issues <<- dplyr::bind_rows(
        issues,
        dplyr::tibble(
          type = type,
          table = as.character(table),
          detail = as.character(detail)
        )
      )
    }
  }

  ## Pending push ----
  pending <- NULL
  planTables <- character()
  swapping <- FALSE
  if (PUSH_TABLE %in% existing) {
    pp <- .push_plan(x, name)
    plan <- pp$plan
    planTables <- plan$table
    plan$state <- .push_table_states(plan, existing)
    arch <- plan[which(plan$archive != ""), ]
    registered <- !is.na(current) &&
      !is.na(pp$timestamp) &&
      current == pp$timestamp
    archRows <- any(tst$instance %in% arch$archive)
    oldRows <- any(
      tst$instance %in% arch$table & tst$timestamp != pp$timestamp
    )
    tsState <- dplyr::case_when(
      registered ~ "new instance registered",
      archRows & oldRows ~ "archive records inserted",
      archRows & !oldRows ~ "former records deleted",
      TRUE ~ "untouched"
    )
    swapping <- any(plan$state %in% c("half swapped", "swapped")) ||
      tsState != "untouched"
    actions <- character()
    if (!registered) {
      actions <- "rollback"
    }
    if (pp$uploaded) {
      actions <- c(actions, "complete")
    }
    pending <- list(
      timestamp = pp$timestamp,
      started = pp$started,
      user = pp$user,
      uploaded = pp$uploaded,
      tables = dplyr::select(plan, "table", "instance", "archive", "state"),
      timestamps = tsState,
      registered = registered,
      last_write = .chMDB_last_write(
        x,
        name,
        intersect(c(PUSH_TABLE, refs$pending, refs$pendingSub), existing)
      ),
      actions = actions
    )
  }

  ## Timestamps ----
  if (nrow(tst) > 0) {
    missInst <- tst[which(!tst$instance %in% existing), ]
    add_issues(
      "missing instance",
      missInst$instance,
      sprintf(
        "Instance of table '%s' at timestamp %s does not exist",
        missInst$table,
        format(missInst$timestamp, usetz = TRUE)
      )
    )
    dupl <- tst |>
      dplyr::distinct(.data$timestamp, .data$table, .data$instance) |>
      dplyr::count(.data$timestamp, .data$table) |>
      dplyr::filter(.data$n > 1, !.data$table %in% !!planTables)
    add_issues(
      "several instances",
      dupl$table,
      sprintf(
        "%s instances at timestamp %s",
        dupl$n,
        format(dupl$timestamp, usetz = TRUE)
      )
    )
    nbCur <- sum(tst$table == "___MDB___" & tst$instance == "___MDB___")
    if (nbCur > 1) {
      add_issues(
        "several current timestamps",
        "___MDB___",
        sprintf("%s timestamps refer to the current instance", nbCur)
      )
    }
    if (is.na(current) && !swapping) {
      add_issues(
        "info",
        "___MDB___",
        paste(
          "There is no current instance:",
          "the MDB is archived (see unarchive_chMDB())"
        )
      )
    }
  }

  ## Current instance ----
  if (!swapping) {
    missTab <- setdiff(refs$natural, existing)
    add_issues(
      "missing table",
      missTab,
      "Table of the current instance which does not exist"
    )
    missSub <- setdiff(refs$naturalSub, existing)
    add_issues(
      "missing table",
      missSub,
      "Sub-table of a matrix of the current instance which does not exist"
    )
  }

  ## Orphan tables ----
  orphans <- setdiff(
    existing,
    c(
      MGT_TABLES,
      names(CHMDB_DATA_MODEL),
      refs$natural,
      refs$naturalSub,
      refs$instances,
      refs$instancesSub,
      refs$pending,
      refs$pendingSub
    )
  )

  toRet <- list(
    name = name,
    ok = is.null(pending) &&
      sum(issues$type != "info") == 0 &&
      length(orphans) == 0,
    pending = pending,
    issues = issues,
    orphans = orphans
  )

  ## Summary ----
  if (verbose) {
    message(sprintf("Check of the '%s' chMDB", name))
    if (toRet$ok) {
      message("- No inconsistency found")
    }
    if (!is.null(pending)) {
      message(sprintf(
        "- Pending push of instance %s, started on %s by '%s'",
        format(pending$timestamp, usetz = TRUE),
        format(pending$started, usetz = TRUE),
        pending$user
      ))
      message(sprintf(
        "   - Upload: %s",
        ifelse(pending$uploaded, "complete", "NOT complete")
      ))
      stt <- table(pending$tables$state)
      message(sprintf(
        "   - Tables: %s",
        paste(sprintf("%s %s", stt, names(stt)), collapse = ", ")
      ))
      message(sprintf("   - Timestamps: %s", pending$timestamps))
      message(sprintf(
        "   - Last write: %s",
        ifelse(
          is.na(pending$last_write),
          "unknown (no access to the system.parts table)",
          sprintf("%s seconds ago", pending$last_write)
        )
      ))
      message(sprintf(
        "   - Possible actions with repair_chMDB(): %s",
        paste(sprintf("'%s'", pending$actions), collapse = " or ")
      ))
    }
    for (i in seq_len(nrow(issues))) {
      message(sprintf(
        "- %s: %s (%s)",
        issues$type[i],
        issues$table[i],
        issues$detail[i]
      ))
    }
    if (length(orphans) > 0) {
      message(sprintf(
        "- %s orphan table(s): %s",
        length(orphans),
        paste(utils::head(orphans, 10), collapse = ", ")
      ))
      if (length(orphans) > 10) {
        message("   ...")
      }
    }
  }
  invisible(toRet)
}

###############################################################################@
#' Repair a chMDB in a [chTKCat]
#'
#' This function corrects the inconsistencies identified by [check_chMDB()]
#' which can be safely corrected: an interrupted push (see [as_chMDB()])
#' and orphan tables. Other issues are only reported because the way to
#' correct them depends on what should be kept: see [empty_chMDB()],
#' [unarchive_chMDB()] or push the MDB again.
#'
#' @param x a [chTKCat] object
#' @param name the name of the database to repair
#' @param action the action to apply to a pending push: there is no default
#' value and it must be provided only if a push is pending.
#' - "rollback": the former instance is restored as the current one and the
#' staging tables are dropped.
#' - "complete": the former instance is archived and the new instance becomes
#' the current one. This action is available only if the upload was finished.
#' @param dropOrphans if TRUE, tables which are not referenced by any
#' instance of the MDB are dropped (default: FALSE)
#' @param force by default (FALSE), nothing is done if the tables to
#' modify have been written during the last 10 minutes, because a push might
#' still be running in another session. It is also the case when the time of
#' the last write cannot be determined: it requires to be allowed to query
#' the "system.parts" table of ClickHouse. Set to TRUE to proceed anyway,
#' after having checked that no push is running.
#'
#' @return The invisible result of [check_chMDB()] after repair.
#'
#' @seealso [check_chMDB()]
#'
#' @export
#'
repair_chMDB <- function(
  x,
  name,
  action,
  dropOrphans = FALSE,
  force = FALSE
) {
  stopifnot(
    is.chTKCat(x),
    is.character(name),
    length(name) == 1,
    !is.na(name),
    is.logical(dropOrphans),
    length(dropOrphans) == 1,
    !is.na(dropOrphans),
    is.logical(force),
    length(force) == 1,
    !is.na(force)
  )
  if (missing(action)) {
    action <- as.character(NA)
  } else {
    action <- match.arg(action, c("rollback", "complete"))
  }
  managed <- list_MDBs(x, withInfo = TRUE) |>
    dplyr::filter(.data$access == "write and read")
  if (!name %in% managed$name) {
    stop(sprintf("No admin permission on '%s' database", name))
  }
  ## When the time of the last write is unknown, tables are considered as
  ## recently written
  is_recent <- function(age) {
    is.na(age) || age < 600
  }
  when <- function(age) {
    ifelse(
      is.na(age),
      "at an unknown time",
      sprintf("%s seconds ago", age)
    )
  }
  chk <- check_chMDB(x, name)

  ## Pending push ----
  if (!is.null(chk$pending)) {
    possible <- paste(sprintf("'%s'", chk$pending$actions), collapse = " or ")
    if (is.na(action)) {
      stop("A push is pending. Choose an action: ", possible)
    }
    if (!action %in% chk$pending$actions) {
      stop(sprintf(
        "The '%s' action cannot be applied. Possible action: %s",
        action,
        possible
      ))
    }
    if (is_recent(chk$pending$last_write) && !force) {
      stop(
        sprintf(
          "Tables of the pending push were written %s:",
          when(chk$pending$last_write)
        ),
        " the push might still be running.",
        " Set force to TRUE to proceed anyway."
      )
    }
    if (action == "rollback") {
      message("Roll back the pending push")
      .rollback_chMDB_push(x, name)
    } else {
      message("Complete the pending push")
      .swap_chMDB_instance(x, name)
    }
    update_chMDB_grants(x, name)
    chk <- check_chMDB(x, name, verbose = FALSE)
  } else {
    if (!is.na(action)) {
      stop("There is no pending push: action must not be provided")
    }
  }

  ## Orphan tables ----
  if (dropOrphans && length(chk$orphans) > 0) {
    age <- .chMDB_last_write(x, name, chk$orphans)
    if (is_recent(age) && !force) {
      stop(
        sprintf("Orphan tables were written %s:", when(age)),
        " a push might still be running.",
        " Set force to TRUE to proceed anyway."
      )
    }
    message(sprintf("Drop %s orphan table(s)", length(chk$orphans)))
    for (tn in chk$orphans) {
      get_query(x, sprintf("DROP TABLE `%s`.`%s`", name, tn))
    }
  }

  message("After repair:")
  invisible(check_chMDB(x, name))
}


###############################################################################@
#' Is a chMDB public
#'
#' @param x a [chTKCat] object
#' @param mdb name of the modeled database
#'
#' @return A logical indicating if the chMDB is public or not.
#'
#' @export
#'
is_chMDB_public <- function(x, mdb) {
  stopifnot(
    is.chTKCat(x),
    is.character(mdb),
    length(mdb) == 1,
    !is.na(mdb)
  )
  if (!mdb %in% list_MDBs(x, withInfo = FALSE)) {
    stop("The database does not exist")
  }
  con <- x$chcon
  toRet <- DBI::dbGetQuery(
    con,
    sprintf("SELECT public from `%s`.___Public___", mdb),
    format = "TabSeparatedWithNamesAndTypes"
  ) |>
    dplyr::pull("public") |>
    as.logical()
  if (length(toRet) == 0) {
    toRet <- FALSE
  }
  return(toRet)
}


###############################################################################@
#' Set  chMDB access
#'
#' @param x a [chTKCat] object
#' @param mdb name of the modeled database
#' @param public if access is public
#'
#' @return No return value, called for side effects
#'
#' @export
#'
set_chMDB_access <- function(x, mdb, public) {
  stopifnot(
    is.chTKCat(x),
    is.character(mdb),
    length(mdb) == 1,
    !is.na(mdb),
    is.logical(public),
    length(public) == 1,
    !is.na(public)
  )
  if (!mdb %in% list_MDBs(x, withInfo = FALSE)) {
    stop("The database does not exist")
  }
  con <- x$chcon
  DBI::dbSendQuery(
    con,
    sprintf(
      "ALTER TABLE `%s`.___Public___ DELETE WHERE 1",
      mdb
    )
  )
  ch_insert(
    con,
    dbName = mdb,
    tableName = "___Public___",
    value = dplyr::tibble(public = public)
  )
  update_chMDB_grants(x, mdb)
  invisible()
}


###############################################################################@
#' List users of an MDB of a [chTKCat] object
#'
#' @param x a [chTKCat] object
#' @param mdbs names of the modeled databases.
#' If NULL (default), all the databases are considered.
#'
#' @return A tibble with 3 columns:
#' - user: the user login
#' - mdb: the name of the modeled database
#' - admin: if the user is an admin of the MDB
#'
#' @export
#'
list_chMDB_users <- function(x, mdbs = NULL) {
  stopifnot(
    is.chTKCat(x)
  )
  con <- x$chcon
  ## Check access ----
  allMdbs <- list_MDBs(x, withInfo = FALSE)
  mdbWithUsers <- DBI::dbGetQuery(
    con,
    "SELECT database FROM system.tables WHERE name='___MDBUsers___'",
    format = "TabSeparatedWithNamesAndTypes"
  ) |>
    dplyr::pull("database")
  if (is.null(mdbs)) {
    mdbs <- mdbWithUsers
  } else {
    stopifnot(
      is.character(mdbs),
      all(!is.na(mdbs)),
      length(mdbs) > 0
    )
    notIn <- setdiff(mdbs, allMdbs)
    if (length(notIn) > 0) {
      stop(sprintf(
        "The following mdbs do not exist: %s",
        paste(notIn, collapse = ", ")
      ))
    }
    withoutUsers <- setdiff(mdbs, mdbWithUsers)
    if (length(withoutUsers) > 0) {
      stop(sprintf(
        "The following mdbs have not any registered user: %s",
        paste(withoutUsers, collapse = ", ")
      ))
    }
  }
  if (length(mdbs) == 0) {
    toRet <- dplyr::tibble(
      db = character(),
      login = character(),
      admin = logical()
    )
  } else {
    toRet <- DBI::dbGetQuery(
      con,
      paste(
        sprintf(
          "SELECT '%s' as db, login, admin from `%s`.`___MDBUsers___`",
          mdbs,
          mdbs
        ),
        collapse = " UNION ALL "
      ),
      format = "TabSeparatedWithNamesAndTypes"
    ) |>
      dplyr::as_tibble() |>
      dplyr::mutate(admin = as.logical(.data$admin)) |>
      dplyr::arrange(.data$db, .data$admin, .data$login)
  }
  return(toRet)
}


###############################################################################@
#' Add a user to an MDB of a [chTKCat] object
#'
#' @param x a [chTKCat] object
#' @param mdb name of the modeled database
#' @param login login of the user to drop
#' @param admin if the user is an admin of the MDB
#'
#' @return No return value, called for side effects
#'
#' @export
#'
add_chMDB_user <- function(x, mdb, login, admin = FALSE) {
  stopifnot(
    is.chTKCat(x),
    is.character(login),
    length(login) == 1,
    !is.na(login),
    is.character(mdb),
    length(mdb) == 1,
    !is.na(mdb)
  )
  if (!mdb %in% list_MDBs(x, withInfo = FALSE)) {
    stop("The database does not exist")
  }
  if (!login %in% list_chTKCat_users(x)$login) {
    stop("The user does not exist")
  }
  if (login %in% list_chMDB_users(x, mdbs = mdb)$login) {
    stop(sprintf("%s is already registered for %s chMDB", login, mdb))
  }
  con <- x$chcon
  ch_insert(
    con,
    dbName = mdb,
    tableName = "___MDBUsers___",
    value = dplyr::tibble(login = login, admin = admin)
  )
  update_chMDB_grants(x, mdb)
  invisible()
}


###############################################################################@
#' Drop a user of an MDB of a [chTKCat] object
#'
#' @param x a [chTKCat] object
#' @param mdb name of the modeled database
#' @param login login of the user to drop
#'
#' @return No return value, called for side effects
#'
#' @export
#'
remove_chMDB_user <- function(x, mdb, login) {
  stopifnot(
    is.chTKCat(x),
    is.character(login),
    length(login) == 1,
    !is.na(login),
    is.character(mdb),
    length(mdb) == 1,
    !is.na(mdb)
  )
  if (!mdb %in% list_MDBs(x, withInfo = FALSE)) {
    stop("The database does not exist")
  }
  con <- x$chcon
  DBI::dbSendQuery(
    con,
    sprintf(
      "ALTER TABLE `%s`.___MDBUsers___ DELETE WHERE login='%s'",
      mdb,
      login
    )
  )
  update_chMDB_grants(x, mdb)
  invisible()
}


###############################################################################@
#' Get the metadata of an MDB from a [chTKCat] connection
#'
#' @param x a [chTKCat] object
#' @param dbName the name of the MDB
#' @param timestamp the timestamp of the instance to get.
#' Default=NA: get the current version.
#'
#' @return A list with the following elements:
#' - dbInfo: General information regarding the MDB
#' - dataModel: The data model
#' - collectionMembers: Members of different collections
#' - access: type of access to the MDB
#'
#' @seealso [get_MDB]
#'
#' @export
#'
get_chMDB_metadata <- function(x, dbName, timestamp = NA) {
  timestamp <- as.POSIXct(timestamp)
  stopifnot(
    is.chTKCat(x),
    is.na(timestamp) || inherits(timestamp, "POSIXct"),
    length(timestamp) == 1
  )
  dbl <- list_MDBs(x)
  if (!is.data.frame(dbl) || !dbName %in% dbl$name) {
    stop(sprintf(
      "%s does not exist in the provided chTKCat",
      dbName
    ))
  }
  access <- dplyr::filter(dbl, .data$name == !!dbName)$access
  tst <- list_chMDB_timestamps(x, dbName)
  if (is.null(tst) || nrow(tst) == 0) {
    tstToComplete <- TRUE
    if (!is.na(timestamp)) {
      stop("This MDB is not timestamped: timestamp must be NA")
    } else {
      if (!dplyr::filter(dbl, .data$name == !!dbName)$populated) {
        stop(sprintf("The %s is not populated yet", dbName))
      }
      tst <- dplyr::tibble(
        table = setdiff(names(CHMDB_DATA_MODEL), MGT_TABLES)
      ) |>
        dplyr::mutate(
          instance = .data$table
        )
    }
  } else {
    tstToComplete <- FALSE
    if (is.na(timestamp)) {
      if (is.na(attr(tst, "current"))) {
        stop("There is no current instance of the MDB: provide a timestamp")
      } else {
        timestamp <- attr(tst, "current")
      }
    }
    if (!timestamp %in% tst$timestamp) {
      stop("The selected timestamp does not exist")
    }
    tst <- tst |>
      dplyr::filter(.data$timestamp == !!timestamp)
  }

  ## Data model ----
  tsSelect <- function(table) {
    sprintf(
      "SELECT * FROM `%s`.`%s`",
      dbName,
      tst$instance[which(tst$table == table)]
    )
  }
  dbm <- list(
    tables = get_query(
      x,
      tsSelect("___Tables___"),
      format = "Arrow"
    ),
    fields = get_query(
      x,
      tsSelect("___Fields___"),
      format = "Arrow"
    ),
    primaryKeys = get_query(
      x,
      tsSelect("___PrimaryKeys___"),
      format = "TabSeparatedWithNamesAndTypes"
    ),
    foreignKeys = get_query(
      x,
      tsSelect("___ForeignKeys___"),
      format = "TabSeparatedWithNamesAndTypes"
    ),
    indexes = get_query(
      x,
      tsSelect("___Indexes___"),
      format = "TabSeparatedWithNamesAndTypes"
    )
  )
  dbm$fields$nullable <- as.logical(dbm$fields$nullable)
  dbm$fields$unique <- as.logical(dbm$fields$unique)
  dbm$indexes$unique <- as.logical(dbm$indexes$unique)
  for (mtn in c("indexes", "primaryKeys", "foreignKeys")) {
    if ("row_order" %in% colnames(dbm[[mtn]])) {
      dbm[[mtn]] <- dbm[[mtn]] |>
        dplyr::arrange(.data$row_order)
    }
  }
  dataModel <- ReDaMoR::fromDBM(dbm)

  ## DB information ----
  dbInfo <- as.list(get_query(
    x,
    tsSelect("___MDB___"),
    format = "Arrow"
  ))
  dbInfo <- c(dbInfo, list("timestamp" = as.POSIXct(timestamp)))

  ## Collection members ----
  collectionMembers <- get_query(
    x,
    tsSelect("___CollectionMembers___"),
    format = "TabSeparatedWithNamesAndTypes"
  ) |>
    dplyr::mutate(
      resource = dbName,
      static = as.logical(.data$static)
    ) |>
    dplyr::select(
      "collection",
      "cid",
      "resource",
      "mid",
      "table",
      "field",
      "static",
      "value",
      "type"
    )
  attr(collectionMembers, "data.type") <- NULL

  ## Return model ----
  return(list(
    dbInfo = dbInfo,
    dataModel = dataModel,
    collectionMembers = collectionMembers,
    access = access
  ))
}


###############################################################################@
#### COLLECTIONS ####
###############################################################################@

###############################################################################@
#' List collections available in a [chTKCat]
#'
#' @param x a [chTKCat] object
#' @param withJson if TRUE, returns the json strings of the collection
#' (default: FALSE)
#'
#' @return A tibble with the title, the description and optionally the json
#' definition of the collections
#'
#' @export
#'
list_chTKCat_collections <- function(x, withJson = FALSE) {
  stopifnot(is.chTKCat(x))
  if ("Collections" %in% list_tables(x$chcon, "default")$name) {
    toRet <- DBI::dbGetQuery(
      conn = x$chcon,
      statement = sprintf(
        "SELECT title, description %s FROM default.Collections",
        ifelse(withJson, ", json", "")
      ),
      format = "Arrow"
    ) |>
      dplyr::as_tibble()
  } else {
    toRet <- dplyr::tibble("title" = character(), "description" = character())
  }
  return(toRet)
}


###############################################################################@
#' Get a collection from a [chTKCat]
#'
#' @param x a [chTKCat] object
#' @param title the title of the collection to get
#'
#' @return The definition of the collection as a JSON string.
#'
#' @export
#'
get_chTKCat_collection <- function(x, title) {
  stopifnot(
    is.chTKCat(x),
    is.character(title),
    length(title) == 1,
    !is.na(title)
  )
  if (!title %in% list_chTKCat_collections(x)$title) {
    stop("This collection is not available")
  }
  DBI::dbGetQuery(
    conn = x$chcon,
    statement = sprintf(
      "SELECT json FROM default.Collections WHERE title='%s'",
      title
    ),
    format = "Arrow"
  )$json
}


###############################################################################@
#' Import a collection in a [chTKCat] database
#'
#' @param x a [chTKCat] object
#' @param json a single character indicating the collection to import. Can be:
#' - a path to a file
#' - the name of a local collection (see [list_local_collections()])
#' - the json text defining the collection
#' @param overwrite a logical indicating if the existing collection should
#' be replaced.
#'
#' @return No return value, called for side effects
#'
#' @export
#'
add_chTKCat_collection <- function(x, json, overwrite = FALSE) {
  stopifnot(
    is.chTKCat(x),
    is.character(json),
    length(json) == 1
  )
  if (!x$admin) {
    stop("Only chTKCat admin can add collections")
  }
  if (file.exists(json)) {
    raw <- readLines(json) |> paste(collapse = "\n")
  } else if (json %in% list_local_collections()$title) {
    raw <- get_local_collection(json)
  } else {
    raw <- json
  }
  if (
    !jsonvalidate::json_validate(
      raw,
      tkcatEnv$COL_SCHEMA,
      verbose = TRUE,
      engine = "ajv"
    )
  ) {
    stop("Not a valid collection")
  }
  def <- jsonlite::fromJSON(raw)
  ctitle <- def$properties$collection$enum
  writeCol <- TRUE
  if (ctitle %in% list_chTKCat_collections(x)$title) {
    lcol <- raw |>
      jsonlite::fromJSON(simplifyVector = FALSE)
    rcol <- get_chTKCat_collection(x, ctitle) |>
      jsonlite::fromJSON(simplifyVector = FALSE)
    if (identical(lcol, rcol)) {
      writeCol <- FALSE
    } else {
      if (!overwrite) {
        stop(
          sprintf(
            "Remote %s collection is different from the local version.",
            ctitle
          ),
          " Use the overwrite parameter of",
          " the add_chTKCat_collection function to update it in chTKCat"
        )
      } else {
        writeCol <- TRUE
      }
    }
  }
  if (writeCol) {
    DBI::dbSendQuery(
      conn = x$chcon,
      statement = sprintf(
        "ALTER TABLE default.Collections DELETE WHERE title='%s'",
        ctitle
      )
    )
    toWrite <- dplyr::tibble(
      title = ctitle,
      description = def$description,
      json = raw
    )
    ch_insert(
      con = x$chcon,
      dbName = "default",
      tableName = "Collections",
      value = toWrite
    )
  }
  invisible()
}


###############################################################################@
#' Remove a collection from a [chTKCat] database
#'
#' @param x a [chTKCat] object
#' @param title the title of the collection to remove
#'
#' @return No return value, called for side effects
#'
#' @export
#'
remove_chTKCat_collection <- function(x, title) {
  stopifnot(
    is.chTKCat(x),
    is.character(title),
    length(title) == 1,
    !is.na(title)
  )
  if (!x$admin) {
    stop("Only chTKCat admin can remove collections")
  }
  if (!title %in% list_chTKCat_collections(x)$title) {
    stop("The collection does not exist in the chTKCat")
  }
  DBI::dbSendQuery(
    conn = x$chcon,
    statement = sprintf(
      "ALTER TABLE default.Collections DELETE WHERE title='%s'",
      title
    )
  )
  invisible()
}


###############################################################################@
#'
#' @rdname collection_members
#' @method collection_members chTKCat
#'
#' @export
#'
collection_members.chTKCat <- function(
  x,
  ...
) {
  con <- x$chcon
  dbNames <- DBI::dbGetQuery(
    con,
    "SELECT name FROM system.databases",
    format = "TabSeparatedWithNamesAndTypes"
  ) |>
    dplyr::pull("name") |>
    setdiff(CH_RESERVED_DB)

  check_chTKCat(x, verbose = TRUE)
  toRet <- c()
  for (dbName in dbNames) {
    dbTables <- DBI::dbGetQuery(
      con,
      sprintf("SHOW TABLES FROM `%s`", dbName),
      format = "TabSeparatedWithNamesAndTypes"
    )
    if ("___CollectionMembers___" %in% dbTables$name) {
      toRet <- dplyr::bind_rows(
        toRet,
        DBI::dbGetQuery(
          con,
          sprintf(
            paste(
              "SELECT DISTINCT collection, table",
              "FROM `%s`.___CollectionMembers___"
            ),
            dbName
          ),
          format = "TabSeparatedWithNamesAndTypes"
        ) |>
          dplyr::as_tibble() |>
          dplyr::mutate(resource = dbName) |>
          dplyr::select("resource", "collection", "table") |>
          dplyr::distinct()
      )
    }
  }
  return(toRet)
}


###############################################################################@
#### SHINY EXPLORER ####
###############################################################################@

###############################################################################@
#'
#' @param subSetSize the maximum number of records to show
#' @param host the name of the host to show in the application
#' @param download a logical indicating if data can be downloaded
#' (default: FALSE). If TRUE a temporary directory is created and made
#' available for shiny.
#' @param workers number of available workers when download is available
#' (default: 4)
#' @param userManager URL for user management interface
#' (see [manage_chTKCat_users()]). If NULL (default), the functionality
#' is not added.
#' @param title A title for the application. If NULL (default):
#' the chTKCat instance name
#' @param skinColors two colors for the application skin: one for default
#' connection ("blue" by default) and one for user
#' connection ("yellow" by default).
#' Working values: "blue", "black", "purple", "green", "red", "yellow".
#' @param logoDiv a [shiny::div] object with a logo to display in side bar.
#' The default is the TKCat hex sticker with a link to TKCat github repository.
#' @param rDirs a named character vector with resource path
#' for [shiny::addResourcePath]
#' @param tabTitle a title to display in tab (default: "chTKCat")
#' @param tabIcon a path to an image
#' (in available resource paths: "www", "doc" or in rDirs) to use as a tab icon.
#'
#' @rdname explore_MDBs
#' @method explore_MDBs chTKCat
#'
#' @export
#'
explore_MDBs.chTKCat <- function(
  x,
  subSetSize = 100,
  host = x$chcon@host,
  download = FALSE,
  workers = 4,
  userManager = NULL,
  title = NULL,
  skinColors = c("blue", "yellow"),
  logoDiv = TKCAT_LOGO_DIV,
  tabTitle = "chTKCat",
  tabIcon = 'www/TKCat-small.png',
  rDirs = NULL,
  ...
) {
  stopifnot(
    is.logical(download),
    length(download) == 1,
    !is.na(download),
    is.character(skinColors),
    length(skinColors) > 0,
    all(!is.na(skinColors))
  )
  if (length(skinColors) == 1) {
    skinColors <- rep(skinColors, 2)
  }
  skinColors <- skinColors[1:2]
  if (!is.null(userManager)) {
    stopifnot(
      is.character(userManager),
      length(userManager) == 1,
      !is.na(userManager)
    )
  }
  if (download) {
    ddir <- tempfile()
    dir.create(ddir)
    oplan <- future::plan(
      future::multisession,
      workers = workers
    )
  } else {
    ddir <- NULL
  }
  on.exit(
    {
      if (interactive()) {
        warning(
          "Disconnected from clickhouse database. ",
          "Use the db_reconnect(x) function to reconnect x."
        )
      }
    },
    add = TRUE
  )
  shiny::shinyApp(
    ui = .build_etkc_ui(
      x = x,
      ddir = ddir,
      userManager = !is.null(userManager),
      logoDiv = logoDiv,
      rDirs = rDirs,
      tabTitle = tabTitle,
      tabIcon = tabIcon
    ),
    server = .build_etkc_server(
      x = x,
      subSetSize = subSetSize,
      host = host,
      ddir = ddir,
      userManager = userManager,
      title = title,
      skinColors = skinColors
    ),
    enableBookmarking = "url",
    onStart = function() {
      shiny::onStop(function() {
        unlink(ddir, recursive = TRUE, force = TRUE)
        if (exists("oplan")) {
          future::plan(oplan)
        }
      })
    }
  )
}

###############################################################################@
.build_etkc_ui.chTKCat <- function(
  x,
  ddir = NULL,
  userManager = FALSE,
  logoDiv = TKCAT_LOGO_DIV,
  rDirs = NULL,
  tabTitle = "chTKCat",
  tabIcon = 'www/TKCat-small.png',
  ...
) {
  .etkc_add_resources(ddir = ddir, rDirs = rDirs)

  function(req) {
    shinydashboard::dashboardPage(
      title = tabTitle,

      ########################@
      ## Dashboard header ----
      ## Uses output$instance and output$status
      header = .etkc_sd_header(),

      ########################@
      ## Sidebar ----
      ## Uses uiOutput("currentUser") and uiOutput("signin")
      sidebar = .etkc_sd_sidebar(
        sysInterface = TRUE,
        userManager = userManager,
        manList = c(
          "Introduction to TKCat" = "doc/TKCat.html",
          "Requirements for Knowledge Management" = "doc/TKCat-KMR-POK.html"
        ),
        logoDiv = logoDiv,
        totalSize = TRUE
      ),

      ########################@
      ## Body ----
      body = .etkc_sd_body(sysInterface = TRUE, tabIcon = tabIcon)
    )
  }
}


###############################################################################@
.build_etkc_server.chTKCat <- function(
  x,
  subSetSize = 100,
  host = x$chcon@host,
  ddir = NULL,
  userManager = NULL,
  title = NULL,
  skinColors = c("blue", "yellow"),
  ...
) {
  .build_etkc_server_default(
    x = x,
    subSetSize = subSetSize,
    xparams = list(host = host),
    ddir = ddir,
    userManager = userManager,
    title = title,
    skinColors = skinColors,
    totalSize = TRUE
  )
}


###############################################################################@
#### SHINY MANAGER ####
###############################################################################@

###############################################################################@
#' Manage user information in a shiny interface
#'
#' @param x a [chTKCat] object
#' @param pwdFile a local file in which the password for x can be found.
#' If NULL (default), the connection is shared by all sessions and can
#' be disabled at some point.
#'
#' @export
#'
manage_chTKCat_users <- function(x, pwdFile = NULL) {
  stopifnot(
    is.chTKCat(x),
    x$admin
  )
  check_chTKCat(x)

  .etkc_add_resources(ddir = NULL)

  shiny::shinyApp(
    ui = function(req) {
      shiny::fluidPage(
        shiny::tags$script(
          "
               Shiny.addCustomMessageHandler(
                  'current_password',
                  function(value) {
                     Shiny.setInputValue('current_password', value);
                  }
               );
               $(document).keyup(function(event) {
                  if(event.key == 'Enter'){
                     if($('#update')[0]) {
                        $('#update').click();
                     }else{
                        if($('#connect')[0]) {
                           $('#connect').click();
                        }
                     }
                  }
               });
            "
        ),
        shiny::fluidRow(
          shiny::column(
            6,
            shiny::textInput(
              "login",
              "User name"
            ),
            shiny::passwordInput(
              "current_password",
              "Current password"
            ),
            shiny::actionButton(
              "connect",
              "Connect to check and modify settings"
            )
          ),
          shiny::column(
            6,
            shiny::uiOutput("userInfo")
          )
        )
      )
    },

    server = function(input, output, session) {
      ## Manage DB connection ----
      if (!is.null(pwdFile)) {
        db_reconnect(x, password = readLines(pwdFile))
        shiny::onSessionEnded(function() db_disconnect(x))
      }
      shiny::onStop(function() db_disconnect(x))
      userInstance <- shiny::reactiveVal()

      ## Connect as user ----
      shiny::observeEvent(input$connect, {
        l <- shiny::isolate(input$login)
        p <- shiny::isolate(input$current_password)
        shiny::req(l)
        userInstance(try(
          chTKCat(
            host = x$chcon@host,
            port = x$chcon@port,
            user = l,
            password = p,
            settings = x$settings,
            https = x$chcon@https,
            ssl_verifypeer = x$chcon@ssl_verifypeer,
            reset_handle = x$chcon@reset_handle
          ),
          silent = TRUE
        ))
        session$sendCustomMessage("current_password", 'null')
      })

      ## Display user settings ----
      newpwd <- shiny::reactiveValues(
        pwd = character(0),
        cpwd = character(0),
        valid = FALSE
      )
      output$userInfo <- shiny::renderUI({
        ui <- userInstance()
        shiny::req(!is.null(ui))
        if (inherits(ui, "try-error")) {
          return(shiny::fluidRow(shiny::column(
            12,
            shiny::p(shiny::strong("Bad credentials", style = "color:red;"))
          )))
        }
        if (ui$chcon@user == "default") {
          return(shiny::fluidRow(shiny::column(
            12,
            shiny::p(shiny::strong(
              "The default user cannot be modified",
              style = "color:red;"
            ))
          )))
        }
        if (ui$chcon@user == x$chcon@user) {
          return(shiny::fluidRow(shiny::column(
            12,
            shiny::p(shiny::strong(
              sprintf("The %s user cannot be modified", x$chcon@user),
              style = "color:red;"
            ))
          )))
        }
        ut <- list_chTKCat_users(x)
        cur_cont <- ut |>
          dplyr::filter(.data$login == ui$chcon@user) |>
          dplyr::pull("contact")
        toRet <- shiny::fluidRow(shiny::column(
          12,
          shiny::textInput(
            "contact",
            "Contact",
            placeholder = cur_cont
          ),
          shiny::passwordInput(
            "new_password",
            "New password (8 charcters or more)"
          ),
          shiny::passwordInput(
            "conf_password",
            "Confirm new password"
          ),
          shiny::uiOutput("pwdCheck"),
          shiny::actionButton(
            "update",
            "Update settings"
          ),
          shiny::uiOutput("updInfo")
        ))
        return(toRet)
      })
      output$pwdCheck <- shiny::renderUI({
        nclim <- 8
        pwd <- input$new_password
        cpwd <- input$conf_password
        valid <- nchar(pwd) >= nclim &
          pwd == cpwd
        newpwd$pwd <- pwd
        newpwd$cpwd <- cpwd
        newpwd$valid <- valid
        if (!valid) {
          if (nchar(pwd) == 0) {
            return()
          } else {
            if (nchar(pwd) < nclim) {
              return(shiny::strong(
                "8 characters or more are required",
                style = "color:red;"
              ))
            }
            if (pwd != cpwd) {
              return(shiny::strong(
                "Passwords are differents",
                style = "color:red;"
              ))
            }
          }
        } else {
          return(shiny::strong(
            "Valid new password, ready for update",
            style = "color:green;"
          ))
        }
      })

      ## Update settings ----
      output$updInfo <- shiny::renderUI({
        shiny::req(input$update)
        ui <- shiny::isolate(userInstance())
        shiny::req(ui)
        vui <- try(check_chTKCat(ui), silent = TRUE)
        if (inherits(vui, "try-error")) {
          userInstance(vui)
          return()
        }
        newCont <- shiny::isolate(input$contact)
        toRet <- shiny::tagList()
        if (!is.na(newCont) & length(newCont) & nchar(newCont) > 0) {
          update_chTKCat_user(x, login = ui$chcon@user, contact = newCont)
          toRet <- c(
            toRet,
            shiny::tagList(shiny::p(shiny::strong(
              "- Contact information has been updated",
              style = "color:green;"
            )))
          )
        }
        if (shiny::isolate(newpwd$valid)) {
          pwd <- shiny::isolate(newpwd$pwd)
          change_chTKCat_password(x, login = ui$chcon@user, password = pwd)
          db_disconnect(ui)
          newpwd$pwd <- ""
          newpwd$cpwd <- ""
          newpwd$valid <- FALSE
          toRet <- c(
            toRet,
            shiny::tagList(shiny::p(shiny::strong(
              paste(
                "- Password has been updated",
                "(you need to reconnect to make other changes)"
              ),
              style = "color:green;"
            )))
          )
        }
        return(toRet)
      })
    }
  )
}
