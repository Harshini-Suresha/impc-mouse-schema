## DATA_ACCESS_R_V2: uses Posit Cloud env vars, no db_config.cnf
## -------------------------------------------------------------------------
#' Data access layer for the IMPC impc-mouse-schema dashboard.
#' Tries to connect via environment variables DB_USER/DB_PASSWORD/DB_HOST/DB_NAME.
#' If connection fails, falls back to the bundled snapshot so the app always launches.
#' -------------------------------------------------------------------------
suppressPackageStartupMessages({ library(DBI); library(data.table) })

open_data_source <- function() {
  # Debug: show env‑var values (appears in Posit Cloud build log)
  cat("DBG_USER  =", Sys.getenv("DB_USER", "NOT_SET"), "\n")
  cat("DBG_PW    =", Sys.getenv("DB_PASSWORD", "NOT_SET"), "\n")
  cat("DBG_HOST  =", Sys.getenv("DB_HOST", "NOT_SET"), "\n")
  cat("DBG_NAME  =", Sys.getenv("DB_NAME", "NOT_SET"), "\n")

  # Read credentials from Posit Cloud environment variables
  user  <- Sys.getenv("DB_USER", "")
  pw    <- if (user == "") "" else Sys.getenv("DB_PASSWORD", "")
  # Treat empty/none/space as "no password"
  pw    <- if (pw %in% c("", "none", " ")) "" else pw
  host  <- Sys.getenv("DB_HOST", "127.0.0.1")
  db    <- Sys.getenv("DB_NAME", "")

  if (nzchar(user) && nzchar(db) && requireNamespace("RMariaDB", quietly = TRUE)) {
    con <- tryCatch(
      dbConnect(
        RMariaDB::MariaDB(),
        host = host,
        user = user,
        password = pw,
        dbname = db
      ),
      error = function(e) NULL
    )
    if (!is.null(con) && dbExistsTable(con, "analysis")) {
      return(list(type = "mysql", con = con,
                  label = paste0("MySQL: ", dbGetQuery(con, "SELECT DATABASE() d")$d)))
    }
  }

  # Fallback to the bundled snapshot – the app always launches
  snap <- c("data/dashboard_snapshot.rds", "shiny/data/dashboard_snapshot.rds")
  snap <- snap[file.exists(snap)][1]
  if (is.na(snap)) stop("No database connection and no snapshot found.")
  s <- readRDS(snap)
  list(type = "snapshot", snap = s, label = "Offline snapshot of IMPC_impc-mouse-schema")
}