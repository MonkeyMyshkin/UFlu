# SPDX-License-Identifier: GPL-3.0-or-later
# Local SQLite store for the master app: sessions and the results copied from the relay.

db_path <- function() {
  Sys.getenv("UFLU_DB", file.path(getwd(), "data", "results.db"))
}

db_connect <- function(path = db_path()) {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  DBI::dbExecute(con, "PRAGMA journal_mode=WAL")
  DBI::dbExecute(con, "PRAGMA busy_timeout=5000")
  con
}

db_init <- function(path = db_path()) {
  con <- db_connect(path)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS sessions (
      code TEXT PRIMARY KEY, scenario TEXT, created_at TEXT NOT NULL, closed_at TEXT)")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS submissions (
      id INTEGER PRIMARY KEY AUTOINCREMENT, relay_id INTEGER, session TEXT NOT NULL,
      nickname TEXT, received_at TEXT NOT NULL, payload TEXT NOT NULL,
      UNIQUE (session, relay_id))")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS joins_count (
      session TEXT PRIMARY KEY, n INTEGER NOT NULL)")
  invisible(path)
}

now_utc <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

# Join codes: 6 characters, no look-alikes (0/O, 1/I/L).
CODE_ALPHABET <- strsplit("ABCDEFGHJKMNPQRSTUVWXYZ23456789", "")[[1]]
CODE_REGEX <- "^[A-HJKMNP-Z2-9]{6}$"

new_session_code <- function() paste(sample(CODE_ALPHABET, 6, replace = TRUE), collapse = "")

`%||%` <- function(a, b) if (is.null(a)) b else a
