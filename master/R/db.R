# SPDX-License-Identifier: GPL-3.0-or-later
# Local SQLite store for the master app: sessions and the results copied from
# the relay (or pasted in as results codes).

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

# Run `f(con)` with a connection that is always closed afterwards.
with_db <- function(f, path = db_path()) {
  con <- db_connect(path)
  on.exit(DBI::dbDisconnect(con))
  f(con)
}

db_init <- function(path = db_path()) {
  with_db(path = path, function(con) {
    DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS sessions (
        code TEXT PRIMARY KEY, scenario TEXT, created_at TEXT NOT NULL, closed_at TEXT)")
    DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS submissions (
        id INTEGER PRIMARY KEY AUTOINCREMENT, relay_id INTEGER, session TEXT NOT NULL,
        nickname TEXT, received_at TEXT NOT NULL, payload TEXT NOT NULL,
        UNIQUE (session, relay_id))")
    DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS joins_count (
        session TEXT PRIMARY KEY, n INTEGER NOT NULL)")
    # Columns added after Phase 0
    add_col <- function(table, col, type) {
      have <- DBI::dbListFields(con, table)
      if (!col %in% have) DBI::dbExecute(con, sprintf("ALTER TABLE %s ADD COLUMN %s %s", table, col, type))
    }
    add_col("sessions", "scenario_hash", "TEXT")
    add_col("sessions", "last_relay_id", "INTEGER NOT NULL DEFAULT 0")
    add_col("sessions", "rejected", "INTEGER NOT NULL DEFAULT 0")
    add_col("submissions", "source", "TEXT NOT NULL DEFAULT 'relay'")
    add_col("submissions", "game_key", "TEXT")
    add_col("submissions", "flags", "TEXT NOT NULL DEFAULT ''")
    add_col("submissions", "verified", "INTEGER")
    DBI::dbExecute(con, "CREATE UNIQUE INDEX IF NOT EXISTS submissions_game
                         ON submissions (session, game_key)")
  })
  invisible(path)
}

now_utc <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

# ---- sessions --------------------------------------------------------------

db_add_session <- function(code, scenario_id, scenario_hash) {
  with_db(function(con) DBI::dbExecute(con,
    "INSERT INTO sessions (code, scenario, scenario_hash, created_at) VALUES (?, ?, ?, ?)
     ON CONFLICT(code) DO UPDATE SET scenario = excluded.scenario,
       scenario_hash = excluded.scenario_hash, closed_at = NULL",
    params = list(code, scenario_id, scenario_hash, now_utc())))
}

db_set_closed <- function(code, closed = TRUE) {
  with_db(function(con) DBI::dbExecute(con, "UPDATE sessions SET closed_at = ? WHERE code = ?",
                                       params = list(if (closed) now_utc() else NA_character_, code)))
}

db_sessions <- function() {
  with_db(function(con) DBI::dbGetQuery(con,
    "SELECT s.code, s.scenario, s.scenario_hash, s.created_at, s.closed_at, s.rejected,
            (SELECT COUNT(*) FROM submissions u WHERE u.session = s.code) AS results,
            COALESCE((SELECT n FROM joins_count j WHERE j.session = s.code), 0) AS joined
     FROM sessions s ORDER BY s.created_at DESC"))
}

# The newest session still open (for resuming after the app restarts).
db_open_session <- function(max_age_hours = 12) {
  s <- db_sessions()
  s <- s[is.na(s$closed_at), , drop = FALSE]
  if (!nrow(s)) return(NULL)
  age <- difftime(Sys.time(), as.POSIXct(s$created_at, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), units = "hours")
  s <- s[age <= max_age_hours, , drop = FALSE]
  if (nrow(s)) s[1, ] else NULL
}

db_delete_session <- function(code) {
  with_db(function(con) {
    DBI::dbExecute(con, "DELETE FROM submissions WHERE session = ?", params = list(code))
    DBI::dbExecute(con, "DELETE FROM joins_count WHERE session = ?", params = list(code))
    DBI::dbExecute(con, "DELETE FROM sessions WHERE code = ?", params = list(code))
  })
}

# ---- submissions -----------------------------------------------------------

db_submissions <- function(code) {
  with_db(function(con) DBI::dbGetQuery(con,
    "SELECT id, relay_id, session, nickname, received_at, payload, source, flags, verified
     FROM submissions WHERE session = ? ORDER BY id", params = list(code)))
}

# A cheap fingerprint of a session's data, for reactivePoll.
db_fingerprint <- function(code) {
  if (is.null(code)) return("")
  with_db(function(con) DBI::dbGetQuery(con,
    "SELECT (SELECT COUNT(*) || ':' || COALESCE(MAX(id), 0) FROM submissions WHERE session = ?1) || '/' ||
            COALESCE((SELECT n FROM joins_count WHERE session = ?1), 0) || '/' ||
            COALESCE((SELECT rejected || closed_at FROM sessions WHERE code = ?1), '') AS k",
    params = list(code))$k)
}

# Insert checked results (a data frame from check_payloads()); duplicates of a
# game already stored are ignored. Returns the number of new rows.
db_insert_results <- function(code, rows) {
  if (!nrow(rows)) return(0L)
  with_db(function(con) {
    n <- DBI::dbExecute(con,
      "INSERT OR IGNORE INTO submissions
         (relay_id, session, nickname, received_at, payload, source, game_key, flags, verified)
       VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)",
      params = list(rows$relay_id, rep(code, nrow(rows)), rows$nickname, rows$received_at,
                    rows$payload, rows$source, rows$game_key, rows$flags, as.integer(rows$verified)))
    as.integer(n)
  })
}

db_note_relay <- function(code, last_relay_id, rejected, joined) {
  with_db(function(con) {
    DBI::dbExecute(con, "UPDATE sessions SET last_relay_id = MAX(last_relay_id, ?),
                         rejected = rejected + ? WHERE code = ?",
                   params = list(last_relay_id, rejected, code))
    DBI::dbExecute(con, "INSERT INTO joins_count (session, n) VALUES (?, ?)
                         ON CONFLICT(session) DO UPDATE SET n = excluded.n", params = list(code, joined))
  })
}

db_last_relay_id <- function(code) {
  with_db(function(con) {
    a <- DBI::dbGetQuery(con, "SELECT last_relay_id FROM sessions WHERE code = ?", params = list(code))$last_relay_id
    b <- DBI::dbGetQuery(con, "SELECT COALESCE(MAX(relay_id), 0) AS m FROM submissions WHERE session = ?",
                         params = list(code))$m
    max(c(a, b, 0), na.rm = TRUE)
  })
}

# ---- codes -----------------------------------------------------------------

# Join codes: 6 characters, no look-alikes (0/O, 1/I/L).
CODE_ALPHABET <- strsplit("ABCDEFGHJKMNPQRSTUVWXYZ23456789", "")[[1]]
CODE_REGEX <- "^[A-HJKMNP-Z2-9]{6}$"

new_session_code <- function() paste(sample(CODE_ALPHABET, 6, replace = TRUE), collapse = "")

`%||%` <- function(a, b) if (is.null(a)) b else a
