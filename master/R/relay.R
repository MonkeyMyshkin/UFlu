# SPDX-License-Identifier: GPL-3.0-or-later
# Talks to the UFlu relay Worker (fixed HTTPS address) on the instructor's
# behalf: opens/closes sessions and collects submitted games.

relay_config <- function() {
  list(url = sub("/$", "", Sys.getenv("UFLU_RELAY_URL")),
       token = Sys.getenv("UFLU_RELAY_TOKEN"))
}

relay_req <- function(path) {
  cfg <- relay_config()
  if (!nzchar(cfg$url) || !nzchar(cfg$token)) {
    stop("Set UFLU_RELAY_URL and UFLU_RELAY_TOKEN in master/.Renviron")
  }
  httr2::request(paste0(cfg$url, path)) |>
    httr2::req_auth_bearer_token(cfg$token) |>
    httr2::req_timeout(15) |>
    httr2::req_retry(max_tries = 3)
}

relay_open <- function(code, scenario) {
  relay_req(paste0("/admin/s/", code)) |>
    httr2::req_method("PUT") |>
    httr2::req_body_json(list(scenario = scenario)) |>
    httr2::req_perform() |>
    httr2::resp_body_json()
}

relay_close <- function(code) {
  try(relay_req(paste0("/admin/s/", code)) |> httr2::req_method("DELETE") |> httr2::req_perform(),
      silent = TRUE)
  invisible(TRUE)
}

relay_purge <- function(code) {
  relay_req(paste0("/admin/s/", code, "/data")) |> httr2::req_method("DELETE") |> httr2::req_perform()
  invisible(TRUE)
}

# Fetch submissions newer than `after`; returns list(submissions = data.frame, joined = int).
relay_fetch <- function(code, after = 0L) {
  r <- relay_req(paste0("/admin/s/", code, "/results")) |>
    httr2::req_url_query(after = after) |>
    httr2::req_perform() |>
    httr2::resp_body_json(simplifyVector = TRUE)
  subs <- r$submissions
  if (!length(subs) || !NROW(subs)) {
    subs <- data.frame(id = integer(), received_at = character(), payload = character())
  }
  list(submissions = as.data.frame(subs), joined = as.integer(r$joined))
}

# Copy new submissions into the local SQLite store; returns the join count.
relay_sync <- function(code) {
  con <- db_connect(); on.exit(DBI::dbDisconnect(con))
  after <- DBI::dbGetQuery(con, "SELECT COALESCE(MAX(relay_id), 0) AS m FROM submissions WHERE session = ?",
                           params = list(code))$m
  res <- relay_fetch(code, after)
  s <- res$submissions
  if (nrow(s)) {
    nick <- vapply(s$payload, function(p) {
      x <- tryCatch(jsonlite::fromJSON(p), error = function(e) list())
      substr(as.character(x$nickname %||% ""), 1, 40)
    }, "", USE.NAMES = FALSE)
    DBI::dbExecute(con,
      "INSERT OR IGNORE INTO submissions (relay_id, session, nickname, received_at, payload) VALUES (?, ?, ?, ?, ?)",
      params = list(s$id, rep(code, nrow(s)), nick, s$received_at, s$payload))
  }
  DBI::dbExecute(con, "INSERT INTO joins_count (session, n) VALUES (?, ?)
                       ON CONFLICT(session) DO UPDATE SET n = excluded.n", params = list(code, res$joined))
  invisible(res$joined)
}

client_link <- function(client_url, code) paste0(client_url, "?session=", code)
