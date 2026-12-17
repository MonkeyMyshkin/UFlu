# SPDX-License-Identifier: GPL-3.0-or-later
# Talks to the UFlu relay Worker (fixed HTTPS address) on the instructor's
# behalf: opens/closes sessions and collects submitted games.

relay_config <- function() {
  list(url = sub("/$", "", Sys.getenv("UFLU_RELAY_URL")),
       token = Sys.getenv("UFLU_RELAY_TOKEN"))
}

relay_configured <- function() {
  cfg <- relay_config()
  nzchar(cfg$url) && nzchar(cfg$token)
}

relay_req <- function(path, timeout = 15, tries = 3) {
  cfg <- relay_config()
  if (!nzchar(cfg$url) || !nzchar(cfg$token)) {
    stop("Set UFLU_RELAY_URL and UFLU_RELAY_TOKEN in master/.Renviron")
  }
  httr2::request(paste0(cfg$url, path)) |>
    httr2::req_auth_bearer_token(cfg$token) |>
    httr2::req_timeout(timeout) |>
    httr2::req_retry(max_tries = tries)
}

relay_open <- function(code, scenario) {
  relay_req(paste0("/admin/s/", code)) |>
    httr2::req_method("PUT") |>
    httr2::req_body_json(list(scenario = scenario)) |>
    httr2::req_perform() |>
    httr2::resp_body_json()
}

relay_close <- function(code) {
  relay_req(paste0("/admin/s/", code)) |> httr2::req_method("DELETE") |> httr2::req_perform()
  invisible(TRUE)
}

relay_purge <- function(code) {
  relay_req(paste0("/admin/s/", code, "/data")) |> httr2::req_method("DELETE") |> httr2::req_perform()
  invisible(TRUE)
}

# Fetch submissions newer than `after`; returns list(submissions = data.frame, joined = int).
# Polling uses a short timeout and no retries so the app never hangs on a bad network.
relay_fetch <- function(code, after = 0L, timeout = 5, tries = 1) {
  r <- relay_req(paste0("/admin/s/", code, "/results"), timeout = timeout, tries = tries) |>
    httr2::req_url_query(after = after) |>
    httr2::req_perform() |>
    httr2::resp_body_json(simplifyVector = TRUE)
  subs <- r$submissions
  if (!length(subs) || !NROW(subs)) {
    subs <- data.frame(id = integer(), received_at = character(), payload = character())
  }
  list(submissions = as.data.frame(subs), joined = as.integer(r$joined %||% 0L))
}

# Copy new submissions for a session into the local store, checking each.
# `sess` is list(code, scenario_hash); `scenarios` is keyed by hash.
# Returns list(new, rejected, joined). The relay returns at most 500 at a
# time, so keep fetching until it has nothing newer.
relay_sync <- function(sess, scenarios, ...) {
  total_new <- 0L; total_rej <- 0L; joined <- 0L
  repeat {
    after <- db_last_relay_id(sess$code)
    res <- relay_fetch(sess$code, after, ...)
    joined <- res$joined
    s <- res$submissions
    if (!nrow(s)) { db_note_relay(sess$code, after, 0L, joined); break }
    chk <- check_payloads(data.frame(relay_id = s$id, received_at = s$received_at, payload = s$payload),
                          sess, scenarios, source = "relay")
    total_new <- total_new + db_insert_results(sess$code, chk$ok)
    total_rej <- total_rej + nrow(chk$rejected)
    db_note_relay(sess$code, max(s$id), nrow(chk$rejected), joined)
    if (nrow(s) < 500) break
  }
  list(new = total_new, rejected = total_rej, joined = joined)
}

client_link <- function(client_url, code) paste0(client_url, "?session=", code)
