# SPDX-License-Identifier: GPL-3.0-or-later
# Checking results that arrive from students, before they are stored.
#
# A payload is rejected (not stored) if it is not a well-formed UFlu result.
# A well-formed payload is stored, with flags for anything the instructor
# should know about: a scenario file other than the session's, another
# version of uflusim, a replay that does not reproduce the reported totals,
# a result from another session, or a practice game pasted in.

MAX_PAYLOAD_BYTES <- 100000
NICK_RE <- "^[A-Z][a-z]+ [A-Z][a-z]+( ([2-9]|[1-9][0-9]))?$"

FLAG_TEXT <- c(
  other_scenario = "played on a different scenario file",
  other_version  = "played with a different uflusim version",
  not_verified   = "replay does not reproduce the reported results",
  other_session  = "submitted to a different class",
  practice       = "practice game (pasted results code)",
  odd_nickname   = "nickname not from the app's word lists"
)

# Decode a fallback results code ("UFLU1." + base64 of gzip-compressed JSON)
# as made by the student app. Returns the JSON text, or stops.
decode_results_code <- function(code) {
  code <- gsub("[[:space:]]", "", code)
  if (!startsWith(code, "UFLU1.")) stop("This isn't a UFlu results code (they start with UFLU1.).")
  raw <- tryCatch(jsonlite::base64_dec(substring(code, 7)), error = function(e) NULL)
  txt <- if (!is.null(raw)) tryCatch(rawToChar(memDecompress(raw, "gzip")), error = function(e) NULL)
  if (is.null(txt)) stop("The results code is incomplete or damaged. Ask the student to copy all of it.")
  txt
}

# Structural check. Returns NULL if the payload is well formed, otherwise a
# short reason.
payload_problem <- function(p, scenario = NULL) {
  if (!is.list(p)) return("not a JSON object")
  if (!identical(as.integer(p$schema %||% NA), 1L)) return("unknown schema")
  if (!is.character(p$nickname) || length(p$nickname) != 1 || !nzchar(p$nickname)) return("no nickname")
  if (!is.numeric(p$seed) || length(p$seed) != 1) return("no seed")
  w <- p$weeks
  if (!is.numeric(w) || length(w) != 1 || w < 1 || w != round(w)) return("bad number of weeks")
  H <- if (!is.null(scenario)) scenario$time$horizon_intervals else 1000
  if (w > H) return("more weeks than the scenario has")
  if (!is.list(p$choices) || !length(p$choices) || is.null(names(p$choices))) return("no choices")
  ok_choice <- vapply(p$choices, function(v) {
    v <- unlist(v); length(v) == w && all(v %in% c(0, 1))
  }, logical(1))
  if (!all(ok_choice)) return("choices don't match the number of weeks")
  if (!is.null(scenario)) {
    ivs <- vapply(scenario$interventions, `[[`, "", "id")
    if (!setequal(names(p$choices), ivs)) return("choices don't match the scenario's interventions")
  }
  if (!is.list(p$weekly) || !all(c("reported_cases", "deaths", "cost") %in% names(p$weekly))) return("no weekly figures")
  if (!all(vapply(p$weekly, function(v) is.numeric(unlist(v)) && length(unlist(v)) == w, logical(1)))) {
    return("weekly figures don't match the number of weeks")
  }
  t <- p$totals
  if (!is.list(t) || !is.numeric(t$cases) || !is.numeric(t$deaths_total) || !is.numeric(t$cost$total %||% NULL)) {
    return("no totals")
  }
  NULL
}

# Check a batch of incoming payloads (JSON text) for a session.
#   rows: data frame with payload (JSON text), relay_id, received_at
#   session: list(code, scenario_hash)
#   scenarios: named list of scenario objects, names = hash
# Returns list(ok = data frame ready for db_insert_results(), rejected = data
# frame of reasons).
check_payloads <- function(rows, session, scenarios, source = "relay") {
  keep <- list(); rejected <- list()
  for (i in seq_len(nrow(rows))) {
    txt <- rows$payload[[i]]
    reason <- NULL
    p <- NULL
    if (!is.character(txt) || nchar(txt, "bytes") > MAX_PAYLOAD_BYTES) reason <- "too large"
    else p <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE), error = function(e) NULL)
    if (is.null(reason) && is.null(p)) reason <- "not JSON"
    sc <- if (!is.null(p) && is.character(p$scenario_hash)) scenarios[[p$scenario_hash]]
    if (is.null(reason)) reason <- payload_problem(p, sc)
    if (!is.null(reason)) {
      rejected[[length(rejected) + 1]] <- data.frame(relay_id = rows$relay_id[[i]], reason = reason)
      next
    }
    flags <- character()
    if (is.null(sc) || !identical(p$scenario_hash, session$scenario_hash)) flags <- c(flags, "other_scenario")
    if (!identical(p$uflusim_version, as.character(utils::packageVersion("uflusim")))) flags <- c(flags, "other_version")
    if (!grepl(NICK_RE, p$nickname)) flags <- c(flags, "odd_nickname")
    if (!nzchar(p$session %||% "")) flags <- c(flags, "practice")
    else if (!identical(p$session, session$code)) flags <- c(flags, "other_session")
    verified <- NA
    if (!is.null(sc)) {
      rp <- tryCatch(uflusim::game_replay(sc, p), error = function(e) list(verified = FALSE))
      verified <- isTRUE(rp$verified)
      if (!verified) flags <- c(flags, "not_verified")
    }
    keep[[length(keep) + 1]] <- data.frame(
      relay_id = rows$relay_id[[i]], nickname = substr(p$nickname, 1, 40),
      received_at = rows$received_at[[i]], payload = txt, source = source,
      game_key = paste(p$nickname, p$play_number %||% 1, p$seed, p$weeks, sep = "|"),
      flags = paste(flags, collapse = ","), verified = verified)
  }
  empty_ok <- data.frame(relay_id = integer(), nickname = character(), received_at = character(),
                         payload = character(), source = character(), game_key = character(),
                         flags = character(), verified = logical())
  list(ok = if (length(keep)) do.call(rbind, keep) else empty_ok,
       rejected = if (length(rejected)) do.call(rbind, rejected) else data.frame(relay_id = integer(), reason = character()))
}

flag_text <- function(flags) {
  f <- strsplit(flags %||% "", ",", fixed = TRUE)[[1]]
  f <- f[nzchar(f)]
  unname(ifelse(f %in% names(FLAG_TEXT), FLAG_TEXT[f], f))
}
