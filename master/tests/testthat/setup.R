# SPDX-License-Identifier: GPL-3.0-or-later
# Tests for the master app's helpers. Run from the repo root:
#   Rscript -e 'testthat::test_dir("master/tests/testthat")'
suppressMessages(library(uflusim))
master_dir <- normalizePath(file.path(testthat::test_path(), "..", ".."))
repo_dir <- dirname(master_dir)
for (f in list.files(file.path(master_dir, "R"), pattern = "[.]R$", full.names = TRUE)) source(f, local = FALSE)

Sys.setenv(UFLU_DB = tempfile(fileext = ".db"), UFLU_CACHE = tempfile("cache"),
           UFLU_NICKNAMES = file.path(repo_dir, "shared", "nicknames.json"))
db_init()

proto <- read_scenario(file.path(repo_dir, "scenarios", "prototype"))
by_hash <- stats::setNames(list(proto), proto$hash)

payload_json <- function(choices = list(school_closure = rep(0, 26), lockdown = rep(0, 26)), seed = 2028,
                         session = "ABCDEF", nickname = "Brave Otter", play = 1, edit = NULL) {
  g <- game_play_choices(proto, choices, seed)
  p <- game_payload(g, session = session, nickname = nickname, play_number = play)
  if (!is.null(edit)) p <- edit(p)
  as.character(jsonlite::toJSON(p, auto_unbox = TRUE, digits = NA, null = "null", na = "null"))
}

make_code <- function(json) paste0("UFLU1.", jsonlite::base64_enc(memCompress(charToRaw(enc2utf8(json)), "gzip")))
