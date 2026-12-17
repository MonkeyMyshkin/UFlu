# SPDX-License-Identifier: GPL-3.0-or-later
# Exemplar strategies, replicated many times, to show how much of an outcome
# is down to chance. Runs in a background R process (callr) so the app stays
# responsive, and is cached on disk per scenario file and uflusim version.

cache_dir <- function() Sys.getenv("UFLU_CACHE", file.path(dirname(db_path()), "cache"))

exemplar_cache_file <- function(sc, n = NULL) {
  file.path(cache_dir(), sprintf("exemplars_%s_%s_%s_%s.rds", sc$id, substr(sc$hash, 8, 19),
                                 utils::packageVersion("uflusim"), n %||% "default"))
}

has_exemplars <- function(sc) file.exists(file.path(sc$dir, "exemplars.yaml"))

# Body of the background job (also callable directly, e.g. in tests).
exemplar_job <- function(dir, n, file) {
  sc <- uflusim::read_scenario(dir)
  ex <- uflusim::read_exemplars(dir, sc)
  # (runs in a fresh R process: use nothing from the app's own environment)
  if (is.null(n)) n <- if (is.null(ex$replicates)) 500 else ex$replicates
  t0 <- Sys.time()
  res <- lapply(ex$exemplars, function(e) uflusim::run_replicates(sc, e, n = n, seed = 1L))
  names(res) <- vapply(ex$exemplars, `[[`, "", "id")
  out <- list(hash = sc$hash, n = n, seconds = as.numeric(difftime(Sys.time(), t0, units = "secs")),
              labels = stats::setNames(vapply(ex$exemplars, `[[`, "", "label"), names(res)),
              res = res)
  dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
  tmp <- paste0(file, ".tmp")
  saveRDS(out, tmp)
  file.rename(tmp, file)
  invisible(out)
}

# Start (or reuse) the exemplar runs for a scenario.
# Returns list(state = "done", value) | list(state = "running", proc, file) |
# list(state = "none").
exemplar_start <- function(sc, n = NULL) {
  if (!has_exemplars(sc)) return(list(state = "none"))
  file <- exemplar_cache_file(sc, n)
  if (file.exists(file)) return(list(state = "done", value = readRDS(file)))
  job <- exemplar_job
  environment(job) <- globalenv()   # don't ship the app's environment to the child process
  proc <- callr::r_bg(function(dir, n, file, job) job(dir, n, file),
                      args = list(dir = sc$dir, n = n, file = file, job = job),
                      package = FALSE, supervise = TRUE)
  list(state = "running", proc = proc, file = file, started = Sys.time())
}

# Advance a running job: returns the new state.
exemplar_poll <- function(st) {
  if (!identical(st$state, "running") || st$proc$is_alive()) return(st)
  if (file.exists(st$file)) return(list(state = "done", value = readRDS(st$file)))
  err <- tryCatch({ st$proc$get_result(); "finished without a result" }, error = function(e) conditionMessage(e))
  list(state = "failed", error = err)
}

# Weekly matrix with weeks after an outbreak died out filled with 0
# (NA is "game over"; it only ends early by extinction).
fill_after_end <- function(m) { m[is.na(m)] <- 0; m }
