# Validate every scenario in scenarios/ (and its exemplars), and check that the
# package's test fixture still matches the prototype. Run from the repo root:
#   Rscript tools/validate_scenarios.R
library(uflusim)
ok <- TRUE
for (d in list.dirs("scenarios", recursive = FALSE)) {
  if (!file.exists(file.path(d, "scenario.yaml"))) next
  res <- tryCatch({
    sc <- read_scenario(d)
    msg <- sprintf("OK   %-24s v%s  %s", sc$id, sc$version, substr(sc$hash, 1, 19))
    if (file.exists(file.path(d, "exemplars.yaml"))) {
      ex <- read_exemplars(d, sc)
      msg <- paste0(msg, sprintf("  (%d exemplars)", length(ex$exemplars)))
    }
    msg
  }, error = function(e) { ok <<- FALSE; sprintf("FAIL %s\n%s", d, conditionMessage(e)) })
  cat(res, "\n")
}
fixture <- "uflusim/tests/testthat/fixtures/prototype"
for (f in c("scenario.yaml", "exemplars.yaml")) {
  same <- identical(readLines(file.path("scenarios/prototype", f)), readLines(file.path(fixture, f)))
  if (!same) { ok <- FALSE; cat(sprintf("FAIL %s/%s differs from scenarios/prototype/%s: copy it across\n", fixture, f, f)) }
}
if (!ok) quit(status = 1)
