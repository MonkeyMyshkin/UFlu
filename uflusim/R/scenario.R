# SPDX-License-Identifier: GPL-3.0-or-later
#
# Reading and validating scenario files (scenario.yaml) and exemplar
# strategy files (exemplars.yaml). See PLAN.md section 4.

SCENARIO_SCHEMA_VERSION <- 1L

# YAML 1.1 (used by the yaml package) reads y/n/yes/no/on/off as booleans,
# which turns keys like `N:`, `on:` and `off:` into TRUE/FALSE. Follow YAML 1.2
# instead: only true/false are booleans, everything else stays a string.
yaml_read <- function(text) {
  keep <- function(truth) function(x) {
    v <- tolower(x)
    if (v == "true") TRUE else if (v == "false") FALSE else x
  }
  yaml::yaml.load(text, eval.expr = FALSE,
                  handlers = list("bool#yes" = keep(TRUE), "bool#no" = keep(FALSE)))
}

# ---- small validation toolkit ------------------------------------------------

new_checker <- function() {
  env <- new.env()
  env$errors <- character()
  env$add <- function(path, msg) env$errors <- c(env$errors, sprintf("%s: %s", path, msg))
  env
}

finish_checks <- function(ck, what) {
  if (length(ck$errors)) {
    stop(sprintf("%s has %d problem%s:\n%s", what, length(ck$errors),
                 if (length(ck$errors) == 1) "" else "s",
                 paste0("  - ", ck$errors, collapse = "\n")), call. = FALSE)
  }
}

is_num <- function(x, n = 1) is.numeric(x) && length(x) == n && !anyNA(x)
is_str <- function(x) is.character(x) && length(x) == 1 && !is.na(x) && nzchar(x)
is_flag <- function(x) is.logical(x) && length(x) == 1 && !is.na(x)

chk_num <- function(ck, x, path, min = -Inf, max = Inf, n = 1, whole = FALSE, required = TRUE) {
  if (is.null(x)) { if (required) ck$add(path, "is required"); return(invisible(FALSE)) }
  x <- unlist(x)
  if (!is_num(x, n)) { ck$add(path, sprintf("must be %s", if (n == 1) "a number" else sprintf("%d numbers", n))); return(invisible(FALSE)) }
  if (any(x < min) || any(x > max)) ck$add(path, sprintf("must be between %s and %s", format(min), format(max)))
  if (whole && any(x != round(x))) ck$add(path, "must be a whole number")
  invisible(TRUE)
}

chk_str <- function(ck, x, path, required = TRUE, choices = NULL, pattern = NULL) {
  if (is.null(x)) { if (required) ck$add(path, "is required"); return(invisible(FALSE)) }
  if (!is_str(x)) { ck$add(path, "must be a non-empty string"); return(invisible(FALSE)) }
  if (!is.null(choices) && !x %in% choices) ck$add(path, sprintf("must be one of: %s", paste(choices, collapse = ", ")))
  if (!is.null(pattern) && !grepl(pattern, x)) ck$add(path, sprintf("must match %s", pattern))
  invisible(TRUE)
}

chk_keys <- function(ck, x, path, allowed, reserved = character()) {
  if (!is.list(x) || (length(x) && is.null(names(x)))) { ck$add(path, "must be a mapping (key: value)"); return(invisible(FALSE)) }
  for (k in setdiff(names(x), allowed)) {
    if (k %in% reserved) ck$add(sprintf("%s.%s", path, k), "is reserved for a future version and not yet supported")
    else ck$add(sprintf("%s.%s", path, k), sprintf("unknown key (allowed: %s)", paste(allowed, collapse = ", ")))
  }
  invisible(TRUE)
}

chk_rule <- function(ck, x, path, variables) {
  if (is.null(x)) { ck$add(path, "is required"); return(NULL) }
  tryCatch(rule_parse(x, variables), error = function(e) { ck$add(path, conditionMessage(e)); NULL })
}

chk_template <- function(ck, x, path, required = TRUE) {
  if (!chk_str(ck, x, path, required = required)) return(invisible(FALSE))
  bad <- setdiff(template_names(x), names(template_placeholders()))
  if (length(bad)) ck$add(path, sprintf("unknown placeholder%s {%s}", if (length(bad) > 1) "s" else "",
                                        paste(bad, collapse = "}, {")))
  invisible(TRUE)
}

chk_image <- function(ck, x, path, dir, required = TRUE) {
  if (!chk_str(ck, x, path, required = required)) return(invisible(FALSE))
  if (!grepl("\\.(webp|png|jpe?g|svg)$", x, ignore.case = TRUE)) ck$add(path, "must be a .webp, .png, .jpg or .svg file")
  if (!is.null(dir) && !file.exists(file.path(dir, x))) ck$add(path, sprintf("file not found: %s", x))
  invisible(TRUE)
}

as_list_of_maps <- function(ck, x, path) {
  if (is.null(x)) return(list())
  if (!is.list(x) || !is.null(names(x))) { ck$add(path, "must be a list of items (each starting with '- ')"); return(list()) }
  x
}

# ---- scenario ---------------------------------------------------------------

SCENARIO_KEYS <- c("schema_version", "id", "version", "title", "logo", "intro", "simulator",
                   "population", "parameters", "initial", "time", "surveillance", "interventions",
                   "events", "outcomes", "news", "end_screens", "credits")

#' Read and validate a scenario
#'
#' Reads `scenario.yaml`, checks every field (reporting all problems at once,
#' with their YAML path), compiles its conditions, and builds the
#' simulator's parameters and initial state.
#'
#' @param path path to `scenario.yaml`, or to the folder containing it.
#' @param text alternatively, the YAML text itself.
#' @param dir folder that image paths are relative to (default: the file's
#'   folder). `NULL` skips checking that image files exist.
#' @return An object of class `uflu_scenario`: the parsed file plus
#'   `$hash` (SHA-256 of the file), `$params` (simulator parameters),
#'   `$init` (initial state), `$rules` (compiled conditions) and `$dir`.
#' @export
read_scenario <- function(path = NULL, text = NULL, dir = NULL) {
  if (is.null(text)) {
    if (is.null(path)) stop("Give `path` or `text`", call. = FALSE)
    if (dir.exists(path)) path <- file.path(path, "scenario.yaml")
    if (!file.exists(path)) stop("Scenario file not found: ", path, call. = FALSE)
    text <- paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    if (missing(dir)) dir <- dirname(normalizePath(path))
  }
  raw <- tryCatch(yaml_read(text),
                  error = function(e) stop("Scenario is not valid YAML: ", conditionMessage(e), call. = FALSE))
  sc <- validate_scenario(raw, dir)
  sc$hash <- scenario_hash(text)
  sc$dir <- dir
  sc
}

validate_scenario <- function(sc, dir) {
  ck <- new_checker()
  if (!is.list(sc) || is.null(names(sc))) stop("Scenario must be a YAML mapping", call. = FALSE)
  if ("exemplars" %in% names(sc)) {
    ck$add("exemplars", "exemplar strategies belong in exemplars.yaml: anything in scenario.yaml is sent to students")
    sc$exemplars <- NULL
  }
  chk_keys(ck, sc, "scenario", SCENARIO_KEYS)

  chk_num(ck, sc$schema_version, "schema_version", whole = TRUE)
  if (is_num(sc$schema_version) && sc$schema_version != SCENARIO_SCHEMA_VERSION) {
    ck$add("schema_version", sprintf("this version of uflusim reads schema_version %d", SCENARIO_SCHEMA_VERSION))
  }
  chk_str(ck, sc$id, "id", pattern = "^[a-z0-9][a-z0-9-]*$")
  chk_str(ck, sc$version, "version", pattern = "^[0-9]+\\.[0-9]+\\.[0-9]+$")
  chk_str(ck, sc$title, "title")
  chk_image(ck, sc$logo, "logo", dir)
  if (chk_keys(ck, sc$intro %||% list(), "intro", c("image", "alt", "text"))) {
    chk_image(ck, sc$intro$image, "intro.image", dir)
    chk_str(ck, sc$intro$alt, "intro.alt")
    chk_template(ck, sc$intro$text, "intro.text")
  }

  # simulator
  sims <- simulators()
  sim <- NULL
  if (chk_str(ck, sc$simulator, "simulator", choices = names(sims))) sim <- sims[[sc$simulator]]

  # population
  groups <- character()
  if (chk_keys(ck, sc$population %||% list(), "population", c("N", "groups", "prop"))) {
    chk_num(ck, sc$population$N, "population.N", min = 1, whole = TRUE)
    groups <- unlist(sc$population$groups)
    if (!is.character(groups) || !length(groups)) {
      ck$add("population.groups", "must be a list of group names")
    } else if (!is.null(sim) && !identical(groups, sim$groups)) {
      ck$add("population.groups", sprintf("simulator %s needs groups [%s]", sim$name, paste(sim$groups, collapse = ", ")))
    }
    if (chk_num(ck, sc$population$prop, "population.prop", 0, 1, n = length(groups)) &&
        abs(sum(unlist(sc$population$prop)) - 1) > 1e-9) {
      ck$add("population.prop", "must add up to 1")
    }
  }
  ng <- length(groups)

  # parameters (checked in detail when the simulator builds them, below)
  par_keys <- c("R0", "beta0", "beta", "latent_mean", "latent_shape", "infectious_mean",
                "infectious_shape", "rel_susceptibility", "ifr", "substeps")
  if (chk_keys(ck, sc$parameters %||% list(), "parameters", par_keys)) {
    for (k in c("latent_shape", "infectious_shape", "substeps")) {
      chk_num(ck, sc$parameters[[k]], paste0("parameters.", k), min = 1, whole = TRUE, required = FALSE)
    }
    if (ng) {
      chk_num(ck, sc$parameters$ifr, "parameters.ifr", 0, 1, n = ng, required = FALSE)
      chk_num(ck, sc$parameters$rel_susceptibility, "parameters.rel_susceptibility", 0, n = ng, required = FALSE)
    }
  }
  if (chk_keys(ck, sc$initial %||% list(), "initial", c("infectious", "exposed")) && ng) {
    chk_num(ck, sc$initial$infectious, "initial.infectious", 0, n = ng, whole = TRUE)
    chk_num(ck, sc$initial$exposed, "initial.exposed", 0, n = ng, whole = TRUE, required = FALSE)
  }

  # time
  if (chk_keys(ck, sc$time %||% list(), "time", c("reporting_interval_days", "horizon_intervals", "end_on_extinction"))) {
    chk_num(ck, sc$time$reporting_interval_days, "time.reporting_interval_days", 1, 365, whole = TRUE)
    chk_num(ck, sc$time$horizon_intervals, "time.horizon_intervals", 1, 520, whole = TRUE)
    if (!is.null(sc$time$end_on_extinction) && !is_flag(sc$time$end_on_extinction)) {
      ck$add("time.end_on_extinction", "must be true or false")
    }
  }
  sc$time$end_on_extinction <- sc$time$end_on_extinction %||% TRUE

  # surveillance
  sv <- sc$surveillance %||% list()
  if (chk_keys(ck, sv, "surveillance", c("case_definition", "reporting_fraction", "reporting_delay_intervals", "shown"))) {
    chk_str(ck, sv$case_definition, "surveillance.case_definition", required = FALSE,
            choices = c("infection", "onset", "recovery"))
    chk_num(ck, sv$reporting_fraction, "surveillance.reporting_fraction", 0, 1, required = FALSE)
    chk_num(ck, sv$reporting_delay_intervals, "surveillance.reporting_delay_intervals", 0, 52, whole = TRUE, required = FALSE)
    shown <- unlist(sv$shown)
    ok_shown <- c("reported_cases", "deaths", "costs")
    if (!is.null(shown) && (!is.character(shown) || any(!shown %in% ok_shown))) {
      ck$add("surveillance.shown", sprintf("must be a list drawn from: %s", paste(ok_shown, collapse = ", ")))
    }
  }
  sc$surveillance <- utils::modifyList(
    list(case_definition = "recovery", reporting_fraction = 1, reporting_delay_intervals = 0L,
         shown = list("reported_cases", "deaths")), sv)

  # interventions
  ivs <- as_list_of_maps(ck, sc$interventions, "interventions")
  if (!length(ivs)) ck$add("interventions", "at least one intervention is required")
  iv_ids <- character()
  for (i in seq_along(ivs)) {
    p <- sprintf("interventions[%d]", i); iv <- ivs[[i]]
    if (!chk_keys(ck, iv, p, c("id", "label", "image", "alt", "tooltip", "effect", "cost_per_day", "news_on", "news_off"),
                  reserved = c("min_duration_intervals", "switch_cost"))) next
    if (chk_str(ck, iv$id, paste0(p, ".id"), pattern = "^[a-z][a-z0-9_]*$")) {
      if (iv$id %in% iv_ids) ck$add(paste0(p, ".id"), sprintf("duplicate id '%s'", iv$id))
      iv_ids <- c(iv_ids, iv$id)
    }
    chk_str(ck, iv$label, paste0(p, ".label"))
    chk_image(ck, iv$image, paste0(p, ".image"), dir)
    chk_str(ck, iv$alt, paste0(p, ".alt"))
    chk_str(ck, iv$tooltip, paste0(p, ".tooltip"))
    chk_num(ck, iv$cost_per_day, paste0(p, ".cost_per_day"), 0)
    chk_template(ck, iv$news_on, paste0(p, ".news_on"), required = FALSE)
    chk_template(ck, iv$news_off, paste0(p, ".news_off"), required = FALSE)
    check_effect(ck, iv$effect, paste0(p, ".effect"), groups, allowed = "sus_multiplier")
  }
  variables <- names(rule_variables(iv_ids))
  rules <- list(events = list(), news = list(), end = NULL)

  # events
  evs <- as_list_of_maps(ck, sc$events, "events")
  ev_ids <- character()
  for (i in seq_along(evs)) {
    p <- sprintf("events[%d]", i); ev <- evs[[i]]
    if (!chk_keys(ck, ev, p, c("id", "type", "condition", "reversible", "probability", "at_interval",
                              "duration_intervals", "repeat", "effect", "on", "off"))) next
    if (chk_str(ck, ev$id, paste0(p, ".id"), pattern = "^[a-z][a-z0-9_]*$")) {
      if (ev$id %in% c(ev_ids, iv_ids)) ck$add(paste0(p, ".id"), sprintf("duplicate id '%s'", ev$id))
      ev_ids <- c(ev_ids, ev$id)
    }
    type <- ev$type %||% ""
    chk_str(ck, ev$type, paste0(p, ".type"), choices = c("threshold", "random", "scheduled"))
    compiled <- NULL
    if (type == "threshold") {
      compiled <- chk_rule(ck, ev$condition, paste0(p, ".condition"), variables)
      if (!is.null(ev$reversible) && !is_flag(ev$reversible)) ck$add(paste0(p, ".reversible"), "must be true or false")
    } else if (type == "random") {
      chk_num(ck, ev$probability, paste0(p, ".probability"), 0, 1)
      if (!is.null(ev$condition)) compiled <- chk_rule(ck, ev$condition, paste0(p, ".condition"), variables)
    } else if (type == "scheduled") {
      chk_num(ck, ev$at_interval, paste0(p, ".at_interval"), 1, whole = TRUE)
    }
    if (type %in% c("random", "scheduled")) {
      chk_num(ck, ev$duration_intervals, paste0(p, ".duration_intervals"), 1, whole = TRUE, required = FALSE)
      if (!is.null(ev$`repeat`) && !is_flag(ev$`repeat`)) ck$add(paste0(p, ".repeat"), "must be true or false")
    }
    check_effect(ck, ev$effect, paste0(p, ".effect"), groups,
                 allowed = c("mortality_multiplier", "sus_multiplier"), required = FALSE)
    for (side in c("on", "off")) {
      pp <- sprintf("%s.%s", p, side); msg <- ev[[side]]
      if (is.null(msg)) { if (side == "on") ck$add(pp, "is required (what students see when it happens)"); next }
      if (!chk_keys(ck, msg, pp, c("image", "alt", "title", "text"))) next
      chk_image(ck, msg$image, paste0(pp, ".image"), dir)
      chk_str(ck, msg$alt, paste0(pp, ".alt"))
      chk_str(ck, msg$title, paste0(pp, ".title"))
      chk_template(ck, msg$text, paste0(pp, ".text"))
    }
    if (is_str(ev$id)) rules$events[[ev$id]] <- compiled
  }

  # outcomes
  oc <- sc$outcomes %||% list()
  if (chk_keys(ck, oc, "outcomes", c("costs", "case_cost_basis"))) {
    if (chk_keys(ck, oc$costs %||% list(), "outcomes.costs", c("per_case", "per_death"))) {
      chk_num(ck, oc$costs$per_case, "outcomes.costs.per_case", 0)
      chk_num(ck, oc$costs$per_death, "outcomes.costs.per_death", 0)
    }
    chk_str(ck, oc$case_cost_basis, "outcomes.case_cost_basis", required = FALSE,
            choices = c("true_cases", "reported_cases"))
  }
  sc$outcomes$case_cost_basis <- oc$case_cost_basis %||% "true_cases"

  # news
  news <- as_list_of_maps(ck, sc$news, "news")
  if (!length(news)) ck$add("news", "at least one news item is required (the last one usually has when: TRUE)")
  for (i in seq_along(news)) {
    p <- sprintf("news[%d]", i)
    if (!chk_keys(ck, news[[i]], p, c("when", "text"))) next
    rules$news[[i]] <- chk_rule(ck, news[[i]]$when, paste0(p, ".when"), variables)
    chk_template(ck, news[[i]]$text, paste0(p, ".text"))
  }

  # end screens
  es <- sc$end_screens %||% list()
  if (chk_keys(ck, es, "end_screens", c("good", "bad", "good_when", "good_alt", "bad_alt",
                                         "good_title", "good_text", "bad_title", "bad_text"))) {
    chk_image(ck, es$good, "end_screens.good", dir)
    chk_image(ck, es$bad, "end_screens.bad", dir)
    chk_str(ck, es$good_alt, "end_screens.good_alt")
    chk_str(ck, es$bad_alt, "end_screens.bad_alt")
    for (k in c("good_title", "bad_title")) chk_str(ck, es[[k]], paste0("end_screens.", k), required = FALSE)
    for (k in c("good_text", "bad_text")) chk_template(ck, es[[k]], paste0("end_screens.", k), required = FALSE)
    rules$end <- chk_rule(ck, es$good_when, "end_screens.good_when", variables)
  }
  if (chk_keys(ck, sc$credits %||% list(), "credits", c("images", "code"))) {
    chk_str(ck, sc$credits$images, "credits.images")
  }

  finish_checks(ck, sprintf("Scenario '%s'", sc$id %||% "?"))

  # Build the simulator's parameters and initial state (its own checks apply)
  built <- tryCatch(sim$from_scenario(sc), error = function(e) {
    stop(sprintf("Scenario '%s' has a problem in population/parameters/initial: %s", sc$id, conditionMessage(e)),
         call. = FALSE)
  })
  sc$params <- built$params
  sc$init <- built$init
  sc$rules <- rules
  class(sc) <- "uflu_scenario"
  sc
}

check_effect <- function(ck, eff, path, groups, allowed, required = TRUE) {
  if (is.null(eff)) { if (required) ck$add(path, "is required"); return(invisible()) }
  if (!chk_keys(ck, eff, path, c("type", "target", "value"))) return(invisible())
  chk_str(ck, eff$type, paste0(path, ".type"), choices = allowed)
  tg <- unlist(eff$target)
  if (!is.character(tg) || !length(tg) || any(!tg %in% groups)) {
    ck$add(paste0(path, ".target"), sprintf("must be a list of groups drawn from: %s", paste(groups, collapse = ", ")))
  }
  chk_num(ck, eff$value, paste0(path, ".value"), 0)
  invisible()
}

#' @export
print.uflu_scenario <- function(x, ...) {
  cat(sprintf("<uflu_scenario> %s (%s v%s)\n", x$title, x$id, x$version))
  cat(sprintf("  simulator %s, N = %s, R0 = %.2f, %d x %d-day intervals\n", x$simulator,
              format(x$params$N, big.mark = ","), x$params$R0,
              x$time$horizon_intervals, x$time$reporting_interval_days))
  cat("  interventions:", paste(vapply(x$interventions, `[[`, "", "id"), collapse = ", "), "\n")
  cat("  events:", if (length(x$events)) paste(vapply(x$events, `[[`, "", "id"), collapse = ", ") else "none", "\n")
  cat("  ", x$hash, "\n", sep = "")
  invisible(x)
}

#' List the scenarios in a folder
#'
#' @param root folder containing one sub-folder per scenario.
#' @return Data frame with `id`, `title`, `version`, `logo` and `dir`, for
#'   every sub-folder whose `scenario.yaml` is valid. Invalid ones are skipped
#'   with a warning.
#' @export
list_scenarios <- function(root) {
  dirs <- list.dirs(root, recursive = FALSE)
  dirs <- dirs[file.exists(file.path(dirs, "scenario.yaml"))]
  rows <- lapply(dirs, function(d) {
    tryCatch({
      sc <- read_scenario(d)
      data.frame(id = sc$id, title = sc$title, version = sc$version,
                 logo = file.path(d, sc$logo), dir = d)
    }, error = function(e) { warning(conditionMessage(e), call. = FALSE); NULL })
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) data.frame(id = character(), title = character(), version = character(),
                               logo = character(), dir = character()) else out
}

# ---- exemplars ----------------------------------------------------------------

#' Read and validate exemplar strategies
#'
#' Exemplars are fixed strategies the master app replays many times to show
#' the effect of chance. They live in `exemplars.yaml`, next to (but never
#' shipped with) `scenario.yaml`. Each exemplar switches interventions either
#' on a fixed schedule (`schedule: {lockdown: ["3-10"]}`) or by threshold
#' rules on what a decision-maker would see (`rules:` with `on` / `off`
#' conditions, checked at the start of each interval on the previous
#' interval's data). Each intervention is controlled one way or the other.
#'
#' @param path path to `exemplars.yaml`, or the scenario folder.
#' @param scenario the matching [read_scenario()] object.
#' @param text alternatively, the YAML text itself.
#' @return An object of class `uflu_exemplars`.
#' @export
read_exemplars <- function(path = NULL, scenario, text = NULL) {
  stopifnot(inherits(scenario, "uflu_scenario"))
  if (is.null(text)) {
    if (dir.exists(path)) path <- file.path(path, "exemplars.yaml")
    if (!file.exists(path)) stop("Exemplars file not found: ", path, call. = FALSE)
    text <- paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  }
  ex <- tryCatch(yaml_read(text),
                 error = function(e) stop("Exemplars file is not valid YAML: ", conditionMessage(e), call. = FALSE))
  ck <- new_checker()
  if (!is.list(ex) || is.null(names(ex))) stop("Exemplars file must be a YAML mapping", call. = FALSE)
  chk_keys(ck, ex, "exemplars file", c("scenario", "replicates", "exemplars"))
  if (chk_str(ck, ex$scenario, "scenario") && ex$scenario != scenario$id) {
    ck$add("scenario", sprintf("is '%s' but the scenario is '%s'", ex$scenario, scenario$id))
  }
  chk_num(ck, ex$replicates, "replicates", 1, 100000, whole = TRUE, required = FALSE)
  ex$replicates <- ex$replicates %||% 500L

  iv_ids <- vapply(scenario$interventions, `[[`, "", "id")
  horizon <- scenario$time$horizon_intervals
  variables <- names(rule_variables(iv_ids))
  items <- as_list_of_maps(ck, ex$exemplars, "exemplars")
  if (!length(items)) ck$add("exemplars", "at least one exemplar is required")
  ids <- character()
  for (i in seq_along(items)) {
    p <- sprintf("exemplars[%d]", i); e <- items[[i]]
    if (!chk_keys(ck, e, p, c("id", "label", "description", "schedule", "rules"))) next
    if (chk_str(ck, e$id, paste0(p, ".id"), pattern = "^[a-z][a-z0-9_]*$")) {
      if (e$id %in% ids) ck$add(paste0(p, ".id"), sprintf("duplicate id '%s'", e$id))
      ids <- c(ids, e$id)
    }
    chk_str(ck, e$label, paste0(p, ".label"))
    plan <- matrix(FALSE, nrow = horizon, ncol = length(iv_ids), dimnames = list(NULL, iv_ids))
    sched <- e$schedule %||% list()
    if (length(sched) && chk_keys(ck, sched, paste0(p, ".schedule"), iv_ids)) {
      for (iv in intersect(names(sched), iv_ids)) {
        weeks <- tryCatch(parse_intervals(sched[[iv]], horizon),
                          error = function(err) { ck$add(sprintf("%s.schedule.%s", p, iv), conditionMessage(err)); integer() })
        plan[weeks, iv] <- TRUE
      }
    }
    compiled <- list()
    rl <- as_list_of_maps(ck, e$rules, paste0(p, ".rules"))
    for (j in seq_along(rl)) {
      pr <- sprintf("%s.rules[%d]", p, j)
      if (!chk_keys(ck, rl[[j]], pr, c("intervention", "on", "off"))) next
      iv <- rl[[j]]$intervention
      if (chk_str(ck, iv, paste0(pr, ".intervention"), choices = iv_ids)) {
        if (iv %in% names(sched)) ck$add(paste0(pr, ".intervention"), sprintf("'%s' is already on a schedule", iv))
        if (iv %in% names(compiled)) ck$add(paste0(pr, ".intervention"), sprintf("'%s' has more than one rule", iv))
      }
      on <- chk_rule(ck, rl[[j]]$on, paste0(pr, ".on"), variables)
      off <- if (is.null(rl[[j]]$off)) NULL else chk_rule(ck, rl[[j]]$off, paste0(pr, ".off"), variables)
      if (is_str(iv)) compiled[[iv]] <- list(on = on, off = off)
    }
    items[[i]]$plan <- plan
    items[[i]]$compiled_rules <- compiled
  }
  finish_checks(ck, sprintf("Exemplars for '%s'", scenario$id))
  names(items) <- ids
  structure(list(scenario = ex$scenario, scenario_hash = scenario$hash, replicates = as.integer(ex$replicates),
                 exemplars = items), class = "uflu_exemplars")
}

# "3-10", 12, "1-4, 8" -> integer weeks
parse_intervals <- function(x, horizon) {
  parts <- unlist(lapply(unlist(x), function(v) strsplit(as.character(v), ",")[[1]]))
  out <- integer()
  for (part in trimws(parts)) {
    if (grepl("^[0-9]+$", part)) {
      w <- as.integer(part)
    } else if (grepl("^[0-9]+\\s*-\\s*[0-9]+$", part)) {
      ab <- as.integer(strsplit(gsub("\\s", "", part), "-")[[1]])
      if (ab[1] > ab[2]) stop(sprintf("range '%s' runs backwards", part), call. = FALSE)
      w <- seq(ab[1], ab[2])
    } else {
      stop(sprintf("'%s' is not a week or a range like 3-10", part), call. = FALSE)
    }
    if (any(w < 1 | w > horizon)) stop(sprintf("'%s' is outside weeks 1-%d", part, horizon), call. = FALSE)
    out <- c(out, w)
  }
  sort(unique(out))
}

#' @export
print.uflu_exemplars <- function(x, ...) {
  cat(sprintf("<uflu_exemplars> %d strategies for %s, %d replicates each\n",
              length(x$exemplars), x$scenario, x$replicates))
  for (e in x$exemplars) cat(sprintf("  - %s: %s\n", e$id, e$label))
  invisible(x)
}

# SHA-256 of the scenario text, normalised so that copies of the same file
# hash alike wherever they are read: CRLF line endings and trailing blank
# lines or spaces are ignored (Shinylive, for one, adds a final newline when
# it writes bundled files into webR's file system).
scenario_hash <- function(text) {
  text <- gsub("\r\n?", "\n", enc2utf8(paste(text, collapse = "\n")))
  text <- sub("[[:space:]]+$", "", text)
  paste0("sha256:", tools::sha256sum(bytes = charToRaw(text)))
}
