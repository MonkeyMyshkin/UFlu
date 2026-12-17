# Tests for reading and validating scenario and exemplar files.

fixture_dir <- test_path("fixtures", "prototype")
proto_text <- function() paste(readLines(file.path(fixture_dir, "scenario.yaml")), collapse = "\n")
ex_text <- function() paste(readLines(file.path(fixture_dir, "exemplars.yaml")), collapse = "\n")
load_proto <- function(text = proto_text()) read_scenario(text = text, dir = NULL)

# Edit the prototype's YAML text: replace one exact snippet
edit_proto <- function(old, new, text = proto_text()) {
  stopifnot(grepl(old, text, fixed = TRUE))
  sub(old, new, text, fixed = TRUE)
}
expect_problem <- function(text, pattern) {
  expect_error(load_proto(text), pattern, fixed = TRUE)
}

# ---- the prototype -------------------------------------------------------

test_that("the prototype scenario loads, with parameters and initial state built", {
  sc <- load_proto()
  expect_s3_class(sc, "uflu_scenario")
  expect_equal(sc$id, "uflu-cambridge")
  expect_equal(sc$params$N, 145700)
  expect_equal(sc$params$R0, 1.5)
  expect_equal(unname(sc$params$prop[["high"]]), 0.2, tolerance = 1e-4)
  expect_equal(unname(sc$params$ifr), c(1e-4, 1e-2))
  expect_equal(seir2_totals(sc$params, sc$init)["I", ], c(low = 3, high = 0))
  expect_equal(sc$time$horizon_intervals, 26)
  expect_length(sc$interventions, 2)
  expect_s3_class(sc$rules$events$hospital_overload, "uflu_rule")
  expect_length(sc$rules$news, length(sc$news))
  expect_s3_class(sc$rules$end, "uflu_rule")
  expect_match(sc$hash, "^sha256:[0-9a-f]{64}$")
  expect_output(print(sc), "Outfluenza comes to Cambridge")
})

test_that("YAML 1.2 rules: N, on and off are keys, not booleans", {
  sc <- load_proto()
  expect_equal(sc$population$N, 145700)
  expect_equal(sc$events[[1]]$on$title, "Hospitals overwhelmed")
  expect_equal(sc$events[[1]]$off$title, "Pressure eases")
  expect_true(sc$time$end_on_extinction)
})

test_that("the hash identifies the exact file", {
  a <- load_proto()$hash
  expect_equal(load_proto()$hash, a)
  expect_false(identical(load_proto(paste0(proto_text(), "\n# a comment")), a))
})

test_that("the hash ignores line endings and trailing blank lines", {
  # e.g. Shinylive adds a final newline when it writes files into webR
  txt <- proto_text()
  h <- read_scenario(text = txt)$hash
  expect_equal(read_scenario(text = paste0(txt, "\n\n"))$hash, h)
  expect_equal(read_scenario(text = gsub("\n", "\r\n", txt))$hash, h)
  f <- tempfile(fileext = ".yaml")
  writeLines(txt, f)
  expect_equal(uflusim:::scenario_hash(readLines(f)), h)
  cat(txt, "\n\n\n", file = f, sep = "")
  expect_equal(uflusim:::scenario_hash(readLines(f)), h)
})

test_that("defaults are filled in", {
  txt <- sub("surveillance:\n(  [^\n]*\n)+", "", proto_text(), perl = TRUE)
  expect_false(grepl("case_definition", txt))
  sc <- load_proto(txt)
  expect_equal(sc$surveillance$case_definition, "recovery")
  expect_equal(sc$surveillance$reporting_fraction, 1)
  expect_equal(sc$outcomes$case_cost_basis, "true_cases")
})

test_that("the simulator registry builds the same parameters as seir2_params()", {
  sc <- load_proto()
  direct <- seir2_params(N = 145700, prop_high = 0.2, R0 = 1.5, ifr = c(1e-4, 1e-2))
  expect_equal(sc$params$beta, direct$beta)
})

# ---- validation ----------------------------------------------------------

test_that("all problems are reported together, with their YAML paths", {
  txt <- edit_proto("R0: 1.5", "R0: 1.5\n  colour: blue")
  txt <- edit_proto("label: \"Lockdown\"", "label: \"\"", txt)
  txt <- edit_proto("target: [low, high], value: 0.15", "target: [children], value: 0.15", txt)
  err <- tryCatch(load_proto(txt), error = conditionMessage)
  expect_match(err, "3 problems", fixed = TRUE)
  expect_match(err, "parameters.colour: unknown key", fixed = TRUE)
  expect_match(err, "interventions[2].label: must be a non-empty string", fixed = TRUE)
  expect_match(err, "interventions[2].effect.target: must be a list of groups", fixed = TRUE)
})

test_that("common mistakes are caught", {
  expect_problem(edit_proto("prop: [0.8, 0.2]", "prop: [0.8, 0.3]"), "population.prop: must add up to 1")
  expect_problem(edit_proto("latent_shape: 2 ", "latent_shape: 2.5 "), "parameters.latent_shape: must be a whole number")
  expect_problem(edit_proto("ifr: [0.0001, 0.01]", "ifr: [0.0001]"), "parameters.ifr: must be 2 numbers")
  expect_problem(edit_proto("simulator: seir2_erlang", "simulator: network"), "simulator: must be one of")
  expect_problem(edit_proto("schema_version: 1", "schema_version: 2"), "reads schema_version 1")
  expect_problem(edit_proto("id: uflu-cambridge", "id: UFlu Cambridge"), "id: must match")
  expect_problem(edit_proto("id: lockdown", "id: school_closure"), "duplicate id 'school_closure'")
  expect_problem(edit_proto("condition: \"prevalence > 100\"", "condition: \"beds > 100\""),
                 "events[1].condition: unknown variable 'beds'")
  expect_problem(edit_proto("text: \"Cases falling: {reported_cases} reported this week.\"",
                            "text: \"Cases falling: {cases} reported this week.\""),
                 "news[4].text: unknown placeholder {cases}")
  expect_problem(edit_proto("type: threshold", "type: sometimes"), "events[1].type: must be one of")
  expect_problem(edit_proto("cost_per_day: 3500000", "cost_per_day: -1"), "interventions[2].cost_per_day: must be between")
  expect_problem(edit_proto("    cost_per_day: 3500000", "    cost_per_day: 3500000\n    min_duration_intervals: 2"),
                 "reserved for a future version")
  expect_problem(edit_proto("case_cost_basis: true_cases", "case_cost_basis: true"),
                 "outcomes.case_cost_basis: must be a non-empty string")
  expect_problem(paste0(proto_text(), "\nexemplars:\n  - id: x\n"), "exemplars: exemplar strategies belong in exemplars.yaml")
  expect_error(load_proto(edit_proto("infectious: [3, 0]", "infectious: [200000, 0]")), "More seeds")
  expect_error(load_proto(edit_proto("latent_mean: 2 ", "latent_mean: 0.25 ")), "substeps")
  expect_error(read_scenario(text = "id: [unclosed"), "not valid YAML")
})

test_that("image files are checked when a folder is given", {
  d <- tempfile("scenario"); dir.create(d)
  writeLines(proto_text(), file.path(d, "scenario.yaml"))
  err <- tryCatch(read_scenario(d), error = conditionMessage)
  expect_match(err, "logo: file not found: img/logo.webp", fixed = TRUE)
  dir.create(file.path(d, "img"))
  for (f in c("logo", "trace", "school", "positive_pm", "sad_pm", "doctor")) {
    file.create(file.path(d, "img", paste0(f, ".webp")))
  }
  expect_s3_class(read_scenario(d), "uflu_scenario")
  file.copy(file.path(fixture_dir, "exemplars.yaml"), d)
  ls <- list_scenarios(dirname(d))
  expect_true("uflu-cambridge" %in% ls$id)
})

# ---- exemplars -------------------------------------------------------------

test_that("the prototype exemplars load into plans and rules", {
  sc <- load_proto()
  ex <- read_exemplars(scenario = sc, text = ex_text())
  expect_s3_class(ex, "uflu_exemplars")
  expect_equal(ex$replicates, 500)
  expect_named(ex$exemplars, c("do_nothing", "schools_only", "early_lockdown", "late_lockdown", "reactive"))
  expect_equal(which(ex$exemplars$early_lockdown$plan[, "lockdown"]), 3:10)
  expect_true(all(ex$exemplars$schools_only$plan[, "school_closure"]))
  expect_false(any(ex$exemplars$do_nothing$plan))
  r <- ex$exemplars$reactive$compiled_rules$lockdown
  expect_true(rule_eval(r$on, list(reported_cases = 250)))
  expect_true(rule_eval(r$off, list(reported_cases = 20)))
  expect_equal(ex$scenario_hash, sc$hash)
  expect_output(print(ex), "5 strategies")
})

test_that("exemplar mistakes are caught", {
  sc <- load_proto()
  bad <- function(old, new) {
    txt <- ex_text(); stopifnot(grepl(old, txt, fixed = TRUE))
    tryCatch(read_exemplars(scenario = sc, text = sub(old, new, txt, fixed = TRUE)),
             error = conditionMessage)
  }
  expect_match(bad("scenario: uflu-cambridge", "scenario: other"), "is 'other' but the scenario is 'uflu-cambridge'")
  expect_match(bad("lockdown: [\"3-10\"]", "lockdown: [\"3-40\"]"), "outside weeks 1-26")
  expect_match(bad("lockdown: [\"3-10\"]", "lockdown: [\"10-3\"]"), "runs backwards")
  expect_match(bad("lockdown: [\"3-10\"]", "curfew: [\"3-10\"]"), "schedule.curfew: unknown key")
  expect_match(bad("intervention: lockdown", "intervention: curfew"), "intervention: must be one of")
  expect_match(bad("on: \"reported_cases > 200\"", "on: \"reported > 200\""), "unknown variable 'reported'")
  both <- sub("  - id: reactive\n", "  - id: reactive\n    schedule:\n      lockdown: [\"1-2\"]\n", ex_text(), fixed = TRUE)
  expect_error(read_exemplars(scenario = sc, text = both), "already on a schedule")
})

test_that("schedules accept single weeks, ranges and comma lists", {
  expect_equal(parse_intervals(list("1-3", 8, "10, 12-13"), 26), c(1:3, 8, 10, 12, 13))
  expect_error(parse_intervals("week 3", 26), "is not a week")
})

test_that("end screens can have titles and texts with placeholders", {
  sc <- read_scenario(text = paste(readLines(test_path("fixtures", "prototype", "scenario.yaml")), collapse = "\n"))
  expect_equal(sc$end_screens$good_title, "Crisis managed")
  expect_match(template_fill(sc$end_screens$bad_text, list(total_cost = 2e9, deaths = 12)), "\u00a32.0bn")
  txt <- sub("  bad_text: |", "  bad_text: \"Cost {money}\"\n  old_text: |",
             paste(readLines(test_path("fixtures", "prototype", "scenario.yaml")), collapse = "\n"), fixed = TRUE)
  expect_error(read_scenario(text = txt), "end_screens.bad_text")
})
