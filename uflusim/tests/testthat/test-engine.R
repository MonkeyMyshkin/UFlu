# Tests for the game engine.

fixture_dir <- test_path("fixtures", "prototype")
proto_text <- function() paste(readLines(file.path(fixture_dir, "scenario.yaml")), collapse = "\n")
scen <- function(text = proto_text()) read_scenario(text = text, dir = NULL)
edit <- function(old, new, text = proto_text()) {
  stopifnot(grepl(old, text, fixed = TRUE)); sub(old, new, text, fixed = TRUE)
}
# Replace the whole events: block
with_events <- function(events_yaml, text = proto_text()) {
  sub("(?s)\nevents:\n.*?\n(?=outcomes:)", paste0("\nevents:\n", events_yaml, "\n"), text, perl = TRUE)
}
popup <- '    on: { image: img/doctor.webp, alt: "a", title: "ON", text: "on in week {week}" }
    off: { image: img/doctor.webp, alt: "a", title: "OFF", text: "off" }'
play <- function(sc, seed = 1, policy = function(w) list(), weeks = Inf) {
  g <- game_new(sc, seed)
  while (!g$finished && g$week < weeks) {
    pol <- policy(g$week + 1L)
    if (length(pol)) g <- game_set_policy(g, pol)
    g <- game_advance(g)
  }
  g
}
sc <- scen()

# ---- basics and reproducibility ---------------------------------------------

test_that("a new game starts at week 0 with everything off", {
  g <- game_new(sc, 5)
  expect_s3_class(g, "uflu_game")
  expect_equal(g$week, 0)
  expect_false(any(g$policy))
  expect_false(g$finished)
  expect_equal(g$seed, 5L)
  expect_equal(nrow(game_weekly(g)), 0)
  expect_output(print(g), "week 0 of 26")
  expect_type(game_new(sc)$seed, "integer")           # picks a seed itself
  expect_error(game_new(sc, 1.5), "whole number")
})

test_that("same seed and choices give the same game; other seeds differ", {
  pol <- function(w) list(lockdown = w %in% 5:8)
  a <- play(sc, 7, pol); b <- play(sc, 7, pol); c <- play(sc, 8, pol)
  expect_identical(game_weekly(a), game_weekly(b))
  expect_identical(a$x, b$x)
  expect_false(identical(game_weekly(a)$true_cases, game_weekly(c)$true_cases))
})

test_that("the game neither disturbs nor depends on the caller's random numbers", {
  set.seed(1); expected <- runif(3)
  set.seed(1)
  g <- game_new(sc, 3); g <- game_advance(g)
  expect_identical(runif(3), expected)
  # Other code using random numbers between weeks changes nothing
  g1 <- game_new(sc, 3); g2 <- game_new(sc, 3)
  for (w in 1:6) {
    g1 <- game_advance(g1)
    set.seed(w); invisible(runif(100)); rm(.Random.seed, envir = globalenv())
    g2 <- game_advance(g2)
  }
  expect_identical(game_weekly(g1), game_weekly(g2))
})

test_that("policy checks", {
  g <- game_new(sc, 1)
  expect_error(game_set_policy(g, list(curfew = TRUE)), "Unknown intervention: curfew")
  g <- game_set_policy(g, list(lockdown = 1))
  expect_true(g$policy[["lockdown"]])
  expect_false(g$policy[["school_closure"]])
  g <- game_set_policy(g, c(school_closure = TRUE))
  expect_true(all(g$policy))
  done <- play(scen(edit("horizon_intervals: 26", "horizon_intervals: 2")))
  expect_true(done$finished)
  expect_error(game_advance(done), "finished")
  expect_error(game_set_policy(done, list(lockdown = TRUE)), "finished")
})

# ---- interventions, costs and reporting -------------------------------------

test_that("intervention effects multiply per group", {
  g <- game_set_policy(game_new(sc, 1), list(lockdown = TRUE, school_closure = TRUE))
  m <- current_multipliers(g)
  expect_equal(m$sus, c(0.75 * 0.15, 0.15))
  expect_equal(m$mort, c(1, 1))
  g <- game_set_policy(g, list(lockdown = FALSE))
  expect_equal(current_multipliers(g)$sus, c(0.75, 1))
})

test_that("costs add up exactly", {
  g <- play(sc, 11, function(w) list(lockdown = w %in% 2:3, school_closure = w == 3), weeks = 5)
  wk <- game_weekly(g)
  expect_gte(g$week, 3)
  expect_equal(wk$cost_interventions, c(0, 3.5e6 * 7, 4e6 * 7, 0, 0)[seq_len(g$week)])
  expect_equal(wk$cost_cases, wk$true_cases * 500)
  expect_equal(wk$cost_deaths, (wk$deaths_low + wk$deaths_high) * 2e6)
  s <- game_summary(g)
  expect_equal(s$cost[["total"]], sum(wk$cost_interventions + wk$cost_cases + wk$cost_deaths))
  expect_equal(s$intervention_weeks[["lockdown"]], 2)
})

test_that("cases follow the case definition, and reporting fraction and delay apply", {
  g <- play(sc, 2, weeks = 8)
  wk <- game_weekly(g); d <- game_daily(g)
  wk_of <- (d$day - 1) %/% 7 + 1
  expect_equal(wk$true_cases, as.numeric(tapply(d$exit_low + d$exit_high, wk_of, sum)))  # recovery
  expect_equal(wk$reported_cases, wk$true_cases)                                       # fraction 1, no delay
  expect_equal(d$day, 1:56)

  onset <- play(scen(edit("case_definition: recovery", "case_definition: onset")), 2, weeks = 8)
  d2 <- game_daily(onset)
  expect_equal(game_weekly(onset)$true_cases, as.numeric(tapply(d2$onset_low + d2$onset_high, wk_of, sum)))

  half <- play(scen(edit("reporting_fraction: 1.0", "reporting_fraction: 0.5")), 4, weeks = 12)
  wk <- game_weekly(half)
  expect_true(all(wk$reported_cases <= wk$true_cases))
  expect_equal(sum(wk$reported_cases) / sum(wk$true_cases), 0.5, tolerance = 0.1)

  late <- play(scen(edit("reporting_delay_intervals: 0", "reporting_delay_intervals: 2")), 2, weeks = 8)
  wk_late <- game_weekly(late); wk_now <- game_weekly(g)
  expect_equal(wk_late$true_cases, wk_now$true_cases)                 # same epidemic
  expect_equal(wk_late$reported_cases, c(0, 0, wk_now$reported_cases[1:6]))
})

test_that("case costs can use reported cases", {
  txt <- edit("case_cost_basis: true_cases", "case_cost_basis: reported_cases",
              edit("reporting_fraction: 1.0", "reporting_fraction: 0.5"))
  wk <- game_weekly(play(scen(txt), 4, weeks = 10))
  expect_equal(wk$cost_cases, wk$reported_cases * 500)
})

# ---- events -------------------------------------------------------------------

test_that("the prototype's hospital event switches on and off with prevalence", {
  low_cap <- scen(edit("condition: \"prevalence > 100\"", "condition: \"prevalence > 20\""))
  g <- game_new(low_cap, 21)
  seen_on <- seen_off <- FALSE
  while (!g$finished) {
    g <- game_set_policy(g, list(lockdown = g$week + 1L >= 6))
    before <- g$ev_active[["hospital_overload"]]
    g <- game_advance(g)
    after <- g$ev_active[["hospital_overload"]]
    expect_equal(after, g$finished && before || (!g$finished && g$values$prevalence > 20))
    if (length(g$last$events_on)) { seen_on <- TRUE; expect_equal(g$last$events_on[[1]]$title, "Hospitals overwhelmed") }
    if (length(g$last$events_off)) { seen_off <- TRUE; expect_equal(g$last$events_off[[1]]$title, "Pressure eases") }
  }
  expect_true(seen_on); expect_true(seen_off)
  # While it is in force, deaths use 10x the IFR
  g <- game_new(low_cap, 1); g$ev_active[["hospital_overload"]] <- TRUE
  expect_equal(current_multipliers(g)$mort, c(10, 10))
  wk <- game_weekly(play(low_cap, 21, function(w) list(lockdown = w >= 6)))
  expect_true(any(wk$event.hospital_overload == 1) && any(wk$event.hospital_overload == 0))
})

test_that("a non-reversible threshold event stays on", {
  txt <- edit("reversible: true", "reversible: false",
              edit("condition: \"prevalence > 100\"", "condition: \"week >= 2\""))
  g <- play(scen(txt), 3, weeks = 6)
  expect_equal(game_weekly(g)$event.hospital_overload, c(0, 0, 1, 1, 1, 1))
})

test_that("scheduled events start on time and last their duration", {
  ev <- paste0('  - id: heatwave
    type: scheduled
    at_interval: 3
    duration_intervals: 2
    effect: { type: sus_multiplier, target: [low, high], value: 2 }
', popup)
  g <- game_new(scen(with_events(ev)), 1)
  pops <- list()
  for (w in 1:6) { g <- game_advance(g); pops[[w]] <- c(length(g$last$events_on), length(g$last$events_off)) }
  expect_equal(game_weekly(g)$event.heatwave, c(0, 0, 1, 1, 0, 0))
  expect_equal(pops[[2]], c(1, 0))                       # announced at the end of week 2
  expect_equal(pops[[4]], c(0, 1))                       # and its end at the end of week 4
  expect_equal(g$last$events_on, list())
  # at_interval 1: in force from the start, announced by game_new()
  g <- game_new(scen(with_events(sub("at_interval: 3", "at_interval: 1", ev))), 1)
  expect_true(g$ev_active[["heatwave"]])
  expect_equal(g$last$events_on[[1]]$title, "ON")
  expect_equal(g$last$events_on[[1]]$text, "on in week 0")
})

test_that("random events follow their probability and repeat setting", {
  ev <- function(p, rep = "false") paste0('  - id: superspreader
    type: random
    probability: ', p, '
    duration_intervals: 1
    repeat: ', rep, '
    effect: { type: sus_multiplier, target: [low], value: 3 }
', popup)
  always <- play(scen(with_events(ev(1))), 1, weeks = 6)
  expect_equal(game_weekly(always)$event.superspreader, c(0, 1, 0, 0, 0, 0))   # once only
  again <- play(scen(with_events(ev(1, "true"))), 1, weeks = 6)
  expect_equal(game_weekly(again)$event.superspreader, c(0, 1, 0, 1, 0, 1))  # on, ends, fires again
  never <- play(scen(with_events(ev(0))), 1, weeks = 6)
  expect_equal(sum(game_weekly(never)$event.superspreader), 0)
  # random draws are part of the seeded game: reproducible
  half <- scen(with_events(ev(0.5, "true")))
  expect_identical(game_weekly(play(half, 9, weeks = 12)), game_weekly(play(half, 9, weeks = 12)))
})

test_that("random events can be conditional", {
  ev <- paste0('  - id: panic
    type: random
    probability: 1
    condition: "week >= 4"
    effect: { type: sus_multiplier, target: [low], value: 1.5 }
', popup)
  g <- play(scen(with_events(ev)), 2, weeks = 7)
  expect_equal(game_weekly(g)$event.panic, c(0, 0, 0, 0, 1, 1, 1))
})

# ---- news and endings ----------------------------------------------------------

test_that("news reports policy changes, then the first matching headline", {
  g <- game_advance(game_new(sc, 2))
  expect_equal(g$last$news, "Health officials confirm the first Outfluenza cases in Cambridge.")
  g <- game_advance(game_set_policy(g, list(school_closure = TRUE)))
  expect_equal(g$last$news[1], "Schools across Cambridge close their gates.")
  expect_length(g$last$news, 2)
  g <- game_advance(game_set_policy(g, list(school_closure = FALSE)))
  expect_equal(g$last$news[1], "Pupils return to classrooms.")
  expect_false(any(grepl("\\{", unlist(g$last$news))))   # all placeholders filled
})

test_that("the game ends at the horizon, or early when the outbreak dies out", {
  short <- play(scen(edit("horizon_intervals: 26", "horizon_intervals: 3")), 1)
  expect_equal(short$week, 3); expect_equal(short$end_reason, "horizon")
  none <- scen(edit("infectious: [3, 0]", "infectious: [0, 0]"))
  g <- play(none, 1)
  expect_equal(g$week, 1); expect_equal(g$end_reason, "extinction")
  expect_true(game_summary(g)$faded_out)
  keep <- play(scen(edit("infectious: [3, 0]", "infectious: [0, 0]",
                         edit("end_on_extinction: true", "end_on_extinction: false"))), 1)
  expect_equal(keep$week, 26); expect_equal(keep$end_reason, "horizon")
})

test_that("the end screen follows the scenario's good_when", {
  g <- play(scen(edit("horizon_intervals: 26", "horizon_intervals: 2")), 1)
  expect_equal(game_summary(g)$end_screen, "good")                 # cheap
  g <- play(scen(edit("horizon_intervals: 26", "horizon_intervals: 2")), 1, function(w) list(lockdown = TRUE))
  expect_equal(game_summary(g)$end_screen, "good")                 # £49m < £1bn
  pricey <- scen(edit("cost_per_day: 3500000", "cost_per_day: 100000000",
                      edit("horizon_intervals: 26", "horizon_intervals: 2")))
  expect_equal(game_summary(play(pricey, 1, function(w) list(lockdown = TRUE)))$end_screen, "bad")
  expect_true(is.na(game_summary(game_new(sc, 1))$end_screen))     # not finished yet
})

# ---- summary, payload and replay ---------------------------------------------

test_that("summary totals agree with the weekly figures and the model state", {
  g <- play(sc, 17, function(w) list(school_closure = w > 3))
  s <- game_summary(g); wk <- game_weekly(g)
  expect_equal(s$weeks, g$week)
  expect_equal(s$cases, sum(wk$true_cases))
  expect_equal(s$infections, sum(wk$infections))
  tot <- seir2_totals(sc$params, g$x)
  expect_equal(unname(s$deaths[c("low", "high")]), unname(tot["D", ]))
  expect_equal(s$infections, sum(tot[c("E", "I", "R", "D"), ]) - 3)   # everyone infected after the 3 seeds
})

test_that("a payload survives JSON and replays exactly", {
  g <- play(sc, 123, function(w) list(lockdown = w %in% 4:9, school_closure = w %in% 3:20))
  p <- game_payload(g, session = "K7Q2XD", nickname = "Blue Otter", play_number = 2)
  expect_equal(p$weeks, g$week)
  expect_equal(p$scenario_hash, sc$hash)
  js <- jsonlite::toJSON(p, auto_unbox = TRUE, digits = NA)
  back <- jsonlite::fromJSON(js, simplifyVector = FALSE)
  r <- game_replay(sc, back)
  expect_true(r$verified)
  expect_identical(game_weekly(r$game), game_weekly(g))
  # Tampering or a different scenario is detected
  back$totals$deaths[[2]] <- back$totals$deaths[[2]] + 1
  expect_false(game_replay(sc, back)$verified)
  other <- scen(paste0(proto_text(), "\n# edited"))
  expect_match(game_replay(other, jsonlite::fromJSON(js, simplifyVector = FALSE))$reason, "scenario file differs")
})

test_that("one-week games keep arrays in JSON", {
  g <- play(scen(edit("horizon_intervals: 26", "horizon_intervals: 1")), 1)
  js <- jsonlite::toJSON(game_payload(g), auto_unbox = TRUE)
  expect_match(js, '"lockdown":[0]', fixed = TRUE)
  expect_true(game_replay(sc <- scen(edit("horizon_intervals: 26", "horizon_intervals: 1")),
                          jsonlite::fromJSON(js, simplifyVector = FALSE))$verified)
})

test_that("playing fixed choices matches playing by hand", {
  pol <- function(w) list(lockdown = w %in% 5:7, school_closure = w >= 2)
  g <- play(sc, 31, pol)
  ch <- g$choices[seq_len(g$week), , drop = FALSE]
  expect_identical(game_weekly(game_play_choices(sc, ch, 31)), game_weekly(g))
  p <- game_payload(g)
  expect_identical(game_weekly(game_play_choices(sc, p$choices, 31)), game_weekly(g))
})

# ---- strategies and replicates -------------------------------------------------

ex <- read_exemplars(scenario = sc, text = paste(readLines(file.path(fixture_dir, "exemplars.yaml")), collapse = "\n"))

test_that("scheduled strategies follow their plan", {
  g <- play_strategy(sc, ex$exemplars$late_lockdown, 4)
  wk <- game_weekly(g)
  expect_equal(which(wk$policy.lockdown == 1), intersect(10:17, seq_len(g$week)))
  expect_true(all(wk$policy.school_closure == 0))
})

test_that("rule strategies react to last week's reported cases", {
  for (seed in 1:15) {
    g <- play_strategy(sc, ex$exemplars$reactive, seed)
    wk <- game_weekly(g)
    on <- wk$policy.lockdown == 1
    prev <- c(0, wk$reported_cases[-nrow(wk)])
    was <- c(FALSE, on[-length(on)])
    expected <- ifelse(!was, prev > 200, !(prev < 50))
    expect_equal(on, expected)
  }
})

test_that("replicates are reproducible and shaped for the master's charts", {
  r1 <- run_replicates(sc, ex$exemplars$early_lockdown, n = 20, seed = 100)
  r2 <- run_replicates(sc, ex$exemplars$early_lockdown, n = 20, seed = 100)
  expect_identical(r1, r2)
  expect_equal(nrow(r1$summary), 20)
  expect_equal(r1$summary$seed, 100:119)
  expect_equal(dim(r1$reported_cases), c(20, 26))
  short <- r1$summary$weeks < 26
  if (any(short)) expect_true(is.na(r1$reported_cases[which(short)[1], 26]))
  # Replicating a student's choices
  g <- play(sc, 5, function(w) list(lockdown = w %in% 3:6))
  rs <- run_replicates(sc, game_payload(g)$choices, n = 5, seed = 5)
  expect_equal(rs$summary$cases[1], game_summary(g)$cases)       # seed 5 is the student's own game
})

test_that("the engine fixture game is unchanged (compared against webR)", {
  g <- play(sc, 2028, function(w) list(lockdown = w %in% 9:10, school_closure = w %in% 4:12))
  s <- game_summary(g)
  expect_equal(c(weeks = s$weeks, cases = s$cases, deaths = s$deaths[["total"]], cost = s$cost[["total"]]),
               engine_fixture_expected)
})
