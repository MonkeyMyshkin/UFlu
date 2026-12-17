# SPDX-License-Identifier: GPL-3.0-or-later

sess <- list(code = "ABCDEF", scenario_hash = proto$hash)
check1 <- function(json, ...) {
  check_payloads(data.frame(relay_id = 1L, received_at = now_utc(), payload = json), sess, by_hash, ...)
}

test_that("results codes from the student app decode", {
  j <- payload_json()
  expect_identical(decode_results_code(make_code(j)), j)
  expect_identical(decode_results_code(paste0("  ", gsub("(.{40})", "\\1\n", make_code(j)), " ")), j)  # wrapped by email
  expect_error(decode_results_code("hello"), "start with UFLU1")
  expect_error(decode_results_code(substr(make_code(j), 1, 60)), "incomplete")
})

test_that("a good game is accepted, verified and not flagged", {
  chk <- check1(payload_json())
  expect_equal(nrow(chk$ok), 1)
  expect_true(chk$ok$verified)
  expect_identical(chk$ok$flags, "")
})

test_that("malformed results are rejected with a reason", {
  bad <- c("{not json", "[]", strrep("x", MAX_PAYLOAD_BYTES + 1),
           payload_json(edit = function(p) { p$schema <- 2L; p }),
           payload_json(edit = function(p) { p$weeks <- 99L; p }),
           payload_json(edit = function(p) { p$choices$lockdown <- I(0L); p }),
           payload_json(edit = function(p) { p$choices <- list(other = I(rep(0L, p$weeks))); p }),
           payload_json(edit = function(p) { p$totals <- NULL; p }))
  chk <- check_payloads(data.frame(relay_id = seq_along(bad), received_at = now_utc(), payload = bad), sess, by_hash)
  expect_equal(nrow(chk$ok), 0)
  expect_equal(nrow(chk$rejected), length(bad))
  expect_true(all(nzchar(chk$rejected$reason)))
})

test_that("doubtful results are kept but flagged", {
  f <- function(edit, ...) check1(payload_json(edit = edit, ...))$ok$flags
  expect_match(f(function(p) { p$totals$deaths_total <- 0; p$totals$deaths <- I(c(0, 0)); p }), "not_verified")
  expect_match(f(function(p) { p$scenario_hash <- "sha256:00"; p }), "other_scenario")
  expect_match(f(function(p) { p$uflusim_version <- "0.0.1"; p }), "other_version")
  expect_match(f(NULL, session = ""), "practice")
  expect_match(f(NULL, session = "ZZZZZZ"), "other_session")
  expect_match(f(NULL, nickname = "xX_Edgelord_Xx"), "odd_nickname")
  expect_equal(flag_text("practice,other_version"), unname(FLAG_TEXT[c("practice", "other_version")]))
})

test_that("the same game is stored once, however it arrives", {
  db_add_session("DUPDUP", proto$id, proto$hash)
  j <- payload_json(session = "DUPDUP")
  s2 <- list(code = "DUPDUP", scenario_hash = proto$hash)
  a <- check_payloads(data.frame(relay_id = 7L, received_at = now_utc(), payload = j), s2, by_hash)
  b <- check_payloads(data.frame(relay_id = NA_integer_, received_at = now_utc(), payload = j), s2, by_hash, source = "code")
  expect_equal(db_insert_results("DUPDUP", a$ok), 1L)
  expect_equal(db_insert_results("DUPDUP", b$ok), 0L)
  expect_equal(nrow(db_submissions("DUPDUP")), 1L)
  db_note_relay("DUPDUP", 9L, 2L, 5L)
  expect_equal(db_last_relay_id("DUPDUP"), 9)
  s <- db_sessions(); s <- s[s$code == "DUPDUP", ]
  expect_equal(c(s$results, s$joined, s$rejected), c(1, 5, 2))
  db_delete_session("DUPDUP")
  expect_false("DUPDUP" %in% db_sessions()$code)
})

test_that("class data: one row per game, with choices summarised", {
  db_add_session("CLSCLS", proto$id, proto$hash)
  s2 <- list(code = "CLSCLS", scenario_hash = proto$hash)
  none <- list(school_closure = rep(0, 26), lockdown = rep(0, 26))
  early <- list(school_closure = rep(0, 26), lockdown = c(0, 0, rep(1, 8), rep(0, 16)))
  twice <- list(school_closure = c(0, 1, 1, 0, 0, 1, 1, rep(0, 19)), lockdown = rep(0, 26))
  js <- c(payload_json(none, 2028, "CLSCLS", "Brave Otter", 1), payload_json(early, 2028, "CLSCLS", "Brave Otter", 2),
          payload_json(twice, 7, "CLSCLS", "Calm Heron", 1))
  chk <- check_payloads(data.frame(relay_id = 1:3, received_at = now_utc(), payload = js), s2, by_hash)
  db_insert_results("CLSCLS", chk$ok)
  cg <- class_games(db_submissions("CLSCLS"), proto)
  g <- cg$games
  expect_equal(nrow(g), 3)
  expect_equal(g$play, c(1, 2, 1))
  expect_true(g$never_intervened[1])
  expect_equal(g$first_lockdown[2], 3)
  expect_identical(g$policy[2], paste0("Lockdown 3\u2013", g$weeks[2]))   # in force until the game ended
  expect_true(g$reimposed_school_closure[3])
  expect_equal(nrow(select_games(g, "first")), 2)
  expect_equal(select_games(g, "latest")$play[select_games(g, "latest")$nickname == "Brave Otter"], 2)

  expect_equal(sum(filter_games(g, "never")), 1)
  expect_equal(sum(filter_games(g, "used:lockdown")), 1)
  expect_equal(sum(filter_games(g, "started_by:lockdown", week = 2)), 0)
  expect_equal(sum(filter_games(g, "started_by:lockdown", week = 3)), 1)
  expect_equal(sum(filter_games(g, "reimposed:school_closure")), 1)
  expect_equal(which(filter_games(g, "near", point = list(deaths = g$deaths[2], cost = g$cost[2]))), 2)
  expect_true(all(c("By choice", "By outcome") %in% names(picker_choices(cg))))

  # picking prefers students not yet called
  set.seed(1)
  p1 <- pick_student(g, rep(TRUE, 3), called = "Brave Otter")
  expect_equal(p1$game$nickname, "Calm Heron")
  p2 <- pick_student(g, rep(TRUE, 3), called = c("Brave Otter", "Calm Heron"))
  expect_false(p2$fresh)
  expect_null(pick_student(g, rep(FALSE, 3))$game)

  tab <- class_table(cg)
  expect_equal(tab$Nickname, g$nickname)   # arrival order, never ranked
  csv <- class_table(cg, for_csv = TRUE)
  expect_true(all(c("deaths", "cost", "policy", "seed", "flags") %in% names(csv)))
})

test_that("best trade-offs are the games no other game beats on both", {
  expect_equal(pareto_front(c(0, 10, 5, 5), c(100, 1, 50, 60)), c(TRUE, TRUE, TRUE, FALSE))
})

test_that("money and weeks are formatted for people", {
  expect_equal(gbp(c(1500, 88e6, 3.62e9)), c("\u00a31,500", "\u00a388m", "\u00a33.6bn"))
  expect_equal(runs_text(c(0, 1, 1, 0, 1)), "2\u20133, 5")
  expect_equal(runs_text(c(0, 0)), "")
})

test_that("a demo class can be simulated and passes the checks", {
  pl <- demo_payloads(proto, "DEMO99", n = 12, seed = 3)
  chk <- check_payloads(data.frame(relay_id = NA_integer_, received_at = now_utc(), payload = pl),
                        list(code = "DEMO99", scenario_hash = proto$hash), by_hash, source = "demo")
  expect_equal(nrow(chk$ok), 12)
  expect_true(all(chk$ok$verified))
  expect_equal(length(unique(chk$ok$nickname)), 12)
})

test_that("exemplar runs produce what the Chance views need", {
  f <- file.path(Sys.getenv("UFLU_CACHE"), "ex.rds")
  ex <- exemplar_job(proto$dir, 20, f)
  expect_true(file.exists(f))
  expect_setequal(names(ex$res), c("do_nothing", "schools_only", "early_lockdown", "late_lockdown", "reactive"))
  expect_equal(nrow(ex$res$do_nothing$summary), 20)
  expect_false(anyNA(fill_after_end(ex$res$early_lockdown$reported_cases)))
})

test_that("every plot draws without error", {
  pl <- demo_payloads(proto, "PLOTPL", n = 15, seed = 5)
  db_add_session("PLOTPL", proto$id, proto$hash)
  chk <- check_payloads(data.frame(relay_id = NA_integer_, received_at = now_utc(), payload = pl),
                        list(code = "PLOTPL", scenario_hash = proto$hash), by_hash)
  db_insert_results("PLOTPL", chk$ok)
  cg <- class_games(db_submissions("PLOTPL"), proto); g <- cg$games
  ex <- readRDS(file.path(Sys.getenv("UFLU_CACHE"), "ex.rds"))
  grDevices::pdf(NULL); on.exit(grDevices::dev.off())
  expect_silent(plot_scatter(g, ex, selected_id = g$id[1]))
  expect_silent(plot_scatter(NULL, NULL))
  expect_silent(plot_curves(cg, g, 26, "deaths", g$id[2]))
  expect_equal(sort(plot_timeline(cg, g, 26, g$id[3])), sort(g$id))
  expect_silent(plot_distributions(g, g$id[1]))
  expect_silent(plot_fans(ex, cg, g, 26))
  expect_silent(plot_ex_outcomes(ex, g, "cost"))
  rep <- run_replicates(proto, cg$payloads[[1]]$choices, n = 30)
  expect_silent(plot_luck(rep, g[1, ]))
})
