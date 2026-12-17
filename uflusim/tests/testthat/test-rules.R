# Tests for the scenario condition language and text templates.

vars <- names(rule_variables(c("lockdown", "school_closure")))
ev <- function(text, ...) rule_eval(rule_parse(text, vars), list(...))

test_that("comparisons work for every operator", {
  expect_true(ev("reported_cases > 100", reported_cases = 101))
  expect_false(ev("reported_cases > 100", reported_cases = 100))
  expect_true(ev("reported_cases >= 100", reported_cases = 100))
  expect_true(ev("deaths < 5", deaths = 4))
  expect_true(ev("deaths <= 5", deaths = 5))
  expect_true(ev("week == 1", week = 1))
  expect_true(ev("week != 1", week = 2))
})

test_that("and binds tighter than or; not and brackets work", {
  # a | b & c  ==  a | (b & c)
  expect_true(ev("week == 1 | deaths > 5 & prevalence > 5", week = 1, deaths = 0, prevalence = 0))
  expect_false(ev("(week == 1 | deaths > 5) & prevalence > 5", week = 1, deaths = 0, prevalence = 0))
  expect_true(ev("!(week == 1)", week = 2))
  expect_true(ev("not week == 1 and deaths > 0", week = 2, deaths = 1))
  expect_true(ev("week == 1 || week == 2", week = 2))
  expect_true(ev("week >= 1 && week <= 3", week = 2))
  expect_true(ev("TRUE"))
  expect_false(ev("FALSE"))
  expect_true(rule_eval(rule_parse(TRUE), list()))
})

test_that("numbers can be negative, decimal, scientific or use underscores", {
  expect_true(ev("growth < -0.2", growth = -0.3))
  expect_true(ev("total_cost < 1e9", total_cost = 5e8))
  expect_true(ev("total_cost < 1_000_000_000", total_cost = 5e8))
  expect_true(ev("growth > .5", growth = 0.6))
})

test_that("intervention state variables are available", {
  expect_true(ev("active.lockdown == 1 & growth < 0", active.lockdown = 1, growth = -0.1))
  expect_error(rule_parse("active.curfew == 1", vars), "unknown variable 'active.curfew'")
})

test_that("missing values make a comparison false, not an error", {
  expect_false(ev("growth > 0.2", growth = NA))
  expect_true(ev("!(growth > 0.2)", growth = NA))
  expect_error(ev("growth > 0.2"), "no value supplied")
})

test_that("bad conditions give clear errors and nothing is ever evaluated as R", {
  expect_error(rule_parse("cases > 100", vars), "unknown variable 'cases'")
  expect_error(rule_parse("week 1", vars), "expected a comparison")
  expect_error(rule_parse("week >", vars), "expected a number")
  expect_error(rule_parse("week > 1 week", vars), "unexpected")
  expect_error(rule_parse("(week > 1", vars), "missing '\\)'")
  expect_error(rule_parse("", vars), "non-empty")
  expect_error(rule_parse("system('rm -rf /') > 1", vars), "unknown variable 'system'|unexpected")
  expect_error(rule_parse("week > 1; quit()", vars), "unexpected character")
  expect_error(rule_parse("week > reported_cases", vars), "expected a number")
})

test_that("compiled rules record their variables", {
  r <- rule_parse("reported_cases > 200 & active.lockdown == 0", vars)
  expect_setequal(r$vars, c("reported_cases", "active.lockdown"))
  expect_output(print(r), "reported_cases > 200")
})

test_that("templates fill and format placeholders", {
  expect_equal(template_fill("{reported_cases} cases, {deaths} deaths",
                             list(reported_cases = 12345.4, deaths = 7)),
               "12,345 cases, 7 deaths")
  expect_equal(template_fill("down {growth_pct}%", list(growth_pct = -23.6)), "down 24%")
  expect_equal(template_fill("spent {total_cost}", list(total_cost = 1.24e9)), "spent £1.2bn")
  expect_equal(template_fill("week {week}", list(week = NA)), "week –")
  expect_equal(template_fill("no placeholders", list()), "no placeholders")
  expect_equal(format_gbp(c(950, 12000, 3.5e6, 2.26e9, -4e6)),
               c("£950", "£12k", "£3.5m", "£2.3bn", "-£4.0m"))
})
