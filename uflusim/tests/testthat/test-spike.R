test_that("rbinom_chain is reproducible and conserves count", {
  set.seed(1); a <- rbinom_chain(1000L, 0.1, 50L)
  set.seed(1); b <- rbinom_chain(1000L, 0.1, 50L)
  expect_identical(a, b)
  expect_lte(sum(a), 1000L)
  expect_true(all(a >= 0L))
})

test_that("spike_info matches the stored native fixture", {
  # Fixture recorded natively; Phase 0 checks webR gives the same checksum.
  info <- spike_info(2027L)
  expect_length(info$draws, 20L)
  expect_identical(info$checksum, spike_fixture_checksum)
})
