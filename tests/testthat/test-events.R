test_that("eed_events validates", {
  expect_error(eed_events(daughter_N = 1e-3, extinction_N = 1e-2), "below")
  expect_equal(eed_events(scope = "clade")$scope, "clade")
})

test_that("a seed fixes the event sequence", {
  cs <- landscape_case()
  ev <- eed_events(speciation_rate = 0.05, jump_sd = 0.1)
  a <- eed_simulate(cs$model, cs$state, seq(0, 60, 10), ev, backend = "rtmb", seed = 3)
  b <- eed_simulate(cs$model, cs$state, seq(0, 60, 10), ev, backend = "rtmb", seed = 3)
  expect_identical(a$events, b$events)
  expect_gt(sum(a$events$event == "speciation"), 0)
})

test_that("without events, richness is constant and the run reaches the end", {
  cs <- landscape_case()
  s <- eed_simulate(cs$model, cs$state, seq(0, 20, 5), eed_events(extinction_N = 0), backend = "rtmb")
  expect_equal(nrow(s$events), 0)
  expect_equal(eed_richness(s)$richness, rep(6L, 5))
  expect_equal(s$t_end, 20)
})

test_that("extinction removes species at the threshold", {
  cs <- landscape_case()
  s <- eed_simulate(cs$model, cs$state, seq(0, 50, 5), eed_events(extinction_N = 1e-3), backend = "rtmb")
  ext <- s$events[s$events$event == "extinction", ]
  expect_gt(nrow(ext), 0)
  expect_false(any(ext$id %in% s$final$ids))
  expect_true(all(s$final$N > 1e-3))
})

test_that("runaway richness stops the run with an explanatory warning", {
  g <- gaussian_model()
  st <- eed_state(matrix(0, 1, 1), 0.1)
  ev <- eed_events(speciation_rate = 0.2, jump_sd = 0.05, max_species = 10)
  expect_warning(s <- eed_simulate(g, st, seq(0, 500, 10), ev, backend = "rtmb", seed = 1),
                 "carrying capacity")
  expect_identical(s$stopped, "max_species")
  expect_lt(s$t_end, 500)
  expect_equal(length(s$final$ids), 11)
})

test_that("check-based extinction removes species only at events", {
  cs <- landscape_case()
  ev <- eed_events(speciation_rate = 0.05, scope = "clade", extinction = "checks", check_rate = 0.2,
                   extinction_N = 1e-3, birth_extinction_N = 1e-4)
  s <- eed_simulate(cs$model, cs$state, seq(0, 80, 10), ev, backend = "rtmb", seed = 8)
  ext <- s$events[s$events$event == "extinction", ]
  expect_gt(nrow(ext), 0)
  ## every extinction time is also an event time (a check or a speciation), never a root
  expect_true(all(ext$time %in% s$events$time))
  expect_false(any(ext$id %in% s$final$ids))
})
