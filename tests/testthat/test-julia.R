test_that("Julia and RTMB right-hand sides agree", {
  julia_ready()
  cs <- landscape_case()
  a <- eed_rhs(cs$model, cs$state, "julia")
  b <- eed_rhs(cs$model, cs$state, "rtmb")
  expect_equal(a$dX, b$dX, tolerance = 1e-10)
  expect_equal(a$dN, b$dN, tolerance = 1e-10)
  g <- gaussian_model()
  st <- eed_state(matrix(c(-0.5, 0, 0.7), 3, 1), c(0.2, 0.3, 0.1))
  expect_equal(eed_rhs(g, st, "julia")$dX, eed_rhs(g, st, "rtmb")$dX, tolerance = 1e-10)
})

test_that("Julia and RTMB give the same events and trajectories", {
  julia_ready()
  cs <- landscape_case()
  ev <- eed_events(speciation_rate = 0.05, scope = "clade", jump_sd = 0.1)
  tt <- seq(0, 80, 10)
  j <- eed_simulate(cs$model, cs$state, tt, ev, backend = "julia", seed = 5, rtol = 1e-9, atol = 1e-11)
  r <- eed_simulate(cs$model, cs$state, tt, ev, backend = "rtmb", seed = 5, rtol = 1e-9, atol = 1e-11)
  expect_equal(j$events$event, r$events$event)
  expect_equal(j$events$id, r$events$id)
  expect_equal(j$events$parent, r$events$parent)
  expect_equal(j$events$time, r$events$time, tolerance = 1e-5)
  m <- merge(j$states, r$states, by = c("time", "id"))
  expect_equal(nrow(m), nrow(r$states))
  expect_equal(m$N.x, m$N.y, tolerance = 1e-5)
  expect_equal(m$x1.x, m$x1.y, tolerance = 1e-5)
})

test_that("stiff and stochastic Julia solvers run with events", {
  julia_ready()
  cs <- landscape_case()
  ev <- eed_events(speciation_rate = 0.05, jump_sd = 0.1)
  s <- eed_simulate(cs$model, cs$state, seq(0, 40, 10), ev, backend = "julia", method = "Rodas5P", seed = 6)
  expect_equal(s$t_end, 40)
  n <- eed_simulate(cs$model, cs$state, seq(0, 40, 10), ev, backend = "julia",
                    noise = eed_noise(0.01, 0.01), seed = 6)
  expect_equal(n$t_end, 40)
  expect_error(eed_simulate(cs$model, cs$state, c(0, 1), ev, backend = "rtmb", noise = eed_noise(0.1)), "Julia")
})

test_that("the Julia backend stops runaway richness the same way", {
  julia_ready()
  g <- gaussian_model()
  st <- eed_state(matrix(0, 1, 1), 0.1)
  ev <- eed_events(speciation_rate = 0.2, jump_sd = 0.05, max_species = 10)
  expect_warning(j <- eed_simulate(g, st, seq(0, 500, 10), ev, backend = "julia", seed = 1), "carrying capacity")
  r <- suppressWarnings(eed_simulate(g, st, seq(0, 500, 10), ev, backend = "rtmb", seed = 1))
  expect_identical(j$stopped, "max_species")
  expect_equal(j$t_end, r$t_end, tolerance = 1e-6)
})

test_that("the nichefillr model agrees across backends (self-competition indicator)", {
  julia_ready()
  set.seed(4)
  d <- 2; u <- 60; m <- 5
  par <- list(h0 = 1, a = 0.01, hz = runif(u, 1, 3), biz = matrix(rnorm(d * u), d, u),
              sigiz = matrix(1.5, d, u), Pz = runif(u, 0.75, 1.5), P0 = 8, sig0i = rep(4, d),
              gamma_i = rep(0.7, d), D0 = 1, C = 0.5)
  mod <- eed_model_nichefillr(par)
  st <- eed_state(matrix(rnorm(m * d, 0, 0.5), m, d), runif(m, 0.05, 0.5))
  expect_equal(eed_rhs(mod, st, "julia")$dX, eed_rhs(mod, st, "rtmb")$dX, tolerance = 1e-10)
})

test_that("check-based extinction agrees across backends", {
  julia_ready()
  cs <- landscape_case()
  ev <- eed_events(speciation_rate = 0.05, scope = "clade", extinction = "checks", check_rate = 0.2)
  j <- eed_simulate(cs$model, cs$state, seq(0, 80, 10), ev, backend = "julia", seed = 8, rtol = 1e-9, atol = 1e-11)
  r <- eed_simulate(cs$model, cs$state, seq(0, 80, 10), ev, backend = "rtmb", seed = 8, rtol = 1e-9, atol = 1e-11)
  expect_equal(j$events$event, r$events$event)
  expect_equal(j$events$id, r$events$id)
  expect_equal(j$events$time, r$events$time, tolerance = 1e-8)
})

test_that("environmental noise runs with check-based extinction", {
  julia_ready()
  cs <- landscape_case()
  ev <- eed_events(speciation_rate = 0.05, scope = "clade", extinction = "checks", check_rate = 0.2)
  s <- eed_simulate(cs$model, cs$state, seq(0, 40, 10), ev, backend = "julia",
                    noise = eed_noise(trait_sd = 0.02, environmental_sd = 0.1), seed = 9)
  expect_equal(s$t_end, 40)
})
