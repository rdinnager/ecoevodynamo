## State-dependent event rates.

## One logistic species, no evolution, with extinction hazard c * N(t). With
## N(t) = K / (1 + (K - N0) / N0 * exp(-r t)), the accumulated hazard is
## (c K / r) log((N0 (e^{r t} - 1) + K) / K), so the first event happens when it
## reaches the run's first exponential threshold E1: exactly at
## t = log(1 + K / N0 * (exp(E1 r / (c K)) - 1)) / r.
logistic_case <- function() {
  mod <- eed_model(function(y, X, N, par) par$r * (1 - N / par$K) + 0 * y[, 1],
                   par = list(r = 0.5, K = 2), evo_rate = 0)
  ev <- eed_events(extinction_rate = function(X, N, G, H, par) par$c * N,
                   rate_par = list(c = 0.02), extinction_N = 0)
  list(model = mod, events = ev, N0 = 0.1, r = 0.5, K = 2, c = 0.02)
}

exact_first_event <- function(cs, seed) {
  set.seed(seed)
  E1 <- stats::rexp(1)
  log(1 + cs$K / cs$N0 * (exp(E1 * cs$r / (cs$c * cs$K)) - 1)) / cs$r
}

test_that("a state-dependent extinction hazard fires at the exact time (RTMB)", {
  cs <- logistic_case()
  for (seed in 1:3) {
    s <- eed_simulate(cs$model, eed_state(matrix(0, 1, 1), cs$N0), c(0, 500), cs$events,
                      backend = "rtmb", seed = seed)
    expect_equal(s$events$time[1], exact_first_event(cs, seed), tolerance = 1e-5)
    expect_equal(s$events$event[1], "extinction")
  }
})

test_that("a state-dependent extinction hazard fires at the exact time (Julia)", {
  julia_ready()
  cs <- logistic_case()
  for (seed in 1:3) {
    s <- eed_simulate(cs$model, eed_state(matrix(0, 1, 1), cs$N0), c(0, 500), cs$events,
                      backend = "julia", seed = seed)
    expect_equal(s$events$time[1], exact_first_event(cs, seed), tolerance = 1e-5)
  }
})

test_that("curvature passed to rate functions is the Hessian of invasion fitness", {
  ## MacArthur-Levins: one species at the peak at equilibrium has
  ## g''(0) = r (1 / sigma_C^2 - 1 / sigma_K^2)
  mod <- eed_model_macarthur(sigma_K = 1, sigma_C = 0.4, r = 1)
  X <- matrix(0, 1, 1); N <- 1
  hz <- hazard_setup(eed_events(speciation_rate = eed_rate_branching()))
  grad <- rtmb_grad_fun(mod, 1, 1, pack_state(X, N))
  r <- hazard_rates(hz, X, N, grad)
  expect_equal(r$H[1, 1, 1], 1 / 0.4^2 - 1, tolerance = 1e-6)
  ## two traits: curvature is isotropic, so both eigenvalues equal it
  mod2 <- eed_model_macarthur(sigma_K = 1, sigma_C = 0.4)
  X2 <- matrix(0, 1, 2)
  grad2 <- rtmb_grad_fun(mod2, 1, 2, pack_state(X2, 1))
  H2 <- fd_hessians(grad2, X2, 1)
  expect_equal(matrix(H2[1, , ], 2, 2), diag(1 / 0.4^2 - 1, 2), tolerance = 1e-6)
})

test_that("branching speciation happens only where selection is disruptive", {
  ev <- eed_events(speciation_rate = eed_rate_branching(rate = 1), placement = "split",
                   jump_sd = 0.05)
  st <- eed_state(matrix(-1.5, 1, 1), 0.3)
  ## narrow competition: the peak of K is a branching point
  a <- eed_simulate(eed_model_macarthur(sigma_K = 1, sigma_C = 0.4), st, seq(0, 300, 5), ev,
                    backend = "rtmb", seed = 1)
  expect_gt(sum(a$events$event == "speciation"), 0)
  sp1 <- a$events[a$events$event == "speciation", ][1, ]
  pre <- a$states[a$states$id == 1 & a$states$time <= sp1$time, ]
  expect_lt(abs(utils::tail(pre$x1, 1)), 0.1)          # the first split is at the peak
  ## wide competition: the peak is evolutionarily stable, so nothing splits
  b <- eed_simulate(eed_model_macarthur(sigma_K = 1, sigma_C = 1.5), st, seq(0, 300, 5), ev,
                    backend = "rtmb", seed = 1)
  expect_equal(sum(b$events$event == "speciation"), 0)
})

test_that("a split conserves abundance and places the pair symmetrically", {
  ev <- eed_events(speciation_rate = eed_rate_branching(rate = 1), placement = "split",
                   jump_sd = 0.05, split_N = 0.3)
  mod <- eed_model_macarthur(sigma_K = 1, sigma_C = 0.4)
  st <- eed_state(matrix(0, 1, 1), 1)                   # start at the branching point
  s <- eed_simulate(mod, st, c(0, 2), ev, backend = "rtmb", seed = 2)
  sp <- s$events[s$events$event == "speciation", ]
  expect_equal(nrow(sp), 1)
  ## shortly after the split the pair sits at about -/+ jump_sd around 0
  x <- s$final$X[, 1]
  expect_equal(sort(abs(x)), c(0.05, 0.05), tolerance = 0.2)
  expect_lt(sum(x), 0.02)
})

test_that("both backends give the same state-dependent event sequence", {
  julia_ready()
  ev <- eed_events(speciation_rate = eed_rate_branching(rate = 1), placement = "split",
                   jump_sd = 0.05)
  mod <- eed_model_macarthur(sigma_K = 1, sigma_C = 0.4)
  st <- eed_state(matrix(c(-1, 0.5), 1, 2), 0.3)
  r <- eed_simulate(mod, st, seq(0, 250, 5), ev, backend = "rtmb", seed = 3)
  j <- eed_simulate(mod, st, seq(0, 250, 5), ev, backend = "julia", seed = 3)
  expect_equal(j$events$parent, r$events$parent)
  expect_equal(j$events$time, r$events$time, tolerance = 1e-4)
  expect_equal(j$final$X, r$final$X, tolerance = 1e-3)
  ## constant rates through the hazard machinery: identical
  ev2 <- eed_events(speciation_rate = 0.05, extinction_rate = 0.03, extinction_N = 0,
                    jump_sd = 0.05)
  st1 <- eed_state(matrix(-1.5, 1, 1), 0.3)
  r2 <- eed_simulate(mod, st1, seq(0, 200, 10), ev2, backend = "rtmb", seed = 4)
  j2 <- eed_simulate(mod, st1, seq(0, 200, 10), ev2, backend = "julia", seed = 4)
  expect_identical(j2$events$event, r2$events$event)
  expect_equal(j2$events$time, r2$events$time, tolerance = 1e-8)
})

test_that("state-dependent rates also run with demographic noise (FellerSplit)", {
  julia_ready()
  ev <- eed_events(speciation_rate = eed_rate_branching(rate = 1), placement = "split",
                   jump_sd = 0.05)
  s <- eed_simulate(eed_model_macarthur(sigma_K = 1, sigma_C = 0.4),
                    eed_state(matrix(-1.5, 1, 1), 0.3), seq(0, 300, 10), ev, backend = "julia",
                    noise = eed_noise(demographic_sd = 0.01), method = "FellerSplit", dt = 0.1,
                    seed = 1)
  expect_equal(s$t_end, 300)
  expect_gt(sum(s$events$event == "speciation"), 0)
})

test_that("rate functions are validated", {
  expect_error(eed_events(speciation_rate = function(X, N) 1), "arguments")
  expect_error(eed_events(rate_par = list(1)), "named list")
  expect_warning(eed_events(placement = "split"), "no effect")
  ev <- eed_events(speciation_rate = eed_rate_branching(rate = 2), rate_par = list(extra = 1))
  expect_equal(ev$rate_par$branch_rate, 2)
  expect_equal(ev$rate_par$extra, 1)
  expect_true(ev$hazard)
  expect_false(eed_events(speciation_rate = 0.1)$hazard)
})

test_that("a curvature threshold ends a branching radiation", {
  ev <- function(cm) eed_events(speciation_rate = eed_rate_branching(rate = 1, curv_min = cm),
                                placement = "split", jump_sd = 0.05)
  mod <- eed_model_macarthur(sigma_K = 1, sigma_C = 0.4)
  st <- eed_state(matrix(-1.5, 1, 1), 0.3)
  lo <- eed_simulate(mod, st, seq(0, 1500, 10), ev(0.5), backend = "rtmb", seed = 1)
  hi <- eed_simulate(mod, st, seq(0, 1500, 10), ev(2), backend = "rtmb", seed = 1)
  n_lo <- length(lo$final$ids); n_hi <- length(hi$final$ids)
  expect_gt(n_lo, n_hi)
  expect_gt(n_hi, 1)
  ## above the curvature at the peak (1/0.4^2 - 1 = 5.25), nothing splits
  none <- eed_simulate(mod, st, seq(0, 500, 10), ev(6), backend = "rtmb", seed = 1)
  expect_equal(sum(none$events$event == "speciation"), 0)
})
