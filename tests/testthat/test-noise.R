## Demographic-noise methods against a known answer: a linear birth-death
## process started from n0 individuals is extinct by time t with probability
## [d (e^{(b-d)t} - 1) / (b e^{(b-d)t} - d)]^n0.

birth_death_case <- function() {
  mod <- eed_model(function(y, X, N, par) par$b - par$d + 0 * y[, 1],
                   par = list(b = 1, d = 0.8), evo_rate = 0,
                   turnover = function(y, X, N, par) par$b + par$d + 0 * y[, 1])
  list(model = mod, Omega = 100, n0 = 5, tend = 20)
}

test_that("FellerSplit reproduces the birth-death extinction probability", {
  julia_ready()
  cs <- birth_death_case()
  ev <- eed_events(speciation_rate = 0, daughter_N = 1, extinction_N = 0)
  nz <- eed_noise(demographic_sd = 1 / sqrt(cs$Omega))
  b <- 1; d <- 0.8; e <- exp((b - d) * cs$tend)
  exact <- (d * (e - 1) / (b * e - d))^cs$n0
  reps <- 200
  gone <- vapply(seq_len(reps), function(k) {
    s <- eed_simulate(cs$model, eed_state(matrix(0, 1, 1), cs$n0 / cs$Omega), c(0, cs$tend), ev,
                      backend = "julia", noise = nz, method = "FellerSplit", dt = 0.5, seed = k)
    length(s$final$ids) == 0
  }, logical(1))
  se <- sqrt(exact * (1 - exact) / reps)
  expect_lt(abs(mean(gone) - exact), 4 * se)
})

test_that("FellerSplit keeps abundances non-negative and reaches the end", {
  julia_ready()
  g <- gaussian_model()
  ev <- eed_events(speciation_rate = 0.02, jump_sd = 0.1, extinction_N = 1e-3, daughter_N = 0.01)
  s <- eed_simulate(g, eed_state(matrix(0, 1, 1), 0.5), seq(0, 200, 20), ev, backend = "julia",
                    noise = eed_noise(demographic_sd = 0.03), method = "FellerSplit", dt = 0.1,
                    seed = 2)
  expect_true(all(s$states$N >= 0))
  expect_equal(s$t_end, 200)
})

test_that("Establish loses some new species at birth and is reproducible", {
  julia_ready()
  g <- gaussian_model()
  ## daughter_N / demographic_sd^2 = 1 individual, so many daughters are lost at once
  ev <- eed_events(speciation_rate = 0.05, jump_sd = 0.1, extinction_N = 1e-3, daughter_N = 0.01)
  run <- function() eed_simulate(g, eed_state(matrix(0, 1, 1), 0.5), seq(0, 200, 20), ev,
                                 backend = "julia", noise = eed_noise(demographic_sd = 0.1),
                                 method = "Establish", seed = 2)
  s <- run()
  expect_equal(s$t_end, 200)
  spec_t <- s$events$time[s$events$event == "speciation"]
  ext <- s$events[s$events$event == "extinction", ]
  expect_gt(sum(ext$time %in% spec_t), 0)   # lost at the moment of origin
  expect_identical(run()$events, s$events)
})
