## The community form, growth(X, N, par), against the individual form.

macarthur_community <- function(evolution = "mutation_limited") {
  eed_model(function(X, N, par) {
    K <- exp(-X[, 1]^2 / (2 * par$sigma_K^2))
    comp <- 0
    for (s in seq_len(nrow(X))) {
      comp <- comp + exp(-(X[, 1] - X[s, 1])^2 / (2 * par$sigma_C^2)) * N[s]
    }
    par$r * (1 - comp / K)
  }, par = list(sigma_K = 1, sigma_C = 0.4, r = 1), evo_rate = 0.05, evolution = evolution)
}

macarthur_individual <- function(evolution = "mutation_limited") {
  eed_model(function(y, X, N, par) {
    K <- exp(-y[, 1]^2 / (2 * par$sigma_K^2))
    comp <- 0
    for (s in seq_len(nrow(X))) {
      comp <- comp + exp(-(y[, 1] - X[s, 1])^2 / (2 * par$sigma_C^2)) * N[s]
    }
    par$r * (1 - comp / K)
  }, par = list(sigma_K = 1, sigma_C = 0.4, r = 1), evo_rate = 0.05, evolution = evolution)
}

test_that("the form is detected from the arguments", {
  expect_equal(macarthur_community()$form, "community")
  expect_equal(macarthur_individual()$form, "individual")
  expect_error(eed_model(function(X, N) 1), "arguments")
  expect_error(eed_model(function(X, N, par) 1, turnover = function(y, X, N, par) 1), "same form")
})

test_that("both forms give the same right-hand side on every backend", {
  set.seed(1)
  st <- eed_state(matrix(rnorm(6, 0, 0.7), 6, 1), runif(6, 0.1, 0.5))
  ref <- eed_rhs(macarthur_individual(), st, "reference")
  for (b in c("reference", "rtmb")) {
    r <- eed_rhs(macarthur_community(), st, b)
    expect_equal(r$dX, ref$dX, tolerance = 1e-6)
    expect_equal(r$dN, ref$dN, tolerance = 1e-10)
  }
  julia_ready()
  j <- eed_rhs(macarthur_community(), st, "julia")
  expect_equal(j$dX, ref$dX, tolerance = 1e-6)
  expect_equal(j$dN, ref$dN, tolerance = 1e-10)
})

test_that("both forms give the same simulation, with speciation", {
  ev <- eed_events(speciation_rate = 0.01, scope = "clade", jump_sd = 0.05)
  st <- eed_state(matrix(-1.5, 1, 1), 0.3)
  a <- eed_simulate(macarthur_individual(), st, seq(0, 600, 20), ev, backend = "rtmb", seed = 2)
  b <- eed_simulate(macarthur_community(), st, seq(0, 600, 20), ev, backend = "rtmb", seed = 2)
  expect_equal(b$events$time, a$events$time, tolerance = 1e-6)
  expect_equal(b$final$X, a$final$X, tolerance = 1e-5)
  julia_ready()
  j <- eed_simulate(macarthur_community(), st, seq(0, 600, 20), ev, backend = "julia", seed = 2)
  expect_equal(j$events$time, a$events$time, tolerance = 1e-4)
  expect_equal(j$final$X, a$final$X, tolerance = 1e-3)
})

test_that("evolution = 'standing_variation' drops the abundance factor", {
  st <- eed_state(matrix(c(-0.5, 0.4), 2, 1), c(0.2, 0.6))
  mut <- eed_rhs(macarthur_community("mutation_limited"), st, "rtmb")
  sv <- eed_rhs(macarthur_community("standing_variation"), st, "rtmb")
  expect_equal(mut$dX[, 1], sv$dX[, 1] * st$N, tolerance = 1e-10)
  expect_equal(sv$dN, mut$dN)
  ref <- eed_rhs(macarthur_individual("standing_variation"), st, "reference")
  expect_equal(sv$dX, ref$dX, tolerance = 1e-6)
  julia_ready()
  j <- eed_rhs(macarthur_community("standing_variation"), st, "julia")
  expect_equal(j$dX, sv$dX, tolerance = 1e-8)
})

test_that("community models that break the zero-abundance rules are refused", {
  st <- eed_state(matrix(c(-0.5, 0.4), 2, 1), c(0.2, 0.6))
  ## competition from every species, whatever its abundance
  bad1 <- eed_model(function(X, N, par) {
    comp <- 0
    for (s in seq_len(nrow(X))) comp <- comp + exp(-(X[, 1] - X[s, 1])^2) * (N[s] + 0.1)
    1 - comp
  })
  expect_error(eed_simulate(bad1, st, c(0, 1)), "abundance 0")
  ## a separate intraspecific term, by species index
  bad2 <- eed_model(function(X, N, par) {
    comp <- 0
    for (s in seq_len(nrow(X))) {
      comp <- comp + (0.5 + 0.5 * (seq_len(nrow(X)) == s)) * exp(-(X[, 1] - X[s, 1])^2) * N[s]
    }
    1 - comp
  })
  expect_error(eed_simulate(bad2, st, c(0, 1)), "same traits")
})

test_that("plots of invasion fitness work with the community form", {
  sim <- eed_simulate(macarthur_community(), eed_state(matrix(-0.5, 1, 1), 0.5), seq(0, 50, 10),
                      backend = "rtmb")
  p <- eed_plot_community(sim, surface = "fitness")
  expect_s3_class(p, "ggplot")
})
