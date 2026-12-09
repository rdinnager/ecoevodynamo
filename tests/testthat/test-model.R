test_that("eed_model validates its inputs", {
  expect_error(eed_model(function(y, X) 1), "arguments")
  expect_error(eed_model(function(y, X, N, par) 1, par = list(1)), "named list")
  expect_error(eed_model(function(y, X, N, par) 1, par = list(a = NA_real_)), "finite")
  expect_s3_class(gaussian_model(), "eed_model")
})

test_that("check_model catches a growth function of the wrong shape", {
  bad <- eed_model(function(y, X, N, par) sum(y))
  st <- eed_state(matrix(c(0, 1, 2), 3, 1), c(1, 1, 1))
  expect_error(eed_simulate(bad, st, c(0, 1), backend = "rtmb"), "one numeric value per row")
})

test_that("RTMB right-hand side matches a finite-difference reference", {
  cs <- landscape_case()
  a <- eed_rhs(cs$model, cs$state, "rtmb")
  r <- eed_rhs(cs$model, cs$state, "reference")
  expect_equal(a$dN, r$dN, tolerance = 1e-12)
  expect_equal(a$dX, r$dX, tolerance = 1e-6)
  g <- gaussian_model()
  st <- eed_state(matrix(c(-0.5, 0, 0.7), 3, 1), c(0.2, 0.3, 0.1))
  expect_equal(eed_rhs(g, st, "rtmb")$dX, eed_rhs(g, st, "reference")$dX, tolerance = 1e-6)
})

test_that("the nichefillr model's autodiff gradient matches finite differences", {
  set.seed(3)
  d <- 2; u <- 5; m <- 4
  par <- list(h0 = 1, a = 0.01, hz = runif(u, 1, 3), biz = matrix(rnorm(d * u), d, u),
              sigiz = matrix(1.5, d, u), Pz = runif(u, 0.75, 1.5), P0 = 8, sig0i = rep(4, d),
              gamma_i = rep(0.7, d), D0 = 1, C = 0.5)
  mod <- eed_model_nichefillr(par)
  st <- eed_state(matrix(rnorm(m * d, 0, 0.5), m, d), runif(m, 0.05, 0.5))
  a <- eed_rhs(mod, st, "rtmb"); r <- eed_rhs(mod, st, "reference")
  expect_equal(a$dX, r$dX, tolerance = 1e-6)
  expect_equal(a$dN, r$dN, tolerance = 1e-12)
})
