test_that("MacArthur-Levins gradient matches the reference in one and two traits", {
  mod <- eed_model_macarthur(sigma_K = 1, sigma_C = 0.4)
  for (d in 1:2) {
    set.seed(d)
    st <- eed_state(matrix(stats::rnorm(4 * d, 0, 0.5), 4, d), c(0.3, 0.2, 0.1, 0.4))
    a <- eed_rhs(mod, st, "rtmb"); r <- eed_rhs(mod, st, "reference")
    expect_equal(a$dX, r$dX, tolerance = 1e-6)
    expect_equal(a$dN, r$dN, tolerance = 1e-12)
  }
})

test_that("a single MacArthur-Levins species climbs to the peak of K", {
  mod <- eed_model_macarthur(sigma_K = 1, sigma_C = 0.4)
  s <- eed_simulate(mod, eed_state(matrix(-1, 1, 1), 0.5), c(0, 400), backend = "rtmb")
  expect_lt(abs(s$final$X[1, 1]), 1e-3)
  expect_equal(unname(s$final$N), 1, tolerance = 1e-3)
})

test_that("Red Queen gradient matches the reference, and the guild never evolves", {
  mod <- eed_model_red_queen()
  st <- eed_state(rbind(c(0.2, 0), c(-0.4, 0), c(0, 1)), c(0.6, 0.3, 0.1))
  a <- eed_rhs(mod, st, "rtmb"); r <- eed_rhs(mod, st, "reference")
  expect_equal(a$dX, r$dX, tolerance = 1e-6)
  expect_equal(a$dN, r$dN, tolerance = 1e-12)
  expect_equal(a$dX[, 2], c(0, 0, 0))
  ## one prey at 0.2 and a predator at 0: the predator moves up toward the prey,
  ## and the prey moves up, away from it
  b <- eed_rhs(mod, eed_state(rbind(c(0.2, 0), c(0, 1)), c(0.6, 0.1)), "rtmb")
  expect_gt(b$dX[1, 1], 0)
  expect_gt(b$dX[2, 1], 0)
})

test_that("the classic models translate to Julia", {
  julia_ready()
  st1 <- eed_state(matrix(c(-0.3, 0.1, 0.5, 0.2, -0.1, 0.4), 3, 2), c(0.3, 0.2, 0.4))
  m1 <- eed_model_macarthur()
  expect_equal(eed_rhs(m1, st1, "julia")$dX, eed_rhs(m1, st1, "rtmb")$dX, tolerance = 1e-8)
  st2 <- eed_state(rbind(c(0.2, 0), c(-0.4, 0), c(0, 1)), c(0.6, 0.3, 0.1))
  m2 <- eed_model_red_queen()
  expect_equal(eed_rhs(m2, st2, "julia")$dX, eed_rhs(m2, st2, "rtmb")$dX, tolerance = 1e-8)
})

test_that("eed_landscape_K() matches the carrying capacity inside the model", {
  set.seed(1)
  par <- eed_random_landscape(n_peaks = 8, d = 2)
  mod <- eed_model_landscape(par)
  x <- rbind(c(0.3, -0.2), c(-1, 1))
  N <- c(1e-3, 0)
  ## a lone species at x with abundance N has g = 1 - N / K(x)
  g <- mod$growth(x[1, , drop = FALSE], x[1, , drop = FALSE], N[1], par)
  expect_equal(eed_landscape_K(par)(x[1, , drop = FALSE]), N[1] / (1 - g), tolerance = 1e-10)
})
