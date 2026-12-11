## eed_model_vital(): where the landscape acts (births, deaths or both) changes
## turnover, and so demographic noise, but not the deterministic dynamics.

vital_case <- function(delta = 0) {
  set.seed(4)
  land <- eed_landscape_nichefillr(1000, 5, num_peaks = 50, h_to_sig_ratio = 2,
                                   P_min_max = c(0.75, 1.5), a = 0.01, dirichlet_param = 10,
                                   d = 2, P = 8, gamma = 0.6, D0 = 1, C = 1)
  par <- land[c("h0", "a", "hz", "biz", "sigiz", "Pz", "P0", "sig0i", "gamma_i", "D0", "C")]
  X <- t(par$biz[, 1:6]) + matrix(stats::rnorm(12, 0, 0.3), 6, 2)
  K <- landscape_K(X, par)
  A <- exp(-as.matrix(stats::dist(X))^2 / (2 * par$gamma_i[1]^2)) * par$C
  diag(A) <- 1
  N <- solve(A, K - delta)                  # frozen-trait ecological equilibrium
  list(par = par, X = X, K = K, N = N, state = eed_state(X, N))
}

test_that("vital models validate the births/deaths split", {
  cs <- vital_case()
  expect_error(eed_model_vital(cs$par, mode = "rate", landscape_births = 2), "")
  expect_error(eed_model_vital(cs$par, mode = "death", landscape_births = 1), "")
  expect_s3_class(eed_model_vital(cs$par, mode = "birth"), "eed_model")
})

test_that("with delta = 0, vital models rescale the nichefillr selection gradient", {
  cs <- vital_case()
  ref <- eed_rhs(eed_model_nichefillr(cs$par), cs$state, "rtmb")
  for (mode in c("death", "birth")) {
    mod <- eed_model_vital(cs$par, mode = mode)
    r <- eed_rhs(mod, cs$state, "rtmb")
    fac <- if (mode == "death") cs$K / mod$par$Kbar else mod$par$m0 / (mod$par$rho - cs$K) * cs$K
    expect_equal(rowMeans(r$dX / ref$dX), fac, tolerance = 1e-6)
    expect_lt(max(abs(r$dN)), 1e-8)
  }
})

test_that("RTMB matches the finite-difference reference for every vital mode", {
  cs <- vital_case(delta = 1.5)
  mods <- list(eed_model_vital(cs$par, mode = "death", delta = 1.5),
               eed_model_vital(cs$par, mode = "birth", delta = 1.5),
               eed_model_vital(cs$par, mode = "rate", delta = 1.5,
                               landscape_births = 0.5, crowding_births = 0.5))
  for (mod in mods) {
    a <- eed_rhs(mod, cs$state, "rtmb"); r <- eed_rhs(mod, cs$state, "reference")
    expect_equal(a$dN, r$dN, tolerance = 1e-10)
    expect_equal(a$dX, r$dX, tolerance = 1e-6)
  }
})

test_that("the births/deaths split changes turnover but not the dynamics", {
  cs <- vital_case(delta = 1.5)
  ref <- eed_rhs(eed_model_vital(cs$par, mode = "death", delta = 1.5), cs$state, "rtmb")
  for (w in c(0, 0.5, 1)) for (phi in c(0, 0.5, 1)) {
    mod <- eed_model_vital(cs$par, mode = "rate", delta = 1.5,
                           landscape_births = w, crowding_births = phi)
    r <- eed_rhs(mod, cs$state, "rtmb")
    expect_equal(r$dX, ref$dX, tolerance = 1e-10)
    ## at equilibrium births = deaths, so turnover = 2 * (beta + (w - phi) * r)
    Ke <- cs$K - 1.5
    expected <- pmax(2 * (mod$par$rho + (w - phi) * Ke) / mod$par$Kbar, 0)
    expect_equal(mod$turnover(cs$X, cs$X, cs$N, mod$par), expected, tolerance = 1e-10)
  }
})

test_that("death-mode turnover is twice the death rate at equilibrium", {
  cs <- vital_case(delta = 1.5)
  mod <- eed_model_vital(cs$par, mode = "death", delta = 1.5)
  Ke <- cs$K - 1.5
  expect_equal(mod$turnover(cs$X, cs$X, cs$N, mod$par), 2 * (mod$par$rho - Ke) / mod$par$Kbar,
               tolerance = 1e-10)
})

test_that("the Julia backend agrees for vital models, turnover included", {
  julia_ready()
  cs <- vital_case(delta = 1.5)
  for (mode in c("death", "birth", "rate")) {
    mod <- if (mode == "rate") {
      eed_model_vital(cs$par, mode = "rate", delta = 1.5, landscape_births = 1, crowding_births = 0)
    } else eed_model_vital(cs$par, mode = mode, delta = 1.5)
    rj <- eed_rhs(mod, cs$state, "julia"); rr <- eed_rhs(mod, cs$state, "rtmb")
    expect_equal(rj$dX, rr$dX, tolerance = 1e-8)
    expect_equal(rj$dN, rr$dN, tolerance = 1e-8)
    nm <- julia_define(mod)
    tj <- JuliaConnectoR::juliaLet(sprintf("%s(X, X, N, %s)", nm[["turnover"]], nm[["par"]]),
                                   X = cs$X, N = cs$N)
    expect_equal(as.numeric(tj), mod$turnover(cs$X, cs$X, cs$N, mod$par), tolerance = 1e-10)
  }
})
