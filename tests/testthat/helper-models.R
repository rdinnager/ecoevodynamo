## Small models shared by the tests.
landscape_case <- function(m = 6, d = 2, seed = 1) {
  set.seed(seed)
  mod <- eed_model_landscape(eed_random_landscape(n_peaks = 8, d = d))
  st <- eed_state(matrix(stats::rnorm(m * d), m, d), rep(0.1, m))
  list(model = mod, state = st)
}

gaussian_model <- function() {
  eed_model(function(y, X, N, par) {
    K <- exp(-(y[, 1]^2) / par$width)
    comp <- 0
    for (s in seq_len(nrow(X))) {
      comp <- comp + exp(-(y[, 1] - X[s, 1])^2 / par$gamma) * N[s]
    }
    1 - comp / K
  }, par = list(width = 4, gamma = 0.5))
}

julia_ready <- function() {
  testthat::skip_on_cran()
  testthat::skip_if_not(eed_julia_available(), "Julia backend not set up")
}
