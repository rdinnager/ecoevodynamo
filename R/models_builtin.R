#' Competition on a rugged carrying-capacity landscape
#'
#' A MacArthur–Levins model on a rugged landscape:
#'
#' \deqn{g(y) = 1 - \sum_s \alpha(y, x_s) N_s / K(y)}
#'
#' with a super-Gaussian competition kernel
#' \eqn{\alpha(y, x) = \exp(-(\sum_k ((y_k - x_k)/\gamma_k)^2)^{D_0})} and a
#' carrying capacity that is a super-Gaussian envelope times a floor plus a sum
#' of super-Gaussian peaks,
#' \eqn{K(y) = h_0 \exp(-(|y|^2 / s_0^2)^{P_0}) (a + \sum_z h_z \exp(-(|y - b_z|^2 / s_z^2)^{P_z}))}.
#'
#' This is a simplified form of the model in the 2019 `nichefillr` simulations
#' (no separate maximum inter-specific competition `C`).
#'
#' @param par Parameter list, as from [eed_random_landscape()], plus `gamma`
#'   (competition width, scalar or one per trait) and `D0` (kernel shape; 1 is
#'   Gaussian; values below 1 give infinite selection gradients at zero
#'   distance).
#' @param evo_rate Rate of trait evolution, as in [eed_model()].
#' @return An [eed_model()].
#' @export
eed_model_landscape <- function(par, evo_rate = 0.01) {
  need <- c("h0", "s0", "P0", "a", "b", "s", "h", "P", "gamma", "D0")
  miss <- setdiff(need, names(par))
  if (length(miss)) stop("`par` is missing: ", paste(miss, collapse = ", "), call. = FALSE)
  eed_model(function(y, X, N, par) {
    m <- nrow(X)
    d <- ncol(X)
    yy <- 0
    for (k in seq_len(d)) {
      yy <- yy + y[, k]^2
    }
    env <- exp(-(yy / par$s0^2)^par$P0)
    pks <- par$a
    for (z in seq_len(length(par$h))) {
      dz <- 0
      for (k in seq_len(d)) {
        dz <- dz + (y[, k] - par$b[z, k])^2
      }
      pks <- pks + par$h[z] * exp(-(dz / par$s[z]^2)^par$P[z])
    }
    K <- par$h0 * env * pks
    comp <- 0
    for (s in seq_len(m)) {
      ds <- 0
      for (k in seq_len(d)) {
        ds <- ds + ((y[, k] - X[s, k]) / par$gamma[k])^2
      }
      comp <- comp + exp(-ds^par$D0) * N[s]
    }
    1 - comp / K
  }, par = par, evo_rate = evo_rate, name = "competition on a rugged landscape")
}

#' Random rugged landscape
#'
#' Places `n_peaks` super-Gaussian peaks uniformly in a `d`-dimensional box.
#' (The 2019 generator, which places peaks in a ball and fixes the mean height,
#' is to be ported separately.)
#'
#' @param n_peaks Number of peaks.
#' @param d Number of traits.
#' @param extent Peaks are placed in `[-extent, extent]^d`.
#' @param peak_width,peak_height Ranges (length-2) for peak widths and heights.
#' @param peak_shape Range for peak shape exponents (`P`; 1 is Gaussian).
#' @param envelope Width `s0` of the overall envelope.
#' @param gamma,D0 Competition width and shape (see [eed_model_landscape()]).
#' @return A parameter list for [eed_model_landscape()].
#' @export
eed_random_landscape <- function(n_peaks = 20, d = 2, extent = 3, peak_width = c(0.5, 0.5),
                                 peak_height = c(0.5, 1.5), peak_shape = c(1, 1.5),
                                 envelope = 3, gamma = 0.5, D0 = 1) {
  list(h0 = 1, s0 = envelope, P0 = 1, a = 0.01,
       b = matrix(stats::runif(n_peaks * d, -extent, extent), n_peaks, d),
       s = stats::runif(n_peaks, peak_width[1], peak_width[2]),
       h = stats::runif(n_peaks, peak_height[1], peak_height[2]),
       P = stats::runif(n_peaks, peak_shape[1], peak_shape[2]),
       gamma = rep_len(gamma, d), D0 = D0)
}

#' The 2019 `nichefillr` model
#'
#' An exact port of the competition model in the `nichefillr` simulations
#' (branch `sde`, `compile_sim_ellip()`), whose selection gradient was derived
#' by hand. With mutant traits \eqn{y}:
#'
#' \deqn{K(y) = h_0 \exp(-\beta_1(y)) (a + \sum_z h_z \exp(-\beta_{2z}(y)))}
#' with \eqn{\beta_1 = (\sum_i y_i^2 / 2\sigma_{0i}^2)^{P_0}} and
#' \eqn{\beta_{2z} = (\sum_i (y_i - b_{iz})^2 / 2\sigma_{iz}^2)^{P_z}};
#' \deqn{g(y) = 1 - \sum_s c_s \exp(-(\sum_i (x_{si} - y_i)^2 / 2\gamma_i^2)^{D_0}) N_s / K(y)}
#' with \eqn{c_s = 1} for the mutant's own species and \eqn{C} otherwise.
#'
#' @param par List with `h0`, `a`, `hz` (peak heights, length `u`), `biz`
#'   (peak centres, `d` x `u`), `sigiz` (peak widths, `d` x `u`), `Pz` (peak
#'   shapes, length `u`), `P0`, `sig0i` (envelope widths, length `d`),
#'   `gamma_i` (competition widths, length `d`), `D0` and `C`. `D0` below 1
#'   gives an infinite gradient of a species' competition with itself.
#' @param evo_rate Rate of trait evolution (`V_gi` in `nichefillr`).
#' @return An [eed_model()].
#' @export
eed_model_nichefillr <- function(par, evo_rate = 0.01) {
  need <- c("h0", "a", "hz", "biz", "sigiz", "Pz", "P0", "sig0i", "gamma_i", "D0", "C")
  miss <- setdiff(need, names(par))
  if (length(miss)) stop("`par` is missing: ", paste(miss, collapse = ", "), call. = FALSE)
  par <- par[need]
  par$biz <- as.matrix(par$biz); par$sigiz <- as.matrix(par$sigiz)
  eed_model(function(y, X, N, par) {
    m <- nrow(X)
    d <- ncol(X)
    n <- nrow(y)
    b1 <- 0
    for (k in seq_len(d)) {
      b1 <- b1 + y[, k]^2 / (2 * par$sig0i[k]^2)
    }
    asum <- par$a
    for (z in seq_len(length(par$hz))) {
      b2 <- 0
      for (k in seq_len(d)) {
        b2 <- b2 + (y[, k] - par$biz[k, z])^2 / (2 * par$sigiz[k, z]^2)
      }
      asum <- asum + par$hz[z] * exp(-b2^par$Pz[z])
    }
    K <- par$h0 * exp(-b1^par$P0) * asum
    comp <- 0
    for (s in seq_len(m)) {
      b3 <- 0
      for (k in seq_len(d)) {
        b3 <- b3 + (X[s, k] - y[, k])^2 / (2 * par$gamma_i[k]^2)
      }
      cs <- par$C + (1 - par$C) * (seq_len(n) == s)
      comp <- comp + cs * exp(-b3^par$D0) * N[s]
    }
    1 - comp / K
  }, par = par, evo_rate = evo_rate, name = "nichefillr (2019) competition model")
}
