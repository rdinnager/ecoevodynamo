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
