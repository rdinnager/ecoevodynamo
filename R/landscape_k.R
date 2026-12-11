#' Carrying capacity of a rugged landscape, as a function of traits
#'
#' Returns the carrying capacity \eqn{K(y)} of [eed_model_landscape()] for a
#' parameter list, as a function of a trait matrix. Useful as the `surface` of
#' [eed_plot_community()] and [eed_animate()], to show the fixed landscape that
#' species radiate across (where `surface = "fitness"` shows the invasion
#' fitness, which also depends on the community).
#'
#' @param par Parameter list for [eed_model_landscape()].
#' @return A function `function(x)` of a matrix with one row per point and one
#'   column per trait, returning \eqn{K} for each row.
#' @export
#' @examples
#' set.seed(1)
#' par <- eed_random_landscape(n_peaks = 10, d = 2)
#' K <- eed_landscape_K(par)
#' K(rbind(c(0, 0), c(1, -1)))
eed_landscape_K <- function(par) {
  force(par)
  function(x) {
    x <- as.matrix(x)
    yy <- rowSums(x^2)
    env <- exp(-(yy / par$s0^2)^par$P0)
    pks <- par$a
    for (z in seq_along(par$h)) {
      dz <- rowSums(sweep(x, 2, par$b[z, ])^2)
      pks <- pks + par$h[z] * exp(-(dz / par$s[z]^2)^par$P[z])
    }
    par$h0 * env * pks
  }
}
