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
#' @section The 2019 gradient:
#' `gradient = "2019"` reproduces the selection gradient `nichefillr` actually
#' used, which differs from the derivative of this model in two ways: the
#' competition term lacks a factor \eqn{1/\gamma_i^2}, and the shape exponents
#' are differentiated as \eqn{P (S^P)^{P-1}} instead of \eqn{P S^{P-1}}. Growth
#' rates (and so the ecological dynamics) are unchanged; only the evolutionary
#' rates differ. It is done by replacing each exponent and each competition
#' distance with a first-order expansion about the mutant's own resident, so it
#' is exact for the right-hand side and is meant only for reproducing the 2019
#' runs. Implemented for `D0 = 1`, the 2019 setting.
#'
#' @param par List with `h0`, `a`, `hz` (peak heights, length `u`), `biz`
#'   (peak centres, `d` x `u`), `sigiz` (peak widths, `d` x `u`), `Pz` (peak
#'   shapes, length `u`), `P0`, `sig0i` (envelope widths, length `d`),
#'   `gamma_i` (competition widths, length `d`), `D0` and `C`. `D0` below 1
#'   gives an infinite gradient of a species' competition with itself.
#' @param evo_rate Rate of trait evolution (`V_gi` in `nichefillr`).
#' @param gradient `"correct"` (the derivative of the model) or `"2019"` (the
#'   hand-derived gradient used in `nichefillr`; see the section above).
#' @return An [eed_model()].
#' @export
eed_model_nichefillr <- function(par, evo_rate = 0.01, gradient = c("correct", "2019")) {
  gradient <- match.arg(gradient)
  need <- c("h0", "a", "hz", "biz", "sigiz", "Pz", "P0", "sig0i", "gamma_i", "D0", "C")
  miss <- setdiff(need, names(par))
  if (length(miss)) stop("`par` is missing: ", paste(miss, collapse = ", "), call. = FALSE)
  par <- par[need]
  par$biz <- as.matrix(par$biz); par$sigiz <- as.matrix(par$sigiz)
  if (gradient == "2019") {
    if (par$D0 != 1) stop("The 2019 gradient is implemented for D0 = 1 only.", call. = FALSE)
    return(eed_model(function(y, X, N, par) {
      m <- nrow(X)
      d <- ncol(X)
      n <- nrow(y)
      ## S(y) and S at the mutant's own resident, x_r = X[row, ]
      b1 <- 0
      b1x <- 0
      for (k in seq_len(d)) {
        b1 <- b1 + y[, k]^2 / (2 * par$sig0i[k]^2)
        b1x <- b1x + X[seq_len(n), k]^2 / (2 * par$sig0i[k]^2)
      }
      ## exponent S^P replaced by S_x^P + P (S_x^P)^(P - 1) (S - S_x)
      e1 <- b1x^par$P0 + par$P0 * (b1x^par$P0)^(par$P0 - 1) * (b1 - b1x)
      asum <- par$a
      for (z in seq_len(length(par$hz))) {
        b2 <- 0
        b2x <- 0
        for (k in seq_len(d)) {
          b2 <- b2 + (y[, k] - par$biz[k, z])^2 / (2 * par$sigiz[k, z]^2)
          b2x <- b2x + (X[seq_len(n), k] - par$biz[k, z])^2 / (2 * par$sigiz[k, z]^2)
        }
        e2 <- b2x^par$Pz[z] + par$Pz[z] * (b2x^par$Pz[z])^(par$Pz[z] - 1) * (b2 - b2x)
        asum <- asum + par$hz[z] * exp(-e2)
      }
      K <- par$h0 * exp(-e1) * asum
      comp <- 0
      for (s in seq_len(m)) {
        b3 <- 0
        for (k in seq_len(d)) {
          ## mutant displaced by gamma^2 (y - x_r): scales the competition gradient by gamma^2
          yk <- X[seq_len(n), k] + par$gamma_i[k]^2 * (y[, k] - X[seq_len(n), k])
          b3 <- b3 + (X[s, k] - yk)^2 / (2 * par$gamma_i[k]^2)
        }
        cs <- par$C + (1 - par$C) * (seq_len(n) == s)
        comp <- comp + cs * exp(-b3) * N[s]
      }
      1 - comp / K
    }, par = par, evo_rate = evo_rate, name = "nichefillr (2019) model, 2019 gradient"))
  }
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

#' Landscape acting through births, deaths or efficiency
#'
#' A variant of [eed_model_nichefillr()] in which the rugged landscape acts on
#' per-capita birth or death, as in MacArthur's consumer–resource derivation,
#' instead of setting the carrying capacity directly:
#'
#' \deqn{g(y) = b(y) (\rho - S(y)) - m(y), \quad
#'   S(y) = \sum_s c_s \exp(-(\sum_i (x_{si} - y_i)^2 / 2\gamma_i^2)^{D_0}) N_s}
#'
#' with \eqn{c_s = 1} for the mutant's own species and \eqn{C} otherwise.
#' Both modes are scaled so that a species alone settles at
#' \eqn{K_e(y) = K(y) - \delta}, where \eqn{K(y)} is the `nichefillr` landscape;
#' `delta > 0` lowers the whole landscape, so valleys where
#' \eqn{K(y) < \delta} become sinks (negative growth even when alone).
#'
#' * `mode = "rate"`: the landscape sets the intrinsic growth rate
#'   \eqn{r(y) = K_e(y)/\bar K} and competition has a fixed per-capita cost,
#'   so \eqn{g = (K_e(y) - S(y)) / \bar K}. How this splits into births and
#'   deaths changes only turnover (and so demographic noise), not growth: with
#'   \eqn{\beta = K_{max}/\bar K}, \eqn{w} = `landscape_births` and
#'   \eqn{\phi} = `crowding_births`, births are
#'   \eqn{\beta + w r(y) - \phi S/\bar K} and deaths are
#'   \eqn{\beta - (1 - w) r(y) + (1 - \phi) S/\bar K}. The alias `"death"` is
#'   `"rate"` with \eqn{w = 0} and \eqn{\phi = 1}: MacArthur's form
#'   \eqn{b (\rho - S) - m(y)} with \eqn{b = 1/\bar K} and \eqn{\rho = K_{max}}.
#' * `mode = "efficiency"` (alias `"birth"`): the landscape acts on conversion
#'   efficiency \eqn{b(y)}, which scales both births and the cost of
#'   competition. Death is constant, \eqn{m_0 = (\rho - \bar K)/\bar K}, with
#'   \eqn{\rho = 2 K_{max}} and \eqn{b(y) = m_0 / (\rho - K_e(y))}; crowding
#'   acts on births only.
#'
#' \eqn{\bar K} (`Kbar`) sets the time scale: at \eqn{K_e = \bar K} the
#' per-capita response to competitors, \eqn{\partial g / \partial S}, equals
#' that of the `nichefillr` model, \eqn{1/K}. With `delta = 0` both modes have
#' the same equilibria as [eed_model_nichefillr()], and at an ecological
#' equilibrium their selection gradients differ from it only by a positive
#' factor per species (\eqn{K/\bar K} for rate, \eqn{b K} for efficiency).
#'
#' @param par As for [eed_model_nichefillr()].
#' @param evo_rate Rate of trait evolution.
#' @param mode `"rate"` or `"efficiency"`, or the aliases `"death"` (rate with
#'   the landscape on deaths) and `"birth"` (efficiency). See Details.
#' @param landscape_births For `mode = "rate"`: the share of the landscape
#'   acting on births rather than deaths, 0 to 1.
#' @param crowding_births For `mode = "rate"`: the share of competition acting
#'   on births (less food) rather than deaths (crowding mortality), 0 to 1.
#' @param delta Amount subtracted from the landscape (sink depth); 0 or more.
#' @param Kbar Reference carrying capacity for the time scale; defaults to the
#'   mean height of the landscape at its peak centres.
#' @details The model carries a `turnover` function (per-capita births plus
#'   deaths, each floored at zero) for demographic noise; see [eed_noise()].
#' @return An [eed_model()].
#' @export
eed_model_vital <- function(par, evo_rate = 0.01, mode = c("rate", "efficiency", "death", "birth"),
                            delta = 0, Kbar = NULL, landscape_births = 0, crowding_births = 1) {
  mode <- match.arg(mode)
  for (w in list(landscape_births, crowding_births)) {
    if (!is.numeric(w) || length(w) != 1 || w < 0 || w > 1) {
      stop("`landscape_births` and `crowding_births` must be single numbers from 0 to 1.", call. = FALSE)
    }
  }
  if (mode == "death") {
    if (landscape_births != 0 || crowding_births != 1) {
      stop("mode = \"death\" means landscape_births = 0 and crowding_births = 1; use mode = \"rate\".", call. = FALSE)
    }
    mode <- "rate"
  }
  if (mode == "birth") mode <- "efficiency"
  if (mode == "efficiency" && (landscape_births != 0 || crowding_births != 1)) {
    stop("`landscape_births` and `crowding_births` apply to mode = \"rate\" only.", call. = FALSE)
  }
  need <- c("h0", "a", "hz", "biz", "sigiz", "Pz", "P0", "sig0i", "gamma_i", "D0", "C")
  miss <- setdiff(need, names(par))
  if (length(miss)) stop("`par` is missing: ", paste(miss, collapse = ", "), call. = FALSE)
  if (!is.numeric(delta) || length(delta) != 1 || delta < 0) stop("`delta` must be one number, 0 or more.", call. = FALSE)
  par <- par[need]
  par$biz <- as.matrix(par$biz); par$sigiz <- as.matrix(par$sigiz)
  ## landscape heights at the peak centres: Kmax, and the default Kbar
  Kc <- landscape_K(t(par$biz), par)
  Kmax <- max(Kc)
  if (is.null(Kbar)) Kbar <- mean(Kc)
  par$delta <- delta
  par$Kbar <- Kbar
  if (mode == "rate") {
    par$rho <- Kmax
    par$wb <- landscape_births
    par$phib <- crowding_births
  } else {
    par$rho <- 2 * Kmax
    par$m0 <- (par$rho - Kbar) / Kbar
  }
  Ke_S <- quote({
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
    Ke <- par$h0 * exp(-b1^par$P0) * asum - par$delta
    comp <- 0
    for (s in seq_len(m)) {
      b3 <- 0
      for (k in seq_len(d)) {
        b3 <- b3 + (X[s, k] - y[, k])^2 / (2 * par$gamma_i[k]^2)
      }
      cs <- par$C + (1 - par$C) * (seq_len(n) == s)
      comp <- comp + cs * exp(-b3^par$D0) * N[s]
    }
  })
  tail_expr <- if (mode == "rate") {
    quote((Ke - comp) / par$Kbar)
  } else {
    quote(par$m0 / (par$rho - Ke) * (par$rho - comp) - par$m0)
  }
  ## per-capita births plus deaths, each floored at zero, for demographic noise
  turn_expr <- if (mode == "rate") {
    quote(pmax((par$rho + par$wb * Ke - par$phib * comp) / par$Kbar, 0) +
            pmax((par$rho - (1 - par$wb) * Ke + (1 - par$phib) * comp) / par$Kbar, 0))
  } else {
    quote(par$m0 / (par$rho - Ke) * (par$rho - comp) + par$m0)
  }
  make_fn <- function(tail) {
    f <- function(y, X, N, par) NULL
    body(f) <- as.call(c(as.list(Ke_S), tail))
    environment(f) <- baseenv()
    f
  }
  eed_model(make_fn(tail_expr), par = par, evo_rate = evo_rate,
            name = if (mode == "rate") {
              sprintf("nichefillr landscape as a rate (births share %g, crowding on births %g, delta %g)",
                      landscape_births, crowding_births, delta)
            } else sprintf("nichefillr landscape on efficiency (delta %g)", delta),
            turnover = make_fn(turn_expr))
}

## nichefillr carrying capacity at the rows of Y (R only; for setup).
landscape_K <- function(Y, par) {
  Y <- as.matrix(Y)
  b1 <- rowSums(sweep(Y^2, 2, 2 * par$sig0i^2, "/"))
  s <- par$a
  for (z in seq_along(par$hz)) {
    b2 <- rowSums(sweep(sweep(Y, 2, par$biz[, z])^2, 2, 2 * par$sigiz[, z]^2, "/"))
    s <- s + par$hz[z] * exp(-b2^par$Pz[z])
  }
  par$h0 * exp(-b1^par$P0) * s
}

#' Random landscape as in the 2019 `nichefillr` simulations
#'
#' A port of `nichefillr::generate_landscape2()`. Peak centres are drawn inside
#' a ball whose volume is `niche_vol`, peak volumes are split by a Dirichlet
#' draw, widths follow from volume and `h_to_sig_ratio`, shapes are uniform on
#' `P_min_max`, and the overall height `h0` is rescaled (by numerical
#' integration) so the mean carrying capacity over the ball is about `mean_h`.
#'
#' @param niche_vol Volume of the niche ball.
#' @param mean_h Target mean height.
#' @param num_peaks Number of peaks.
#' @param h_to_sig_ratio Ratio of peak height to peak width.
#' @param P_min_max Range of the peak shape exponents.
#' @param dirichlet_param Dirichlet concentration for splitting volume among peaks.
#' @param d Number of traits.
#' @param P Shape exponent of the overall envelope (`P0`).
#' @param a Floor added to the peaks.
#' @param gamma,D0,C Competition parameters, added to the returned list.
#' @return A parameter list for [eed_model_nichefillr()], with extra elements
#'   `niche_rad` and `niche_vol`. Needs the cubature package.
#' @export
eed_landscape_nichefillr <- function(niche_vol = 1000, mean_h = 10, num_peaks = 100, h_to_sig_ratio = 2,
                                     P_min_max = c(0.9, 1.1), dirichlet_param = 1.5, d = 2, P = 8,
                                     a = 0.01, gamma = 1, D0 = 1, C = 1) {
  if (!requireNamespace("cubature", quietly = TRUE)) {
    stop("eed_landscape_nichefillr() needs the cubature package.", call. = FALSE)
  }
  norms <- matrix(stats::rnorm(num_peaks * d), ncol = d)
  rexps <- stats::rexp(num_peaks)
  total_rad <- (niche_vol / ((pi^(d / 2)) / (gamma((d / 2) + 1))))^(1 / d)
  sphere_points <- 0.9 * total_rad * (norms / sqrt(rexps + rowSums(norms^2)))
  g <- stats::rgamma(num_peaks, dirichlet_param)          # Dirichlet via gammas
  vol_split <- g / sum(g)
  vols <- niche_vol * mean_h * vol_split
  sigmas <- (vols / (h_to_sig_ratio * ((2 * pi)^(d / 2))))^(1 / (d + 1))
  hs <- sigmas * h_to_sig_ratio
  total_sig <- (2 * total_rad) / (2 * ((2 * log(2))^(1 / (2 * P))) * sqrt(2))
  ## Piz in nichefillr is d x u, but only its first row is used
  Piz <- matrix(stats::runif(d * num_peaks, P_min_max[1], P_min_max[2]), nrow = d)
  par <- list(h0 = 1, a = 0, hz = hs, biz = t(sphere_points),
              sigiz = do.call(rbind, replicate(d, sigmas, simplify = FALSE)),
              Pz = Piz[1, ], P0 = P, sig0i = rep(total_sig, d))
  Kfun <- function(x) {
    env <- par$h0 * exp(-sum(x^2 / (2 * par$sig0i^2))^par$P0)
    env * (sum(par$hz * exp(-colSums((x - par$biz)^2 / (2 * par$sigiz^2))^par$Pz)) + par$a)
  }
  lim <- rep(total_rad * 1.1, d)
  integral <- cubature::adaptIntegrate(Kfun, lowerLimit = -lim, upperLimit = lim)$integral
  miss_h <- mean_h - integral / niche_vol
  vol_miss <- (miss_h - a) * niche_vol
  par$h0 <- (integral + vol_miss) / integral
  par$a <- a
  c(par, list(gamma_i = rep_len(gamma, d), D0 = D0, C = C, niche_rad = total_rad, niche_vol = niche_vol))
}
