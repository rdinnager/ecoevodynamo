#' Classic models: competition for a resource continuum
#'
#' The MacArthur–Levins–Roughgarden model of competition along a resource
#' axis: a Gaussian carrying capacity
#' \eqn{K(x) = K_0 \exp(-|x|^2 / 2\sigma_K^2)} and Gaussian competition
#' \eqn{\alpha(x, y) = \exp(-|x - y|^2 / 2\sigma_C^2)}, with logistic growth
#' \deqn{g(y) = r \left(1 - \sum_s \alpha(y, x_s) N_s / K(y)\right).}
#' A single species climbs to the peak of \eqn{K}. If competition is narrower
#' than the resource distribution (\eqn{\sigma_C < \sigma_K}) the peak is a
#' branching point: there, selection is disruptive, and new species that
#' arise near it diverge (Dieckmann & Doebeli 1999, *Nature* 400: 354–357).
#' Any number of traits may be used: distances are Euclidean.
#'
#' @param sigma_K Width of the carrying capacity.
#' @param sigma_C Width of competition.
#' @param r Intrinsic growth rate.
#' @param K0 Carrying capacity at the optimum.
#' @param evo_rate Rate of trait evolution; see [eed_model()].
#' @return An [eed_model()].
#' @export
#' @examples
#' mod <- eed_model_macarthur(sigma_K = 1, sigma_C = 0.4)
#' mod
eed_model_macarthur <- function(sigma_K = 1, sigma_C = 0.4, r = 1, K0 = 1, evo_rate = 0.05) {
  stopifnot(sigma_K > 0, sigma_C > 0, r > 0, K0 > 0)
  eed_model(function(y, X, N, par) {
    d2 <- 0
    for (k in seq_len(ncol(y))) d2 <- d2 + y[, k]^2
    K <- par$K0 * exp(-d2 / (2 * par$sigma_K^2))
    comp <- 0
    for (s in seq_len(nrow(X))) {
      e2 <- 0
      for (k in seq_len(ncol(y))) e2 <- e2 + (y[, k] - X[s, k])^2
      comp <- comp + exp(-e2 / (2 * par$sigma_C^2)) * N[s]
    }
    par$r * (1 - comp / K)
  }, par = list(sigma_K = sigma_K, sigma_C = sigma_C, r = r, K0 = K0), evo_rate = evo_rate,
  name = "MacArthur-Levins competition")
}

#' Classic models: predator–prey coevolution with trait matching
#'
#' A Red Queen arms race. Prey and predators share one trait axis: a predator
#' with trait \eqn{v} attacks prey with trait \eqn{u} at rate
#' \eqn{a \exp(-(u - v)^2 / 2\sigma_a^2)}, so predators gain by matching their
#' prey and prey gain by moving away. Moving away is costly: prey carrying
#' capacity falls off as \eqn{\exp(-u^2 / 2\sigma_K^2)} away from \eqn{u = 0},
#' and prey compete with each other with Gaussian width \eqn{\sigma_C}.
#' Predators convert captured prey with efficiency \eqn{e}, die at rate
#' \eqn{m}, and interfere with each other at rate \eqn{q}.
#'
#' Each species carries a second trait, its guild (0 for prey, 1 for
#' predators), which never evolves (`evo_rate` is 0 for it) and should not
#' change at speciation (use `jump_sd = c(sd, 0)` in [eed_events()]). Start
#' communities with [eed_state()] rows `c(u, 0)` for prey and `c(v, 1)` for
#' predators.
#'
#' Depending on the parameters, the pair settles to a fixed point, or the
#' predator chases the prey back and forth across the axis in a sustained
#' cycle (Dieckmann, Marrow & Law 1995, *Journal of Theoretical Biology* 176:
#' 91–102). With speciation, prey can diversify to both sides of the predator.
#'
#' @param sigma_K Width of prey carrying capacity: the cost of escaping.
#' @param sigma_C Width of competition among prey.
#' @param sigma_a Width of trait matching in attack.
#' @param a Maximum attack rate.
#' @param r Prey intrinsic growth rate.
#' @param e Conversion efficiency.
#' @param m Predator death rate.
#' @param q Interference among predators.
#' @param evo_rate Rate of evolution of the shared trait.
#' @return An [eed_model()] with two traits (the shared trait and the guild).
#' @export
#' @examples
#' mod <- eed_model_red_queen()
#' st <- eed_state(rbind(c(0.2, 0), c(0, 1)), c(0.8, 0.05))
#' sim <- eed_simulate(mod, st, seq(0, 600, by = 5), backend = "rtmb")
#' eed_plot_traits(sim, colour_by = function(s) ifelse(s$x2 == 1, "predator", "prey"))
eed_model_red_queen <- function(sigma_K = 1, sigma_C = 0.6, sigma_a = 0.4, a = 2, r = 1,
                                e = 0.5, m = 0.2, q = 0.2, evo_rate = 0.1) {
  stopifnot(sigma_K > 0, sigma_C > 0, sigma_a > 0, a > 0, r > 0, e > 0, m >= 0, q >= 0)
  eed_model(function(y, X, N, par) {
    u <- y[, 1]
    p <- y[, 2]                                  # 1 = predator, 0 = prey
    K <- exp(-u^2 / (2 * par$sigma_K^2))
    comp <- 0; attack <- 0; food <- 0; crowd <- 0
    for (s in seq_len(nrow(X))) {
      prey_s <- 1 - X[s, 2]
      pred_s <- X[s, 2]
      match <- par$a * exp(-(u - X[s, 1])^2 / (2 * par$sigma_a^2))
      comp <- comp + prey_s * exp(-(u - X[s, 1])^2 / (2 * par$sigma_C^2)) * N[s]
      attack <- attack + pred_s * match * N[s]   # losses of prey with trait u
      food <- food + prey_s * match * N[s]       # gains of predators with trait u
      crowd <- crowd + pred_s * N[s]
    }
    g_prey <- par$r * (1 - comp / K) - attack
    g_pred <- par$e * food - par$m - par$q * crowd
    (1 - p) * g_prey + p * g_pred
  }, par = list(sigma_K = sigma_K, sigma_C = sigma_C, sigma_a = sigma_a, a = a, r = r, e = e,
                m = m, q = q),
  evo_rate = c(evo_rate, 0), name = "Red Queen predator-prey")
}
