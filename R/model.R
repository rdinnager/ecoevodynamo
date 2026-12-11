#' Define an eco-evolutionary model
#'
#' A model is the ecological dynamics: the per-capita growth rate of each
#' species, \eqn{\dot N_i / N_i}, as a function of the community's traits and
#' abundances at the current time (no equilibrium is assumed). Trait evolution
#' follows the selection gradient: the derivative of the per-capita growth rate
#' of an individual with respect to its own traits, with the rest of the
#' community (its own species included) held fixed. Every backend computes it by
#' automatic differentiation: you never write a derivative.
#'
#' @section Two ways to write `growth`:
#' **Community form**, `growth(X, N, par)`: the ecological dynamics as you would
#' write them for a community model. It receives the trait matrix `X` (one row
#' per species, one column per trait), the abundances `N` and `par`, and returns
#' one per-capita growth rate per species. The package derives the fitness of an
#' individual with traits `y` from it, as the per-capita growth rate of an
#' extra species with traits `y` and abundance 0: a variant too rare to change
#' its environment. This requires that a species affects the others only
#' through terms weighted by its abundance, so that a species with `N = 0` has
#' no effect, and that the model has no terms for a species' interaction with
#' itself other than those that follow from its traits; [eed_simulate()]
#' checks both on the initial community. Evaluating the extra species doubles
#' the size of the community the function sees, so this form can be slower than
#' the individual form: in timings of a pairwise competition model with 100 to
#' 200 species, two to five times slower on the Julia backend, and about the
#' same on the RTMB backend.
#'
#' **Individual form**, `growth(y, X, N, par)`: the per-capita growth rate of
#' individuals with traits `y` (a matrix, one row per individual) in the
#' community `X`, `N`. Evaluated at `y = X` it is each species' per-capita
#' growth rate. It must return one value per row of `y`, and row `i` of the
#' result may depend only on row `i` of `y`. Row `i` of `y` belongs to species
#' `i`, so a model may treat a species' interaction with itself specially, using
#' an indicator such as `(seq_len(nrow(y)) == s)`. Use this form for such
#' models, and when speed matters.
#'
#' @section Rate of evolution:
#' With `evolution = "mutation_limited"` (the default), trait `k` of species `r`
#' changes at rate `evo_rate[k] * N[r] * dg/dy_k`, as in the canonical equation
#' of adaptive dynamics (Dieckmann & Law 1996): new variants arise in proportion
#' to population size, so abundant species evolve faster. With
#' `evolution = "standing_variation"` it changes at rate `evo_rate[k] * dg/dy_k`,
#' as in quantitative-genetic models (Lande 1976; Iwasa et al. 1991), where
#' `evo_rate` is the additive genetic variance and does not depend on abundance.
#' Both are approximations for a trait distribution within each species that is
#' narrow and unimodal; where selection is disruptive (see
#' [eed_rate_branching()]) that assumption fails, which is where speciation
#' events come in.
#'
#' The body is restricted to a subset of R that every backend supports:
#' assignment with `<-`; arithmetic (`+ - * / ^`); `exp`, `log`, `sqrt`, `abs`;
#' `sum`; `nrow`, `ncol`, `length`; comparisons (`==`, `<`, ...), which act as
#' 0/1 in arithmetic; `for` loops over `seq_len()` or `a:b`;
#' indexing such as `X[s, k]`, `y[, k]` and `N[s]`; and parameters read with
#' `par$name`. Arithmetic is elementwise with scalars recycled, as in R.
#' Avoid `if` on values that depend on `y`, `X` or `N`.
#'
#' @param growth Function `function(X, N, par)` or `function(y, X, N, par)`;
#'   see the sections below.
#' @param par Named list of parameters (numeric scalars, vectors or matrices).
#' @param evo_rate Rate of trait evolution: a scalar, or one value per trait.
#'   See "Rate of evolution".
#' @param evolution `"mutation_limited"` or `"standing_variation"`; see "Rate of
#'   evolution".
#' @param name Optional label.
#' @param turnover Optional function in the same form as `growth` (community or
#'   individual), written under the same rules, giving each species' per-capita births plus
#'   deaths. With it, demographic noise (see [eed_noise()]) has variance
#'   proportional to turnover times `N`, as in a birth–death process; without
#'   it, turnover is taken as 1.
#'
#' @return An object of class `eed_model`.
#' @export
#' @references
#' Dieckmann, U., & Law, R. (1996). The dynamical theory of coevolution: a
#' derivation from stochastic ecological processes. *Journal of Mathematical
#' Biology*, 34, 579–612.
#'
#' Iwasa, Y., Pomiankowski, A., & Nee, S. (1991). The evolution of costly mate
#' preferences II. The "handicap" principle. *Evolution*, 45, 1431–1442.
#'
#' Lande, R. (1976). Natural selection and random genetic drift in phenotypic
#' evolution. *Evolution*, 30, 314–334.
#' @examples
#' ## community form: the ecological dynamics
#' mod <- eed_model(function(X, N, par) {
#'   K <- exp(-(X[, 1]^2) / par$width)
#'   comp <- 0
#'   for (s in seq_len(nrow(X))) {
#'     comp <- comp + exp(-(X[, 1] - X[s, 1])^2 / par$gamma) * N[s]
#'   }
#'   1 - comp / K
#' }, par = list(width = 4, gamma = 0.5))
#' mod
#'
#' ## individual form: the same model, giving the growth of individuals y
#' mod2 <- eed_model(function(y, X, N, par) {
#'   K <- exp(-(y[, 1]^2) / par$width)
#'   comp <- 0
#'   for (s in seq_len(nrow(X))) {
#'     comp <- comp + exp(-(y[, 1] - X[s, 1])^2 / par$gamma) * N[s]
#'   }
#'   1 - comp / K
#' }, par = list(width = 4, gamma = 0.5))
#' mod2
eed_model <- function(growth, par = list(), evo_rate = 0.01, name = NULL, turnover = NULL,
                      evolution = c("mutation_limited", "standing_variation")) {
  evolution <- match.arg(evolution)
  form <- model_form(growth, "growth")
  if (!is.null(turnover) && !identical(model_form(turnover, "turnover"), form)) {
    stop("`turnover` must be in the same form as `growth`: arguments ",
         if (form == "community") "(X, N, par)" else "(y, X, N, par)", ".", call. = FALSE)
  }
  dynamics <- NULL; turnover_dynamics <- NULL
  if (form == "community") {
    dynamics <- growth
    growth <- as_individual(growth)
    if (!is.null(turnover)) {
      turnover_dynamics <- turnover
      turnover <- as_individual(turnover)
    }
  }
  if (!is.list(par) || (length(par) > 0 && (is.null(names(par)) || any(names(par) == "")))) {
    stop("`par` must be a named list.", call. = FALSE)
  }
  ok <- vapply(par, function(p) is.numeric(p) && all(is.finite(p)), logical(1))
  if (!all(ok)) {
    stop("All `par` elements must be finite numeric values; check: ",
         paste(names(par)[!ok], collapse = ", "), call. = FALSE)
  }
  if (!is.numeric(evo_rate) || any(evo_rate < 0)) {
    stop("`evo_rate` must be non-negative.", call. = FALSE)
  }
  structure(list(growth = growth, par = par, evo_rate = evo_rate, name = name, turnover = turnover,
                 form = form, dynamics = dynamics, turnover_dynamics = turnover_dynamics,
                 evolution = evolution),
            class = "eed_model")
}

model_form <- function(f, what) {
  if (!is.function(f)) stop("`", what, "` must be a function.", call. = FALSE)
  a <- names(formals(f))
  if (identical(a, c("X", "N", "par"))) return("community")
  if (identical(a, c("y", "X", "N", "par"))) return("individual")
  stop("`", what, "` must have arguments (X, N, par) or (y, X, N, par), in that order.", call. = FALSE)
}

## Individual-form wrapper for a community-form function: the growth of
## individuals with traits y is the per-capita growth rate of extra species
## with those traits and abundance 0. Works on plain numbers and on RTMB
## advectors (the Julia backend builds the same wrapper natively).
as_individual <- function(f) {
  force(f)
  function(y, X, N, par) {
    m <- nrow(X); my <- nrow(y); d <- ncol(X)
    parts <- list()
    for (k in seq_len(d)) parts <- c(parts, list(X[, k], y[, k]))
    nparts <- list(N, 0 * y[, 1])
    ## RTMB's c() keeps the AD class only when its first argument has it
    ad <- any(vapply(c(parts, nparts), inherits, TRUE, what = "advector"))
    if (ad) {
      to_ad <- function(p) if (inherits(p, "advector")) p else RTMB::advector(p)
      parts <- lapply(parts, to_ad); nparts <- lapply(nparts, to_ad)
    }
    v <- do.call(c, parts)
    Z <- if (ad) RTMB::matrix(v, m + my, d) else matrix(v, m + my, d)
    f(Z, do.call(c, nparts), par)[m + seq_len(my)]
  }
}

## A model's evolution rate as a function of abundance: N or 1.
evo_N <- function(model) !identical(model$evolution, "standing_variation")

#' @export
print.eed_model <- function(x, ...) {
  cat("<eed_model>", if (!is.null(x$name)) x$name, "\n")
  cat("  parameters:", if (length(x$par)) paste(names(x$par), collapse = ", ") else "(none)", "\n")
  cat("  form:      ", x$form %||% "individual", "\n")
  cat("  evo_rate:  ", format(x$evo_rate), "(", x$evolution %||% "mutation_limited", ")\n")
  invisible(x)
}

#' Initial community
#'
#' @param X Trait matrix, one row per species and one column per trait (a
#'   vector is treated as a single species).
#' @param N Abundances, one per species.
#' @param ids Optional integer species identifiers; default `seq_len(nrow(X))`.
#' @return An object of class `eed_state`.
#' @export
eed_state <- function(X, N, ids = NULL) {
  if (is.null(dim(X))) X <- matrix(X, nrow = 1)
  X <- unname(as.matrix(X)); storage.mode(X) <- "double"
  N <- as.numeric(N)
  if (length(N) != nrow(X)) stop("`N` must have one value per row of `X`.", call. = FALSE)
  if (any(N <= 0)) stop("Initial abundances must be positive.", call. = FALSE)
  if (is.null(ids)) ids <- seq_len(nrow(X))
  ids <- as.integer(ids)
  if (length(ids) != nrow(X) || anyDuplicated(ids)) stop("`ids` must be unique, one per species.", call. = FALSE)
  structure(list(X = X, N = N, ids = ids), class = "eed_state")
}

## Check that a model runs on an initial state and returns the right shape.
check_model <- function(model, state) {
  X <- state$X
  g <- tryCatch(model$growth(X, X, state$N, model$par),
                error = function(e) stop("`growth` failed on the initial state: ",
                                         conditionMessage(e), call. = FALSE))
  if (length(g) != nrow(X) || !is.numeric(g)) {
    stop("`growth` must return one numeric value per row of `y` (got length ",
         length(g), " for ", nrow(X), " rows).", call. = FALSE)
  }
  if (!all(is.finite(g))) stop("`growth` returned non-finite values on the initial state.", call. = FALSE)
  if (!length(model$evo_rate) %in% c(1, ncol(X))) {
    stop("`evo_rate` must have length 1 or one value per trait (", ncol(X), ").", call. = FALSE)
  }
  if (identical(model$form, "community")) check_community(model, state)
  invisible(TRUE)
}

## The community form needs (1) species at zero abundance to have no effect on
## the others, and (2) an extra species at a resident's traits to grow at that
## resident's rate. Check both on the initial community.
check_community <- function(model, state) {
  X <- state$X; N <- state$N; m <- nrow(X)
  f <- model$dynamics; par <- model$par
  g <- f(X, N, par)
  if (length(g) != m || !is.numeric(g) || !all(is.finite(g))) {
    stop("`growth` must return one finite per-capita growth rate per species.", call. = FALSE)
  }
  shift <- X + 0.37 * (1 + abs(X))
  g2 <- f(rbind(X, shift), c(N, rep(0, m)), par)
  tol <- 1e-8 * (1 + max(abs(g)))
  if (max(abs(g2[seq_len(m)] - g)) > tol) {
    stop("In the community form, a species with abundance 0 must have no effect on the others, ",
         "but adding zero-abundance species changed the residents' growth rates. Weight every ",
         "species' effect by its abundance (for example `... * N[s]`), or use the individual ",
         "form, growth(y, X, N, par).", call. = FALSE)
  }
  g3 <- f(rbind(X, X), c(N, rep(0, m)), par)[m + seq_len(m)]
  if (max(abs(g3 - g)) > tol) {
    stop("In the community form, a rare variant with the same traits as a resident must grow at ",
         "the resident's rate, but it did not, so the model treats a species' interaction with ",
         "itself differently from its traits. Use the individual form, growth(y, X, N, par), ",
         "and mark the species' own terms there.", call. = FALSE)
  }
  invisible(TRUE)
}

## Canonical state vector used by the R-side code: c(X column-major, N).
pack_state <- function(X, N) c(as.vector(X), N)
unpack_state <- function(y, d) {
  m <- length(y) %/% (d + 1)
  list(X = matrix(y[seq_len(m * d)], m, d), N = y[m * d + seq_len(m)])
}

## Reference right-hand side in plain R with a central-difference gradient.
## Slow; used in tests and for checking backends.
rhs_reference <- function(model, X, N, h = 1e-6) {
  m <- nrow(X); d <- ncol(X)
  vr <- rep_len(model$evo_rate, d)
  g0 <- if (is.null(model$dynamics)) model$growth(X, X, N, model$par) else model$dynamics(X, N, model$par)
  G <- matrix(0, m, d)
  for (k in seq_len(d)) {
    Yp <- X; Yp[, k] <- Yp[, k] + h
    Ym <- X; Ym[, k] <- Ym[, k] - h
    G[, k] <- (model$growth(Yp, X, N, model$par) - model$growth(Ym, X, N, model$par)) / (2 * h)
  }
  list(dX = sweep(G * (if (evo_N(model)) N else 1), 2, vr, `*`), dN = N * g0)
}
