#' Define an eco-evolutionary model
#'
#' The model is a single function giving the per-capita growth rate of a rare
#' mutant with trait vector `y`, in a resident community with trait matrix `X`
#' and abundances `N`. Trait evolution follows the selection gradient
#' \eqn{\partial g / \partial y} evaluated at each resident's own traits, which
#' every backend computes by automatic differentiation: you never write a
#' derivative.
#'
#' @section Writing `growth`:
#' `growth(y, X, N, par)` receives
#' * `y`: a matrix of mutant traits, one row per mutant;
#' * `X`: the residents' trait matrix (`m` rows, one column per trait);
#' * `N`: the residents' abundances (length `m`);
#' * `par`: the list given as `par` here.
#'
#' It must return a vector with one growth rate per row of `y`, and row `i` of
#' the result may depend only on row `i` of `y` (each mutant is evaluated
#' against the same resident community). Row `i` of `y` is a mutant of
#' resident species `i`, so a model may treat a species' competition with
#' itself differently, using an indicator such as `(seq_len(nrow(y)) == s)`.
#'
#' The body is restricted to a subset of R that every backend supports:
#' assignment with `<-`; arithmetic (`+ - * / ^`); `exp`, `log`, `sqrt`, `abs`;
#' `sum`; `nrow`, `ncol`, `length`; comparisons (`==`, `<`, ...), which act as
#' 0/1 in arithmetic; `for` loops over `seq_len()` or `a:b`;
#' indexing such as `X[s, k]`, `y[, k]` and `N[s]`; and parameters read with
#' `par$name`. Arithmetic is elementwise with scalars recycled, as in R.
#' Avoid `if` on values that depend on `y`, `X` or `N`.
#'
#' @param growth Function `function(y, X, N, par)`; see Details.
#' @param par Named list of parameters (numeric scalars, vectors or matrices).
#' @param evo_rate Rate of trait evolution (the additive genetic variance
#'   \eqn{V_g}): a scalar, or one value per trait. Trait `k` of species `r`
#'   changes at rate `evo_rate[k] * N[r] * dg/dy_k`.
#' @param name Optional label.
#' @param turnover Optional function `function(y, X, N, par)`, written under the
#'   same rules as `growth`, giving each species' per-capita births plus
#'   deaths. With it, demographic noise (see [eed_noise()]) has variance
#'   proportional to turnover times `N`, as in a birth–death process; without
#'   it, turnover is taken as 1.
#'
#' @return An object of class `eed_model`.
#' @export
#' @examples
#' mod <- eed_model(function(y, X, N, par) {
#'   K <- exp(-(y[, 1]^2) / par$width)
#'   comp <- 0
#'   for (s in seq_len(nrow(X))) {
#'     comp <- comp + exp(-(y[, 1] - X[s, 1])^2 / par$gamma) * N[s]
#'   }
#'   1 - comp / K
#' }, par = list(width = 4, gamma = 0.5))
#' mod
eed_model <- function(growth, par = list(), evo_rate = 0.01, name = NULL, turnover = NULL) {
  if (!is.function(growth)) stop("`growth` must be a function.", call. = FALSE)
  if (!identical(names(formals(growth)), c("y", "X", "N", "par"))) {
    stop("`growth` must have arguments (y, X, N, par), in that order.", call. = FALSE)
  }
  if (!is.null(turnover) && (!is.function(turnover) || !identical(names(formals(turnover)), c("y", "X", "N", "par")))) {
    stop("`turnover` must be a function with arguments (y, X, N, par), in that order.", call. = FALSE)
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
  structure(list(growth = growth, par = par, evo_rate = evo_rate, name = name, turnover = turnover),
            class = "eed_model")
}

#' @export
print.eed_model <- function(x, ...) {
  cat("<eed_model>", if (!is.null(x$name)) x$name, "\n")
  cat("  parameters:", if (length(x$par)) paste(names(x$par), collapse = ", ") else "(none)", "\n")
  cat("  evo_rate:  ", format(x$evo_rate), "\n")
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
  g0 <- model$growth(X, X, N, model$par)
  G <- matrix(0, m, d)
  for (k in seq_len(d)) {
    Yp <- X; Yp[, k] <- Yp[, k] + h
    Ym <- X; Ym[, k] <- Ym[, k] - h
    G[, k] <- (model$growth(Yp, X, N, model$par) - model$growth(Ym, X, N, model$par)) / (2 * h)
  }
  list(dX = sweep(G * N, 2, vr, `*`), dN = N * g0)
}
