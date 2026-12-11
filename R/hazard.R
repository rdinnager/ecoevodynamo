## State-dependent event rates ("hazard mode").
##
## When eed_events() is given a rate function (or a constant extinction rate,
## or split placement), events no longer arrive at constant rates. Each species
## i has a speciation rate s_i(t) and an extinction rate e_i(t), functions of
## the community at time t, and the clade has a constant check rate. The total
## hazard Lambda(t) = integral of (sum s_i + sum e_i + check) is integrated with
## the dynamics, and the k-th event happens when the hazard accumulated since
## event k-1 reaches E_k, a unit exponential drawn before the run: this is an
## exact simulation of the time-inhomogeneous process. At the event, its type
## is drawn with probabilities proportional to the three totals (uniform V_k)
## and the species with probability proportional to its own rate (uniform
## U_k). Both backends use the same streams in the same order.

#' Branching (disruptive-selection) speciation rate
#'
#' A speciation rate function for [eed_events()] under which species split
#' where selection is disruptive: at an evolutionary branching point, where the
#' selection gradient is near zero and invasion fitness curves upward around
#' the species' own traits, so that mutants on either side grow faster than
#' the resident. The rate of species \eqn{i} is
#' \deqn{b\, N_i \max(H_i - h_0, 0)\, \exp(-|G_i|^2 / 2\tau^2),}
#' where \eqn{H_i} is the largest eigenvalue of the Hessian of invasion fitness
#' at its traits (its curvature in the most disruptive direction) and
#' \eqn{G_i} its selection gradient. The rate grows with abundance (more
#' mutants arise in larger populations) and with the strength of disruptive
#' selection, and is switched off away from points where the gradient
#' vanishes. The threshold \eqn{h_0} sets a minimum strength of disruptive
#' selection. With Gaussian competition, branching may never stop (each split
#' leaves weaker disruptive selection, but some); a threshold above 0 ends it
#' at a finite number of species.
#'
#' Use it with `placement = "split"` in [eed_events()], so that the species
#' divides along the direction of disruptive selection. A large `rate` makes
#' splitting nearly immediate once the branching conditions hold.
#'
#' @param rate The constant \eqn{b}.
#' @param curv_min The curvature threshold \eqn{h_0}.
#' @param grad_tol The gradient scale \eqn{\tau}: how close to zero the selection
#'   gradient must be.
#' @return A function `function(X, N, G, H, par)`, with its parameters attached,
#'   for the `speciation_rate` argument of [eed_events()].
#' @export
#' @examples
#' ev <- eed_events(speciation_rate = eed_rate_branching(rate = 1), placement = "split",
#'                  jump_sd = 0.05)
eed_rate_branching <- function(rate = 1, grad_tol = 0.01, curv_min = 0) {
  stopifnot(rate > 0, grad_tol > 0, curv_min >= 0)
  f <- function(X, N, G, H, par) {
    g2 <- 0
    for (k in seq_len(ncol(G))) {
      g2 <- g2 + G[, k]^2
    }
    par$branch_rate * N * pmax(H - par$branch_curv_min, 0) * exp(-g2 / (2 * par$branch_grad_tol^2))
  }
  attr(f, "rate_par") <- list(branch_rate = rate, branch_grad_tol = grad_tol,
                              branch_curv_min = curv_min)
  f
}

## Normalise the hazard-mode settings of an eed_events object.
hazard_setup <- function(events) {
  fns <- list(spec = events$speciation_fn, ext = events$extinction_fn)
  uses <- function(f, nm) !is.null(f) && nm %in% all.names(body(f))
  list(spec_fn = fns$spec, ext_fn = fns$ext, par = events$rate_par,
       rate = events$speciation_rate, lineage = events$scope == "lineage",
       ext_rate = events$extinction_rate,
       check = if (events$extinction == "checks") events$check_rate else 0,
       needH = uses(fns$spec, "H") || uses(fns$ext, "H") || events$placement == "split")
}

clamp_rates <- function(r, m) {
  r <- rep_len(as.numeric(r), m)
  r[!is.finite(r) | r < 0] <- 0
  r
}

## Per-species rates: list(s, e, check, H (m x d x d array or NULL)).
hazard_rates <- function(hz, X, N, grad) {
  m <- nrow(X); d <- ncol(X)
  xs <- as.vector(X)
  G <- grad(xs, xs, N)
  H <- if (hz$needH) fd_hessians(grad, X, N) else NULL
  Hv <- if (is.null(H)) rep(0, m) else vapply(seq_len(m), function(i) top_curv(H, i)$value, 0)
  s <- if (is.null(hz$spec_fn)) rep(0, m) else clamp_rates(hz$spec_fn(X, N, G, Hv, hz$par), m)
  s <- s + if (hz$lineage) hz$rate else hz$rate / m
  e <- if (is.null(hz$ext_fn)) rep(0, m) else clamp_rates(hz$ext_fn(X, N, G, Hv, hz$par), m)
  e <- e + hz$ext_rate
  list(s = s, e = e, check = hz$check, H = H)
}

## Per-species Hessians of invasion fitness at own traits, by central
## differences of the exact (automatic-differentiation) gradient: growth is
## row-separable in y, so shifting trait l of every row at once gives every
## species' own derivative.
fd_hessians <- function(grad, X, N, h = 1e-4) {
  m <- nrow(X); d <- ncol(X)
  xs <- as.vector(X)
  H <- array(0, c(m, d, d))
  for (l in seq_len(d)) {
    Yp <- X; Yp[, l] <- Yp[, l] + h
    Ym <- X; Ym[, l] <- Ym[, l] - h
    H[, , l] <- (grad(as.vector(Yp), xs, N) - grad(as.vector(Ym), xs, N)) / (2 * h)
  }
  H
}

## Largest eigenvalue of species i's (symmetrised) Hessian and its eigenvector,
## signed so that its largest-magnitude component is positive.
top_curv <- function(H, i) {
  d <- dim(H)[2]
  if (d == 1) return(list(value = H[i, 1, 1], vector = 1))
  A <- matrix(H[i, , ], d, d)
  e <- eigen((A + t(A)) / 2, symmetric = TRUE)
  v <- e$vectors[, 1]
  if (v[which.max(abs(v))] < 0) v <- -v
  list(value = e$values[1], vector = v)
}

## Index chosen with probability proportional to w, by uniform u.
pick_index <- function(w, u) {
  cw <- cumsum(w) / sum(w)
  min(length(w), which(cw >= u)[1])
}

## Gradient function for m species: grad(ys, xs, N) gives dg_i/dy at Y = ys,
## residents xs, as an m x d matrix.
rtmb_grad_fun <- function(model, m, d, y0) {
  growth <- model$growth; par <- model$par
  nd <- m * d
  H <- function(z) {
    Y <- RTMB::matrix(z[seq_len(nd)], m, d)
    X <- RTMB::matrix(z[nd + seq_len(nd)], m, d)
    N <- z[2 * nd + seq_len(m)]
    sum(growth(Y, X, N, par))
  }
  xv <- y0[seq_len(nd)]; n0 <- y0[nd + seq_len(m)]
  J <- RTMB::MakeTape(H, c(xv, xv, n0))$jacfun()
  function(ys, xs, N) matrix(J(c(ys, xs, N))[seq_len(nd)], m, d)
}

## RTMB backend with state-dependent rates: the accumulated hazard is an extra
## solver variable, and deSolve's root finding stops the solver when it reaches
## the next exponential threshold.
run_rtmb_hazard <- function(model, state, times, events, streams, method, rtol, atol, verbose) {
  X <- state$X; N <- state$N; ids <- state$ids
  d <- ncol(X); m <- nrow(X)
  hz <- hazard_setup(events)
  thr <- events$extinction_N
  root_ext <- events$extinction != "checks" && thr > 0
  jump <- rep_len(events$jump_sd, d)
  t <- times[1]; tmax <- utils::tail(times, 1)
  next_id <- max(ids) + 1L
  k_e <- 1L; k_s <- 1L; hit_max_events <- FALSE; stopped <- NA_character_
  saves <- list(state_rows(t, X, N, ids))
  log <- list()
  acc <- 0
  target <- streams$E[1]
  n_segments <- 0L

  build <- function() {
    y0 <- pack_state(X, N)
    list(tape = rtmb_rhs_tape(model, m, d, y0), grad = rtmb_grad_fun(model, m, d, y0))
  }
  remove <- function(dead) {
    if (!length(dead)) return(invisible())
    log[[length(log) + 1L]] <<- data.frame(time = t, event = "extinction", id = ids[dead],
                                           parent = NA_integer_)
    X <<- X[-dead, , drop = FALSE]; N <<- N[-dead]; ids <<- ids[-dead]; m <<- length(ids)
    if (verbose) message(sprintf("t = %.4g: extinction; %d species", t, m))
  }
  tp <- build()

  while (t < tmax && m > 0) {
    out_t <- c(t, times[times > t & times < tmax], tmax)
    nd <- m * d
    rate_total <- function(s) {
      st <- unpack_state(s, d)
      r <- hazard_rates(hz, st$X, st$N, tp$grad)
      sum(r$s) + sum(r$e) + r$check
    }
    fn <- function(tt, y, p) {
      s <- y[-length(y)]
      list(c(tp$tape(s), rate_total(s)))
    }
    tg <- if (is.finite(target)) target else .Machine$double.xmax
    rootf <- function(tt, y, p) {
      c(if (root_ext) y[nd + seq_len(m)] - thr, y[length(y)] - tg)
    }
    sol <- deSolve::ode(c(pack_state(X, N), acc), out_t, fn, NULL, method = method,
                        rtol = rtol, atol = atol, rootfunc = rootf)
    if (attr(sol, "istate")[1] < 0) {
      warning("deSolve stopped early at t = ", sol[nrow(sol), 1], " (istate ",
              attr(sol, "istate")[1], "); returning what was computed.", call. = FALSE)
      break
    }
    n_segments <- n_segments + 1L
    troot <- attr(sol, "troot")
    nr <- nrow(sol); nc <- ncol(sol)
    for (i in seq_len(nr)[-1]) {
      ti <- unname(sol[i, 1])
      if (!is.null(troot) && i == nr) break
      if (any(abs(times - ti) < 1e-12 * max(1, abs(ti))) && ti > t) {
        s <- unpack_state(sol[i, -c(1, nc)], d)
        saves[[length(saves) + 1L]] <- state_rows(ti, s$X, s$N, ids)
      }
    }
    s <- unpack_state(sol[nr, -c(1, nc)], d); X <- s$X; N <- s$N
    acc <- unname(sol[nr, nc])
    t <- unname(sol[nr, 1])
    if (is.null(troot)) break                       # reached tmax
    if (acc >= tg * (1 - 1e-8)) {
      ## a hazard event
      r <- hazard_rates(hz, X, N, tp$grad)
      S <- sum(r$s); Ex <- sum(r$e); tot <- S + Ex + r$check
      v <- streams$V[k_e]; u <- streams$U[k_e]
      k_e <- k_e + 1L
      if (tot > 0) {
        if (v < S / tot) {
          p <- pick_index(r$s, u)
          x <- X[p, ]
          if (events$placement == "split") {
            dir <- top_curv(r$H, p)$vector
            sgn <- if (streams$Z[k_s, 1] < 0) -1 else 1
            off <- sgn * jump[1] * dir
            X[p, ] <- x - off
            child <- x + off
            Nd <- events$split_N * N[p]
            N[p] <- N[p] - Nd
          } else {
            child <- x + jump * streams$Z[k_s, ]
            Nd <- events$daughter_N
          }
          k_s <- k_s + 1L
          X <- rbind(X, child); N <- c(N, Nd); ids <- c(ids, next_id); m <- m + 1L
          log[[length(log) + 1L]] <- data.frame(time = t, event = "speciation", id = next_id,
                                                parent = ids[p])
          if (verbose) message(sprintf("t = %.4g: speciation %d -> %d; %d species", t, ids[p], next_id, m))
          next_id <- next_id + 1L
          if (m > events$max_species) {
            stopped <- "max_species"
            break
          }
        } else if (v < (S + Ex) / tot) {
          remove(pick_index(r$e, u))
        } else {
          remove(which(N < thr))
        }
      }
      if (root_ext) remove(which(N <= thr * (1 + 1e-6)))
      acc <- 0
      if (k_e > events$max_events) {
        hit_max_events <- TRUE
        target <- Inf
      } else {
        target <- streams$E[k_e]
      }
    } else {
      ## an abundance reached the extinction threshold
      dead <- which(N <= thr * (1 + 1e-6))
      if (!length(dead)) dead <- which.min(N)
      remove(dead)
    }
    if (m > 0) tp <- build()
  }
  if (hit_max_events) warning("Reached `max_events`; no further events after that point.", call. = FALSE)
  if (m == 0) message("All species went extinct by t = ", signif(t, 4), ".")
  ev <- if (length(log)) do.call(rbind, log) else empty_event_log()
  rownames(ev) <- NULL
  st <- do.call(rbind, saves); rownames(st) <- NULL
  list(states = st, events = ev, final = eed_state_unchecked(X, N, ids), t_end = t,
       initial = state, method = method, segments = n_segments, stopped = stopped)
}
