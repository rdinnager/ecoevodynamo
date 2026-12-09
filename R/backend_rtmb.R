## RTMB backend: the growth function is recorded once per community size as an
## RTMB tape; the selection gradient is the tape's Jacobian (RTMB `$jacfun()`),
## composed into a right-hand-side tape that deSolve calls. Speciation and
## extinction run as an R event loop between deSolve segments, re-taping when
## the number of species changes (about 0.03 s at 50 species).

## Right-hand-side tape for m species and d traits, recorded at state y0.
## Note: RTMB::matrix() must be used on AD vectors; base::matrix() silently drops
## the advector class and leaves bare complex numbers.
rtmb_rhs_tape <- function(model, m, d, y0) {
  growth <- model$growth; par <- model$par
  vr <- rep(rep_len(model$evo_rate, d), each = m)
  nd <- m * d
  H <- function(z) {
    Y <- RTMB::matrix(z[seq_len(nd)], m, d)
    X <- RTMB::matrix(z[nd + seq_len(nd)], m, d)
    N <- z[2 * nd + seq_len(m)]
    sum(growth(Y, X, N, par))
  }
  xv <- y0[seq_len(nd)]; n0 <- y0[nd + seq_len(m)]
  Ht <- RTMB::MakeTape(H, c(xv, xv, n0))
  J <- Ht$jacfun()
  rhs <- function(st) {
    xs <- st[seq_len(nd)]; N <- st[nd + seq_len(m)]
    G <- J(c(xs, xs, N))[seq_len(nd)]
    g <- growth(RTMB::matrix(xs, m, d), RTMB::matrix(xs, m, d), N, par)
    c(vr * rep(N, d) * G, N * g)
  }
  tape <- RTMB::MakeTape(rhs, y0)
  tape$simplify()
  tape
}

#' Right-hand side of a model for one community (for checking backends)
#'
#' @param model An [eed_model()].
#' @param state An [eed_state()].
#' @param backend `"rtmb"`, `"julia"` or `"reference"` (plain R with a
#'   finite-difference gradient; slow).
#' @return List with `dX` (matrix of trait rates) and `dN` (abundance rates).
#' @export
eed_rhs <- function(model, state, backend = c("rtmb", "julia", "reference")) {
  backend <- match.arg(backend)
  check_model(model, state)
  X <- state$X; N <- state$N; m <- nrow(X); d <- ncol(X)
  switch(backend,
    reference = rhs_reference(model, X, N),
    rtmb = {
      y0 <- pack_state(X, N)
      out <- rtmb_rhs_tape(model, m, d, y0)(y0)
      unpack <- unpack_state(out, d)
      list(dX = unpack$X, dN = unpack$N)
    },
    julia = julia_rhs(model, X, N))
}

run_rtmb <- function(model, state, times, events, streams, method, rtol, atol, verbose) {
  X <- state$X; N <- state$N; ids <- state$ids
  d <- ncol(X); m <- nrow(X)
  checks <- events$extinction == "checks"
  thr <- events$extinction_N
  jump <- rep_len(events$jump_sd, d)
  t <- times[1]; tmax <- utils::tail(times, 1)
  next_id <- max(ids) + 1L
  k_e <- 1L; k_s <- 1L; hit_max_events <- FALSE; stopped <- NA_character_
  next_spec <- TRUE
  saves <- list(state_rows(t, X, N, ids))
  log <- list()

  ## waiting time to the next event; also decides its type
  wait <- function(m) {
    r <- event_rates(events, m)
    tot <- sum(r)
    if (tot <= 0 || m == 0) return(Inf)
    if (k_e > events$max_events) { hit_max_events <<- TRUE; return(Inf) }
    w <- streams$E[k_e] / tot
    next_spec <<- streams$V[k_e] < r[["speciation"]] / tot
    k_e <<- k_e + 1L
    w
  }
  ## remove every species with N below `below`
  cull <- function(below) {
    dead <- which(N < below)
    if (length(dead)) {
      gone <- ids[dead]
      log[[length(log) + 1L]] <<- data.frame(time = t, event = "extinction", id = gone,
                                             parent = NA_integer_)
      X <<- X[-dead, , drop = FALSE]; N <<- N[-dead]; ids <<- ids[-dead]; m <<- length(ids)
      if (verbose) message(sprintf("t = %.4g: extinction of %s; %d species", t, paste(gone, collapse = ","), m))
    }
  }
  t_next <- t + wait(m)
  tape <- rtmb_rhs_tape(model, m, d, pack_state(X, N))
  n_segments <- 0L

  while (t < tmax && m > 0) {
    target <- min(t_next, tmax)
    inner <- times[times > t & times < target]
    out_t <- c(t, inner, target)
    fn <- function(tt, y, p) list(tape(y))
    rootf <- if (!checks && thr > 0) function(tt, y, p) y[m * d + seq_len(m)] - thr else NULL
    sol <- deSolve::ode(pack_state(X, N), out_t, fn, NULL, method = method,
                        rtol = rtol, atol = atol, rootfunc = rootf)
    if (attr(sol, "istate")[1] < 0) {
      warning("deSolve stopped early at t = ", sol[nrow(sol), 1], " (istate ",
              attr(sol, "istate")[1], "); returning what was computed.", call. = FALSE)
      break
    }
    n_segments <- n_segments + 1L
    troot <- attr(sol, "troot")
    nr <- nrow(sol)
    ## save rows at user save times (rows 2..; exclude the root row)
    for (i in seq_len(nr)[-1]) {
      ti <- unname(sol[i, 1])
      if (!is.null(troot) && i == nr) break
      if (any(abs(times - ti) < 1e-12 * max(1, abs(ti))) && ti > t) {
        s <- unpack_state(sol[i, -1], d)
        saves[[length(saves) + 1L]] <- state_rows(ti, s$X, s$N, ids)
      }
    }
    s <- unpack_state(sol[nr, -1], d); X <- s$X; N <- s$N
    if (!is.null(troot)) {
      ## extinction at the threshold, found by root finding
      t <- unname(troot)
      dead <- which(N <= thr * (1 + 1e-6))
      if (length(dead) == 0) dead <- which.min(N)
      log[[length(log) + 1L]] <- data.frame(time = t, event = "extinction", id = ids[dead],
                                            parent = NA_integer_)
      X <- X[-dead, , drop = FALSE]; N <- N[-dead]; ids <- ids[-dead]; m <- length(ids)
      if (verbose) message(sprintf("t = %.4g: extinction; %d species", t, m))
      if (m > 0) {
        tape <- rtmb_rhs_tape(model, m, d, pack_state(X, N))
        t_next <- t + wait(m)
      }
      next
    }
    t <- target
    if (t < t_next || t >= tmax) next
    if (next_spec) {
      if (checks) cull(events$birth_extinction_N)
      if (m > 0) {
        p <- min(m, max(1L, ceiling(streams$U[k_s] * m)))
        child <- X[p, ] + jump * streams$Z[k_s, ]
        k_s <- k_s + 1L
        X <- rbind(X, child); N <- c(N, events$daughter_N)
        ids <- c(ids, next_id); m <- m + 1L
        log[[length(log) + 1L]] <- data.frame(time = t, event = "speciation", id = next_id,
                                              parent = ids[p])
        if (verbose) message(sprintf("t = %.4g: speciation %d -> %d; %d species", t, ids[p], next_id, m))
        next_id <- next_id + 1L
        if (m > events$max_species) {
          stopped <- "max_species"
          break
        }
      }
    } else {
      cull(thr)
    }
    if (m > 0) {
      tape <- rtmb_rhs_tape(model, m, d, pack_state(X, N))
      t_next <- t + wait(m)
    }
  }
  if (hit_max_events) warning("Reached `max_events`; no further events after that point.", call. = FALSE)
  if (m == 0) message("All species went extinct by t = ", signif(t, 4), ".")
  ev <- if (length(log)) do.call(rbind, log) else empty_event_log()
  rownames(ev) <- NULL
  st <- do.call(rbind, saves); rownames(st) <- NULL
  list(states = st, events = ev, final = eed_state_unchecked(X, N, ids), t_end = t,
       initial = state, method = method, segments = n_segments,
       stopped = stopped)
}

## Like eed_state() but allows an empty community.
eed_state_unchecked <- function(X, N, ids) {
  structure(list(X = X, N = N, ids = ids), class = "eed_state")
}
