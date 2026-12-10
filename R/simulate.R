#' Simulate eco-evolutionary dynamics with speciation and extinction
#'
#' Integrates the ecological and evolutionary equations of `model` together,
#' applying the speciation and extinction rules in `events` between solver
#' segments.
#'
#' @param model An [eed_model()].
#' @param state Initial community, an [eed_state()].
#' @param times Times at which to save the community; the simulation runs from
#'   `times[1]` to the last element.
#' @param events Speciation and extinction rules, an [eed_events()].
#' @param backend `"rtmb"` (R only: RTMB automatic differentiation with
#'   deSolve), `"julia"` (Julia DifferentialEquations via JuliaConnectoR;
#'   faster, and needed for SDEs), or `"auto"`, which uses Julia when
#'   [eed_julia_available()] is `TRUE` and RTMB otherwise.
#' @param noise Optional [eed_noise()] for stochastic dynamics (Julia backend
#'   only).
#' @param method Solver name. RTMB backend: a deSolve method (default
#'   `"lsoda"`). Julia backend: `"Tsit5"` (default), `"Rodas5P"`, `"KenCarp4"`;
#'   with noise `"SOSRI"` (default), `"SKenCarp"`, `"LambaEM"`.
#' @param rtol,atol Solver tolerances. Defaults are `1e-6` and `1e-8` for
#'   deterministic runs and `1e-2` for both with `noise` (tight tolerances make
#'   adaptive SDE solvers take tiny steps).
#' @param seed Optional seed. All event randomness is drawn in R before the run,
#'   so a seed fixes the event sequence for every backend. Setting it changes
#'   the global random number stream.
#' @param verbose Print progress.
#'
#' @return An object of class `eed_sim`: `states` (a long data frame of saved
#'   states: time, id, N and one column per trait), `events` (the event log),
#'   `final` (the community at the end, an [eed_state()]), `stopped`
#'   (`"max_species"` if the run was cut short because richness passed
#'   `max_species`, otherwise `NA`), and run details.
#' @export
eed_simulate <- function(model, state, times, events = eed_events(),
                         backend = c("auto", "rtmb", "julia"), noise = NULL,
                         method = NULL, rtol = NULL, atol = NULL, seed = NULL,
                         verbose = FALSE) {
  stopifnot(inherits(model, "eed_model"), inherits(state, "eed_state"),
            inherits(events, "eed_events"))
  backend <- match.arg(backend)
  if (backend == "auto") backend <- if (eed_julia_available()) "julia" else "rtmb"
  times <- sort(unique(as.numeric(times)))
  if (length(times) < 2) stop("`times` needs at least a start and an end.", call. = FALSE)
  if (!is.null(noise) && backend != "julia") {
    stop("Stochastic dynamics (`noise`) need the Julia backend.", call. = FALSE)
  }
  if (isTRUE(events$floor_N > 0) && backend != "julia") {
    stop("An abundance floor (`floor_N`) needs the Julia backend.", call. = FALSE)
  }
  check_model(model, state)
  if (is.null(rtol)) rtol <- if (is.null(noise)) 1e-6 else 1e-2
  if (is.null(atol)) atol <- if (is.null(noise)) 1e-8 else 1e-2
  d <- ncol(state$X)
  if (!length(events$jump_sd) %in% c(1, d)) stop("`jump_sd` must have length 1 or ", d, ".", call. = FALSE)
  if (!is.null(seed)) set.seed(seed)
  streams <- draw_streams(events, d)
  t0 <- proc.time()[["elapsed"]]
  run <- switch(backend,
    rtmb = run_rtmb(model, state, times, events, streams, method %||% "lsoda", rtol, atol, verbose),
    julia = run_julia(model, state, times, events, streams, noise, method, rtol, atol, verbose))
  if (identical(run$stopped, "max_species")) {
    warning(runaway_message(events, run$t_end, run$events), call. = FALSE)
  }
  structure(c(run, list(backend = backend, method = run$method, model = model,
                        event_rules = events, times = times,
                        elapsed = proc.time()[["elapsed"]] - t0)),
            class = "eed_sim")
}

#' @export
print.eed_sim <- function(x, ...) {
  ev <- x$events
  cat("<eed_sim> backend:", x$backend, "(", x$method, ")", "\n")
  cat("  time", x$times[1], "to", utils::tail(x$times, 1), "; ", length(unique(x$states$time)),
      "saved times;", round(x$elapsed, 2), "s\n")
  cat("  species at end:", length(x$final$ids), "; speciations:", sum(ev$event == "speciation"),
      "; extinctions:", sum(ev$event == "extinction"), "\n")
  invisible(x)
}

#' Species richness through time
#'
#' @param sim An `eed_sim`.
#' @return Data frame with `time` and `richness` at each saved time.
#' @export
eed_richness <- function(sim) {
  tab <- table(sim$states$time)
  data.frame(time = as.numeric(names(tab)), richness = as.integer(tab))
}

`%||%` <- function(a, b) if (is.null(a)) b else a

## Long data frame of one saved community.
state_rows <- function(t, X, N, ids) {
  if (length(ids) == 0) return(NULL)
  df <- data.frame(time = unname(t), id = ids, N = unname(N))
  tr <- as.data.frame(X); names(tr) <- paste0("x", seq_len(ncol(X)))
  cbind(df, tr)
}
