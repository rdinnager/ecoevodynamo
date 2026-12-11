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
#'   with noise `"SOSRI"` (default), `"SKenCarp"`, `"LambaEM"`,
#'   `"FellerSplit"` or `"Establish"`. See "Choosing a method with demographic
#'   noise" below.
#' @param rtol,atol Solver tolerances. Defaults are `1e-6` and `1e-8` for
#'   deterministic runs and `1e-2` for both with `noise` (tight tolerances make
#'   adaptive SDE solvers take tiny steps). Not used by `"FellerSplit"`.
#' @param dt Fixed step for `method = "FellerSplit"` (default 0.1).
#' @param seed Optional seed. All event randomness is drawn in R before the run,
#'   so a seed fixes the event sequence for every backend. Setting it changes
#'   the global random number stream.
#' @param verbose Print progress.
#'
#' @section Choosing a method with demographic noise:
#' Demographic noise has standard deviation proportional to \eqn{\sqrt{N}}, which
#' has an infinite slope at \eqn{N = 0}. General-purpose SDE solvers handle this
#' badly exactly where it matters, at small populations: a step approximates the
#' change as Gaussian, which can throw a population of a few individuals below
#' zero or past the extinction threshold. Adaptive solvers either fail
#' (`"SOSRI"` stops with a step-size error) or must take very small steps
#' (`"LambaEM"` needs tight tolerances, and then it is slow). The methods differ
#' in how they treat this:
#'
#' * `"SOSRI"`, `"SKenCarp"`, `"LambaEM"`: Gaussian demographic noise in an
#'   adaptive SDE solver. Fine without demographic noise, or when every
#'   population stays large (hundreds of individuals or more); not recommended
#'   when new species start small.
#' * `"FellerSplit"`: fixed steps of length `dt` for the deterministic dynamics
#'   and trait drift (Euler–Maruyama), each followed by an exact draw of the
#'   demographic change over the step: the transition of
#'   \eqn{dN = \sigma \sqrt{N} dW} (a Poisson–Gamma mixture), with
#'   \eqn{\sigma^2} = `demographic_sd`^2 times turnover. It keeps abundances
#'   non-negative and reaches zero exactly, so extinction by drift is
#'   represented at any step size. The error is in the splitting (first order
#'   in `dt`) and in the deterministic step. The general choice when small
#'   populations and drift matter.
#' * `"Establish"`: no demographic noise during the dynamics; instead each new
#'   species survives its first generations with the probability that a
#'   linear birth–death process started from `daughter_N / demographic_sd^2`
#'   individuals escapes extinction, \eqn{1 - (D/B)^{n_0}}, with births
#'   \eqn{B} and deaths \eqn{D} at its traits in the community at that moment.
#'   The fastest. It treats drift only at the moment of origin, so a species
#'   that later spends a long time at low abundance is not exposed to it; use it
#'   when establishment is the step where drift matters.
#'
#' @section Checking that the integrator is not driving the results:
#' Integrator error can change a result systematically (for example, too many
#' extinctions), and this does not average away over replicates. Before
#' interpreting a sweep:
#'
#' 1. **Step-size convergence.** Repeat a few runs at `dt` (or tolerance)
#'    halved twice, with several seeds each. The summaries you will analyse
#'    (richness, extinction counts, event rates) should not drift with step
#'    size beyond their seed-to-seed spread.
#' 2. **Method agreement.** Without demographic noise, the method you use
#'    should match a deterministic solver at tight tolerance (`"Tsit5"`,
#'    `rtol = 1e-8`) on the same seed.
#' 3. **A known answer.** For a single species with no speciation, the
#'    probability that a population of a few individuals is lost should match
#'    the birth–death result \eqn{(D/B)^{n_0}}; the extinction rate of a
#'    resident at equilibrium should fall roughly exponentially with
#'    `1 / demographic_sd^2`.
#' 4. **Compare methods.** `"FellerSplit"` and `"Establish"` make different
#'    approximations; where they agree, the result is unlikely to be an
#'    artefact of either.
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
                         verbose = FALSE, dt = 0.1) {
  stopifnot(is.numeric(dt), length(dt) == 1, dt > 0)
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
    rtmb = if (isTRUE(events$hazard)) {
      run_rtmb_hazard(model, state, times, events, streams, method %||% "lsoda", rtol, atol, verbose)
    } else {
      run_rtmb(model, state, times, events, streams, method %||% "lsoda", rtol, atol, verbose)
    },
    julia = run_julia(model, state, times, events, streams, noise, method, rtol, atol, verbose, dt))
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
