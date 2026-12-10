#' Speciation and extinction rules
#'
#' Declares the macroevolutionary events applied between stretches of
#' eco-evolutionary dynamics. Every backend applies the same rules to the same
#' random draws, so a simulation with a given seed gives the same event
#' sequence whichever backend runs it (up to the solvers' tolerances).
#'
#' * **Speciation** happens at rate `speciation_rate` per lineage
#'   (`scope = "lineage"`, a Yule process) or for the clade as a whole
#'   (`scope = "clade"`, as in the 2019 `nichefillr` simulations). The parent is
#'   chosen uniformly among living species; the daughter starts at the parent's
#'   traits plus normal noise with standard deviation `jump_sd`, at abundance
#'   `daughter_N`. The parent is unchanged.
#' * **Extinction**, with `extinction = "threshold"` (the default), removes a
#'   species at the moment its abundance falls to `extinction_N` (found by the
#'   solver's root finding). With `extinction = "checks"`, as in the 2019
#'   `nichefillr` simulations, extinction is checked only at discrete events:
#'   check events occur at rate `check_rate` (for the clade) and remove every
#'   species below `extinction_N`; and each speciation event first removes every
#'   species below `birth_extinction_N`.
#'
#' * **Floor** (Julia backend only): with `floor_N > 0`, any species whose
#'   abundance falls below `floor_N` is removed at once, tested after every
#'   solver step, whichever extinction rule is in force. With demographic noise
#'   on a scale of `Omega` individuals per unit abundance, `floor_N = 1/Omega`
#'   removes a species when it falls below one individual, and keeps the
#'   noise, which grows as `sqrt(N)`, away from `N = 0`.
#'
#' Waiting times are redrawn after every event (the process is memoryless, so
#' this is exact for constant rates). When check events are on, speciation and
#' checks compete: the waiting time uses their total rate and the event type is
#' drawn in proportion to the two rates.
#'
#' @param speciation_rate Speciation rate (0 for none).
#' @param scope `"lineage"` or `"clade"`; see Details.
#' @param jump_sd Standard deviation of the daughter's trait offset; a scalar or
#'   one value per trait.
#' @param daughter_N Initial abundance of a new species.
#' @param extinction_N Abundance threshold for extinction (0 for none).
#' @param extinction `"threshold"` or `"checks"`; see Details.
#' @param check_rate Rate of extinction checks (`extinction = "checks"`).
#' @param birth_extinction_N Threshold applied at speciation events
#'   (`extinction = "checks"`).
#' @param floor_N Abundance below which a species is removed at once (0 for
#'   none; Julia backend only). See Details.
#' @param max_events Upper limit on the number of events in one simulation.
#' @param max_species Upper limit on simultaneous species. A safety limit: if
#'   richness passes it, the simulation stops early with a warning and returns
#'   what it has. Without it, a model in which nothing limits diversity grows
#'   richness exponentially until the computer runs out of memory (the RTMB
#'   backend's memory grows with the square of richness). Raise it only if you
#'   expect a community that large.
#' @return An object of class `eed_events`.
#' @export
eed_events <- function(speciation_rate = 0, scope = c("lineage", "clade"), jump_sd = 0.1,
                       daughter_N = 0.005, extinction_N = 1e-3,
                       extinction = c("threshold", "checks"), check_rate = 0.005,
                       birth_extinction_N = 1e-4,
                       max_events = 10000L, max_species = 200L, floor_N = 0) {
  scope <- match.arg(scope)
  extinction <- match.arg(extinction)
  stopifnot(check_rate >= 0, birth_extinction_N >= 0, floor_N >= 0)
  if (floor_N >= daughter_N) {
    stop("`floor_N` must be below `daughter_N`, or new species die at birth.", call. = FALSE)
  }
  stopifnot(speciation_rate >= 0, all(jump_sd >= 0), daughter_N > 0, extinction_N >= 0,
            max_events >= 1, max_species >= 1)
  if (extinction_N >= daughter_N) {
    stop("`extinction_N` must be below `daughter_N`, or new species die at birth.", call. = FALSE)
  }
  structure(list(speciation_rate = speciation_rate, scope = scope, jump_sd = jump_sd,
                 daughter_N = daughter_N, extinction_N = extinction_N,
                 extinction = extinction, check_rate = check_rate,
                 birth_extinction_N = birth_extinction_N,
                 max_events = as.integer(max_events), max_species = as.integer(max_species),
                 floor_N = floor_N),
            class = "eed_events")
}

#' @export
print.eed_events <- function(x, ...) {
  cat("<eed_events>\n")
  cat("  speciation:", x$speciation_rate, "per", x$scope, "; jump sd", format(x$jump_sd),
      "; daughter N", x$daughter_N, "\n")
  if (x$extinction == "threshold") {
    cat("  extinction when N reaches", x$extinction_N, "\n")
  } else {
    cat("  extinction checks at rate", x$check_rate, "(N <", x$extinction_N, ") and at speciation (N <",
        x$birth_extinction_N, ")\n")
  }
  invisible(x)
}

## All randomness for events is drawn here, in R, and handed to every backend:
## E = unit exponentials (one per waiting time), V = uniforms (event type, one
## per waiting time), U = uniforms (parent choice), Z = standard normals
## (daughter offsets, one row per speciation).
draw_streams <- function(events, d) {
  n <- events$max_events
  list(E = stats::rexp(n), U = stats::runif(n), Z = matrix(stats::rnorm(n * d), n, d),
       V = stats::runif(n))
}

## Rates of the two event types with m living species.
event_rates <- function(events, m) {
  c(speciation = spec_rate_total(events, m),
    check = if (events$extinction == "checks") events$check_rate else 0)
}

## Total speciation rate with m living species.
spec_rate_total <- function(events, m) {
  if (events$scope == "lineage") events$speciation_rate * m else events$speciation_rate
}

## Warning when a run is stopped at max_species: richness grew without bound.
runaway_message <- function(events, t, ev) {
  n_spec <- sum(ev$event == "speciation"); n_ext <- sum(ev$event == "extinction")
  paste0(
    "Species richness passed `max_species` (", events$max_species, ") at t = ", signif(t, 4),
    ", so the simulation was stopped early to protect memory; results up to that point are returned. ",
    "There were ", n_spec, " speciations and ", n_ext, " extinctions. ",
    "Richness that keeps growing usually means nothing in the model limits diversity. Consider: ",
    "a carrying capacity in the growth function (for example K(y) that falls away from an optimum), ",
    "competition strong enough to drive species extinct, ",
    "a higher `extinction_N` or a lower `daughter_N` in eed_events(), ",
    "or `scope = \"clade\"` so the total speciation rate does not grow with richness. ",
    "If a community this large is intended, raise `max_species`.")
}

## Event log constructor (shared format across backends).
empty_event_log <- function() {
  data.frame(time = numeric(0), event = character(0), id = integer(0), parent = integer(0))
}
