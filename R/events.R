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
#' * **Extinction** removes a species at the moment its abundance falls to
#'   `extinction_N` (found by the solver's root finding).
#'
#' Waiting times are redrawn after every event (the process is memoryless, so
#' this is exact for constant rates).
#'
#' @param speciation_rate Speciation rate (0 for none).
#' @param scope `"lineage"` or `"clade"`; see Details.
#' @param jump_sd Standard deviation of the daughter's trait offset; a scalar or
#'   one value per trait.
#' @param daughter_N Initial abundance of a new species.
#' @param extinction_N Abundance threshold for extinction (0 for none).
#' @param max_events Upper limit on the number of events in one simulation.
#' @param max_species Upper limit on simultaneous species; the simulation stops
#'   with a warning if it is reached.
#' @return An object of class `eed_events`.
#' @export
eed_events <- function(speciation_rate = 0, scope = c("lineage", "clade"), jump_sd = 0.1,
                       daughter_N = 0.005, extinction_N = 1e-3,
                       max_events = 10000L, max_species = 1000L) {
  scope <- match.arg(scope)
  stopifnot(speciation_rate >= 0, all(jump_sd >= 0), daughter_N > 0, extinction_N >= 0,
            max_events >= 1, max_species >= 1)
  if (extinction_N >= daughter_N) {
    stop("`extinction_N` must be below `daughter_N`, or new species die at birth.", call. = FALSE)
  }
  structure(list(speciation_rate = speciation_rate, scope = scope, jump_sd = jump_sd,
                 daughter_N = daughter_N, extinction_N = extinction_N,
                 max_events = as.integer(max_events), max_species = as.integer(max_species)),
            class = "eed_events")
}

#' @export
print.eed_events <- function(x, ...) {
  cat("<eed_events>\n")
  cat("  speciation:", x$speciation_rate, "per", x$scope, "; jump sd", format(x$jump_sd),
      "; daughter N", x$daughter_N, "\n")
  cat("  extinction below N =", x$extinction_N, "\n")
  invisible(x)
}

## All randomness for events is drawn here, in R, and handed to every backend:
## E = unit exponentials (one per waiting time), U = uniforms (parent choice),
## Z = standard normals (daughter offsets, one row per speciation).
draw_streams <- function(events, d) {
  n <- events$max_events
  list(E = stats::rexp(n), U = stats::runif(n), Z = matrix(stats::rnorm(n * d), n, d))
}

## Total speciation rate with m living species.
spec_rate_total <- function(events, m) {
  if (events$scope == "lineage") events$speciation_rate * m else events$speciation_rate
}

## Event log constructor (shared format across backends).
empty_event_log <- function() {
  data.frame(time = numeric(0), event = character(0), id = integer(0), parent = integer(0))
}
