## Julia backend: the growth function is translated to Julia (see
## eed_translate_julia()), and the simulation runs in Julia's
## DifferentialEquations via JuliaConnectoR, with ForwardDiff for the selection
## gradient and solver callbacks for speciation and extinction.

.jl <- new.env(parent = emptyenv())

julia_packages <- c("OrdinaryDiffEq", "OrdinaryDiffEqTsit5", "OrdinaryDiffEqRosenbrock",
                    "OrdinaryDiffEqSDIRK", "StochasticDiffEq", "DiffEqCallbacks", "ForwardDiff")

#' Julia backend setup
#'
#' `eed_julia_setup()` creates a Julia project holding the packages the Julia
#' backend needs (it installs them, which takes a few minutes the first time).
#' `eed_julia_available()` reports whether the backend is ready to use. Julia
#' itself must be installed and findable by JuliaConnectoR.
#'
#' The project lives in `tools::R_user_dir("ecoevodynamo", "data")`, or in the
#' folder set by `options(ecoevodynamo.julia_project = )` or the environment
#' variable `ECOEVODYNAMO_JULIA_PROJECT`.
#'
#' @return `eed_julia_setup()`: the project path, invisibly.
#'   `eed_julia_available()`: `TRUE` or `FALSE`.
#' @export
eed_julia_setup <- function() {
  if (!requireNamespace("JuliaConnectoR", quietly = TRUE)) {
    stop("The Julia backend needs the JuliaConnectoR package.", call. = FALSE)
  }
  if (!JuliaConnectoR::juliaSetupOk()) stop("JuliaConnectoR cannot find a working Julia.", call. = FALSE)
  path <- julia_project_dir()
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  JuliaConnectoR::juliaEval(sprintf('import Pkg; Pkg.activate("%s"); Pkg.add([%s]); Pkg.instantiate()',
                                    jl_path(path), paste0('"', julia_packages, '"', collapse = ", ")))
  .jl$ready <- FALSE
  invisible(path)
}

#' @rdname eed_julia_setup
#' @export
eed_julia_available <- function() {
  if (!requireNamespace("JuliaConnectoR", quietly = TRUE)) return(FALSE)
  if (!file.exists(file.path(julia_project_dir(), "Manifest.toml"))) return(FALSE)
  isTRUE(tryCatch(JuliaConnectoR::juliaSetupOk(), error = function(e) FALSE))
}

julia_project_dir <- function() {
  env <- Sys.getenv("ECOEVODYNAMO_JULIA_PROJECT")
  getOption("ecoevodynamo.julia_project",
            if (nzchar(env)) env else file.path(tools::R_user_dir("ecoevodynamo", "data"), "julia"))
}

jl_path <- function(p) gsub("\\\\", "/", normalizePath(p, mustWork = FALSE))

julia_init <- function() {
  if (isTRUE(.jl$ready)) return(invisible(TRUE))
  if (!eed_julia_available()) {
    stop("The Julia backend is not set up; run eed_julia_setup() first.", call. = FALSE)
  }
  src <- system.file("julia", "eed.jl", package = "ecoevodynamo")
  JuliaConnectoR::juliaEval(sprintf('import Pkg; Pkg.activate("%s"; io = devnull)', jl_path(julia_project_dir())))
  JuliaConnectoR::juliaEval(sprintf('include("%s"); nothing', jl_path(src)))
  .jl$ready <- TRUE
  .jl$keys <- character(0)
  .jl$names <- list()
  .jl$n <- 0L
  invisible(TRUE)
}

## Julia literal for a parameter value (always Float64).
jl_literal <- function(v) {
  num <- function(x) sprintf("%.17g", as.numeric(x))
  if (is.matrix(v)) {
    return(sprintf("reshape(Float64[%s], %d, %d)", paste(num(v), collapse = ", "), nrow(v), ncol(v)))
  }
  if (length(v) == 1) return(sprintf("Float64(%s)", num(v)))
  sprintf("Float64[%s]", paste(num(v), collapse = ", "))
}

## Define the model's growth function and parameters in Julia (once per
## distinct model); returns the Julia names.
julia_define <- function(model) {
  julia_init()
  key <- paste(c(deparse(model$growth), deparse(model$par, control = "digits17")), collapse = "\n")
  hit <- match(key, .jl$keys)
  if (!is.na(hit)) return(.jl$names[[hit]])
  .jl$n <- .jl$n + 1L
  gname <- sprintf("eed_growth_%d", .jl$n)
  pname <- sprintf("eed_par_%d", .jl$n)
  par_src <- if (length(model$par)) {
    paste0("(", paste(sprintf("%s = %s", vapply(names(model$par), jl_name, ""),
                              vapply(model$par, jl_literal, "")), collapse = ", "), ",)")
  } else "NamedTuple()"
  src <- paste0("const ", pname, " = ", par_src, "\n", eed_translate_julia(model, gname), "\nnothing")
  JuliaConnectoR::juliaEval(src)
  out <- c(growth = gname, par = pname)
  .jl$keys <- c(.jl$keys, key)
  .jl$names <- c(.jl$names, list(out))
  out
}

julia_rhs <- function(model, X, N) {
  nm <- julia_define(model)
  d <- ncol(X)
  r <- JuliaConnectoR::juliaCall("EED.rhs_named", nm[["growth"]], nm[["par"]],
                                 as.numeric(rep_len(model$evo_rate, d)), X, as.numeric(N))
  list(dX = matrix(as.numeric(r$dX), nrow(X), d), dN = as.numeric(r$dN))
}

#' Stochastic dynamics
#'
#' Adds noise to the eco-evolutionary equations (Julia backend only): Brownian
#' drift of each trait with standard deviation `trait_sd` per unit time, and
#' noise on each abundance, `(demographic_sd * sqrt(N) + environmental_sd * N) dW`
#' (one Wiener process per abundance). The 2019 `nichefillr` runs used
#' `trait_sd = 2 * V` and `environmental_sd = 0.1`.
#'
#' @param trait_sd Trait noise; scalar or one value per trait.
#' @param demographic_sd Demographic noise, scaling with `sqrt(N)`.
#' @param environmental_sd Environmental noise, proportional to `N`.
#' @return An object of class `eed_noise`.
#' @export
eed_noise <- function(trait_sd = 0, demographic_sd = 0, environmental_sd = 0) {
  stopifnot(all(trait_sd >= 0), demographic_sd >= 0, environmental_sd >= 0)
  structure(list(trait_sd = trait_sd, demographic_sd = demographic_sd,
                 environmental_sd = environmental_sd), class = "eed_noise")
}

run_julia <- function(model, state, times, events, streams, noise, method, rtol, atol, verbose) {
  nm <- julia_define(model)
  d <- ncol(state$X)
  stochastic <- !is.null(noise)
  if (is.null(method)) method <- if (stochastic) "SOSRI" else "Tsit5"
  ok <- if (stochastic) c("SOSRI", "SKenCarp", "LambaEM") else c("Tsit5", "Rodas5P", "KenCarp4")
  if (!method %in% ok) {
    stop("Julia method must be one of ", paste(ok, collapse = ", "),
         if (stochastic) " with noise" else " without noise", ".", call. = FALSE)
  }
  if (!stochastic) noise <- eed_noise()
  if (!length(noise$trait_sd) %in% c(1, d)) stop("`trait_sd` must have length 1 or ", d, ".", call. = FALSE)
  seed <- sample.int(.Machine$integer.max, 1)
  r <- JuliaConnectoR::juliaCall(
    "EED.run_named", nm[["growth"]], nm[["par"]], as.numeric(rep_len(model$evo_rate, d)),
    state$X, as.numeric(state$N), as.numeric(state$ids), as.numeric(times),
    streams$E, streams$U, streams$Z, as.numeric(events$speciation_rate), events$scope == "lineage",
    as.numeric(rep_len(events$jump_sd, d)), as.numeric(events$daughter_N),
    as.numeric(events$extinction_N), as.numeric(events$max_species), method, rtol, atol,
    stochastic, as.numeric(rep_len(noise$trait_sd, d)), as.numeric(noise$demographic_sd), seed,
    streams$V, events$extinction == "checks", as.numeric(events$check_rate),
    as.numeric(events$birth_extinction_N), as.numeric(noise$environmental_sd))
  if (!r$retcode %in% c("Success", "Terminated")) {
    warning("Julia solver returned ", r$retcode, "; returning what was computed.", call. = FALSE)
  }
  if (isTRUE(r$hit_max_events)) warning("Reached `max_events`; no further speciation after that point.", call. = FALSE)
  n <- length(r$state_time)
  SX <- matrix(as.numeric(r$state_X), n, d)
  states <- state_rows(as.numeric(r$state_time), SX, as.numeric(r$state_N), as.integer(r$state_id))
  ev <- if (length(r$log_time)) {
    par_id <- as.integer(r$log_parent)
    data.frame(time = as.numeric(r$log_time), event = as.character(unlist(r$log_event)),
               id = as.integer(r$log_id), parent = ifelse(par_id < 0, NA_integer_, par_id))
  } else empty_event_log()
  fids <- as.integer(r$final_ids)
  final <- eed_state_unchecked(matrix(as.numeric(r$final_X), length(fids), d),
                               as.numeric(r$final_N), fids)
  if (length(fids) == 0) message("All species went extinct by t = ", signif(r$t_end, 4), ".")
  list(states = states, events = ev, final = final, t_end = as.numeric(r$t_end), initial = state,
       method = method, segments = NA_integer_,
       stopped = if (isTRUE(r$hit_max_species)) "max_species" else NA_character_)
}
