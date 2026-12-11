
<!-- README.md is generated from README.Rmd. Please edit that file -->

# ecoevodynamo

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

`ecoevodynamo` simulates eco-evolutionary dynamics when you only have
equations for the ecology. You write the ecological dynamics, each
species’ per-capita growth rate as a function of the community’s traits
`X` and abundances `N`. The package gets the selection gradient by
automatic differentiation: the derivative of an individual’s per-capita
growth rate with respect to its own traits, in the community as it is at
that moment. It integrates ecological and evolutionary change together,
rather than separating them onto different timescales and assuming an
ecological equilibrium as adaptive dynamics does. Speciation and
extinction can be added, so a community radiates from a common ancestor
and leaves a phylogeny.

Two backends share one interface and are tested against each other:

| backend | needs | strengths |
|----|----|----|
| `"rtmb"` | R only (RTMB, deSolve) | nothing outside R to install |
| `"julia"` | Julia, via JuliaConnectoR | faster; stiff and stochastic (SDE) solvers |

`backend = "auto"` uses Julia when it is set up and RTMB otherwise.

## Installation

``` r
# install.packages("remotes")
remotes::install_github("rdinnager/ecoevodynamo")
```

For the Julia backend, install [Julia](https://julialang.org/downloads/)
and then run `ecoevodynamo::eed_julia_setup()` once.

## Example

A predator and its prey coevolving along one trait: the predator gains
by matching the prey, and the prey by moving away, at a cost. With these
parameters the two cycle back and forth across the trait axis
indefinitely. The curves are the per-capita growth rate a rare prey or
predator variant would have at each trait value, against the community
at that moment.

``` r
library(ecoevodynamo)

sim <- eed_simulate(
  eed_model_red_queen(),
  eed_state(X = rbind(c(0.2, 0),    # one prey (guild 0)
                      c(0.0, 1)),   # one predator (guild 1)
            N = c(0.8, 0.05)),
  times = seq(0, 1000, by = 4)
)
guild <- function(s) ifelse(s$x2 == 1, "predator", "prey")
eed_plot_traits(sim, colour_by = guild)
eed_animate(sim, "red-queen.gif", surface = "fitness", colour_by = guild,
            fixed = data.frame(x2 = c(0, 1), label = c("prey mutant", "predator mutant")),
            every = 2)
```

![](man/figures/README-red-queen.gif)

A radiation from one ancestor across a rugged carrying-capacity
landscape (grey), with speciation and extinction:

![](man/figures/README-landscape.gif)

## Writing your own model

You write the ecological dynamics: each species’ per-capita growth rate,
$\dot N_i / N_i$, given the traits `X` and abundances `N`. Here is the
MacArthur–Levins model of competition for a resource continuum, which is
also built in as `eed_model_macarthur()`:

``` r
mod <- eed_model(function(X, N, par) {
  K <- exp(-X[, 1]^2 / (2 * par$sigma_K^2))          # carrying capacity
  comp <- 0
  for (s in seq_len(nrow(X))) {                       # Gaussian competition
    comp <- comp + exp(-(X[, 1] - X[s, 1])^2 / (2 * par$sigma_C^2)) * N[s]
  }
  par$r * (1 - comp / K)
}, par = list(sigma_K = 1, sigma_C = 0.4, r = 1), evo_rate = 0.05)

sim <- eed_simulate(
  mod,
  eed_state(X = matrix(-1.5, 1, 1), N = 0.3),
  times = seq(0, 2000, by = 10),
  events = eed_events(speciation_rate = 0.01, scope = "clade", jump_sd = 0.05),
  seed = 2
)
eed_plot_traits(sim)                          # traits through time
eed_plot_community(sim, surface = "fitness")  # the community on its fitness curve
tree <- eed_tree(sim, drop_extinct = TRUE)    # the phylogeny (needs ape)
```

The package derives an individual’s fitness from these dynamics as the
growth rate of a variant with abundance 0, so it does not change its
environment. Models that need a species’ interaction with itself handled
specially can instead give that fitness directly, as
`function(y, X, N, par)` with `y` the individual’s traits. By default
traits evolve at a rate proportional to abundance (mutation-limited, as
in adaptive dynamics); `evolution = "standing_variation"` removes that
factor, as in quantitative-genetic models. See `?eed_model`.

The growth function is written in a small subset of R (arithmetic,
`exp`, `log`, `sum`, `for` loops over `seq_len()`, indexing and
`par$name`) so that both backends can run it; see `?eed_model`.
`eed_translate_julia(mod)` shows the Julia code the Julia backend
generates.

`vignette("ecoevodynamo")` works through evolutionary branching, the Red
Queen model and the landscape radiation, with plots and animations of
each.
