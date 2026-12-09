<!-- README.md is generated from README.Rmd. Please edit that file -->

# ecoevodynamo

<!-- badges: start -->
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

`ecoevodynamo` simulates eco-evolutionary dynamics when you only have equations
for the ecology. You write the per-capita growth rate of a rare mutant with
traits `y` in a resident community (traits `X`, abundances `N`); the package
gets the selection gradient by automatic differentiation and integrates
ecological and evolutionary change together, rather than separating them onto
different timescales as adaptive dynamics does. Speciation and extinction can be
added, so a community radiates from a common ancestor and leaves a phylogeny.

Two backends share one interface and are tested against each other:

| backend | needs | strengths |
|---|---|---|
| `"rtmb"` | R only (RTMB, deSolve) | nothing outside R to install |
| `"julia"` | Julia, via JuliaConnectoR | faster; stiff and stochastic (SDE) solvers |

`backend = "auto"` uses Julia when it is set up and RTMB otherwise.

## Installation

``` r
# install.packages("remotes")
remotes::install_github("rdinnager/ecoevodynamo")
```

For the Julia backend, install [Julia](https://julialang.org/downloads/) and then
run `ecoevodynamo::eed_julia_setup()` once.

## Example

``` r
library(ecoevodynamo)

mod <- eed_model(function(y, X, N, par) {
  K <- exp(-(y[, 1]^2) / par$width)            # carrying capacity
  comp <- 0
  for (s in seq_len(nrow(X))) {                 # Gaussian competition
    comp <- comp + exp(-(y[, 1] - X[s, 1])^2 / par$gamma) * N[s]
  }
  1 - comp / K
}, par = list(width = 4, gamma = 0.5), evo_rate = 0.01)

sim <- eed_simulate(
  mod,
  eed_state(X = matrix(0, 1, 1), N = 0.1),
  times = seq(0, 1000, by = 10),
  events = eed_events(speciation_rate = 0.05, scope = "clade", jump_sd = 0.05,
                      extinction_N = 1e-3),
  backend = "rtmb", seed = 1
)
sim
eed_richness(sim)
tree <- eed_tree(sim, drop_extinct = TRUE)   # needs ape
```

The growth function is written in a small subset of R (arithmetic, `exp`,
`log`, `sum`, `for` loops over `seq_len()`, indexing and `par$name`) so that
both backends can run it; see `?eed_model`. `eed_translate_julia(mod)` shows the
Julia code the Julia backend generates.
