# ecoevodynamo 0.1.0.9000

## Models and simulation

* Two backends behind one interface: `"rtmb"` (R only: RTMB automatic
  differentiation with deSolve) and `"julia"` (DifferentialEquations.jl via
  JuliaConnectoR), tested against each other and against a finite-difference
  reference.
* Speciation and extinction events (`eed_events()`), with a shared random event
  stream so a seed gives the same event sequence on either backend, and
  phylogenies from the event log (`eed_tree()`).
* State-dependent speciation and extinction rates: `speciation_rate` and
  `extinction_rate` in `eed_events()` may be functions of the traits,
  abundances, selection gradients and fitness curvatures of the current
  community, on both backends. Events are timed by integrating the total rate
  along the solution. `eed_rate_branching()` makes speciation happen at
  evolutionary branching points, and `placement = "split"` divides a species
  along the direction of disruptive selection.
* Stochastic dynamics on the Julia backend (`eed_noise()`): trait drift scaled
  by abundance, environmental noise, and demographic noise scaled by turnover.
  Demographic noise can be integrated with `method = "FellerSplit"` (an exact
  draw of the demographic change each step) or `method = "Establish"` (drift
  applied only when a species originates). `?eed_simulate` explains how to
  choose a method and how to check that integrator error is not driving a
  result.
* Built-in models: `eed_model_macarthur()` (competition for a resource
  continuum), `eed_model_red_queen()` (predator-prey coevolution with trait
  matching), `eed_model_landscape()` (competition on a rugged landscape, with
  `eed_landscape_K()` for its carrying capacity), `eed_model_nichefillr()` (the
  2019 nichefillr model) and `eed_model_vital()` (a landscape acting through
  births, deaths or both).

## Plots and animations

* `eed_plot_traits()`, `eed_plot_abundance()`, `eed_plot_richness()`,
  `eed_plot_community()` and `eed_plot_tree()`. `eed_plot_community()` can draw
  the invasion-fitness surface of the community at a given time.
* `eed_animate()` writes the community through time to a GIF or MP4.
* A vignette, `vignette("ecoevodynamo")`, works through three classic models
  with plots and animations.
