#' ecoevodynamo: eco-evolutionary dynamics from ecological equations
#'
#' Write the ecological model (each species' per-capita growth rate given the
#' community's traits and abundances) and ecoevodynamo derives the selection
#' gradient by automatic differentiation, integrates ecological and evolutionary change
#' together, and adds speciation and extinction.
#'
#' Two backends share one interface: `"rtmb"` (R only, via RTMB and deSolve)
#' and `"julia"` (Julia's DifferentialEquations via JuliaConnectoR; faster,
#' with stochastic and stiff solvers). Both must give the same answers, and the
#' package tests check that they do.
#'
#' @keywords internal
#' @importFrom ggplot2 .data
"_PACKAGE"
