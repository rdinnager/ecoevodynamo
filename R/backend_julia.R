#' Is the Julia backend available?
#' @return `TRUE` if the Julia backend can be used.
#' @export
eed_julia_available <- function() FALSE

run_julia <- function(...) stop("The Julia backend is not implemented yet.", call. = FALSE)
julia_rhs <- function(...) stop("The Julia backend is not implemented yet.", call. = FALSE)
