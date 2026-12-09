#' Phylogeny of a simulation
#'
#' Builds the phylogeny implied by a simulation's event log. The species
#' present at the start descend from a single root at time
#' `times[1] - root_age` (if there is more than one of them).
#'
#' @param sim An `eed_sim`.
#' @param root_age Branch length from the root to the initial species.
#' @return `eed_tree_edges()`: a data frame of edges (`parent_node`,
#'   `child_node`, `length`, `id` for tip edges, `extinct`).
#'   `eed_tree()`: an `ape::phylo` (requires the ape package), with tips
#'   labelled `sp<id>` and extinct tips kept unless `drop_extinct = TRUE`.
#' @export
eed_tree_edges <- function(sim, root_age = 1) {
  init <- sim$initial$ids
  t0 <- sim$times[1]; tend <- sim$t_end
  ev <- sim$events
  n_node <- 1L                                  # node 1 = root
  root_t <- if (length(init) > 1) t0 - root_age else t0
  start_node <- stats::setNames(rep(1L, length(init)), init)
  start_time <- stats::setNames(rep(root_t, length(init)), init)
  edges <- list()
  close_edge <- function(id, t, extinct) {
    key <- as.character(id)
    n_node <<- n_node + 1L
    edges[[length(edges) + 1L]] <<- data.frame(parent_node = start_node[[key]], child_node = n_node,
                                               length = t - start_time[[key]], id = id,
                                               extinct = extinct)
  }
  for (i in seq_len(nrow(ev))) {
    e <- ev[i, ]
    if (e$event == "speciation") {
      key <- as.character(e$parent)
      n_node <- n_node + 1L
      v <- n_node
      edges[[length(edges) + 1L]] <- data.frame(parent_node = start_node[[key]], child_node = v,
                                                length = e$time - start_time[[key]],
                                                id = NA_integer_, extinct = NA)
      start_node[[key]] <- v; start_time[[key]] <- e$time
      start_node[[as.character(e$id)]] <- v; start_time[[as.character(e$id)]] <- e$time
    } else {
      close_edge(e$id, e$time, TRUE)
      start_node <- start_node[names(start_node) != as.character(e$id)]
    }
  }
  for (key in names(start_node)) close_edge(as.integer(key), tend, FALSE)
  out <- do.call(rbind, edges); rownames(out) <- NULL
  out
}

#' @rdname eed_tree_edges
#' @param drop_extinct Drop extinct lineages.
#' @export
eed_tree <- function(sim, root_age = 1, drop_extinct = FALSE) {
  if (!requireNamespace("ape", quietly = TRUE)) stop("eed_tree() needs the ape package.", call. = FALSE)
  e <- eed_tree_edges(sim, root_age)
  tips <- e[!is.na(e$id), ]
  ntip <- nrow(tips)
  if (ntip < 2) stop("The tree has fewer than two tips.", call. = FALSE)
  internal <- setdiff(unique(c(e$parent_node, e$child_node)), tips$child_node)
  internal <- c(1L, setdiff(internal, 1L))       # root first
  map <- integer(max(e$child_node))
  map[tips$child_node] <- seq_len(ntip)
  map[internal] <- ntip + seq_along(internal)
  tr <- list(edge = cbind(map[e$parent_node], map[e$child_node]), edge.length = e$length,
             tip.label = paste0("sp", tips$id[order(map[tips$child_node])]),
             Nnode = length(internal))
  class(tr) <- "phylo"
  tr <- ape::collapse.singles(tr)
  if (drop_extinct) {
    ext <- paste0("sp", e$id[!is.na(e$id) & e$extinct])
    if (length(ext)) tr <- ape::drop.tip(tr, ext)
  }
  tr
}
