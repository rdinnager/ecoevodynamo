## Plotting: traits, abundances and richness through time, the community at one
## time on its fitness surface, and the phylogeny. All return ggplot objects.

#' Trait values through time
#'
#' Draws each species' trait as a line through time, thicker when the species is
#' more abundant, with a thin link from parent to daughter at each speciation.
#'
#' @param sim An `eed_sim` from [eed_simulate()].
#' @param trait Which trait to plot (a column number of the trait matrix).
#' @param colour_by How to colour species: `NULL` (one colour), `"id"`, a
#'   trait number, which colours by that trait's value at the species' first
#'   appearance, or a function of a data frame of each species' first saved
#'   row (columns `time`, `id`, `N`, `x1`, ...) returning one label per row,
#'   such as `function(s) ifelse(s$x2 == 1, "predator", "prey")`. Rename the
#'   legend with `+ ggplot2::labs(colour = ...)`.
#' @param size_by_N Scale line width by abundance.
#' @param links Draw parent-to-daughter links at speciation events.
#' @return A ggplot.
#' @export
#' @examples
#' mod <- eed_model(function(y, X, N, par) {
#'   K <- exp(-(y[, 1]^2) / par$width)
#'   comp <- 0
#'   for (s in seq_len(nrow(X))) {
#'     comp <- comp + exp(-(y[, 1] - X[s, 1])^2 / par$gamma) * N[s]
#'   }
#'   1 - comp / K
#' }, par = list(width = 4, gamma = 0.5), evo_rate = 0.05)
#' sim <- eed_simulate(mod, eed_state(matrix(0, 1, 1), 0.5), seq(0, 400, by = 4),
#'                     eed_events(speciation_rate = 0.02, jump_sd = 0.05),
#'                     backend = "rtmb", seed = 1)
#' eed_plot_traits(sim)
#' eed_plot_abundance(sim)
#' eed_plot_community(sim, surface = "fitness")
eed_plot_traits <- function(sim, trait = 1, colour_by = NULL, size_by_N = TRUE, links = TRUE) {
  check_sim(sim)
  st <- sim$states
  tc <- trait_col(sim, trait)
  df <- data.frame(time = st$time, id = st$id, N = st$N, value = st[[tc]])
  df$colour <- colour_values(sim, colour_by, df$id)
  p <- ggplot2::ggplot(df, ggplot2::aes(.data$time, .data$value, group = .data$id))
  if (links) {
    lk <- speciation_links(sim, tc)
    if (nrow(lk)) {
      p <- p + ggplot2::geom_segment(
        data = lk, ggplot2::aes(x = .data$time, xend = .data$time_end, y = .data$from,
                                yend = .data$to),
        inherit.aes = FALSE, colour = "grey60", linewidth = 0.2)
    }
  }
  p <- p + add_colour_lines(df, colour_by, size_by_N)
  p + ggplot2::labs(x = "Time", y = trait_label(trait)) + theme_eed()
}

#' Abundances and richness through time
#'
#' @inheritParams eed_plot_traits
#' @param log Plot abundance on a log scale.
#' @return A ggplot.
#' @export
eed_plot_abundance <- function(sim, colour_by = NULL, log = TRUE) {
  check_sim(sim)
  st <- sim$states
  df <- data.frame(time = st$time, id = st$id, N = st$N)
  df$colour <- colour_values(sim, colour_by, df$id)
  p <- ggplot2::ggplot(df, ggplot2::aes(.data$time, .data$N, group = .data$id)) +
    add_colour_lines(df, colour_by, size_by_N = FALSE) +
    ggplot2::labs(x = "Time", y = "Abundance") + theme_eed()
  if (log) p <- p + ggplot2::scale_y_log10()
  p
}

#' @rdname eed_plot_abundance
#' @export
eed_plot_richness <- function(sim) {
  check_sim(sim)
  ggplot2::ggplot(eed_richness(sim), ggplot2::aes(.data$time, .data$richness)) +
    ggplot2::geom_step(colour = "grey20") +
    ggplot2::labs(x = "Time", y = "Number of species") + theme_eed()
}

#' The community at one time, on its fitness surface
#'
#' With one trait, each species is a vertical bar at its trait value with
#' height equal to its abundance. With two or more, species are points in the
#' plane of two traits, sized by abundance. Behind them is an optional surface:
#'
#' * `"fitness"`: the invasion fitness of a rare mutant, the model's growth
#'   rate \eqn{g(y; X, N)} at each trait value `y` against the community at
#'   that time. Species climb this surface (the selection gradient is its
#'   slope at each species), and it moves as the community changes. With one
#'   trait it is drawn as a curve on its own axis (right), with a dashed line at
#'   zero: mutants above the line can invade.
#' * A function `function(x)` of a matrix of trait values (one row per point,
#'   one column per plotted trait) returning one value per row, such as a
#'   carrying capacity.
#'
#' Traits not plotted are held at the values in `fixed` when the surface is
#' computed. `fixed` may be a data frame with several rows to draw several
#' fitness curves (one trait only), for example one per guild.
#'
#' @inheritParams eed_plot_traits
#' @param time The saved time to show; the nearest saved time is used. Default:
#'   the last.
#' @param traits One or two trait numbers to plot.
#' @param surface `NULL`, `"fitness"` or a function; see Details.
#' @param fixed Values for traits not plotted, named `x1`, `x2`, ... (a named
#'   vector, or a data frame for several curves, with an optional `label`
#'   column naming each curve). Default 0.
#' @param limits Trait range(s) for the axes and surface: a length-2 vector, or
#'   a list of two for two traits. Default: the range over the whole run.
#' @param n_grid Grid resolution for the surface.
#' @return A ggplot.
#' @export
eed_plot_community <- function(sim, time = NULL, traits = 1, surface = NULL, fixed = NULL,
                               colour_by = NULL, limits = NULL, n_grid = 200) {
  check_sim(sim)
  fr <- community_frame(sim, time)
  sc <- community_scales(sim, traits, limits)
  draw_community(sim, fr, traits, surface, fixed, colour_by, sc, n_grid)
}

#' Phylogeny of a simulation, with tips coloured by a trait
#'
#' A light wrapper around [eed_tree()] that draws with ape's plotting.
#'
#' @inheritParams eed_tree_edges
#' @param drop_extinct Drop extinct lineages.
#' @param ... Passed to `ape::plot.phylo()`.
#' @return The tree, invisibly.
#' @export
eed_plot_tree <- function(sim, drop_extinct = TRUE, ...) {
  tr <- eed_tree(sim, drop_extinct = drop_extinct)
  graphics::plot(tr, show.tip.label = FALSE, ...)
  ape::axisPhylo()
  invisible(tr)
}

## ---- internals -------------------------------------------------------------

check_sim <- function(sim) {
  if (!inherits(sim, "eed_sim")) stop("`sim` must be an `eed_sim` from eed_simulate().", call. = FALSE)
  if (is.null(sim$states) || !nrow(sim$states)) stop("`sim` has no saved states.", call. = FALSE)
  invisible(TRUE)
}

n_traits <- function(sim) sum(grepl("^x[0-9]+$", names(sim$states)))

trait_col <- function(sim, k) {
  if (!is.numeric(k) || length(k) != 1 || k < 1 || k > n_traits(sim)) {
    stop("`trait` must be a trait number between 1 and ", n_traits(sim), ".", call. = FALSE)
  }
  paste0("x", k)
}

trait_label <- function(k) paste("Trait", k)

theme_eed <- function() {
  ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank())
}

## One value per row of ids: NULL -> all the same; "id" -> factor; a trait
## number k -> trait k at the species' first saved appearance; a function ->
## applied to each species' first saved row.
colour_values <- function(sim, colour_by, ids) {
  if (is.null(colour_by)) return(rep("a", length(ids)))
  if (identical(colour_by, "id")) return(factor(ids))
  st <- sim$states
  first <- st[!duplicated(st$id), , drop = FALSE]
  vals <- if (is.function(colour_by)) colour_by(first) else first[[trait_col(sim, colour_by)]]
  if (length(vals) != nrow(first)) {
    stop("A `colour_by` function must return one value per row.", call. = FALSE)
  }
  vals[match(ids, first$id)]
}

## Few distinct values, or non-numeric values, are coloured as categories.
is_discrete <- function(values) !is.numeric(values) || length(unique(values)) <= 6

colour_aes <- function(colour_by, values, ...) {
  disc <- !is.null(colour_by) && !identical(colour_by, "id") && is_discrete(values)
  a <- if (disc) ggplot2::aes(colour = factor(.data$colour)) else ggplot2::aes(colour = .data$colour)
  utils::modifyList(a, ggplot2::aes(...))
}

colour_scale <- function(colour_by, values) {
  if (is.null(colour_by)) return(ggplot2::scale_colour_manual(values = "grey15", guide = "none"))
  if (identical(colour_by, "id")) return(ggplot2::scale_colour_discrete(guide = "none"))
  lab <- if (is.function(colour_by)) "Group" else trait_label(colour_by)
  if (is_discrete(values)) {
    ggplot2::scale_colour_brewer(palette = "Dark2", name = lab)
  } else {
    ggplot2::scale_colour_viridis_c(name = lab, end = 0.9)
  }
}

add_colour_lines <- function(df, colour_by, size_by_N) {
  out <- list(
    if (size_by_N) {
      ggplot2::geom_path(mapping = colour_aes(colour_by, df$colour, linewidth = .data$N),
                         lineend = "round")
    } else {
      ggplot2::geom_path(mapping = colour_aes(colour_by, df$colour), linewidth = 0.4)
    },
    if (size_by_N) ggplot2::scale_linewidth(range = c(0.1, 1.6), name = "Abundance"),
    colour_scale(colour_by, df$colour))
  Filter(Negate(is.null), out)
}

## Parent-to-daughter links: from the parent's trait at the speciation time to
## the daughter's first saved value.
speciation_links <- function(sim, tc) {
  ev <- sim$events
  ev <- ev[ev$event == "speciation", , drop = FALSE]
  st <- sim$states
  out <- lapply(seq_len(nrow(ev)), function(i) {
    par_rows <- st[st$id == ev$parent[i], , drop = FALSE]
    dau_rows <- st[st$id == ev$id[i], , drop = FALSE]
    if (!nrow(par_rows) || !nrow(dau_rows)) return(NULL)
    from <- stats::approx(par_rows$time, par_rows[[tc]], xout = ev$time[i], rule = 2)$y
    data.frame(time = ev$time[i], time_end = dau_rows$time[1], from = from, to = dau_rows[[tc]][1])
  })
  out <- do.call(rbind, out)
  if (is.null(out)) data.frame(time = numeric(0), time_end = numeric(0), from = numeric(0),
                               to = numeric(0)) else out
}

community_frame <- function(sim, time) {
  st <- sim$states
  ts <- sort(unique(st$time))
  if (is.null(time)) time <- max(ts)
  t <- ts[which.min(abs(ts - time))]
  list(time = t, rows = st[st$time == t, , drop = FALSE])
}

community_scales <- function(sim, traits, limits) {
  if (!length(traits) %in% 1:2) stop("`traits` must be one or two trait numbers.", call. = FALSE)
  cols <- vapply(traits, function(k) trait_col(sim, k), "")
  st <- sim$states
  if (is.null(limits)) {
    limits <- lapply(cols, function(cc) grow_range(range(st[[cc]])))
  } else if (!is.list(limits)) {
    limits <- rep(list(limits), length(cols))
  }
  list(cols = cols, limits = limits, N_max = max(st$N))
}

grow_range <- function(r, f = 0.08) {
  w <- diff(r)
  if (w == 0) w <- 1
  r + c(-1, 1) * f * w
}

## Surface values on a grid. `grid` has one column per plotted trait; the other
## traits come from `fixed` (a named vector).
surface_values <- function(sim, surface, grid, traits, fixed, rows) {
  if (is.function(surface)) return(as.numeric(surface(grid)))
  d <- n_traits(sim)
  Y <- matrix(0, nrow(grid), d)
  if (!is.null(fixed)) {
    for (nm in names(fixed)) {
      k <- as.integer(sub("^x", "", nm))
      if (!is.na(k) && k <= d) Y[, k] <- fixed[[nm]]
    }
  }
  Y[, traits] <- grid
  if (!nrow(rows)) return(rep(NA_real_, nrow(grid)))
  X <- as.matrix(rows[, paste0("x", seq_len(d)), drop = FALSE])
  dimnames(X) <- NULL
  model <- sim$model
  as.numeric(model$growth(Y, X, rows$N, model$par))
}

draw_community <- function(sim, fr, traits, surface, fixed, colour_by, sc, n_grid,
                           trails = NULL, surf_range = NULL) {
  rows <- fr$rows
  rows$colour <- colour_values(sim, colour_by, rows$id)
  all_vals <- colour_values(sim, colour_by, unique(sim$states$id))
  col_aes <- colour_aes(colour_by, all_vals)
  title <- sprintf("t = %s, %d species", format(signif(fr$time, 4)), nrow(rows))
  if (length(traits) == 1) {
    x <- sc$cols[1]
    rows$value <- rows[[x]]
    p <- ggplot2::ggplot()
    scale_y <- ggplot2::scale_y_continuous(limits = c(0, sc$N_max * 1.05), name = "Abundance")
    if (!is.null(surface)) {
      gx <- seq(sc$limits[[1]][1], sc$limits[[1]][2], length.out = n_grid)
      fx <- if (is.data.frame(fixed)) fixed else as.data.frame(as.list(fixed %||% c(x0 = 0)))
      curves <- do.call(rbind, lapply(seq_len(max(1, nrow(fx))), function(i) {
        f <- fixed_row(fx, i)
        data.frame(x = gx, value = surface_values(sim, surface, matrix(gx), traits, f, rows),
                   curve = curve_label(fx, i))
      }))
      rng <- surf_range %||% range(c(curves$value, if (identical(surface, "fitness")) 0), na.rm = TRUE)
      if (diff(rng) == 0) rng <- rng + c(-1, 1)
      a <- sc$N_max / diff(rng)                       # surface -> abundance axis
      to_N <- function(v) (v - rng[1]) * a
      curves$y <- to_N(curves$value)
      if (identical(surface, "fitness")) {
        p <- p + ggplot2::geom_hline(yintercept = to_N(0), linetype = "dashed", colour = "grey50")
      }
      p <- p + ggplot2::geom_line(data = curves, ggplot2::aes(.data$x, .data$y, linetype = .data$curve),
                                  colour = "steelblue", linewidth = 0.7)
      p <- p + ggplot2::scale_linetype_discrete(
        guide = if (length(unique(curves$curve)) > 1) "legend" else "none", name = NULL)
      lab <- if (identical(surface, "fitness")) "Invasion fitness" else "Surface"
      scale_y <- ggplot2::scale_y_continuous(
        limits = c(0, sc$N_max * 1.05), name = "Abundance",
        sec.axis = ggplot2::sec_axis(~ . / a + rng[1], name = lab))
    }
    p <- p + ggplot2::geom_segment(data = rows, mapping = utils::modifyList(
      col_aes, ggplot2::aes(x = .data$value, xend = .data$value, y = 0, yend = .data$N)), linewidth = 0.8) +
      ggplot2::geom_point(data = rows, mapping = utils::modifyList(
        col_aes, ggplot2::aes(x = .data$value, y = .data$N)), size = 1.6) +
      ggplot2::scale_x_continuous(limits = sc$limits[[1]], name = trait_label(traits[1])) +
      scale_y
  } else {
    xc <- sc$cols[1]; yc <- sc$cols[2]
    rows$x <- rows[[xc]]; rows$y <- rows[[yc]]
    p <- ggplot2::ggplot()
    if (!is.null(surface)) {
      gx <- seq(sc$limits[[1]][1], sc$limits[[1]][2], length.out = n_grid %/% 2)
      gy <- seq(sc$limits[[2]][1], sc$limits[[2]][2], length.out = n_grid %/% 2)
      g <- expand.grid(x = gx, y = gy)
      f <- if (is.data.frame(fixed)) fixed_row(fixed, 1) else fixed
      g$value <- surface_values(sim, surface, as.matrix(g[, c("x", "y")]), traits, f, rows)
      p <- p + ggplot2::geom_raster(data = g, ggplot2::aes(.data$x, .data$y, fill = .data$value),
                                    interpolate = TRUE)
      if (identical(surface, "fitness")) {
        ## diverging around zero: red where mutants can invade, blue where they cannot.
        ## Very negative values (where carrying capacity is near zero) are clipped.
        lim <- surf_range %||% fitness_limits(g$value)
        p <- p + ggplot2::scale_fill_gradient2(
          low = "#2166AC", mid = "white", high = "#B2182B", midpoint = 0, limits = lim,
          oob = scales_squish, name = "Invasion\nfitness") +
          ggplot2::geom_contour(data = g, ggplot2::aes(.data$x, .data$y, z = .data$value),
                                breaks = 0, colour = "grey30", linewidth = 0.3)
      } else {
        p <- p + ggplot2::scale_fill_gradient(low = "white", high = "grey35", name = "Surface",
                                              limits = surf_range, oob = scales_squish)
      }
    }
    if (!is.null(trails) && nrow(trails)) {
      trails$colour <- colour_values(sim, colour_by, trails$id)
      p <- p + ggplot2::geom_path(data = trails, mapping = utils::modifyList(
        col_aes, ggplot2::aes(.data$x, .data$y, group = .data$id)), alpha = 0.35, linewidth = 0.3)
    }
    p <- p + ggplot2::geom_point(data = rows, mapping = utils::modifyList(
      col_aes, ggplot2::aes(.data$x, .data$y, size = .data$N)), alpha = 0.85) +
      ggplot2::scale_size_area(max_size = 6, limits = c(0, sc$N_max), name = "Abundance") +
      ggplot2::scale_x_continuous(limits = sc$limits[[1]], name = trait_label(traits[1]),
                                  expand = c(0, 0)) +
      ggplot2::scale_y_continuous(limits = sc$limits[[2]], name = trait_label(traits[2]),
                                  expand = c(0, 0)) +
      ggplot2::coord_fixed()
  }
  ## the time goes in a label inside the panel, not a title
  p + colour_scale(colour_by, all_vals) +
    ggplot2::annotate("text", x = -Inf, y = Inf, label = title, hjust = -0.08, vjust = 1.6,
                      size = 3.4, colour = "grey20") +
    theme_eed()
}

## Trait values of row i of a `fixed` data frame, without its label.
fixed_row <- function(fx, i) {
  if (!nrow(fx)) return(NULL)
  unlist(fx[i, setdiff(names(fx), "label"), drop = FALSE])
}

## Name of curve i of a `fixed` data frame: its `label` column if present.
curve_label <- function(fx, i) {
  if (nrow(fx) <= 1) return("surface")
  if ("label" %in% names(fx)) return(as.character(fx$label[i]))
  tr <- setdiff(names(fx), "label")
  paste(tr, unlist(fx[i, tr]), sep = " = ", collapse = ", ")
}

## Fill limits for an invasion-fitness surface: always include zero, and clip
## the long negative tail so that the colours show the region near zero.
fitness_limits <- function(v) {
  r <- stats::quantile(v, c(0.02, 1), na.rm = TRUE, names = FALSE)
  c(min(r[1], 0), max(r[2], 0))
}

scales_squish <- function(x, range = c(0, 1), only.finite = TRUE) {
  x[x < range[1]] <- range[1]
  x[x > range[2]] <- range[2]
  x
}
