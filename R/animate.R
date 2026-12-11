#' Animate a simulation
#'
#' Writes an animation of the community through time, one frame per saved
#' time: the view of [eed_plot_community()] at each time, with fading trails of
#' each species' recent path when two traits are shown. Axis ranges and the
#' surface's scale are fixed across frames, so movement on screen is movement
#' in the model.
#'
#' The file type follows the extension: `.gif` needs the gifski package and
#' `.mp4` the av package.
#'
#' @inheritParams eed_plot_community
#' @param file Output file, ending `.gif` or `.mp4`.
#' @param every Use every `every`-th saved time.
#' @param trail Number of earlier frames in each species' trail (two traits
#'   only; 0 for none).
#' @param fps Frames per second.
#' @param width,height Size in pixels.
#' @param res Resolution (pixels per inch), which sets text size.
#' @param labs Optional named list of labels applied to every frame with
#'   [ggplot2::labs()], such as `list(x = "Body size", colour = NULL)`.
#' @param progress Print progress.
#' @return `file`, invisibly.
#' @export
#' @examples
#' \dontrun{
#' eed_animate(sim, "radiation.gif", traits = 1:2, surface = "fitness")
#' }
eed_animate <- function(sim, file, traits = 1, surface = NULL, fixed = NULL, colour_by = NULL,
                        limits = NULL, every = 1, trail = 15, fps = 12, width = 720,
                        height = 540, res = 110, n_grid = 120, labs = NULL,
                        progress = interactive()) {
  check_sim(sim)
  ext <- tolower(tools::file_ext(file))
  if (!ext %in% c("gif", "mp4")) stop("`file` must end in .gif or .mp4.", call. = FALSE)
  pkg <- if (ext == "gif") "gifski" else "av"
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Writing .", ext, " files needs the ", pkg, " package.", call. = FALSE)
  }
  ts <- sort(unique(sim$states$time))
  ts <- ts[seq(1, length(ts), by = every)]
  sc <- community_scales(sim, traits, limits)
  surf_range <- if (!is.null(surface)) surface_range(sim, ts, surface, fixed, traits, sc, n_grid) else NULL
  st <- sim$states
  frame <- function(i) {
    fr <- community_frame(sim, ts[i])
    tr <- NULL
    if (length(traits) == 2 && trail > 0) {
      keep <- st$time <= ts[i] & st$time >= ts[max(1, i - trail * every)]
      tr <- st[keep, c("time", "id")]
      tr$x <- st[[sc$cols[1]]][keep]; tr$y <- st[[sc$cols[2]]][keep]
      tr <- tr[tr$id %in% fr$rows$id, , drop = FALSE]
    }
    p <- draw_community(sim, fr, traits, surface, fixed, colour_by, sc, n_grid,
                        trails = tr, surf_range = surf_range)
    if (length(labs)) p <- p + do.call(ggplot2::labs, labs)
    p
  }
  draw_all <- function() {
    for (i in seq_along(ts)) {
      if (progress && i %% 20 == 0) message("frame ", i, " of ", length(ts))
      print(frame(i))
    }
  }
  if (ext == "gif") {
    gifski::save_gif(draw_all(), gif_file = file, width = width, height = height,
                     delay = 1 / fps, res = res, progress = FALSE)
  } else {
    av::av_capture_graphics(draw_all(), output = file, width = width, height = height,
                            res = res, framerate = fps, verbose = FALSE)
  }
  invisible(file)
}

## Range of the surface over all frames, so its scale does not jump.
surface_range <- function(sim, ts, surface, fixed, traits, sc, n_grid) {
  if (!identical(surface, "fitness")) {
    g <- if (length(traits) == 1) {
      matrix(seq(sc$limits[[1]][1], sc$limits[[1]][2], length.out = n_grid))
    } else {
      as.matrix(expand.grid(seq(sc$limits[[1]][1], sc$limits[[1]][2], length.out = n_grid %/% 2),
                            seq(sc$limits[[2]][1], sc$limits[[2]][2], length.out = n_grid %/% 2)))
    }
    return(range(surface(g), na.rm = TRUE))
  }
  fx <- if (is.data.frame(fixed)) fixed else as.data.frame(as.list(fixed %||% c(x0 = 0)))
  pick <- unique(round(seq(1, length(ts), length.out = min(length(ts), 25))))
  vals <- unlist(lapply(ts[pick], function(t) {
    rows <- community_frame(sim, t)$rows
    lapply(seq_len(max(1, nrow(fx))), function(i) {
      f <- fixed_row(fx, i)
      g <- if (length(traits) == 1) {
        matrix(seq(sc$limits[[1]][1], sc$limits[[1]][2], length.out = n_grid))
      } else {
        as.matrix(expand.grid(seq(sc$limits[[1]][1], sc$limits[[1]][2], length.out = 40),
                              seq(sc$limits[[2]][1], sc$limits[[2]][2], length.out = 40)))
      }
      surface_values(sim, surface, g, traits, f, rows)
    })
  }))
  fitness_limits(vals)
}
