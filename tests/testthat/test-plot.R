plot_case <- function() {
  mod <- eed_model_red_queen()
  st <- eed_state(rbind(c(0.2, 0), c(0, 1)), c(0.8, 0.05))
  ev <- eed_events(speciation_rate = 0.02, scope = "clade", jump_sd = c(0.05, 0))
  eed_simulate(mod, st, seq(0, 200, by = 10), ev, backend = "rtmb", seed = 1)
}

guild <- function(s) ifelse(s$x2 == 1, "predator", "prey")

test_that("plots build without error", {
  sim <- plot_case()
  ps <- list(eed_plot_traits(sim), eed_plot_traits(sim, colour_by = guild),
             eed_plot_traits(sim, colour_by = "id", size_by_N = FALSE),
             eed_plot_abundance(sim, colour_by = 2), eed_plot_richness(sim),
             eed_plot_community(sim),
             eed_plot_community(sim, surface = "fitness", colour_by = guild,
                                fixed = data.frame(x2 = c(0, 1))),
             eed_plot_community(sim, traits = 1:2, surface = function(x) -x[, 1]^2))
  for (p in ps) {
    expect_s3_class(p, "ggplot")
    expect_no_error(ggplot2::ggplot_build(p))
  }
})

test_that("the fitness surface is the model's growth rate against the community", {
  sim <- plot_case()
  fr <- community_frame(sim, 100)
  rows <- fr$rows
  X <- unname(as.matrix(rows[, c("x1", "x2")]))
  v <- surface_values(sim, "fitness", matrix(c(-0.5, 0.5)), 1, c(x2 = 1), rows)
  expect_equal(v, sim$model$growth(cbind(c(-0.5, 0.5), 1), X, rows$N, sim$model$par))
})

test_that("colour_by validates", {
  sim <- plot_case()
  expect_error(eed_plot_traits(sim, trait = 3), "trait number")
  expect_error(eed_plot_traits(sim, colour_by = function(s) 1:2), "one value per row")
})

test_that("animations are written", {
  skip_on_cran()
  skip_if_not_installed("gifski")
  sim <- plot_case()
  f <- tempfile(fileext = ".gif")
  eed_animate(sim, f, surface = "fitness", fixed = data.frame(x2 = c(0, 1)), colour_by = guild,
              width = 300, height = 200)
  expect_gt(file.size(f), 1000)
  expect_error(eed_animate(sim, tempfile(fileext = ".png")), "gif or .mp4")
})
