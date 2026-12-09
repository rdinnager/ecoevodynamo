fake_sim <- function(events, ids = 1:2, t_end = 10) {
  structure(list(initial = eed_state(matrix(0, length(ids), 1), rep(1, length(ids)), ids),
                 events = events, times = c(0, t_end), t_end = t_end), class = "eed_sim")
}

test_that("edges follow the event log", {
  ev <- data.frame(time = c(2, 5, 7), event = c("speciation", "extinction", "speciation"),
                   id = c(3L, 1L, 4L), parent = c(1L, NA, 3L))
  e <- eed_tree_edges(fake_sim(ev), root_age = 1)
  tips <- e[!is.na(e$id), ]
  expect_setequal(tips$id, 1:4)
  expect_true(tips$extinct[tips$id == 1])
  expect_equal(sum(e$length[!is.na(e$id) & e$id == 1]), 3)   # 2 -> 5
  expect_equal(sum(e$length[!is.na(e$id) & e$id == 2]), 11)  # root (-1) -> 10
})

test_that("eed_tree gives an ultrametric tree of survivors", {
  skip_if_not_installed("ape")
  ev <- data.frame(time = c(2, 5, 7), event = c("speciation", "extinction", "speciation"),
                   id = c(3L, 1L, 4L), parent = c(1L, NA, 3L))
  tr <- eed_tree(fake_sim(ev))
  expect_equal(ape::Ntip(tr), 4)
  tr2 <- eed_tree(fake_sim(ev), drop_extinct = TRUE)
  expect_setequal(tr2$tip.label, c("sp2", "sp3", "sp4"))
  expect_true(ape::is.ultrametric(tr2))
})

test_that("a simulated tree has one tip per species ever alive", {
  skip_if_not_installed("ape")
  cs <- landscape_case()
  s <- eed_simulate(cs$model, cs$state, seq(0, 60, 10), eed_events(speciation_rate = 0.05), backend = "rtmb", seed = 4)
  tr <- eed_tree(s)
  expect_equal(ape::Ntip(tr), 6 + sum(s$events$event == "speciation"))
})
