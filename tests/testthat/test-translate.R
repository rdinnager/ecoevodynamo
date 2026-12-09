test_that("arithmetic becomes broadcasting and loops translate", {
  src <- eed_translate_julia(gaussian_model())
  expect_match(src, "function eed_growth(y, X, N, par)", fixed = TRUE)
  expect_match(src, "for s in 1:(size(X, 1))", fixed = TRUE)
  expect_match(src, "exp.(", fixed = TRUE)
  expect_match(src, "y[:, 1]", fixed = TRUE)
  expect_match(src, "par.width", fixed = TRUE)
})

test_that("unsupported constructs are refused by name", {
  expect_error(eed_translate_julia(function(y, X, N, par) ifelse(y > 0, 1, 2)), "ifelse")
  expect_error(eed_translate_julia(function(y, X, N, par) { while (TRUE) 1 }), "while")
  expect_error(eed_translate_julia(function(y, X, N, par) { for (i in rev(1:3)) 1 }), "loop range")
})

test_that("reserved Julia names and dotted names are renamed", {
  src <- eed_translate_julia(function(y, X, N, par) { end <- 1; my.var <- 2; end + my.var })
  expect_match(src, "end_ = 1", fixed = TRUE)
  expect_match(src, "my_var = 2", fixed = TRUE)
})

test_that("comparisons translate to broadcast comparisons", {
  src <- eed_translate_julia(function(y, X, N, par) { w <- (seq_len(nrow(y)) == 2); w * y[, 1] })
  expect_match(src, "((1:(size(y, 1))) .== 2)", fixed = TRUE)
})
