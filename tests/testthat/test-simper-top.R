test_that("simper_top gives the same ranking as vegan::simper", {
  skip_if_not_installed("vegan")
  set.seed(7); n <- 24; p <- 40
  m <- matrix(rnbinom(n * p, mu = rep(rexp(p, 1 / 15), each = n), size = 1), n, p, dimnames = list(NULL, sprintf("f%02d", 1:p)))
  m[13:24, 1:5] <- m[13:24, 1:5] * 4L
  g <- factor(rep(c("a", "b"), each = 12))
  ref <- rownames(summary(vegan::simper(m, g, permutations = 0))[[1]])[1:3]
  expect_identical(simper_top(m, g, 3), ref)
  g2 <- factor(rep(c("a", "b"), c(7, 17)))          # unequal groups
  expect_identical(simper_top(m, g2, 3), rownames(summary(vegan::simper(m, g2, permutations = 0))[[1]])[1:3])
})
test_that("simper_top copes with an empty sample and with fewer features than asked", {
  m <- matrix(c(0, 0, 0, 5, 1, 0, 2, 2, 9, 0, 3, 3), 4, 3, dimnames = list(NULL, c("x", "y", "z"))); g <- factor(c("a", "a", "b", "b"))
  expect_length(simper_top(m, g, 5), 3)
  expect_error(simper_top(m, factor(c("a", "b", "c", "c")), 3), "two groups")
})
