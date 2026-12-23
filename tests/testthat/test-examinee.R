test_that("separated groups give the boundary, for one and for two cuts", {
  s <- 1:30; g <- rep(c("N", "P", "A"), each = 10)
  x <- contrasting_groups(s, g, levels = c("N", "P", "A"))
  expect_equal(unname(coef(x)), c(11, 21))
  expect_equal(x$details$false_pass, c(0, 0))
  expect_equal(unname(coef(contrasting_groups(s[1:20], g[1:20], c("N", "P")))), 11)
})
test_that("the logistic cut equals the closed form from glm", {
  s <- sim_scores(500); set.seed(3); g <- ifelse(rlogis(500, s - 28, 3) > 0, "M", "N")
  x <- contrasting_groups(s, g, c("N", "M"), method = "logistic", false_pass_cost = 2)
  f <- coef(glm(I(g == "M") ~ s, family = binomial))
  expect_equal(unname(coef(x)), unname((log(2) - f[1]) / f[2]))
})
test_that("dearer false passes never lower the cut", {
  s <- sim_scores(800); set.seed(4); g <- ifelse(s + rnorm(800, 0, 6) > 28, "M", "N")
  k <- sapply(c(.5, 1, 2, 4), function(w) coef(contrasting_groups(s, g, c("N", "M"), false_pass_cost = w)))
  expect_false(is.unsorted(k))
})
test_that("borderline group gives one median per borderline label", {
  x <- borderline_group(c(5, 6, 7, 20, 22, 30, 1), c("a", "a", "a", "b", "b", "b", "none"), c("a", "b"))
  expect_equal(unname(coef(x)), c(6, 22)); expect_equal(x$cuts$n, c(3, 3))
})
test_that("borderline regression predicts the score at each borderline rating", {
  r <- rep(1:4, 25); set.seed(5); s <- 10 + 5 * r + rnorm(100)
  x <- borderline_regression(s, r, c(pass = 2, honours = 3.5))
  p <- predict(lm(s ~ r), data.frame(r = c(2, 3.5)), se.fit = TRUE)
  expect_equal(unname(coef(x)), unname(p$fit)); expect_equal(x$cuts$se, unname(p$se.fit))
})
