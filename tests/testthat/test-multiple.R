test_that("gap SE uses the covariance between cuts", {
  r <- three_cut_ratings(); g <- cut_gaps(angoff(r))
  d <- colSums(r$proficient) - colSums(r$basic)
  expect_equal(g$gap[1], mean(d)); expect_equal(g$se[1], sd(d) / sqrt(10))
})
test_that("reversed judgments are located by panelist and item", {
  r <- three_cut_ratings(); r$advanced[5, 3] <- r$proficient[5, 3] - .1
  o <- order_check(angoff(r))
  hit <- o$items[o$items$item == "i5" & o$items$panelist == "p3", ]
  expect_equal(hit$lower, "proficient"); expect_equal(hit$difference, -.1)
  expect_equal(nrow(o$panel), 0)
})
test_that("pooling replaces reversed panel cuts by their mean and keeps the rest", {
  bk <- data.frame(page = 1:10, location = 1:10)
  x <- bookmark(cbind(a = c(5, 5), b = c(3, 3), c = c(9, 9)), bk, center = "mean")
  expect_equal(nrow(order_check(x)$panel), 1)
  expect_equal(unname(coef(order_cuts(x))), c(4, 4, 9))
})
test_that("impact splits examinees into K + 1 levels", {
  i <- impact(c(low = 3, high = 5), c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10))
  expect_equal(i$percent, c(20, 20, 60)); expect_equal(i$at_or_above, c(100, 80, 60))
  expect_error(impact(c(5, 3), 1:10), "order")
})
test_that("impact rounds the cut before applying it", {
  expect_equal(impact(4.2, 1:10, rounding = "up")$percent, c(40, 60))
  expect_equal(impact(4.2, 1:10, rounding = "down")$percent, c(30, 70))
})
