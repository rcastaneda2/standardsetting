test_that("a panelist's cut is the sum of their ratings and the panel cut is the mean", {
  m <- cbind(A = c(.5, .6, .7), B = c(.7, .8, .9))
  x <- angoff(m)
  expect_equal(unname(x$panelist[, 1]), c(1.8, 2.4))
  expect_equal(unname(coef(x)), 2.1)
  expect_equal(x$cuts$se, sd(c(1.8, 2.4)) / sqrt(2))
  expect_equal(x$cuts$upper, 2.1 + qt(.975, 1) * x$cuts$se)
})
test_that("percent ratings need an explicit scale", {
  m <- cbind(A = c(50, 60), B = c(70, 80))
  expect_error(angoff(m), "percent")
  expect_equal(unname(coef(angoff(m, scale = "percent"))), 1.3)
})
test_that("a data frame with an item column is accepted", {
  d <- data.frame(Item = c("i1", "i2"), A = c(.5, .6), B = c(.7, .8))
  expect_equal(rownames(angoff(d)$ratings[[1]]), c("i1", "i2"))
})
test_that("several cuts are estimated jointly with the panelist covariance", {
  r <- three_cut_ratings(); x <- angoff(r)
  expect_equal(names(coef(x)), c("basic", "proficient", "advanced"))
  pc <- sapply(r, colSums)
  expect_equal(unname(vcov(x)), unname(cov(pc) / 10))
})
test_that("one cut out of several equals the single cut analysis", {
  r <- three_cut_ratings()
  expect_equal(coef(angoff(r))[["proficient"]], unname(coef(angoff(r$proficient))))
})
test_that("extended Angoff sums expected points and respects item maxima", {
  m <- cbind(A = c(.5, 2.5), B = c(.7, 3))
  x <- angoff(m, max_points = c(1, 4))
  expect_equal(unname(coef(x)), mean(c(3, 3.7)))
  expect_equal(x$max_score, 5)
  expect_error(angoff(cbind(A = c(.5, 4.5)), max_points = c(1, 4)), "exceed")
})
test_that("yes/no ratings must be 0 or 1", {
  expect_equal(unname(coef(angoff(cbind(A = c(1, 0, 1), B = c(1, 1, 1)), variant = "yesno"))), 2.5)
  expect_error(angoff(cbind(A = c(1, .5)), variant = "yesno"), "0 or 1")
})
test_that("additive filling recovers a severity-adjusted value that item means miss", {
  full <- outer(c(.3, .5, .7), c(A = 0, B = .1, C = .2), `+`)
  m <- full; m[2, "C"] <- NA
  expect_equal(angoff(m)$panelist, angoff(full)$panelist, tolerance = 1e-6)
  im <- angoff(m, missing = "item_mean")
  expect_equal(im$n_missing, 1)
  expect_equal(im$panelist["C", 1], .5 + .55 + .9)
  expect_error(angoff(m, missing = "fail"), "missing")
})
test_that("a design split into unconnected panels cannot be filled", {
  m <- matrix(NA_real_, 4, 4); m[1:2, 1:2] <- .5; m[3:4, 3:4] <- .6
  expect_error(angoff(m), "connected")
})
test_that("mismatched cuts are rejected", {
  r <- three_cut_ratings(); r$advanced <- r$advanced[, -1]
  expect_error(angoff(r), "same")
})
test_that("one panelist gives a cut without an SE", {
  x <- angoff(cbind(A = c(.5, .6)))
  expect_equal(unname(coef(x)), 1.1); expect_true(is.na(x$cuts$se))
})
test_that("an empty table gives a clear error", {
  expect_error(angoff(matrix(numeric(), 0, 3)), "at least one item")
})
test_that("five rounds of real ratings reproduce Kim, Kang and Park (2022), Table 3", {
  x <- lapply(kmle_yesno, angoff, variant = "yesno")
  expect_equal(round(unname(sapply(x, coef)), 2), c(217.43, 206.57, 200.43, 199.64, 198.71))
  se <- sapply(x, function(z) z$cuts$se)
  expect_lt(max(abs(se - c(4.45, 2.20, 1.22, 1.05, .91))), .011)
})
