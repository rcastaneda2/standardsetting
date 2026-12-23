u <- seq(0, 100, length.out = 20001)
test_that("Hofstee finds the crossing with a uniform distribution", {
  h <- hofstee(u, min_cut = 10, max_cut = 50, min_fail = 0, max_fail = 40)
  expect_equal(unname(coef(h)), 25, tolerance = 1e-3)
  expect_equal(h$details$fail, 25, tolerance = 1e-3)
})
test_that("Hofstee handles several cuts and reports a missing crossing", {
  h <- hofstee(u, c(10, 60), c(50, 80), c(0, 50), c(40, 80), levels = c("pass", "honours"))
  expect_equal(unname(coef(h)), c(25, 68), tolerance = 1e-3)
  expect_warning(z <- hofstee(u, 60, 90, 0, 20), "cross"); expect_true(is.na(coef(z)))
})
test_that("the Hofstee line reproduces the 2022 KMLE cuts (Yim & Shin, Table 4)", {
  # published: cut 65.0% with 7.92% failing; 63.8% with 6.68%
  mk <- function(cut, fail) { n <- 1e4; k <- round(n * fail / 100); c(rep(cut - 1e-6, k), rep(100, n - k)) }
  a <- hofstee(mk(65.26, 7.92), 61.4, 70.4, 3.43, 11.3)
  b <- hofstee(mk(63.73, 6.68), 60.6, 66.7, 3.43, 10.1)
  expect_equal(floor(unname(coef(a)) * 3.2), 208); expect_equal(round(unname(coef(b)) * 3.2), 204)
})
test_that("the Beuk line matches Mills and Melican (1987), test 1", {
  # At 20 of 34 correct the published gap between line and curve is 2 points
  j <- list(cut = c(63.87 - 6.13 / sqrt(2), 63.87 + 6.13 / sqrt(2)),
            pass = c(67 - 16.71 / sqrt(2), 67 + 16.71 / sqrt(2)))
  b <- beuk(u, j$cut, j$pass)
  s <- b$details$slope
  expect_equal(s, 16.71 / 6.13, tolerance = 1e-6)
  expect_equal(round(55 - (67 + s * (100 * 20 / 34 - 63.87))), 2)
})
test_that("Beuk finds the crossing and handles agreement on the cut", {
  expect_equal(unname(coef(beuk(u, c(40, 60), c(50, 70)))), 45, tolerance = 1e-3)
  expect_equal(unname(coef(beuk(u, c(50, 50), c(40, 60)))), 50)
  expect_error(beuk(u, c(50, 50), c(40, 40)), "agree")
})
test_that("Beuk with several cuts treats each column separately", {
  b <- beuk(u, cbind(a = c(20, 40), b = c(40, 60)), cbind(a = c(70, 90), b = c(50, 70)))
  expect_equal(names(coef(b)), c("a", "b")); expect_equal(coef(b)[["b"]], 45, tolerance = 1e-3)
  expect_true(all(b$cuts$se > 0))
})
