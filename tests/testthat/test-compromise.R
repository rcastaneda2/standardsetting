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
test_that("real panelist limits and scores reproduce the Hofstee fail rates of Kim, Kang and Park (2022)", {
  f <- kmle_failure; s <- rep(f$score_pct, round(100 * diff(c(0, f$cum_fail_pct))))
  h <- kmle_hofstee
  fit <- function(w) hofstee(s, as.matrix(h[paste0("cut_min_", w)]), as.matrix(h[paste0("cut_max_", w)]),
                             100 - as.matrix(h[paste0("pass_max_", w)]), 100 - as.matrix(h[paste0("pass_min_", w)]))
  a <- fit("pre"); b <- fit("post")
  expect_equal(round(c(a$details$observed_fail, b$details$observed_fail), 2), c(7.92, 6.68))
  # published as the highest failing score: 208 and 204 of 320
  expect_equal(ceiling(c(coef(a), coef(b)) * 3.2) - 1, c(208, 204), ignore_attr = TRUE)
  expect_true(a$cuts$se > 0)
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
