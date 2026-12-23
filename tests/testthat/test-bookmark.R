test_that("three cuts match Cizek and Bunch (2007), Table 10-5", {
  bk <- utils::read.csv(test_path("cizek_bunch_items.csv"))
  x <- bookmark(cb_pages(), data.frame(page = bk$page, location = bk$theta_rp),
                items = cb_items(), center = "mean")
  expect_equal(round(unname(coef(x)), 3), c(.060, .561, 1.442))
  expect_equal(round(x$cuts$sd, 3), c(.217, .161, .233))
  expect_equal(x$raw$estimate, c(22.04, 28.73, 39.87), tolerance = 6e-4)
  y <- bookmark(cb_pages(), data.frame(page = bk$page, location = bk$theta_rp),
                items = cb_items(), center = "median")
  expect_equal(round(unname(coef(y)), 3), c(.082, .540, 1.489))
  expect_equal(y$raw$estimate, c(22.31, 28.44, 40.32), tolerance = 6e-4)
})
test_that("the first-not-mastered convention moves back one page", {
  bk <- data.frame(page = 1:5, location = c(-2, -1, 0, 1, 2))
  a <- bookmark(cbind(cut = c(3, 4)), bk)
  b <- bookmark(cbind(cut = c(4, 5)), bk, convention = "first_not_mastered")
  expect_equal(coef(a), coef(b))
  expect_error(bookmark(cbind(cut = 1), bk, convention = "first_not_mastered"), "page")
  expect_error(bookmark(cbind(cut = 9), bk), "page")
})
test_that("table clustering gives the SE of the table means when tables are equal in size", {
  bk <- data.frame(page = 1:20, location = 1:20)
  p <- c(3, 4, 5, 9, 10, 11, 6, 7, 9); tb <- rep(1:3, each = 3)
  x <- bookmark(cbind(cut = p), bk, center = "mean", table = tb)
  expect_equal(x$cuts$se, sd(tapply(p, tb, mean)) / sqrt(3))
  expect_equal(x$df, 2)
})
test_that("median SE carries the normal theory factor", {
  bk <- data.frame(page = 1:20, location = 1:20); p <- c(3, 5, 6, 8, 11)
  expect_equal(bookmark(cbind(p), bk)$cuts$se, sqrt(pi / 2) * sd(p) / sqrt(5))
})
test_that("Wisconsin Forward grade 3 medians are reproduced for every round and cut", {
  pub <- list(c(1502, 1539, 1585), c(1502, 1539, 1585), c(1511, 1563, 1622))
  for (r in 1:3) {
    d <- forward_ela3[forward_ela3$round == r, ]
    x <- bookmark(d[4:6], forward_ela3_booklet, table = d$table)
    expect_equal(unname(coef(x)), pub[[r]])
  }
})
test_that("the midpoint rule averages adjacent locations", {
  bk <- data.frame(page = 1:3, location = c(0, 1, 3))
  expect_equal(unname(coef(bookmark(cbind(p = c(2, 2)), bk, rule = "midpoint"))), 2)
})
