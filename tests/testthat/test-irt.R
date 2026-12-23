test_that("partial credit locations match Cizek and Bunch (2007), Table 10-6", {
  it <- cb_items(); bk <- ordered_booklet(it, rp = 2/3)
  pub <- read.csv(test_path("cizek_bunch_items.csv"))
  key <- paste(pub$item, pub$step)
  got <- bk$location[match(key, paste(bk$item, bk$step))]
  # steps and their locations are both published to two decimals, so allow .01
  expect_lt(max(abs(got - pub$theta_rp)), 0.01)
  one <- !pub$item %in% pub$item[pub$step == 2]
  expect_lt(max(abs(got - pub$theta_rp)[one]), 0.0006)
})
test_that("3PL probability, RP location and TCC inversion", {
  it <- irt_items(data.frame(item = 1:3, a = 1, b = c(-1, 0, 1), c = .2), D = 1.7)
  loc <- ordered_booklet(it, rp = .67)$location
  p <- .2 + .8 * plogis(1.7 * (loc - c(-1, 0, 1)))
  expect_equal(p, rep(.67, 3), tolerance = 1e-6)
  expect_equal(tcc(theta_from_raw(2, it), it), 2, tolerance = 1e-6)
  expect_true(is.na(theta_from_raw(.3, it)))
})
test_that("GRM and GPCM expected scores agree with mirt", {
  skip_if_not_installed("mirt")
  d <- data.frame(item = c("g", "p"), model = c("GRM", "GPCM"), a = c(1.2, .8),
                  b1 = c(-1, -.5), b2 = c(0, .3), b3 = c(1, 1.1))
  it <- irt_items(d, D = 1)
  th <- c(-2, 0, .7, 2)
  grm <- function(t) { s <- plogis(1.2 * (t - c(-1, 0, 1))); sum(s) }
  gp <- mirt::simdata(a = matrix(.8), d = matrix(c(0, -.8 * cumsum(c(-.5, .3, 1.1))), 1),
                      Theta = matrix(th), itemtype = "gpcm", N = 4, returnList = TRUE)$itemobjects[[1]]
  e <- as.vector(mirt::expected.item(gp, matrix(th)))
  expect_equal(tcc(th, it), sapply(th, grm) + e, tolerance = 1e-6)
})
test_that("conditional SEM is the root of summed item variances", {
  it <- irt_items(data.frame(item = 1:2, a = 1, b = 0), D = 1)
  expect_equal(csem(0, it), sqrt(.5))
})
