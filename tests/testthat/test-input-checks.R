test_that("an impossible confidence level is an error, not a row of NaN", {
  for (bad in list(95, 0, 1, NA_real_, c(.9, .95))) {
    expect_error(angoff(angoff3, conf = bad), "between 0 and 1")
  }
  expect_error(confint(angoff(angoff3), level = 95), "between 0 and 1")
  expect_error(boot_cuts(angoff(angoff3), R = 5, conf = 95), "between 0 and 1")
})
test_that("one panelist or one table gives missing gap SEs without warnings", {
  one <- lapply(angoff3, function(m) m[, 1, drop = FALSE])
  expect_no_warning(g <- cut_gaps(angoff(one)))
  expect_true(all(is.na(g$se))); expect_true(all(is.na(g$upper)))
  expect_no_warning(g <- cut_gaps(angoff(angoff3, table = rep(1, 12))))
  expect_true(all(is.na(g$se)))
})
test_that("the bootstrap refuses a single unit, whose SE would be a false zero", {
  expect_error(boot_cuts(angoff(angoff3$basic[, 1, drop = FALSE])), "two panelists")
  expect_error(boot_cuts(angoff(angoff3, table = rep(1, 12))), "two tables")
  expect_error(boot_cuts(angoff(angoff3), R = 1), "at least 2")
})
test_that("a booklet with a repeated page is rejected", {
  expect_error(bookmark(c(1, 2), data.frame(page = c(1, 1, 2), location = 0:2)), "more than once")
})
test_that("plot limits can be set by the user", {
  grDevices::pdf(NULL); on.exit(grDevices::dev.off())
  expect_no_error(plot(angoff(angoff3), xlim = c(0, 30), xlab = "Raw score"))
})
test_that("polytomous items accept an empty or missing theta", {
  it <- irt_items(data.frame(item = 1:2, model = "GPCM", b1 = c(0, -1), b2 = c(1, .5)), D = 1)
  expect_no_warning(e <- tcc(numeric(), it)); expect_length(e, 0)
  v <- tcc(c(NA, 0), it); expect_true(is.na(v[1])); expect_equal(v[2], tcc(0, it))
})
