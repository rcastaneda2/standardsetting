sf <- matrix(c(9,2,5,8, 6,1,3,2, 8,4,6,8, 7,1,2,6, 10,5,6,9, 6,2,4,7), ncol = 4, byrow = TRUE)
test_that("ICCs match Shrout and Fleiss (1979), Table 4", {
  a <- agreement(angoff(sf, max_points = 10))
  expect_equal(round(a$icc_single, 2), .29); expect_equal(round(a$icc_average, 2), .62)
})
test_that("ICCs match irr and psych, components match lme4, for every cut", {
  skip_if_not_installed("irr"); skip_if_not_installed("lme4"); skip_if_not_installed("psych")
  r <- three_cut_ratings(); a <- agreement(angoff(r))
  for (k in 1:3) {
    ir <- irr::icc(r[[k]], model = "twoway", type = "agreement", unit = "single")$value
    ps <- psych::ICC(r[[k]], lmer = FALSE)$results$ICC[c(2, 5)]
    expect_equal(a$icc_single[k], ir); expect_equal(c(a$icc_single[k], a$icc_average[k]), ps)
    d <- data.frame(y = as.vector(r[[k]]), i = factor(row(r[[k]])), p = factor(col(r[[k]])))
    v <- as.data.frame(lme4::VarCorr(lme4::lmer(y ~ 1 + (1 | i) + (1 | p), d)))
    expect_equal(a$var_item[k], v$vcov[v$grp == "i"], tolerance = 1e-3)
    expect_equal(a$var_panelist[k], v$vcov[v$grp == "p"], tolerance = 1e-3)
  }
})
test_that("the items-fixed error equals SD over root J and items-random is larger", {
  x <- angoff(three_cut_ratings()); a <- agreement(x)
  expect_equal(a$se_items_fixed, x$cuts$se); expect_true(all(a$se_items_random > x$cuts$se))
})
test_that("panelist table reports influence on the cut", {
  r <- three_cut_ratings(); p <- panelist_summary(angoff(r))
  one <- p[p$cut == "basic" & p$panelist == "p1", ]
  cs <- colSums(r$basic)
  expect_equal(one$influence, mean(cs) - mean(cs[-1]))
  expect_equal(one$r_panel, cor(r$basic[, 1], rowMeans(r$basic[, -1])))
})
test_that("a panelist who follows the item model has consistency 1", {
  it <- irt_items(data.frame(item = paste0("i", 1:20), a = 1, b = seq(-2, 2, length.out = 20)), D = 1)
  P <- sapply(c(A = 0, B = .5), function(t) plogis(t - seq(-2, 2, length.out = 20)))
  rownames(P) <- paste0("i", 1:20); P <- cbind(P, C = rev(P[, 1]))
  p <- panelist_summary(angoff(P), items = it)
  expect_equal(p$consistency[1:2], c(1, 1), tolerance = 1e-5); expect_lt(p$consistency[3], .6)
})
test_that("items with wide disagreement are flagged", {
  m <- cbind(a = c(.5, .1), b = c(.5, .9)); i <- item_summary(angoff(m))
  expect_equal(i$flag, c(FALSE, TRUE))
})
test_that("round change reports movement and spread", {
  xs <- lapply(1:3, function(r) { d <- forward_ela3[forward_ela3$round == r, ]
    rownames(d) <- d$panelist; bookmark(d[4:6], forward_ela3_booklet) })
  ch <- round_change(xs)
  a <- ch[ch$cut == "page_approaching", ]
  expect_equal(a$estimate, c(1502, 1502, 1511)); expect_equal(a$change, c(NA, 0, 9))
  expect_equal(a$moved, c(NA, 7, 11))
})
test_that("panelist bootstrap SE approaches the analytic SE of a mean", {
  x <- angoff(three_cut_ratings()); set.seed(6)
  b <- boot_cuts(x, R = 4000)
  expect_equal(b$se, x$cuts$se * sqrt(9 / 10), tolerance = .04)
})
test_that("comparison table lines up methods on the raw score scale", {
  s <- sim_scores(); r <- three_cut_ratings(50)
  t <- compare_cuts(Angoff = angoff(r), Hofstee = hofstee(s, 15, 35, 5, 60, levels = "basic"), scores = s)
  expect_equal(nrow(t), 4); expect_true(all(c("method", "cut", "raw", "at_or_above") %in% names(t)))
})
