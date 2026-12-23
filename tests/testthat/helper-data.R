sim_scores <- function(n = 4000, seed = 1) {
  set.seed(seed)
  stats::rbinom(n, 50, stats::plogis(stats::rnorm(n, 0.3, 0.8)))
}
# A complete three-cut Angoff data set in list form (items x panelists).
three_cut_ratings <- function(I = 40, J = 10, seed = 2) {
  set.seed(seed)
  b <- stats::rnorm(I); sev <- stats::rnorm(J, 0, 0.25)
  lapply(c(basic = -0.8, proficient = 0.2, advanced = 1.2), function(t0) {
    m <- outer(b, sev, function(b, s) stats::plogis(t0 + s - b))
    m[] <- stats::plogis(stats::qlogis(m) + stats::rnorm(I * J, 0, 0.3))
    dimnames(m) <- list(paste0("i", 1:I), paste0("p", 1:J)); m
  })
}
cb_items <- function() {
  i <- utils::read.csv(testthat::test_path("cizek_bunch_items.csv"))
  w <- stats::reshape(i[c("item", "step", "b")], idvar = "item", timevar = "step", direction = "wide")
  names(w) <- c("item", "b1", "b2", "b3", "b4")
  w$model <- "GPCM"; w$a <- 1
  irt_items(w, D = 1)
}
cb_pages <- function() {
  b <- utils::read.csv(testthat::test_path("cizek_bunch_bookmarks.csv"))
  as.matrix(b[-1])
}
