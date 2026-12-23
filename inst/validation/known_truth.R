# Known-truth simulation. Run: Rscript inst/validation/known_truth.R
# Panelists draw borderline thetas around true values, with a severity that is
# shared by their three cuts, optional table effects, and rating noise on the
# logit scale. The target is the expected raw cut over panelists.
library(standardsetting)
set.seed(20261223)
R <- 2000; I <- 40; b <- qnorm(ppoints(I)); true <- c(low = -0.8, mid = 0.2, high = 1.2)
P <- function(t) plogis(1.7 * outer(b, t, function(b, t) t - b))
one <- function(J, tables, sd_table, noise = 0.4) {
  tab <- rep(seq_len(tables), length.out = J)
  sev <- rnorm(J, 0, 0.20) + rnorm(tables, 0, sd_table)[tab]
  r <- lapply(true, function(t0) {
    p <- P(t0 + sev + rnorm(J, 0, 0.10))
    m <- plogis(qlogis(p) + rnorm(I * J, 0, noise)); dimnames(m) <- list(1:I, 1:J); m
  })
  list(r = r, tab = tab)
}
target <- function(sd_table) {  # large-sample expected cuts
  big <- one(20000, 20000, sd_table); sapply(big$r, function(m) mean(colSums(m)))
}
run <- function(J, tables, sd_table) {
  mu <- target(sd_table)
  cover <- function(x) { ci <- confint(x); ci[, 1] <= mu & mu <= ci[, 2] }
  z <- replicate(R, {
    d <- one(J, tables, sd_table)
    x <- angoff(d$r); y <- angoff(d$r, table = d$tab)
    g <- cut_gaps(x); gt <- diff(mu)
    ind <- sqrt(x$cuts$se[-1]^2 + x$cuts$se[-3]^2); tq <- qt(.975, J - 1)
    c(bias = mean(coef(x) - mu), est = coef(x)[[2]], se = x$cuts$se[2], se_tab = y$cuts$se[2],
      cov = mean(cover(x)), cov_tab = mean(cover(y)),
      gap = g$gap[1], gap_se = g$se[1], gap_cov = mean(g$lower <= gt & gt <= g$upper),
      gap_se_ind = ind[1], gap_cov_ind = mean(abs(g$gap - gt) <= tq * ind))
  })
  m <- rowMeans(z)
  data.frame(J = J, tables = tables, sd_table = sd_table, bias = m["bias"],
             true_se = sd(z["est", ]), mean_se = sqrt(mean(z["se", ]^2)), mean_se_table = sqrt(mean(z["se_tab", ]^2)),
             coverage = m["cov"], coverage_table = m["cov_tab"],
             gap_true_se = sd(z["gap", ]), gap_se = sqrt(mean(z["gap_se", ]^2)), gap_se_if_independent = sqrt(mean(z["gap_se_ind", ]^2)),
             gap_coverage = m["gap_cov"], gap_coverage_if_independent = m["gap_cov_ind"], row.names = NULL)
}
grid <- list(c(12, 12, 0), c(12, 3, 0.20), c(24, 6, 0.20))
res <- do.call(rbind, parallel::mclapply(grid, function(g) run(g[1], g[2], g[3]), mc.cores = 3))

# Percent, yes/no and Bookmark answers from the same noise-free borderline
# thetas. The target is the raw score at the true theta.
items <- irt_items(data.frame(item = 1:I, a = 1, b = b), D = 1.7)
bk <- ordered_booklet(items, 2 / 3)
th <- outer(rnorm(4000, 0, 0.20), true, `+`)
meth <- data.frame(cut = names(true), target = tcc(true, items),
  percent = colMeans(matrix(tcc(as.vector(th), items), ncol = 3)),
  yes_no = colMeans(matrix(colSums(P(as.vector(th)) >= 0.5), ncol = 3)),
  bookmark = tcc(colMeans(matrix(bk$location[pmax(1, findInterval(as.vector(th), bk$location))], ncol = 3)), items))
out <- commandArgs(TRUE); out <- if (length(out)) out[1] else "."
write.csv(res, file.path(out, "known_truth_se.csv"), row.names = FALSE)
write.csv(meth, file.path(out, "known_truth_methods.csv"), row.names = FALSE)
print(res, digits = 3); print(meth, digits = 4, row.names = FALSE)
