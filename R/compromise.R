# Where a falling line meets the rising curve of percent failing.
# fail(k) = 100 * P(score < k) is constant between observed scores, so the
# crossing is found exactly: either inside a flat stretch or at a jump.
cross_fail <- function(scores, line, inverse) {
  s <- sort(unique(scores))
  f <- 100 * c(0, cumsum(tabulate(match(scores, s))) / length(scores))
  ends <- c(s, Inf); starts <- c(-Inf, s)
  i <- which(f >= line(ends))[1]
  max(inverse(f[i]), starts[i])
}
clean_scores <- function(scores) {
  scores <- scores[!is.na(scores)]
  if (!is.numeric(scores) || !length(scores)) stop("`scores` must contain numbers.", call. = FALSE)
  scores
}
pct_below <- function(scores, k) vapply(unname(k), function(z) 100 * mean(scores < z), 0)

# Delete-one-panelist jackknife.
jackknife_vcov <- function(J, f) {
  v <- do.call(rbind, lapply(seq_len(J), f))
  (J - 1) / J * crossprod(sweep(v, 2, colMeans(v)))
}

#' Hofstee cut scores
#'
#' Finds where the line from (lowest cut, highest fail rate) to (highest cut,
#' lowest fail rate) meets the observed percentage of examinees below each
#' score. With several cuts, "fail" means "below this cut".
#'
#' The four limits can be single panel values, one per cut, or matrices of
#' panelists by cuts. With matrices the panel means are used and a jackknife
#' over panelists supplies standard errors.
#'
#' @param scores Examinee scores.
#' @param min_cut,max_cut Lowest and highest acceptable cut, on the scale of
#'   `scores`.
#' @param min_fail,max_fail Lowest and highest acceptable percentage below the
#'   cut.
#' @param levels Labels for the cuts.
#' @param conf Confidence level for the limits.
#' @return A [cutscores] object. `details` holds `fail`, the percentage on the
#'   line at the cut, and `observed_fail`, the percentage actually below it. A
#'   cut is `NA`, with a warning, when the line and the curve do not cross
#'   inside the panel's limits.
#' @references Hofstee, W. K. B. (1983). The case for compromise in educational
#'   selection and grading. In S. B. Anderson & J. S. Helmick (Eds.), *On
#'   educational testing* (pp. 109-127). Jossey-Bass.
#' @examples
#' hofstee(exam_scores$score, min_cut = 15, max_cut = 25, min_fail = 10, max_fail = 50)
#' @export
hofstee <- function(scores, min_cut, max_cut, min_fail, max_fail, levels = NULL, conf = 0.95) {
  scores <- clean_scores(scores)
  lim <- list(min_cut, max_cut, min_fail, max_fail)
  panel <- all(vapply(lim, function(z) !is.null(dim(z)), NA))
  if (panel) {
    lim <- lapply(lim, as.matrix); J <- nrow(lim[[1]]); levels <- levels %||% colnames(lim[[1]])
    if (any(vapply(lim, function(z) !identical(dim(z), dim(lim[[1]])), NA))) stop("The four limits must have the same size.", call. = FALSE)
    m <- lapply(lim, colMeans)
  } else m <- lim
  if (length(unique(lengths(m))) != 1) stop("Give each limit one value per cut.", call. = FALSE)
  if (anyNA(unlist(m)) || any(m[[1]] >= m[[2]]) || any(m[[3]] >= m[[4]])) {
    stop("Each highest value must exceed the lowest.", call. = FALSE)
  }
  solve1 <- function(m) mapply(function(k0, k1, f0, f1) {
    b <- (f0 - f1) / (k1 - k0)
    k <- cross_fail(scores, function(k) f1 + b * (k - k0), function(f) k0 + (f - f1) / b)
    if (k < k0 || k > k1) NA_real_ else k
  }, m[[1]], m[[2]], m[[3]], m[[4]])
  est <- solve1(m)
  if (anyNA(est)) warning("The Hofstee line does not cross the score distribution inside the panel's limits.", call. = FALSE)
  v <- if (panel && J > 1) jackknife_vcov(J, function(j) solve1(lapply(lim, function(z) colMeans(z[-j, , drop = FALSE]))))
  new_cutscores("Hofstee", "score", est, if (is.null(v)) NA else sqrt(diag(v)),
                df = if (is.null(v)) Inf else J - 1, levels = levels, vcov = v, conf = conf,
                n = if (panel) J else NA,
                details = list(fail = unname(m[[4]] + (m[[3]] - m[[4]]) * (est - m[[1]]) / (m[[2]] - m[[1]])),
                               observed_fail = pct_below(scores, est), limits = m))
}

#' Beuk cut scores
#'
#' Each panelist gives a cut score and the pass rate they expect. A line
#' through the panel means, with slope `sd(pass) / sd(cut)`, is followed until
#' it meets the observed pass rates. The more the panel agrees on the cut
#' relative to the pass rate, the less the cut moves.
#'
#' @param scores Examinee scores.
#' @param cuts Panelists' cuts on the scale of `scores`: a vector, or a
#'   panelists by cuts matrix.
#' @param pass_rates Expected percentages at or above each cut, in the same
#'   shape as `cuts`.
#' @param levels Labels for the cuts.
#' @param conf Confidence level for the limits.
#' @return A [cutscores] object with jackknife standard errors over panelists.
#'   `details` holds `slope`, the panel means and `pass`, the pass rate on the
#'   line at the cut.
#' @references
#' Beuk, C. H. (1984). A method for reaching a compromise between absolute and
#' relative standards in examinations. *Journal of Educational Measurement,
#' 21*(2), 147-152.
#'
#' Mills, C. N., & Melican, G. J. (1987). *A preliminary investigation of three
#' compromise methods for establishing cut-off scores* (RR-87-14). ETS.
#' @examples
#' beuk(exam_scores$score, cuts = c(20, 22, 19, 23), pass_rates = c(60, 50, 65, 55))
#' @export
beuk <- function(scores, cuts, pass_rates, levels = NULL, conf = 0.95) {
  scores <- clean_scores(scores)
  cuts <- as.matrix(cuts); pass_rates <- as.matrix(pass_rates)
  if (!identical(dim(cuts), dim(pass_rates)) || nrow(cuts) < 2) {
    stop("`cuts` and `pass_rates` must match in size and cover at least two panelists.", call. = FALSE)
  }
  if (anyNA(cuts) || anyNA(pass_rates)) stop("Panelist answers cannot be missing.", call. = FALSE)
  levels <- levels %||% colnames(cuts)
  one <- function(k, p) {
    mk <- mean(k); mp <- mean(p); sk <- stats::sd(k); sp <- stats::sd(p)
    if (sk == 0 && sp == 0) return(NA_real_)
    if (sk == 0) return(mk)
    b <- sp / sk
    cross_fail(scores, function(k) if (b == 0) rep(100 - mp, length(k)) else 100 - (mp + b * (k - mk)),
               function(f) if (b == 0) -Inf else mk + (100 - f - mp) / b)
  }
  all_cuts <- function(keep) vapply(seq_len(ncol(cuts)), function(h) one(cuts[keep, h], pass_rates[keep, h]), 0)
  J <- nrow(cuts); est <- all_cuts(seq_len(J))
  if (anyNA(est)) stop("The panelists agree on both the cut and the pass rate, so the Beuk line is undefined. ",
                       "Their common answer is the standard.", call. = FALSE)
  v <- if (J > 2) jackknife_vcov(J, function(j) all_cuts(-j))
       else jackknife_vcov(J, function(j) cuts[-j, ])
  slope <- apply(pass_rates, 2, stats::sd) / apply(cuts, 2, stats::sd)
  new_cutscores("Beuk", "score", est, sqrt(diag(v)), df = J - 1, levels = levels, vcov = v, conf = conf, n = J,
                details = list(slope = unname(slope), mean_cut = unname(colMeans(cuts)), mean_pass = unname(colMeans(pass_rates)),
                               pass = unname(colMeans(pass_rates) + slope * (est - colMeans(cuts))),
                               observed_pass = 100 - pct_below(scores, est)))
}
