#' Agreement among panelists
#'
#' Intraclass correlations and generalizability analysis of the item ratings,
#' for each cut.
#'
#' `icc_single` and `icc_average` are ICC(2,1) and ICC(2,k) for absolute
#' agreement (Shrout & Fleiss, 1979). They describe how alike panelists' item
#' ratings are, not how precise the cut is. For that, `se_items_fixed` treats
#' the test form as given and equals the SD of the panelists' cuts over the
#' root of their number. `se_items_random` adds the variation from sampling
#' items (Brennan & Lockwood, 1980) and applies when the cut should carry over
#' to other forms.
#'
#' @param x An [angoff()] result.
#' @return Data frame with one row per cut: ICCs, variance components for items,
#'   panelists and the residual, and the two SEs. Negative variance estimates
#'   are set to zero.
#' @references
#' Brennan, R. L., & Lockwood, R. E. (1980). A comparison of the Nedelsky and
#' Angoff cutting score procedures using generalizability theory. *Applied
#' Psychological Measurement, 4*(2), 219-240.
#'
#' Shrout, P. E., & Fleiss, J. L. (1979). Intraclass correlations: Uses in
#' assessing rater reliability. *Psychological Bulletin, 86*(2), 420-428.
#' @examples
#' agreement(angoff(angoff3))
#' @export
agreement <- function(x) {
  need_ratings(x)
  rows <- lapply(x$ratings, function(m) {
    n <- nrow(m); k <- ncol(m)
    if (n < 2 || k < 2) stop("Agreement needs at least two items and two panelists.", call. = FALSE)
    g <- mean(m)
    ssi <- k * sum((rowMeans(m) - g)^2); ssp <- n * sum((colMeans(m) - g)^2)
    msi <- ssi / (n - 1); msp <- ssp / (k - 1)
    mse <- (sum((m - g)^2) - ssi - ssp) / ((n - 1) * (k - 1))
    vi <- max(0, (msi - mse) / k); vp <- max(0, (msp - mse) / n)
    data.frame(icc_single = (msi - mse) / (msi + (k - 1) * mse + k * (msp - mse) / n),
               icc_average = (msi - mse) / (msi + (msp - mse) / n),
               var_item = vi, var_panelist = vp, var_residual = mse,
               se_items_fixed = sqrt(n * msp / k),
               se_items_random = n * sqrt(vi / n + vp / k + mse / (n * k)))
  })
  data.frame(cut = x$levels, do.call(rbind, rows), row.names = NULL)
}
need_ratings <- function(x) {
  check_cutscores(x)
  if (is.null(x$ratings)) stop("This needs item ratings from angoff().", call. = FALSE)
  invisible(x)
}

safe_cor <- function(a, b) {
  if (length(a) < 3 || stats::sd(a) == 0 || stats::sd(b) == 0) NA_real_ else stats::cor(a, b)
}

#' Panelist and item diagnostics
#'
#' `panelist_summary()` shows how each panelist relates to the panel, and
#' `item_summary()` which items the panel disagrees about. Both are meant to
#' prompt discussion between rounds. Neither is a rule for removing anyone.
#'
#' `consistency` compares each panelist's ratings with the item probabilities
#' at the theta implied by their own cut, following van der Linden (1982). If
#' E is the mean absolute difference and M the largest value it could take,
#' the index is (M - E) / M: 1 means the ratings follow the item model exactly.
#' For polytomous items it uses expected scores.
#'
#' @param x A [cutscores] object with panelist cuts. `item_summary()` needs an
#'   [angoff()] result.
#' @param items Optional [irt_items()] object covering the rated items.
#' @param sd_flag Flag items whose ratings have an SD above this share of the
#'   item maximum.
#' @return `panelist_summary()`: one row per panelist and cut with their
#'   `estimate`, its distance `z` from the panel mean in SDs, `influence` (how
#'   far the panel cut moves because of them) and, for Angoff ratings,
#'   `r_panel` (correlation with the mean of the others) and `rmsd` (typical
#'   difference from the others). `item_summary()`: one row per item and cut.
#' @references van der Linden, W. J. (1982). A latent trait method for
#'   determining intrajudge inconsistency in the Angoff and Nedelsky techniques
#'   of standard setting. *Journal of Educational Measurement, 19*(4), 295-308.
#' @examples
#' x <- angoff(angoff3)
#' panelist_summary(x)
#' subset(item_summary(x), flag)
#' @export
panelist_summary <- function(x, items = NULL) {
  need_panel(x)
  ctr <- if (identical(x$center, "median")) stats::median else mean
  J <- nrow(x$panelist)
  if (!is.null(items)) {
    need_ratings(x)
    idx <- match(rownames(x$ratings[[1]]), items$names)
    if (anyNA(idx)) stop("`items` must cover every rated item, matched by name.", call. = FALSE)
    items$items <- items$items[idx]; items$max_points <- items$max_points[idx]
  }
  rows <- lapply(seq_along(x$levels), function(k) {
    v <- x$panelist[, k]
    d <- data.frame(cut = x$levels[k], panelist = rownames(x$panelist), estimate = unname(v),
                    z = unname(if (J > 1 && stats::sd(v) > 0) (v - mean(v)) / stats::sd(v) else NA_real_),
                    influence = if (J > 1) vapply(seq_len(J), function(j) ctr(v) - ctr(v[-j]), 0) else NA_real_)
    if (!is.null(x$ratings)) {
      m <- x$ratings[[k]]
      rest <- function(j) rowMeans(m[, -j, drop = FALSE])
      d$r_panel <- if (J > 1) vapply(seq_len(J), function(j) safe_cor(m[, j], rest(j)), 0) else NA_real_
      d$rmsd <- if (J > 1) vapply(seq_len(J), function(j) sqrt(mean((m[, j] - rest(j))^2)), 0) else NA_real_
      if (!is.null(items)) {
        d$consistency <- vapply(seq_len(J), function(j) {
          th <- theta_from_raw(v[j], items)
          if (is.na(th)) return(NA_real_)
          p <- vapply(items$items, function(i) sum(p_at_least(th, i)), 0)
          M <- mean(pmax(p, items$max_points - p))
          (M - mean(abs(m[, j] - p))) / M
        }, 0)
      }
    }
    d
  })
  do.call(rbind, rows)
}

#' @rdname panelist_summary
#' @export
item_summary <- function(x, sd_flag = 0.15) {
  need_ratings(x)
  rows <- lapply(seq_along(x$levels), function(k) {
    m <- x$ratings[[k]]
    s <- if (ncol(m) > 1) apply(m, 1, stats::sd) else rep(NA_real_, nrow(m))
    data.frame(cut = x$levels[k], item = rownames(m), mean = unname(rowMeans(m)), sd = unname(s),
               min = unname(apply(m, 1, min)), max = unname(apply(m, 1, max)),
               flag = unname(!is.na(s) & s > sd_flag * x$max_points))
  })
  do.call(rbind, rows)
}

#' Change across rounds
#'
#' @param rounds List of [cutscores] objects, one per round in order, with the
#'   same cuts. Panelists are matched by name.
#' @return Data frame with one row per cut and round: the `estimate`, its
#'   `change` from the round before, `sd` and `range` of the panelists' cuts,
#'   `se`, and how many panelists `moved`.
#' @examples
#' rounds <- lapply(1:3, function(r) {
#'   d <- forward_ela3[forward_ela3$round == r, ]
#'   rownames(d) <- d$panelist
#'   bookmark(d[4:6], forward_ela3_booklet, table = d$table)
#' })
#' round_change(rounds)
#' @export
round_change <- function(rounds) {
  lapply(rounds, need_panel)
  lev <- rounds[[1]]$levels
  if (!all(vapply(rounds, function(x) identical(x$levels, lev), NA))) stop("Every round needs the same cuts.", call. = FALSE)
  labels <- names(rounds) %||% as.character(seq_along(rounds))
  rows <- lapply(lev, function(k) {
    est <- vapply(rounds, function(x) coef(x)[[k]], 0)
    moved <- vapply(seq_along(rounds), function(r) {
      if (r == 1) return(NA_integer_)
      a <- rounds[[r - 1]]$panelist[, k]; b <- rounds[[r]]$panelist[, k]
      both <- intersect(names(a), names(b))
      sum(abs(a[both] - b[both]) > 1e-10)
    }, 0L)
    data.frame(cut = k, round = labels, estimate = unname(est), change = c(NA, unname(diff(est))),
               sd = unname(vapply(rounds, function(x) stats::sd(x$panelist[, k]), 0)),
               range = unname(vapply(rounds, function(x) diff(range(x$panelist[, k])), 0)),
               se = unname(vapply(rounds, function(x) x$cuts$se[x$levels == k], 0)), moved = moved)
  })
  do.call(rbind, rows)
}

#' Bootstrap cut scores
#'
#' Resamples panelists, whole discussion tables, items, or both panelists and
#' items for test-centred methods, and examinees for examinee-centred methods.
#' All cuts are recomputed in each sample, so their covariance is kept.
#'
#' The panelist bootstrap is a little small in small panels: for a mean its
#' expected variance is (J - 1) / J times the usual estimate.
#'
#' @param x A [cutscores] object.
#' @param R Number of resamples.
#' @param unit What to resample. The default is tables when `x` has them,
#'   panelists when it has panelist cuts, and examinees otherwise.
#' @param conf Level of the percentile interval.
#' @return Data frame with `cut`, `estimate`, `se`, `lower`, `upper` and
#'   `reversed`, the share of resamples in which the cut fell below the one
#'   before it. The resampled cuts are in attribute `"replicates"`.
#' @examples
#' set.seed(1)
#' boot_cuts(angoff(angoff3), R = 200)
#' @export
boot_cuts <- function(x, R = 1000, unit = c("auto", "panelist", "table", "item", "both", "examinee"), conf = 0.95) {
  check_cutscores(x); unit <- match.arg(unit); check_conf(conf)
  if (!is.numeric(R) || length(R) != 1 || is.na(R) || R < 2) stop("`R` must be at least 2.", call. = FALSE)
  if (unit == "auto") {
    unit <- if (!is.null(x$table)) "table" else if (!is.null(x$panelist)) "panelist" else "examinee"
  }
  n_units <- switch(unit, panelist = , both = NROW(x$panelist), table = length(unique(x$table)), NA)
  if (!is.na(n_units) && n_units == 1) {
    stop("Resampling needs at least two ", if (unit == "table") "tables" else "panelists", ".", call. = FALSE)
  }
  ctr <- if (identical(x$center, "median")) stats::median else mean
  draw <- function(n) sample.int(n, n, replace = TRUE)
  one <- switch(unit,
    panelist = { need_panel(x); function() apply(x$panelist[draw(nrow(x$panelist)), , drop = FALSE], 2, ctr) },
    table = {
      if (is.null(x$table)) stop("`x` has no tables.", call. = FALSE)
      idx <- split(seq_len(nrow(x$panelist)), x$table)
      function() apply(x$panelist[unlist(idx[draw(length(idx))]), , drop = FALSE], 2, ctr)
    },
    item = , both = {
      need_ratings(x)
      function() {
        i <- draw(nrow(x$ratings[[1]])); J <- ncol(x$ratings[[1]])
        j <- if (unit == "both") draw(J) else seq_len(J)
        vapply(x$ratings, function(m) ctr(colSums(m[i, j, drop = FALSE])), 0)
      }
    },
    examinee = {
      if (is.null(x$refit)) stop("The ", x$method, " method has no examinee sample to resample.", call. = FALSE)
      function() tryCatch(x$refit(draw(x$n_examinees)), error = function(e) rep(NA_real_, length(x$levels)))
    })
  reps <- matrix(replicate(R, unname(one())), ncol = R)
  reps <- t(reps); colnames(reps) <- x$levels
  bad <- sum(!stats::complete.cases(reps))
  if (bad) warning(bad, " resamples could not be analysed and were dropped.", call. = FALSE)
  reps <- reps[stats::complete.cases(reps), , drop = FALSE]
  a <- (1 - conf) / 2
  q <- apply(reps, 2, stats::quantile, probs = c(a, 1 - a))
  K <- ncol(reps)
  out <- data.frame(cut = x$levels, estimate = x$cuts$estimate, se = unname(apply(reps, 2, stats::sd)),
                    lower = unname(q[1, ]), upper = unname(q[2, ]),
                    reversed = c(NA, if (K > 1) unname(colMeans(reps[, -1, drop = FALSE] < reps[, -K, drop = FALSE]))))
  attr(out, "replicates") <- reps
  out
}
