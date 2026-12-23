#' Distance between adjacent cuts
#'
#' The same panelists set every cut, so the cuts are correlated and the SE of a
#' gap cannot be found from the two SEs alone. This uses their covariance.
#'
#' @param x A [cutscores] object with at least two cuts and a covariance matrix.
#' @return Data frame with the `gap`, its `se`, confidence limits, and the
#'   correlation `r` between the two cuts.
#' @examples
#' cut_gaps(angoff(angoff3))
#' @export
cut_gaps <- function(x) {
  check_cutscores(x)
  K <- length(x$levels)
  if (K < 2 || is.null(x$vcov)) stop("Gaps need at least two cuts and their covariance.", call. = FALSE)
  lo <- seq_len(K - 1); hi <- lo + 1
  v <- x$vcov; d <- diag(v); cv <- v[cbind(lo, hi)]
  gap <- x$cuts$estimate[hi] - x$cuts$estimate[lo]
  se <- sqrt(pmax(0, d[hi] + d[lo] - 2 * cv))
  t <- stats::qt(1 - (1 - x$conf) / 2, x$df)
  data.frame(lower_cut = x$levels[lo], upper_cut = x$levels[hi], gap = gap, se = unname(se),
             lower = unname(gap - t * se), upper = unname(gap + t * se), r = unname(cv / sqrt(d[lo] * d[hi])))
}

#' Find and repair reversed cuts
#'
#' `order_check()` lists judgments that put a higher performance level below a
#' lower one: in the panel's cuts, in each panelist's cuts and, for Angoff
#' ratings, item by item. `order_cuts()` replaces reversed panel cuts by their
#' average (isotonic regression).
#'
#' A reversal is a reason to go back to the panel. Pooling is a fallback for
#' when that is not possible, and pooled cuts leave no examinees in the level
#' between them.
#'
#' @param x A [cutscores] object.
#' @return `order_check()` returns a list of data frames `panel`, `panelists`
#'   and `items`, each with the `lower` and `upper` cut involved and the
#'   (negative) `difference`. `order_cuts()` returns a [cutscores] object.
#' @examples
#' order_check(angoff(angoff3))$items
#' @export
order_check <- function(x) {
  check_cutscores(x)
  K <- length(x$levels)
  find <- function(m, id) {   # m: units x cuts
    out <- lapply(seq_len(K - 1), function(k) {
      d <- m[, k + 1] - m[, k]; i <- which(d < -1e-10)
      data.frame(id[i, , drop = FALSE], lower = rep(x$levels[k], length(i)),
                 upper = rep(x$levels[k + 1], length(i)), difference = d[i], row.names = NULL)
    })
    do.call(rbind, out)
  }
  if (K < 2) stop("Order needs at least two cuts.", call. = FALSE)
  panel <- find(t(x$cuts$estimate), data.frame(level = "panel"))[-1]
  pans <- if (!is.null(x$panelist)) find(x$panelist, data.frame(panelist = rownames(x$panelist)))
  items <- if (!is.null(x$ratings)) {
    r <- x$ratings[[1]]
    find(vapply(x$ratings, as.vector, numeric(length(r))),
         data.frame(item = rownames(r)[row(r)], panelist = colnames(r)[col(r)]))
  }
  list(panel = panel, panelists = pans, items = items)
}

#' @rdname order_check
#' @export
order_cuts <- function(x) {
  check_cutscores(x)
  e <- x$cuts$estimate
  if (anyNA(e)) stop("Some cuts are missing.", call. = FALSE)
  if (!is.unsorted(e)) return(x)
  fit <- stats::isoreg(e)$yf
  block <- cumsum(c(TRUE, diff(fit) > 1e-12))
  A <- outer(block, block, `==`) / tabulate(block)[block]
  x$cuts$estimate <- drop(A %*% e)
  if (!is.null(x$vcov)) {
    x$vcov <- structure(A %*% x$vcov %*% t(A), dimnames = dimnames(x$vcov))
    x$cuts$se <- sqrt(diag(x$vcov))
  } else x$cuts$se <- NA_real_
  ci <- confint(x); x$cuts$lower <- ci[, 1]; x$cuts$upper <- ci[, 2]
  if (!is.null(x$items)) x$raw <- data.frame(cut = x$levels, estimate = tcc(x$cuts$estimate, x$items), se = NA_real_)
  x$pooled <- TRUE
  x
}

round_cut <- function(k, rule = c("none", "nearest", "up", "down")) {
  switch(match.arg(rule), none = k, nearest = floor(k + 0.5), up = ceiling(k - 1e-9), down = floor(k + 1e-9))
}

# Cuts on the examinee score scale: raw equivalents when cuts are thetas.
score_cuts <- function(x) {
  if (!inherits(x, "cutscores")) return(x)
  if (!is.null(x$raw)) return(stats::setNames(x$raw$estimate, x$levels))
  if (x$scale == "booklet") stop("These cuts are on the booklet scale. Give `items` to bookmark() for raw scores.", call. = FALSE)
  coef(x)
}

#' Percentage of examinees in each performance level
#'
#' An examinee reaches a level when their score is at or above its cut.
#'
#' @param x A [cutscores] object, or a numeric vector of cuts in increasing
#'   order. Cuts on the theta scale are applied through their raw equivalents.
#' @param scores Examinee scores on the same scale.
#' @param levels Labels for the K + 1 levels, lowest first.
#' @param rounding Rounding rule applied to the cuts first.
#' @return Data frame with one row per level: the applied `cut`, `n`, `percent`
#'   and `at_or_above`, the cumulative percentage.
#' @examples
#' impact(c(basic = 12, proficient = 18), exam_scores$score, rounding = "up")
#' @export
impact <- function(x, scores, levels = NULL, rounding = c("none", "nearest", "up", "down")) {
  k <- round_cut(score_cuts(x), match.arg(rounding))
  scores <- clean_scores(scores)
  if (anyNA(k)) stop("Some cuts are missing.", call. = FALSE)
  if (is.unsorted(k)) stop("Cuts must be in increasing order. See order_check().", call. = FALSE)
  levels <- levels %||% c("below", names(k) %||% paste0("level", seq_along(k)))
  if (length(levels) != length(k) + 1) stop("`levels` needs one more label than there are cuts.", call. = FALSE)
  above <- c(100, 100 - pct_below(scores, k))
  pct <- above - c(above[-1], 0)
  data.frame(level = levels, cut = c(NA, unname(k)), n = as.integer(round(pct * length(scores) / 100)),
             percent = pct, at_or_above = above)
}

#' Compare cut scores from several methods
#'
#' @param ... Named [cutscores] objects whose cuts are raw scores, or have raw
#'   score equivalents.
#' @param scores Optional examinee scores.
#' @param rounding Rounding rule applied before computing impact.
#' @return Data frame with one row per method and cut.
#' @examples
#' compare_cuts(Angoff = angoff(angoff3),
#'              Contrasting = contrasting_groups(exam_scores$score, exam_scores$level,
#'                c("Below", "Basic", "Proficient", "Advanced")),
#'              scores = exam_scores$score)
#' @export
compare_cuts <- function(..., scores = NULL, rounding = c("none", "nearest", "up", "down")) {
  xs <- list(...); rounding <- match.arg(rounding)
  lapply(xs, check_cutscores)
  if (is.null(names(xs)) || any(names(xs) == "")) names(xs) <- vapply(xs, `[[`, "", "method")
  rows <- Map(function(x, nm) {
    k <- score_cuts(x)
    d <- data.frame(method = nm, cut = x$levels, raw = unname(k),
                    se = if (is.null(x$raw)) x$cuts$se else x$raw$se, applied = unname(round_cut(k, rounding)))
    if (!is.null(scores)) d$at_or_above <- 100 - pct_below(clean_scores(scores), d$applied)
    d
  }, xs, names(xs))
  d <- do.call(rbind, rows); rownames(d) <- NULL
  d
}
