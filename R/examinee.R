#' Contrasting groups cut scores
#'
#' Judges sort examinees into ordered performance levels without seeing their
#' scores. With K levels there are K - 1 cuts, each separating the levels below
#' a boundary from those above it.
#'
#' `"misclassification"` picks the observed score that minimises the cost of
#' misplaced examinees; ties go to the middle of the equally good scores.
#' `"logistic"` finds the score at which the chance of belonging above the
#' boundary balances the two costs, which is .50 when they are equal. Both
#' depend on the size of the groups, so the judged sample should mirror the
#' population.
#'
#' @param scores Examinee scores.
#' @param group Judged level of each examinee. Other values are ignored.
#' @param levels Performance levels from lowest to highest.
#' @param method See Details.
#' @param false_pass_cost Cost of placing an examinee too high relative to too
#'   low.
#' @param compare `"all"` uses every examinee at each boundary, which keeps the
#'   misclassification cuts in order. `"adjacent"` uses only the two levels
#'   next to the boundary.
#' @param conf Confidence level.
#' @return A [cutscores] object. Use [boot_cuts()] for standard errors.
#'   `details` gives the proportions passed and failed in error.
#' @references Livingston, S. A., & Zieky, M. J. (1982). *Passing scores*.
#'   Educational Testing Service.
#' @examples
#' contrasting_groups(exam_scores$score, exam_scores$level,
#'                    levels = c("Below", "Basic", "Proficient", "Advanced"))
#' @export
contrasting_groups <- function(scores, group, levels, method = c("misclassification", "logistic"),
                               false_pass_cost = 1, compare = c("all", "adjacent"), conf = 0.95) {
  method <- match.arg(method); compare <- match.arg(compare)
  if (length(scores) != length(group)) stop("`scores` and `group` must have the same length.", call. = FALSE)
  ok <- !is.na(scores) & group %in% levels
  s <- scores[ok]; g <- match(group[ok], levels); K <- length(levels)
  if (K < 2 || length(unique(g)) < K) stop("Every level needs at least one examinee, with at least two levels.", call. = FALSE)
  res <- vapply(seq_len(K - 1), function(k) {
    use <- if (compare == "all") rep(TRUE, length(g)) else g %in% c(k, k + 1)
    x <- s[use]; up <- g[use] > k
    if (method == "logistic") {
      cf <- stats::coef(suppressWarnings(stats::glm(up ~ x, family = stats::binomial())))
      cut <- (log(false_pass_cost) - cf[[1]]) / cf[[2]]
      if (!is.finite(cut) || cf[[2]] <= 0) stop("Higher levels do not score higher at boundary ", k, ".", call. = FALSE)
    } else {
      cand <- sort(unique(c(x, max(x) + 1)))
      cost <- vapply(cand, function(z) false_pass_cost * sum(!up & x >= z) + sum(up & x < z), 0)
      best <- cand[cost == min(cost)]
      cut <- best[ceiling(length(best) / 2)]
    }
    c(cut, mean(x[!up] >= cut), mean(x[up] < cut), length(x))
  }, numeric(4))
  lab <- if (K == 2) "cut" else levels[-1]
  refit <- function(i) coef(contrasting_groups(scores[i], group[i], levels, method, false_pass_cost, compare))
  new_cutscores("Contrasting groups", "score", res[1, ], levels = lab, n = res[4, ], conf = conf,
                refit = refit, n_examinees = length(scores),
                details = list(false_pass = res[2, ], false_fail = res[3, ], method = method))
}

#' Borderline group and borderline regression cut scores
#'
#' `borderline_group()` takes the median score of the examinees judged to be on
#' each borderline. `borderline_regression()` regresses scores on a global
#' rating and reads off the expected score at each borderline rating, as is
#' common for performance examinations.
#'
#' @param scores Examinee scores.
#' @param group Judged group of each examinee.
#' @param levels Borderline labels in `group`, from lowest cut to highest.
#' @param rating Numeric global rating of each examinee.
#' @param borderline Named vector of ratings that define each borderline.
#' @param conf Confidence level.
#' @return A [cutscores] object. The borderline group SE is that of a median
#'   under normality; the regression SE is that of the fitted mean.
#' @references Livingston, S. A., & Zieky, M. J. (1982). *Passing scores*.
#'   Educational Testing Service.
#' @examples
#' set.seed(1)
#' rating <- sample(1:5, 200, replace = TRUE)
#' score <- 10 + 4 * rating + rnorm(200, 0, 3)
#' borderline_regression(score, rating, c(pass = 2, honours = 4))
#' @export
borderline_group <- function(scores, group, levels, conf = 0.95) {
  g <- lapply(levels, function(l) scores[group %in% l & !is.na(scores)])
  if (any(lengths(g) == 0)) stop("Every borderline label needs at least one examinee.", call. = FALSE)
  s <- vapply(g, stats::sd, 0)
  new_cutscores("Borderline group", "score", vapply(g, stats::median, 0), sqrt(pi / 2) * s / sqrt(lengths(g)),
                levels = levels, sd = s, n = lengths(g), conf = conf, n_examinees = length(scores),
                refit = function(i) coef(borderline_group(scores[i], group[i], levels)))
}

#' @rdname borderline_group
#' @export
borderline_regression <- function(scores, rating, borderline, conf = 0.95) {
  d <- data.frame(s = scores, r = rating); d <- d[stats::complete.cases(d), ]
  fit <- stats::lm(s ~ r, d)
  p <- stats::predict(fit, data.frame(r = unname(borderline)), se.fit = TRUE)
  X <- cbind(1, unname(borderline))
  new_cutscores("Borderline regression", "score", unname(p$fit), unname(p$se.fit), df = p$df,
                levels = names(borderline), vcov = X %*% stats::vcov(fit) %*% t(X), n = nrow(d), conf = conf,
                n_examinees = length(scores), details = list(r_squared = summary(fit)$r.squared, fit = fit),
                refit = function(i) coef(borderline_regression(scores[i], rating[i], borderline)))
}
