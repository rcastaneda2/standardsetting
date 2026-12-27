#' Cut score objects
#'
#' Every method in the package returns an object of class `cutscores`. It holds
#' one row per cut, from the lowest performance level boundary to the highest,
#' plus the panelist-level cuts when the method has them, so that all cuts from
#' one panel can be analysed together.
#'
#' @section Components:
#' \describe{
#'   \item{`cuts`}{Data frame with `cut`, `estimate`, `se`, `lower`, `upper`, `sd` and `n`.}
#'   \item{`panelist`}{Panelists by cuts matrix, or `NULL`.}
#'   \item{`vcov`}{Covariance matrix of the cut estimates, or `NULL`.}
#'   \item{`scale`}{`"raw"`, `"theta"` or `"score"` (the scale of the scores supplied).}
#'   \item{`raw`}{Raw score equivalents for cuts set on the theta scale, or `NULL`.}
#'   \item{`details`}{Method-specific results.}
#' }
#'
#' @param object,x A `cutscores` object.
#' @param parm Cuts to include, by name or position.
#' @param level Confidence level.
#' @param digits Digits to print.
#' @param row.names,optional,... Passed to or from other methods.
#' @return `coef()` returns the named cut scores, `vcov()` their covariance
#'   matrix, `confint()` a matrix of limits, and `as.data.frame()` the `cuts`
#'   table with method and scale. `print()` returns `x` invisibly.
#' @name cutscores
#' @examples
#' x <- angoff(angoff3)
#' coef(x)
#' vcov(x)
#' confint(x, level = 0.90)
NULL

# Median SE factor under normality, sqrt(pi / 2) = 1.2533.
center_factor <- function(center) if (center == "median") sqrt(pi / 2) else 1

# Covariance matrix of the panel centre. Panelists are independent, or
# clustered in discussion tables. With equal tables the clustered form equals
# the covariance of the table means over the number of tables.
panel_vcov <- function(panelist, center = "mean", table = NULL) {
  J <- nrow(panelist)
  units <- if (is.null(table)) seq_len(J) else as.character(table)
  G <- length(unique(units))
  if (G < 2) return(matrix(NA_real_, ncol(panelist), ncol(panelist),
                           dimnames = rep(list(colnames(panelist)), 2)))
  dev <- sweep(panelist, 2, colMeans(panelist))
  tot <- rowsum(dev, units)
  v <- crossprod(tot) * G / (G - 1) / J^2 * center_factor(center)^2
  dimnames(v) <- rep(list(colnames(panelist)), 2)
  v
}

# Two-sided t critical value. NA when there are no degrees of freedom.
t_crit <- function(conf, df) {
  check_conf(conf)
  if (is.finite(df) && df < 1) NA_real_ else stats::qt(1 - (1 - conf) / 2, df)
}
check_conf <- function(conf) {
  if (!is.numeric(conf) || length(conf) != 1 || is.na(conf) || conf <= 0 || conf >= 1) {
    stop("The confidence level must be one number between 0 and 1, such as 0.95.", call. = FALSE)
  }
  invisible(conf)
}

new_cutscores <- function(method, scale, estimate, se = NA_real_, df = Inf, levels = NULL,
                          panelist = NULL, vcov = NULL, sd = NA_real_, n = NA_integer_,
                          conf = 0.95, raw = NULL, ..., details = list()) {
  K <- length(estimate)
  levels <- levels %||% names(estimate) %||% if (K == 1) "cut" else paste0("cut", seq_len(K))
  if (length(levels) != K || anyDuplicated(levels)) {
    stop("`levels` needs one distinct label per cut.", call. = FALSE)
  }
  estimate <- unname(estimate)
  t <- t_crit(conf, df)
  se <- rep_len(unname(se), K)
  cuts <- data.frame(cut = levels, estimate = estimate, se = se,
                     lower = estimate - t * se, upper = estimate + t * se,
                     sd = rep_len(unname(sd), K), n = rep_len(unname(n), K))
  structure(c(list(method = method, scale = scale, levels = levels, cuts = cuts,
                   panelist = panelist, vcov = vcov, df = df, conf = conf, raw = raw,
                   details = details), list(...)), class = "cutscores")
}

# Build the object from a panelists x cuts matrix.
from_panel <- function(method, scale, panelist, center, table, conf, ...) {
  if (!is.null(table)) {
    if (length(table) != nrow(panelist) || anyNA(table)) {
      stop("`table` needs one value per panelist.", call. = FALSE)
    }
  }
  est <- apply(panelist, 2, if (center == "median") stats::median else mean)
  v <- panel_vcov(panelist, center, table)
  G <- if (is.null(table)) nrow(panelist) else length(unique(table))
  new_cutscores(method, scale, est, sqrt(diag(v)), df = G - 1, levels = colnames(panelist),
                panelist = panelist, vcov = v, conf = conf, n = nrow(panelist),
                sd = if (nrow(panelist) > 1) apply(panelist, 2, stats::sd) else NA_real_,
                center = center, table = table, ...)
}

`%||%` <- function(a, b) if (is.null(a)) b else a

check_cutscores <- function(x) {
  if (!inherits(x, "cutscores")) stop("Expected a `cutscores` object.", call. = FALSE)
  invisible(x)
}
need_panel <- function(x) {
  check_cutscores(x)
  if (is.null(x$panelist)) {
    stop("This needs panelist-level cuts, which the ", x$method, " method does not have.", call. = FALSE)
  }
  invisible(x)
}

#' @rdname cutscores
#' @export
coef.cutscores <- function(object, ...) stats::setNames(object$cuts$estimate, object$levels)

#' @rdname cutscores
#' @export
vcov.cutscores <- function(object, ...) object$vcov

#' @rdname cutscores
#' @export
confint.cutscores <- function(object, parm = object$levels, level = object$conf, ...) {
  t <- t_crit(level, object$df)
  a <- (1 - level) / 2
  e <- object$cuts
  m <- cbind(e$estimate - t * e$se, e$estimate + t * e$se)
  dimnames(m) <- list(e$cut, paste(format(100 * c(a, 1 - a), trim = TRUE, digits = 3), "%"))
  m[parm, , drop = FALSE]
}

#' @rdname cutscores
#' @export
as.data.frame.cutscores <- function(x, row.names = NULL, optional = FALSE, ...) {
  data.frame(method = x$method, scale = x$scale, x$cuts, row.names = row.names)
}

#' @rdname cutscores
#' @export
print.cutscores <- function(x, digits = 3, ...) {
  cat(x$method, " cut score", if (length(x$levels) > 1) "s", " on the ", x$scale, " scale\n", sep = "")
  if (!is.null(x$panelist)) {
    cat(nrow(x$panelist), " panelists", if (!is.null(x$table)) paste0(" in ", length(unique(x$table)), " tables"),
        ", panel ", x$center, "\n", sep = "")
  }
  if (isTRUE(x$n_missing > 0)) cat(x$n_missing, "missing ratings were filled\n")
  cat("\n")
  tab <- x$cuts
  if (!is.null(x$raw)) tab$raw <- x$raw$estimate
  num <- vapply(tab, is.numeric, NA)
  tab[num] <- lapply(tab[num], round, digits)
  print(tab[, !vapply(tab, function(v) all(is.na(v)), NA), drop = FALSE], row.names = FALSE)
  if (isTRUE(x$pooled)) cat("\nReversed cuts were pooled; SEs are those of the pooled average.\n")
  else if (is.unsorted(stats::na.omit(x$cuts$estimate))) cat("\nThe cuts are not in increasing order. See order_check().\n")
  invisible(x)
}
