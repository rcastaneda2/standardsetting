cut_colours <- c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#56B4E9", "#E69F00")

#' Plot cut scores
#'
#' `type = "panelists"` shows each panelist's cuts with the panel cut and its
#' confidence limits. `type = "scores"` draws the cuts on the distribution of
#' examinee scores.
#'
#' @param x A [cutscores] object.
#' @param type What to draw.
#' @param scores Examinee scores, for `type = "scores"`.
#' @param ... Passed to [graphics::plot.default()] or [graphics::hist()].
#' @return `x`, invisibly.
#' @examples
#' plot(angoff(angoff3))
#' plot(angoff(angoff3), type = "scores", scores = exam_scores$score)
#' @export
plot.cutscores <- function(x, type = c("panelists", "scores"), scores = NULL, ...) {
  type <- match.arg(type)
  K <- length(x$levels); col <- rep_len(cut_colours, K)
  if (type == "panelists") {
    need_panel(x)
    J <- nrow(x$panelist); o <- order(rowMeans(x$panelist))
    old <- graphics::par(mar = c(4.2, 7, 2.6, 1)); on.exit(graphics::par(old))
    rng <- range(x$panelist, x$cuts$lower, x$cuts$upper, na.rm = TRUE)
    args <- utils_modify(list(x = NA, xlim = rng, ylim = c(0.5, J + 0.5), yaxt = "n", ylab = "", main = "",
                              xlab = paste("Cut score,", x$scale, "scale")), list(...))
    do.call(graphics::plot, args)
    graphics::axis(2, seq_len(J), rownames(x$panelist)[o], las = 1, cex.axis = 0.8)
    for (k in seq_len(K)) {
      e <- x$cuts[k, ]
      if (!is.na(e$se)) graphics::rect(e$lower, 0, e$upper, J + 1, col = grDevices::adjustcolor(col[k], 0.15), border = NA)
      graphics::abline(v = e$estimate, col = col[k], lwd = 2)
      graphics::points(x$panelist[o, k], seq_len(J), pch = c(16, 17, 15, 18, 8, 4)[(k - 1) %% 6 + 1], col = col[k])
      graphics::mtext(x$levels[k], 3, 0.4 + (k + 1) %% 2, at = e$estimate, col = col[k], cex = 0.85)
    }
  } else {
    if (is.null(scores)) stop("Give the examinee `scores`.", call. = FALSE)
    scores <- clean_scores(scores); k <- score_cuts(x)
    whole <- all(scores == round(scores))
    args <- utils_modify(list(main = "", xlab = "Score", ylab = "Examinees", col = "grey85", border = "white",
                              breaks = if (whole) seq(min(scores) - 0.5, max(scores) + 0.5) else "Sturges"), list(...))
    do.call(graphics::hist, c(list(x = scores), args))
    # With whole scores the boundary sits just below the lowest passing score.
    at <- if (whole) ceiling(k - 1e-9) - 0.5 else k
    graphics::abline(v = at, col = col, lwd = 2)
    graphics::mtext(x$levels, 3, 0.4 + seq_len(K) %% 2, at = at, col = col, cex = 0.85)
  }
  invisible(x)
}
utils_modify <- function(a, b) { a[names(b)] <- b; a }
