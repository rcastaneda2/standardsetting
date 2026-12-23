# One rating table -> numeric items x panelists matrix.
rating_matrix <- function(x) {
  if (is.data.frame(x)) {
    if (!is.numeric(x[[1]]) || tolower(names(x)[1]) == "item") {
      ids <- as.character(x[[1]]); x <- x[-1]
    } else ids <- NULL
    if (!length(x) || !all(vapply(x, function(v) is.numeric(v) || all(is.na(v)), NA))) {
      stop("Ratings must be numeric, with one column per panelist.", call. = FALSE)
    }
    x <- as.matrix(x); rownames(x) <- ids
  }
  if (!is.matrix(x)) stop("Ratings must be a matrix or data frame of items by panelists.", call. = FALSE)
  if (!nrow(x) || !ncol(x)) stop("Ratings need at least one item and one panelist.", call. = FALSE)
  storage.mode(x) <- "double"
  if (is.null(rownames(x))) rownames(x) <- paste0("item", seq_len(nrow(x)))
  if (is.null(colnames(x))) colnames(x) <- paste0("panelist", seq_len(ncol(x)))
  if (anyDuplicated(rownames(x))) stop("Item names must be unique.", call. = FALSE)
  if (anyDuplicated(colnames(x))) stop("Panelist names must be unique.", call. = FALSE)
  x
}

# Is every item and panelist linked to the rest through observed ratings?
is_connected <- function(obs) {
  p <- seq_len(ncol(obs)) == 1
  repeat {
    i <- rowSums(obs[, p, drop = FALSE]) > 0
    q <- colSums(obs[i, , drop = FALSE]) > 0 | p
    if (identical(q, p)) return(all(p) && all(i))
    p <- q
  }
}

fill_ratings <- function(m, how, max_points) {
  miss <- is.na(m)
  if (!any(miss)) return(m)
  if (how == "fail") stop(sum(miss), " ratings are missing.", call. = FALSE)
  if (any(rowSums(!miss) == 0)) stop("Some items have no ratings.", call. = FALSE)
  if (any(colSums(!miss) == 0)) stop("Some panelists have no ratings. Remove them first.", call. = FALSE)
  if (how == "item_mean") {
    fit <- rowMeans(m, na.rm = TRUE)[row(m)]
  } else {
    if (!is_connected(!miss)) {
      stop("The panelists and items are not connected by common ratings, so panelist severity ",
           "cannot be separated from item difficulty. Analyse the separate panels one at a time.", call. = FALSE)
    }
    item <- rowMeans(m, na.rm = TRUE); pan <- numeric(ncol(m))
    for (k in 1:5000) {   # least squares for the two-way additive model
      new <- colMeans(m - item, na.rm = TRUE); new <- new - mean(new)
      item <- rowMeans(sweep(m, 2, new), na.rm = TRUE)
      done <- max(abs(new - pan)) < 1e-10
      pan <- new
      if (done) break
    }
    fit <- outer(item, pan, `+`)
  }
  fit <- pmin(pmax(fit, 0), max_points[row(m)])
  m[miss] <- fit[miss]
  m
}

#' Angoff cut scores
#'
#' Computes one or several cut scores from item ratings with the modified,
#' yes/no or extended Angoff method. A panelist's cut is the sum of their
#' ratings over items, and the panel cut is the mean (or median) of those sums.
#'
#' For several performance levels, pass a named list with one rating table per
#' cut, ordered from the lowest cut to the highest. The tables must cover the
#' same items and panelists.
#'
#' @section Missing ratings:
#' `"additive"` fills a gap from a two-way model with an effect for each item
#' and each panelist, so a severe panelist's gaps are filled with severe
#' values. It needs enough overlap for the design to be connected.
#' `"item_mean"` uses the mean of the other panelists. Neither adds
#' uncertainty for the filled values, so standard errors are too small when
#' many ratings are missing.
#'
#' @param ratings Items by panelists matrix or data frame, or a named list of
#'   them, one per cut. In a data frame the first column may hold item names.
#' @param max_points Maximum score on each item. One value or one per item.
#'   Ratings on items worth more than one point are expected scores (the
#'   extended Angoff method).
#' @param scale `"points"` if ratings are probabilities or expected scores,
#'   `"percent"` if they run from 0 to 100. The scale is never guessed.
#' @param variant `"modified"`, or `"yesno"` for ratings of 0 and 1.
#' @param center Combine panelists by `"mean"` or `"median"`.
#' @param missing What to do with missing ratings.
#' @param table Optional discussion table of each panelist. Standard errors
#'   then allow for panelists at a table being alike.
#' @param conf Confidence level for the limits.
#' @return A [cutscores] object on the raw score scale.
#' @references
#' Angoff, W. H. (1971). Scales, norms, and equivalent scores. In R. L.
#' Thorndike (Ed.), *Educational measurement* (2nd ed., pp. 508-600).
#'
#' Hambleton, R. K., & Plake, B. S. (1995). Using an extended Angoff procedure
#' to set standards on complex performance assessments. *Applied Measurement in
#' Education, 8*(1), 41-55.
#'
#' Impara, J. C., & Plake, B. S. (1997). Standard setting: An alternative
#' approach. *Journal of Educational Measurement, 34*(4), 353-366.
#' @examples
#' angoff(angoff3$proficient)   # one cut
#' angoff(angoff3)              # three cuts, analysed together
#' @export
angoff <- function(ratings, max_points = 1, scale = c("points", "percent"),
                   variant = c("modified", "yesno"), center = c("mean", "median"),
                   missing = c("additive", "item_mean", "fail"), table = NULL, conf = 0.95) {
  scale <- match.arg(scale); variant <- match.arg(variant)
  center <- match.arg(center); missing <- match.arg(missing)
  if (is.matrix(ratings) || is.data.frame(ratings)) ratings <- list(cut = ratings)
  if (is.null(names(ratings))) names(ratings) <- paste0("cut", seq_along(ratings))
  r <- lapply(ratings, rating_matrix)
  same <- vapply(r, function(m) identical(dimnames(m), dimnames(r[[1]])), NA)
  if (!all(same)) stop("Every cut needs the same items and panelists, in the same order.", call. = FALSE)
  I <- nrow(r[[1]])
  if (!length(max_points) %in% c(1L, I)) stop("`max_points` needs one value, or one per item.", call. = FALSE)
  max_points <- rep_len(max_points, I)
  if (scale == "percent") r <- lapply(r, function(m) m / 100 * max_points)
  for (m in r) {
    if (any(m < 0, na.rm = TRUE)) stop("Ratings cannot be negative.", call. = FALSE)
    if (any(m > max_points, na.rm = TRUE)) {
      stop("Some ratings exceed the item maximum. Use scale = \"percent\" for ratings from 0 to 100.", call. = FALSE)
    }
    if (variant == "yesno" && !all(m %in% c(0, 1, NA))) stop("Yes/no ratings must be 0 or 1.", call. = FALSE)
  }
  n_missing <- sum(vapply(r, function(m) sum(is.na(m)), 0L))
  r <- lapply(r, fill_ratings, how = missing, max_points = max_points)
  panelist <- vapply(r, colSums, numeric(ncol(r[[1]])))
  panelist <- matrix(panelist, ncol = length(r), dimnames = list(colnames(r[[1]]), names(r)))
  name <- if (variant == "yesno") "Yes/no Angoff" else if (any(max_points > 1)) "Extended Angoff" else "Modified Angoff"
  from_panel(name, "raw", panelist, center, table, conf, ratings = r, n_missing = n_missing,
             max_points = max_points, max_score = sum(max_points))
}
