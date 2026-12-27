#' Bookmark cut scores
#'
#' Turns bookmark placements for one or several performance levels into cut
#' scores on the booklet's scale, and into raw scores when item parameters are
#' given.
#'
#' @section Which page counts:
#' The cut is the location of the last page the borderline test taker masters.
#' Panels are sometimes told to place the bookmark on the first page *not*
#' mastered. Set `convention` to match the instructions the panel received; the
#' difference is one page for every panelist.
#'
#' @section Standard errors:
#' The covariance matrix comes from the panelists' cuts. With `table`, the
#' tables are the independent units, which is the cluster-sample logic used
#' with Bookmark because panelists at a table discuss their placements. With
#' few tables the interval is wide, and it should be. For `center = "median"`
#' the SE is multiplied by `sqrt(pi / 2)`, which is right for normal data and
#' approximate otherwise; [boot_cuts()] is an alternative.
#'
#' @param pages Panelists by cuts matrix or data frame of page numbers, with
#'   columns ordered from the lowest cut to the highest.
#' @param booklet Data frame with `page` and `location`, such as the result of
#'   [ordered_booklet()], or a published page-to-scale-score table.
#' @param items Optional [irt_items()] object, used to add raw score
#'   equivalents. Give it only if `location` is on the theta scale.
#' @param convention Does a bookmark mark the last page mastered or the first
#'   page not mastered?
#' @param rule Take the location of the page, or the midpoint between it and
#'   the next page.
#' @inheritParams angoff
#' @return A [cutscores] object.
#' @references
#' Cizek, G. J., & Bunch, M. B. (2007). *Standard setting: A guide to
#' establishing and evaluating performance standards on tests*. Sage.
#'
#' Mitzel, H. C., Lewis, D. M., Patz, R. J., & Green, D. R. (2001). The
#' Bookmark procedure: Psychological perspectives. In G. J. Cizek (Ed.),
#' *Setting performance standards* (pp. 249-281). Erlbaum.
#' @examples
#' r3 <- forward_ela3[forward_ela3$round == 3, ]
#' bookmark(r3[4:6], forward_ela3_booklet, table = r3$table)
#' @export
bookmark <- function(pages, booklet, items = NULL,
                     convention = c("last_mastered", "first_not_mastered"),
                     rule = c("page", "midpoint"), center = c("median", "mean"),
                     table = NULL, conf = 0.95) {
  convention <- match.arg(convention); rule <- match.arg(rule); center <- match.arg(center)
  if (is.null(dim(pages))) pages <- cbind(cut = pages)
  ids <- if (is.data.frame(pages) && .row_names_info(pages) < 0) NULL else rownames(pages)
  pages <- as.matrix(pages)
  if (!is.numeric(pages) || anyNA(pages)) stop("`pages` must be numeric with no missing values.", call. = FALSE)
  if (is.null(colnames(pages)) || any(colnames(pages) == "")) colnames(pages) <- paste0("cut", seq_len(ncol(pages)))
  rownames(pages) <- ids %||% paste0("panelist", seq_len(nrow(pages)))
  booklet <- booklet[order(booklet$page), ]
  if (is.null(booklet$location) || is.unsorted(booklet$location)) {
    stop("`booklet` needs `page` and `location`, with locations that never decrease.", call. = FALSE)
  }
  if (anyDuplicated(booklet$page)) stop("`booklet` lists a page more than once.", call. = FALSE)
  at <- function(p) {
    i <- match(p, booklet$page)
    if (anyNA(i)) stop("Not in the booklet: page ", paste(unique(p[is.na(i)]), collapse = ", "), call. = FALSE)
    booklet$location[i]
  }
  last <- if (convention == "first_not_mastered") pages - 1 else pages
  loc <- pages; loc[] <- at(last)
  if (rule == "midpoint") {
    end <- last == max(booklet$page); nxt <- last; nxt[!end] <- last[!end] + 1
    loc[] <- (loc + at(nxt)) / 2
  }
  x <- from_panel("Bookmark", if (is.null(items)) "booklet" else "theta", loc, center, table, conf,
                  pages = pages, items = items, booklet = booklet)
  if (!is.null(items)) {
    e <- x$cuts$estimate
    slope <- (tcc(e + 1e-4, items) - tcc(e - 1e-4, items)) / 2e-4
    x$raw <- data.frame(cut = x$levels, estimate = tcc(e, items), se = slope * x$cuts$se)
    x$max_score <- sum(items$max_points)
  }
  x
}
