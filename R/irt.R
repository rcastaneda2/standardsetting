#' Item parameters for ordered booklets and test characteristic curves
#'
#' Prepares item parameters for [ordered_booklet()], [bookmark()] and the score
#' conversions. Dichotomous and polytomous items can be mixed.
#'
#' @param x Data frame with one row per item. Column `item` names the item.
#'   Dichotomous items use `b`. Polytomous items use step columns `b1`, `b2`,
#'   and so on, with `NA` for steps an item does not have. Optional columns are
#'   `a` (default 1), `c` (default 0) and `model`: `"3PL"`, `"GRM"` or `"GPCM"`.
#'   The partial credit model is `"GPCM"` with `a = 1`.
#' @param D Scaling constant: 1 for the logistic metric, 1.7 for the normal
#'   metric. Use the value from your calibration. There is no default, because
#'   the wrong value moves every cut without an error message.
#' @return An `irt_items` object.
#' @examples
#' it <- irt_items(data.frame(item = 1:3, a = 1, b = c(-1, 0, 1)), D = 1.7)
#' tcc(0, it)
#' theta_from_raw(2, it)
#' @export
irt_items <- function(x, D) {
  if (missing(D)) stop("State the scaling constant: D = 1 (logistic) or D = 1.7 (normal metric).", call. = FALSE)
  names(x)[tolower(names(x)) == "item"] <- "item"
  if (is.null(x$item)) x$item <- seq_len(nrow(x))
  if (anyDuplicated(x$item)) stop("Item names must be unique.", call. = FALSE)
  steps <- grep("^b[0-9]+$", names(x), value = TRUE)
  steps <- steps[order(as.integer(sub("b", "", steps)))]
  a <- x$a %||% rep(1, nrow(x)); c <- x$c %||% rep(0, nrow(x))
  c[is.na(c)] <- 0
  items <- lapply(seq_len(nrow(x)), function(i) {
    b <- if (length(steps)) unlist(x[i, steps], use.names = FALSE) else numeric()
    b <- b[!is.na(b)]
    if (!length(b)) b <- x$b[i]
    if (!length(b) || anyNA(b) || is.na(a[i])) stop("Item ", x$item[i], " has missing parameters.", call. = FALSE)
    if (a[i] <= 0) stop("Item ", x$item[i], " needs a positive `a`.", call. = FALSE)
    model <- if (is.null(x$model)) (if (length(b) == 1) "3PL" else NA) else toupper(x$model[i])
    if (is.na(model) || !model %in% c("3PL", "GRM", "GPCM")) {
      stop("Item ", x$item[i], " needs a `model`: 3PL, GRM or GPCM.", call. = FALSE)
    }
    if (model == "3PL" && length(b) > 1) stop("Item ", x$item[i], " has several steps but model 3PL.", call. = FALSE)
    if (model == "GRM" && is.unsorted(b)) stop("GRM steps must increase (item ", x$item[i], ").", call. = FALSE)
    if (c[i] < 0 || c[i] >= 1 || (model != "3PL" && c[i] > 0)) stop("Invalid `c` for item ", x$item[i], ".", call. = FALSE)
    list(item = as.character(x$item[i]), model = model, a = a[i] * D, b = b, c = c[i])
  })
  structure(list(items = items, names = as.character(x$item), D = D,
                 max_points = vapply(items, function(i) length(i$b), 1L)), class = "irt_items")
}

#' @rdname irt_items
#' @param ... Not used.
#' @export
print.irt_items <- function(x, ...) {
  cat(length(x$items), "items worth", sum(x$max_points), "points, D =", x$D, "\n")
  invisible(x)
}

# P(score >= k) for k = 1..m, as a length(theta) x m matrix.
p_at_least <- function(theta, it) {
  m <- length(it$b)
  if (it$model == "GPCM" && m > 1) {
    z <- vapply(seq_len(m), function(k) it$a * (k * theta - sum(it$b[1:k])), numeric(length(theta)))
    z <- cbind(rep(0, length(theta)), matrix(z, ncol = m))
    z <- exp(z - do.call(pmax, lapply(seq_len(m + 1), function(k) z[, k])))
    p <- z / rowSums(z)
    out <- vapply(seq_len(m), function(k) rowSums(p[, (k + 1):(m + 1), drop = FALSE]), numeric(length(theta)))
  } else {
    out <- vapply(it$b, function(b) it$c + (1 - it$c) * stats::plogis(it$a * (theta - b)), numeric(length(theta)))
  }
  matrix(out, ncol = m)
}

#' Convert between theta and raw scores
#'
#' `tcc()` gives the expected raw score at each theta, `theta_from_raw()`
#' inverts it, and `csem()` gives the conditional standard error of
#' measurement of the raw score.
#'
#' @param theta Ability values.
#' @param raw Raw scores.
#' @param items An [irt_items()] object.
#' @return A numeric vector. `theta_from_raw()` gives `NA` for raw scores the
#'   test characteristic curve does not reach, such as scores below the sum of
#'   the guessing parameters.
#' @examples
#' it <- irt_items(data.frame(item = 1:3, b = c(-1, 0, 1)), D = 1)
#' tcc(c(-1, 0, 1), it)
#' csem(0, it)
#' @export
tcc <- function(theta, items) {
  Reduce(`+`, lapply(items$items, function(i) rowSums(p_at_least(theta, i))))
}

#' @rdname tcc
#' @export
theta_from_raw <- function(raw, items) {
  vapply(raw, function(r) {
    if (is.na(r)) return(NA_real_)
    f <- function(t) tcc(t, items) - r
    if (f(-12) >= 0 || f(12) <= 0) return(NA_real_)
    stats::uniroot(f, c(-12, 12), tol = 1e-10)$root
  }, 0)
}

#' @rdname tcc
#' @export
csem <- function(theta, items) {
  v <- lapply(items$items, function(i) {
    p <- p_at_least(theta, i); k <- 2 * seq_len(ncol(p)) - 1
    drop(p %*% k) - rowSums(p)^2      # E(X^2) - E(X)^2
  })
  sqrt(Reduce(`+`, v))
}

#' Ordered item booklet
#'
#' Orders score points by the theta at which a test taker reaches them with
#' the chosen response probability. A polytomous item appears once for each
#' score point `k`, located where the probability of scoring `k` or higher
#' equals `rp`.
#'
#' @param items An [irt_items()] object.
#' @param rp Response probability: one value, or one per item.
#'   `"huynh"` uses `(2 + c) / 3` for each item (Huynh, 2006).
#' @return Data frame with `page`, `item`, `step`, `location` and `rp`.
#' @references Huynh, H. (2006). A clarification on the response probability
#'   criterion RP67 for standard settings based on bookmark and item mapping.
#'   *Educational Measurement: Issues and Practice, 25*(2), 19-20.
#' @examples
#' it <- irt_items(data.frame(item = 1:3, b = c(1, -1, 0)), D = 1)
#' ordered_booklet(it, rp = 0.67)
#' @export
ordered_booklet <- function(items, rp = 2 / 3) {
  n <- length(items$items)
  if (identical(rp, "huynh")) rp <- vapply(items$items, function(i) (2 + i$c) / 3, 0)
  if (!is.numeric(rp) || !length(rp) %in% c(1L, n) || any(rp <= 0 | rp >= 1)) {
    stop("`rp` must lie between 0 and 1, with one value or one per item.", call. = FALSE)
  }
  rp <- rep_len(rp, n)
  rows <- Map(function(it, r) {
    if (r <= it$c) stop("`rp` must exceed the guessing parameter of item ", it$item, ".", call. = FALSE)
    m <- length(it$b)
    loc <- if (it$model == "GPCM" && m > 1) {
      vapply(seq_len(m), function(k) {
        lim <- range(it$b) + c(-20, 20) / min(it$a, 1)
        stats::uniroot(function(t) p_at_least(t, it)[1, k] - r, lim, tol = 1e-10)$root
      }, 0)
    } else it$b + stats::qlogis((r - it$c) / (1 - it$c)) / it$a
    data.frame(item = it$item, step = seq_len(m), location = loc, rp = r)
  }, items$items, rp)
  d <- do.call(rbind, rows)
  d <- d[order(d$location), ]
  data.frame(page = seq_len(nrow(d)), d, row.names = NULL)
}
