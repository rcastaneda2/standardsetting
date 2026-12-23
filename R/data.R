#' Bookmark placements from the 2024 Wisconsin Forward Exam, grade 3 ELA
#'
#' Real placements by 13 panelists at three tables, over three rounds, for
#' three cut scores. `forward_ela3_booklet` gives the scale score of each
#' booklet page that a panelist chose. Other pages were not published in this
#' table, so `rule = "midpoint"` cannot be used with it.
#'
#' @format `forward_ela3` is a data frame with 39 rows and the columns `round`,
#'   `table`, `panelist`, `page_approaching`, `page_meeting` and
#'   `page_advanced`. `forward_ela3_booklet` has `page` and `location`.
#' @source Data Recognition Corporation. (2024). *Wisconsin Forward Exam ELA
#'   and mathematics standard setting technical report*, Appendix C, Tables C1,
#'   C3 and C5. Wisconsin Department of Public Instruction.
"forward_ela3"

#' @rdname forward_ela3
"forward_ela3_booklet"

#' Synthetic Angoff ratings for three cuts, and examinee scores
#'
#' Invented data for the examples. `angoff3` has ratings of 30 items by 12
#' panelists for three cuts, generated from the item parameters in
#' `angoff3_items` with panelist severity and rating noise. The panelists'
#' borderline thetas have means -0.8, 0.2 and 1.2. `exam_scores` has 2,000
#' examinees with raw scores on the same items and a judged performance level.
#'
#' @format `angoff3` is a named list of three 30 by 12 matrices of
#'   probabilities. `angoff3_items` is a data frame with `item`, `a`, `b` and
#'   `c` for the 3PL model with D = 1.7. `exam_scores` is a data frame with
#'   `score` and `level`.
"angoff3"

#' @rdname angoff3
"angoff3_items"

#' @rdname angoff3
"exam_scores"
