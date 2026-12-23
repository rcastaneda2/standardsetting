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

#' Yes/no Angoff and Hofstee judgments for the 2022 Korean medical licensing test
#'
#' Real judgments by 14 panelists on the 320 items of the 86th Korean Medical
#' Licensing Examination, over five rounds. Panelists are coded P01 to P14.
#'
#' @format `kmle_yesno` is a list of five 320 by 14 matrices of 0 and 1, one per
#'   round. `kmle_hofstee` has each panelist's lowest and highest acceptable cut
#'   (percent of items) and pass rate (percent), before the study (`_pre`) and
#'   after round 2 (`_post`). `kmle_failure` has the cumulative percentage of
#'   examinees scoring at or below each score (percent of items).
#' @source Kim, D.-H., Kang, Y. J., & Park, H.-K. (2022). Possibility of
#'   independent use of the yes/no Angoff and Hofstee methods for the standard
#'   setting of the Korean Medical Licensing Examination written test: A
#'   descriptive study. *Journal of Educational Evaluation for Health
#'   Professions, 19*, 33. \doi{10.3352/jeehp.2022.19.33}. The article is open
#'   access under the Creative Commons Attribution License.
"kmle_yesno"

#' @rdname kmle_yesno
"kmle_hofstee"

#' @rdname kmle_yesno
"kmle_failure"
