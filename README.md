# standardsetting

An R package that turns a standard setting panel's judgments into one or several ordered cut scores, with standard errors, panel diagnostics and impact data. It uses base R only.

```r
# install.packages("remotes")
remotes::install_github("rcastaneda2/standardsetting")
library(standardsetting)

x <- angoff(angoff3)          # three cuts from one panel
x
cut_gaps(x)                   # precision of the distance between adjacent cuts
order_check(x)$items          # ratings that reverse the performance levels
panelist_summary(x)           # severity, influence and agreement
impact(x, exam_scores$score, rounding = "up")
```

## What it covers

| Task | Functions |
|---|---|
| Test-centred cuts | `angoff()` (modified, yes/no, extended), `bookmark()` |
| Compromise cuts | `hofstee()`, `beuk()` |
| Examinee-centred cuts | `contrasting_groups()`, `borderline_group()`, `borderline_regression()` |
| Several cuts together | `cut_gaps()`, `order_check()`, `order_cuts()` |
| Panel diagnostics | `agreement()`, `panelist_summary()`, `item_summary()`, `round_change()`, `boot_cuts()` |
| Consequences | `impact()`, `compare_cuts()` |
| IRT support | `irt_items()`, `ordered_booklet()`, `tcc()`, `theta_from_raw()`, `csem()` |

It does not cover Embedded Standard Setting (see the EmStanS package), or classification accuracy and consistency (see cacIRT and irtQ).

## How the results were checked

| Result | Checked against |
|---|---|
| Bookmark cuts, SDs and raw equivalents for three cuts | Cizek and Bunch (2007), Table 10-5 |
| Partial credit booklet locations, 51 score points | Cizek and Bunch (2007), Table 10-6 |
| Median cuts for three rounds and three cuts | 2024 Wisconsin Forward Exam report, Tables C1 to C6 |
| ICCs | Shrout and Fleiss (1979), `irr`, `psych` |
| Variance components | `lme4` |
| Expected scores for polytomous items | `mirt` |
| Beuk slope | Mills and Melican (1987) |
| Yes/no Angoff cuts and SEs, five rounds of raw ratings | Kim, Kang and Park (2022), Table 3 |
| Hofstee fail rates from raw panelist limits | Kim, Kang and Park (2022), two published results |
| Standard errors and interval coverage | Known-truth simulation, `inst/validation/known_truth.R` |

The first nine rows run as unit tests. The panelist consistency index follows van der Linden (1982) and is tested only on constructed cases, not on a published example.
