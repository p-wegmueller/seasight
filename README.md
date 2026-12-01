
<!-- README.md is generated from README.Rmd. Please edit that file. -->

# seasight <img src="man/figures/logo.png" align="right" height="139" />

<!-- badges: start -->

[![Project Status:
Active](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![R-CMD-check](https://github.com/p-wegmueller/seasight/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/p-wegmueller/seasight/actions/workflows/R-CMD-check.yaml)
[![pkgdown](https://github.com/p-wegmueller/seasight/actions/workflows/pkgdown.yaml/badge.svg)](https://p-wegmueller.github.io/seasight/)
[![Codecov test
coverage](https://codecov.io/gh/p-wegmueller/seasight/branch/main/graph/badge.svg)](https://app.codecov.io/gh/p-wegmueller/seasight?branch=main)
[![lint](https://github.com/p-wegmueller/seasight/actions/workflows/lint.yaml/badge.svg)](https://github.com/p-wegmueller/seasight/actions/workflows/lint.yaml)
[![pkgcheck](https://github.com/p-wegmueller/seasight/workflows/pkgcheck/badge.svg)](https://github.com/p-wegmueller/seasight/actions?query=workflow%3Apkgcheck)
[![Lifecycle:
stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![License:
MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](LICENSE)
<!-- badges: end -->

`seasight` provides R tools for seasonal adjustment diagnostics, model
comparison and reproducible HTML reporting. It builds on
[`seasonal`](https://cran.r-project.org/package=seasonal) and
X-13ARIMA-SEATS, with workflows aimed at official statistics,
macroeconomic monitoring and production review.

`seasight` is designed for teams that need more than a one-off
adjustment: transparent diagnostics, comparable candidates, readable
reports, and a workflow that survives handover across analysts and over
time.

## Why `seasight`

`seasight` complements rather than replaces
[`seasonal`](https://cran.r-project.org/package=seasonal).

- Use `seasonal` when you want direct manual control of a specific X-13
  spec.
- Use `seasight` when you want a reviewable workflow around those specs:
  screening for apparent seasonality, generating candidate models,
  ranking them with explicit diagnostics, and producing a report that
  colleagues can inspect without reading the source code first.

This is especially useful in official statistics and macroeconomic
production workflows, where revisions, analyst turnover, and repeated
model review all matter.

## Workflow

<img src="man/figures/seasight_workflow.png" alt="seasight workflow from input series to seasonality check, candidate search, scoring, engine choice and reporting" width="100%" />

The package supports a six-step workflow:

1.  start from a raw quarterly or monthly series, with an optional
    current production adjustment;
2.  check whether adjustment is warranted at all;
3.  search across candidate ARIMA, trading-day, Easter, outlier, and
    engine choices;
4.  score and filter candidates using diagnostics such as QS, Ljung-Box,
    AICc, revisions, and distance to the incumbent;
5.  compare SEATS and X-11 when both are relevant;
6.  generate a self-contained HTML report with plots, rationale, and
    copy-paste `seasonal::seas()` code.

The aim is not full automation without judgment. It is a
human-in-the-loop review workflow with explicit rules and outputs that
are easy to audit, communicate, and revisit later.

## What You Can Do

- Screen for apparent seasonality with `sa_tests_model()`,
  `sa_existence_call()`, and `sa_is_do_not_adjust()`.
- Run a bounded candidate search with `auto_seasonal_analysis()`.
- Compare the preferred model with a current production model via
  `sa_should_switch()`, `sa_compare()`, and `sa_top_candidates_table()`.
- Build reproducible HTML reports with `sa_report_html()`.
- Supply explicit trading-day and moving-holiday regressors with
  `build_user_xreg()` and `td_candidates`.

## Installation

``` r
# install.packages("pak")
pak::pkg_install("p-wegmueller/seasight")
```

## Quick Start

These examples use three default ARIMA specifications and skip the
additional `fivebestmdl()` search and revision-history calculations.
Increase `max_specs` and `include_history_top_n` for a full model
review.

``` r
library(seasight)
library(seasonal)

y <- AirPassengers

res <- auto_seasonal_analysis(
  y, use_fivebest = FALSE, max_specs = 3, include_history_top_n = 0
)

res$table[1, c("arima", "engine", "AICc", "QS_p", "LB_p")]
#> # A tibble: 1 × 5
#>   arima          engine  AICc  QS_p  LB_p
#>   <chr>          <chr>  <dbl> <dbl> <dbl>
#> 1 (0 1 1)(0 1 1) seats   985.     1 0.120
head(res$table[, c("model_label", "engine", "AICc", "QS_p", "LB_p")])
#> # A tibble: 3 × 5
#>   model_label engine  AICc  QS_p   LB_p
#>   <chr>       <chr>  <dbl> <dbl>  <dbl>
#> 1 Spec_1      seats   985.     1 0.120
#> 2 Spec_3      seats   987.     1 0.132
#> 3 Spec_2      seats   989.     1 0.0605
res$seasonality$overall
#> # A tibble: 1 × 5
#>   call_overall share_ids share_qsori share_m7_strong share_m7_weak
#>   <chr>            <dbl>       <dbl>           <dbl>         <dbl>
#> 1 ADJUST               1           1               1             1

out <- sa_report_html(
  y = res,
  outfile = tempfile("sa_airpassengers-", fileext = ".html")
)

file.exists(out$report)
#> [1] TRUE
```

## Compare With a Current Production Model

``` r
library(seasight)
library(seasonal)

y <- AirPassengers

current_model <- seas(
  y,
  x11 = "",
  arima.model = c(0, 1, 1, 0, 1, 1),
  transform.function = "log"
)

res <- auto_seasonal_analysis(
  y = y,
  current_model = current_model,
  engine = "auto",
  use_fivebest = FALSE,
  max_specs = 3,
  include_history_top_n = 0
)

sa_should_switch(res)
#> [1] "KEEP_CURRENT_MODEL"

sa_report_html(
  y = res,
  current_model = current_model,
  outfile = tempfile("sa_airpassengers_with_baseline-", fileext = ".html")
)
```

For an ARIMA-only attribution check, set
`comparison_mode = "incumbent_fixed"`. This requires `current_model` and
holds its selected transformation, calendar terms, fixed outliers and
stored user regressors constant while candidate ARIMA specifications
(and the requested engine) are refitted. Coefficients remain free. The
candidate table records `comparison_mode`, `regression_variables` and
`outlier_variables`.

## Decision Logic In Brief

`auto_seasonal_analysis()` may fit several X-13 models: default
specifications, optional `seasonal::fivebestmdl()` specifications,
no-trading-day and trading-day candidates, and in `engine = "auto"` mode
both SEATS and X-11 attempts. Use `max_specs` for quick exploratory runs
and increase the grid only when you need a broader review.

Model ranking combines residual seasonality on the adjusted series
(`QS_p`), Ljung-Box residual diagnostics, AICc, revision metrics for the
top candidates, distance from any incumbent model, and an
engine-preference penalty. The switching helper `sa_should_switch()`
then compares the selected candidate with the incumbent. A change
requires a material improvement in comparable AICc, acceptable absolute
diagnostics, no material deterioration in QS or Ljung-Box p-values, and
compliance with distance and seasonal-correlation safeguards. Identical
adjustments are kept. Missing or non-comparable evidence is reported as
`"REVIEW_REQUIRED"`; without an incumbent the result is `"NO_BASELINE"`.

`sa_report_html()` writes an HTML file. In examples, use `tempfile()` or
an explicit review-output path so report generation does not
unexpectedly create files in your project root.

## Built For Review

`seasight` was designed for settings where seasonal adjustment decisions
need to be documented and explained, not just computed. The report
output is meant to support internal review, communication with
subject-matter experts, and reproducible handover across analysts.

## Try Alternative Trading-Day Regressors

`td_candidates` should be a named list of `ts` or ts-boxable regressors
aligned to `y`. `seasight` does not ship broad holiday calendars;
production calendar data should come from an authoritative source for
the country, sector and series being adjusted. The example below is
artificial but copy-pasteable.

``` r
library(seasight)

y <- AirPassengers

month_length <- rep(c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31), length.out = length(y))
td_len <- ts(month_length - mean(month_length), start = start(y), frequency = frequency(y))

td_candidates <- list(length_of_month = td_len)

res_td <- auto_seasonal_analysis(
  y = y,
  td_candidates = td_candidates,
  td_usertype = "td",
  include_easter = "auto",
  engine = "auto",
  use_fivebest = FALSE,
  max_specs = 3,
  include_history_top_n = 0
)

res_td$table[1, c(
  "model_label", "with_td", "td_name", "with_easter", "easter_window",
  "td_p", "score_100"
)]
#> # A tibble: 1 × 7
#>   model_label with_td td_name with_easter easter_window  td_p score_100
#>   <chr>       <lgl>   <chr>   <lgl>               <int> <dbl>     <dbl>
#> 1 Spec_1      FALSE   <NA>    TRUE                    1    NA       100
```

With `include_easter = "auto"`, X-13 tests whether Easter improves the
model and selects among its supported Easter windows. Use `"always"` to
impose `easter[easter_len]`, or `"off"` to disable both inclusion and
testing. The candidate table records the effect actually retained in
`with_easter` and `easter_window`.

For moving-holiday pulses, use `build_user_xreg()`. The following
simulated series covers the supplied dates; the output demonstrates
regressor alignment.

``` r
set.seed(123)
month <- seq_len(84)
y_holiday <- ts(
  exp(4 + 0.01 * month + 0.15 * sin(2 * pi * month / 12) + rnorm(84, sd = 0.03)),
  start = c(2018, 1), frequency = 12
)

diwali_dates <- as.Date(c(
  "2018-11-07", "2019-10-27", "2020-11-14", "2021-11-04",
  "2022-10-24", "2023-11-12", "2024-11-01"
))

td_holiday <- build_user_xreg(
  y = y_holiday,
  holidays = list(diwali = list(dates = diwali_dates, start = -1, end = 1)),
  td_usertype = "holiday"
)
names(td_holiday)
#> [1] "diwali"
```

## Programmatic Diagnostics

``` r
library(seasight)
library(seasonal)

y <- AirPassengers
m <- seas(y)

diag_tbl <- sa_tests_model(m)
diag_tbl
#> # A tibble: 1 × 15
#>      M7 IDS   QS_p_x11 QS_p_seats  QS_p QSori_p_x11 QSori_p_seats QSori_p  LB_p
#>   <dbl> <chr>    <dbl>      <dbl> <dbl>       <dbl>         <dbl>   <dbl> <dbl>
#> 1 0.203 yes          1          1     1           0             0       0 0.225
#> # ℹ 6 more variables: QS_SA_x11 <dbl>, QS_SA_seats <dbl>, QS_SA <dbl>,
#> #   QSori_x11 <dbl>, QSori_seats <dbl>, QSori <dbl>

sa_existence_call(diag_tbl)
#> # A tibble: 1 × 6
#>   call_overall share_ids share_qs share_m7_strong share_m7_weak share_qsori
#>   <chr>            <dbl>    <dbl>           <dbl>         <dbl>       <dbl>
#> 1 ADJUST               1        0               1             1           1
extract_outliers(m)
#> # A tibble: 0 × 3
#> # ℹ 3 variables: type <chr>, period <chr>, coef <dbl>
cat(sa_copyable_call(m, x_expr = "AirPassengers"), "\n")
#> seas(x = AirPassengers, regression.variables = c("td1coef", "easter[1]", "ao1951.May"), arima.model = "(0 1 1)(0 1 1)", regression.aictest = NULL, outlier = NULL, transform.function = "log")
```

## Learn More

The [Articles
index](https://p-wegmueller.github.io/seasight/articles/index.html)
provides the getting-started guide, advanced workflows, calendar
examples and seasonal-adjustment practice notes.

## Citation

If you use `seasight` in research, policy work, or production
documentation, please cite the package metadata:

``` r
citation("seasight")
```

## Contributing

Feedback from practitioners is welcome, especially from statistical
offices, central banks, finance ministries and researchers working with
real-time macroeconomic data and revisions. Please open issues for bugs,
diagnostics gaps or report improvements.

Development setup, testing expectations and review-readiness notes are
described in
[`CONTRIBUTING.md`](https://github.com/p-wegmueller/seasight/blob/main/CONTRIBUTING.md).
Normal local tests do not require tokens or external services; a GitHub
token is only useful for checks that query GitHub metadata, such as
`pkgcheck`.

All participants are expected to follow the project [Code of
Conduct](https://github.com/p-wegmueller/seasight/blob/main/CODE_OF_CONDUCT.md).
