# Changelog

## undidR 4.0.0

- **Every silo needs to rerun
  [`undid_stage_two()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_two.md)
  with this version.** The files of earlier versions do not have
  everything that
  [`undid_stage_three()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_three.md)
  needs. The `init.csv` from earlier versions still works. The
  `empty_diff_df.csv` does too, unless the treatment times do not match
  the periods (see below).
- **Staggered adoption: ATTs are now averages of ATT(r,t)’s**, as in the
  latest version of [Karim, Webb, Austin, and
  Strumpf](https://arxiv.org/abs/2403.15910) and in the **didintR**
  package. ATT(r,t) is the effect on treated silo r in period t.
  Previously, the ATT of a treatment time or of a silo came from one
  regression that pooled the differences of all periods. If the control
  silos or the numbers of observations changed over time, common changes
  between periods could end up in the ATT: with `notyet = TRUE`, the ATT
  could be different from zero even if treatment had no effect. Results
  by treatment time and by silo change, and so do many standard errors.
- The options of `agg` now have the names used in **didintR**:
  `"cohort"` (the default) for each treatment time, `"region"` for each
  silo, `"simple"` for each treatment time and period, `"rgt"` for each
  silo and period, and `"time"` for each time since treatment.
  - New: `"calendar"` for each period, and `"policy"`,
    `"policy_cohort"`, `"policy_gt"`, `"policy_time"`, and
    `"policy_calendar"` for silos with different policies. They come
    with the new arguments `treated_policies`, `combine_policies`, and
    `policy_weighting`.
  - The ATT(r,t)’s are in `$att_rt` of the returned object.
- New argument `implementation` in
  [`create_diff_df()`](https://ebjamieson97.github.io/undidR/reference/create_diff_df.md)
  and
  [`undid_stage_three()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_three.md),
  which sets how covariates enter under staggered adoption.
  - `"blended"` (the default) is what earlier versions did: every silo
    estimates the effects of the covariates separately for each pair of
    periods.
  - `"region"` is new: every silo estimates one effect per covariate
    from all of its periods. The results are the same as those of
    `ccc = "region"` in **didintR**. If only `"region"` is chosen,
    [`undid_stage_two()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_two.md)
    only writes `trends_data_$silo_name.csv`, which is all that is
    needed.
  - Both can be computed with `implementation = "both"`. Without
    covariates they are the same.
- **Common adoption: the ATT is now computed as in Section 5.1** of the
  latest version of [Karim, Webb, Austin, and
  Strumpf](https://arxiv.org/abs/2403.15910).
  [`undid_stage_three()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_three.md)
  regresses the time effects of every silo on silo fixed effects, time
  fixed effects, and the treatment indicator, weighting by the number of
  observations of each silo and period (unless `weights = "none"`).
  Previously, it compared one pre/post difference per silo. All common
  adoption results change.
  - [`undid_stage_two()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_two.md)
    now only writes `trends_data_$silo_name.csv`, and
    [`undid_stage_three()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_three.md)
    only needs these files. There is no `filled_diff_df_$silo_name.csv`
    anymore, and `$diff_df` and `$diff` are `NULL`.
  - There are no subaggregate ATTs.
- The jackknife and the randomization inference now follow the paper.
  - Jackknife standard errors are centered at the mean of the
    leave-one-silo-out estimates instead of at the ATT. They need at
    least two treated and two control silos (also for each subaggregate
    ATT), and are `NA` otherwise.
  - Randomization inference p-values now count the actual assignment and
    ties, so they can no longer be zero. They are kernel-smoothed
    ([Racine and MacKinnon,
    2007](https://doi.org/10.1016/j.csda.2006.11.013)) if fewer than 99
    permutations are used. This cutoff can be changed with the new
    argument `ri_kernel_cutoff`.
  - If there are at most `nperm` other assignments of the treatment
    times, all of them are used.
  - Both are now much faster. `verbose` now defaults to `500`, and the
    argument `max_attempts` is removed, as it is no longer needed.
- Dates are now matched to periods as in **didintR**.
  - If a treatment time falls inside a period, observations from the
    treatment time on now belong to the next period, which is the first
    treated period. For example, with yearly periods from January 1 and
    a treatment on July 1, 2005, the first treated period is 2006 and
    includes the second half of 2005. No period mixes observations from
    before and after treatment anymore.
  - Observations after `end_time` are not used anymore. Previously,
    those within the last period were. With daily dates and yearly
    periods, write the end time as `2000-12-31` rather than `2000`,
    which stands for January 1, 2000.
  - Silos that are treated at or before `start_time` are left out, and
    silos that are treated after `end_time` are used as controls, both
    with a warning. These were errors.
- The trends data have the new columns `lambda_covariates` (the
  covariate-adjusted time effects, which replace
  `mean_outcome_residualized`), `diff_var`, `diff_var_covariates`,
  `weights`, `anonymize_size`, and `implementation`.
- Fixed: under staggered adoption, if the data had several dates within
  a period, the trends data only used the observations dated on the
  first day of each period.
- [`plot()`](https://rdrr.io/r/graphics/plot.default.html) has the new
  option `plot_type = "conditional2"`, which shows the change of each
  treated silo since the period before treatment next to that of its
  control silos, and the new arguments `treated_silos`, `controls`,
  `weights`, and `groupmin`. In the parallel trends plot, the control
  silos are now grey and share one entry of the legend. With covariates,
  the plots now show the covariate-adjusted time effects. Event study
  confidence intervals are only drawn for estimates from at least three
  treated silos (`groupmin = 3`), and not at all with `ci = 0`.
- `weights` in
  [`undid_stage_three()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_three.md)
  now defaults to the choice made in
  [`create_diff_df()`](https://ebjamieson97.github.io/undidR/reference/create_diff_df.md),
  which is `"both"` unless another one was given.
- [`undid_stage_two()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_two.md)
  now treats infinite values as missing and warns about covariates that
  it leaves out because they are collinear.
- CSV files:
  - Fixed: silo names that look like numbers, such as `"01"` or
    `"1.50"`, names with a comma, such as `"Washington, DC"`, and dates
    that start with a zero in formats such as `"ddmmyyyy"` were changed
    when the files were read.
  - [`undid_stage_three()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_three.md)
    stops if the folder has two files of the same silo, such as a file
    that was downloaded twice, and warns about names in `only` and
    `omit` that are not silos in the data. Both were ignored before.
  - Empty rows, which spreadsheet programs can add, are ignored.
  - [`undid_stage_three()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_three.md)
    warns about silos that are left out because only one of their two
    files is in the folder, and stops if the files of some silos were
    made with another `empty_diff_df.csv` that has other periods.
    Before, it gave an ATT without saying so.
  - Clearer messages about files that are missing, have semicolons
    instead of commas, or are not saved as UTF-8.
  - Dates in the `init.csv` can have days and months with one digit,
    such as 1/1/2000. The covariates in it can be separated by
    semicolons or commas.
- New vignette on the methods,
  [`vignette("details", package = "undidR")`](https://ebjamieson97.github.io/undidR/articles/details.md).
- [`undid_date_formats()`](https://ebjamieson97.github.io/undidR/reference/undid_date_formats.md)
  now also lists `"mm/yyyy"`, `"mm-yyyy"`, and `"mmyyyy"`. The time
  column in
  [`undid_stage_two()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_two.md)
  can also be `POSIXct`.

## undidR 3.0.3

CRAN release: 2026-11-22

- [`undid_stage_two()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_two.md)
  now accepts categorical covariates. Character and factor covariates
  are automatically converted into dummy variables, omitting a reference
  category (the lowest level for factors, otherwise the first category
  after sorting).
- Added the optional `factor` argument to
  [`undid_stage_two()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_two.md)
  for declaring covariates that should be treated as categorical even
  when they are not character or factor columns (e.g. numerically coded
  categories). Accepts a character vector (`factor = c("educ", "race")`)
  or formula(s) (`factor = ~educ + race`, `factor = ~educ ~race`, or
  `factor = c(~educ, ~race)`).
- [`undid_stage_two()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_two.md)
  now drops rows with missing values in the time, outcome, or covariate
  columns (with a warning reporting the number of missing values per
  column) rather than stopping. Empty or whitespace-only values in
  character columns are treated as missing.
- Covariates that are collinear with the intercept or treatment
  indicator within a given difference are now dropped, rather than
  producing `NA` estimates.

## undidR 3.0.2

CRAN release: 2026-03-02

- Computation of HCCMEs is now faster by using a crossproduct approach
  rather than constructing a full omega matrix.
- Changed the default HCCME from HC3 to HC1 (i.e., `hc = 1`).
- Fixed an issue where standard errors were returning `NA` for certain
  edge cases.

## undidR 3.0.1

CRAN release: 2026-02-16

- Added the `lwd` and `legend` parameters to the S3
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) method for
  `UnDiDObj` which controls line width and legend locations,
  respectively. Removed the default titles of plots.
- Also made other minor aesthetic changes to the default plots, such as
  adding horizontal bars to the ends of the event study plot confidence
  bands (like the letter I).
- Removed “none” as an aggregation option for staggered adoption.

## undidR 3.0.0

CRAN release: 2026-01-26

- Added new aggregation methods for staggered adoption: `"sgt"`,
  `"time"`, and `"none"`.

  - `"sgt"` computes subaggregate ATTs for each treatment-time and
    post-treatment period pair, further separated by silo.
  - `"time"` computes subaggregate ATTs grouped by time since treatment.
  - `"none"` skips subaggregate ATT computation and directly computes
    the aggregate ATT from the underlying differences.

- [`undid_stage_three()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_three.md)
  now returns an object of class `UnDiDObj`, providing a unified S3
  interface.

  - Added S3 methods: [`print()`](https://rdrr.io/r/base/print.html),
    [`summary()`](https://rdrr.io/r/base/summary.html),
    [`coef()`](https://rdrr.io/r/stats/coef.html), and
    [`plot()`](https://rdrr.io/r/graphics/plot.default.html).

- Added support for event study plots via the
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) method for
  `UnDiDObj` objects.

- Added randomization inference p-values for subaggregate ATTs.

- Fixed a miscalculation of jackknife standard errors and p-values.

- Expanded weighting options for ATT computation: `"none"`, `"diff"`,
  `"att"`, and `"both"`.

  - `"diff"` applies weights when computing subaggregate ATTs.
  - `"att"` applies weights when aggregating subaggregate ATTs.
  - `"both"` applies weighting at both stages.
  - `"none"` disables weighting entirely.

## undidR 2.0.0

CRAN release: 2025-05-31

- start_time and end_time columns are now stored as strings in the
  format specified by date_format column in the empty_diff_df CSV file.
- Fixed [`as.Date()`](https://rdrr.io/r/base/as.Date.html) calls in
  [`undid_stage_two()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_two.md),
  [`undid_stage_three()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_three.md),
  and `plot_parllel_trends()` to ensure compatability for R versions
  4.0.0 and onwards.

## undidR 1.0.2

CRAN release: 2025-04-27

- Made compatible for R versions 4.0.0 onwards.

## undidR 1.0.1

CRAN release: 2025-02-24

- Fixed the miscalculation of standard weights during stage two under
  common adoption scenarios.

## undidR 1.0.0

CRAN release: 2025-01-23

- Initial CRAN submission.
- Updated installation instructions.

## undidR 0.1.0

- Initial development version (not yet submitted to CRAN).
- Provides a framework for implementing difference-in-differences with
  unpoolable data.
