# undidR 4.0.0
* The ATT under common adoption is now computed as in Section 5.1 of the latest version of [Karim, Webb, Austin, and Strumpf](https://arxiv.org/abs/2403.15910). `undid_stage_three()` regresses the time effects of every silo on silo fixed effects, time fixed effects, and the treatment indicator, weighting by the number of observations of each silo and period (unless `weights = "none"`). Previously, it compared one pre/post difference per silo. All common adoption results change.
  * Under common adoption, `undid_stage_two()` now only writes `trends_data_$silo_name.csv`, and `undid_stage_three()` only needs these files. There is no `filled_diff_df_$silo_name.csv` anymore, and `$diff_df` and `$diff` are `NULL`. The trends data have the new columns `lambda_covariates`, `diff_var`, `diff_var_covariates`, `weights`, and `anonymize_size`.
  * Every silo needs to rerun `undid_stage_two()` with this version. The `init.csv` and `empty_diff_df.csv` from earlier versions still work.
  * Only the aggregate ATT is computed. `agg = "silo"` gives a warning.
  * If no period starts at the treatment time, `undid_stage_two()` now counts the periods from the treatment time, so that no period mixes observations from before and after treatment.
  * Observations dated after `end_time` but within the last period are now included, as they already were for staggered adoption.
* The jackknife and the randomization inference now follow the paper, for both common and staggered adoption. The staggered adoption ATTs and their HCCME standard errors do not change.
  * Jackknife standard errors are centered at the mean of the leave-one-silo-out estimates instead of at the ATT. They need at least two treated and two control silos (also for each subaggregate ATT), and are `NA` otherwise.
  * Randomization inference p-values now count the actual assignment and ties, so they can no longer be zero. They are kernel-smoothed ([Racine and MacKinnon, 2007](https://doi.org/10.1016/j.csda.2006.11.013)) if fewer than 99 permutations are used. This cutoff can be changed with the new argument `ri_kernel_cutoff`.
  * If there are at most `nperm` other assignments of the treatment times, all of them are used.
  * For `agg = "sgt"`, the silo that takes the place of a treated silo in a permutation is now the same in all periods.
  * Both are now much faster. `verbose` now defaults to `500`, and the argument `max_attempts` is removed, as it is no longer needed.

# undidR 3.0.3
* `undid_stage_two()` now accepts categorical covariates. Character and factor covariates are automatically converted into dummy variables, omitting a reference category (the lowest level for factors, otherwise the first category after sorting).
* Added the optional `factor` argument to `undid_stage_two()` for declaring covariates that should be treated as categorical even when they are not character or factor columns (e.g. numerically coded categories). Accepts a character vector (`factor = c("educ", "race")`) or formula(s) (`factor = ~educ + race`, `factor = ~educ ~race`, or `factor = c(~educ, ~race)`).
* `undid_stage_two()` now drops rows with missing values in the time, outcome, or covariate columns (with a warning reporting the number of missing values per column) rather than stopping. Empty or whitespace-only values in character columns are treated as missing.
* Covariates that are collinear with the intercept or treatment indicator within a given difference are now dropped, rather than producing `NA` estimates.

# undidR 3.0.2
* Computation of HCCMEs is now faster by using a crossproduct approach rather than constructing a full omega matrix.
* Changed the default HCCME from HC3 to HC1 (i.e., `hc = 1`).
* Fixed an issue where standard errors were returning `NA` for certain edge cases.

# undidR 3.0.1

* Added the `lwd` and `legend` parameters to the S3 `plot()` method for `UnDiDObj` which controls line width and legend locations, respectively. Removed the default titles of plots.
* Also made other minor aesthetic changes to the default plots, such as adding horizontal bars to the ends of the event study plot confidence bands (like the letter I).
* Removed "none" as an aggregation option for staggered adoption.

# undidR 3.0.0

* Added new aggregation methods for staggered adoption: `"sgt"`, `"time"`, and `"none"`.
  * `"sgt"` computes subaggregate ATTs for each treatment-time and post-treatment period pair, further separated by silo.
  * `"time"` computes subaggregate ATTs grouped by time since treatment.
  * `"none"` skips subaggregate ATT computation and directly computes the aggregate ATT from the underlying differences.

* `undid_stage_three()` now returns an object of class `UnDiDObj`, providing a unified S3 interface.
  * Added S3 methods: `print()`, `summary()`, `coef()`, and `plot()`.

* Added support for event study plots via the `plot()` method for `UnDiDObj` objects.

* Added randomization inference p-values for subaggregate ATTs.

* Fixed a miscalculation of jackknife standard errors and p-values.

* Expanded weighting options for ATT computation: `"none"`, `"diff"`, `"att"`, and `"both"`.
  * `"diff"` applies weights when computing subaggregate ATTs.
  * `"att"` applies weights when aggregating subaggregate ATTs.
  * `"both"` applies weighting at both stages.
  * `"none"` disables weighting entirely.
  
# undidR 2.0.0

* start_time and end_time columns are now stored as strings in the format specified by date_format column in the empty_diff_df CSV file.
* Fixed `as.Date()` calls in `undid_stage_two()`, `undid_stage_three()`, and `plot_parllel_trends()` to ensure compatability for R versions 4.0.0 and onwards.

# undidR 1.0.2

* Made compatible for R versions 4.0.0 onwards. 

# undidR 1.0.1

* Fixed the miscalculation of standard weights during stage two under common adoption scenarios.

# undidR 1.0.0

* Initial CRAN submission.
* Updated installation instructions.

# undidR 0.1.0

* Initial development version (not yet submitted to CRAN).
* Provides a framework for implementing difference-in-differences with unpoolable data.