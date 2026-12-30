# Computes UNDID results

Takes in the filled diff df and trends data CSV files of all silos and
computes the aggregate ATT and the subaggregate ATTs, with their
standard errors and p-values. The results can be plotted with
[`plot.UnDiDObj()`](https://ebjamieson97.github.io/undidR/reference/plot.UnDiDObj.md).

## Usage

``` r
undid_stage_three(
  dir_path,
  agg = "cohort",
  weights = NULL,
  covariates = FALSE,
  notyet = FALSE,
  nperm = 999,
  verbose = 500,
  check_anon_size = FALSE,
  hc = "hc1",
  only = NULL,
  omit = NULL,
  ri_kernel_cutoff = 99,
  implementation = NULL,
  treated_policies = NULL,
  combine_policies = FALSE,
  policy_weighting = "equal"
)
```

## Arguments

- dir_path:

  A character specifying the filepath to the folder containing all of
  the filled diff df and trends data CSV files.

- agg:

  A character which specifies how the ATTs are aggregated in the case of
  staggered adoption. Defaults to `"cohort"`. The options and their
  subaggregate ATTs are:

  - `"cohort"`: one for each treatment time.

  - `"region"`: one for each treated silo.

  - `"simple"`: one for each treatment time and period.

  - `"rgt"`: one for each treated silo and period, i.e. the ATT(r,t)'s.

  - `"time"`: one for each number of periods since treatment.

  - `"calendar"`: one for each period.

  - `"policy"`: none, but one ATT for each policy (see
    `treated_policies`).

  - `"policy_cohort"`, `"policy_gt"`, `"policy_time"`,
    `"policy_calendar"`: one ATT for each policy, with the subaggregate
    ATTs of `"cohort"`, `"simple"`, `"time"`, and `"calendar"` within
    each policy.

  Under common adoption, there are no subaggregate ATTs. The policy
  options then all give one ATT for each policy.

- weights:

  A string, determines which of the weighting methodologies should be
  used. Options are: `"none"`, `"diff"`, `"att"`, or `"both"`. Defaults
  to the choice made in
  [`create_diff_df()`](https://ebjamieson97.github.io/undidR/reference/create_diff_df.md),
  which is `"both"` unless another one was given. `"diff"` weights the
  control silos of each ATT(r,t) by their numbers of observations,
  `"att"` weights the ATT(r,t)'s by the numbers of treated observations,
  and `"both"` does both. Under common adoption, every option other than
  `"none"` weights by the number of observations of each silo and
  period.

- covariates:

  A logical value (either `TRUE` or `FALSE`) which specifies whether to
  use the estimates that adjust for the covariates. Defaults to `FALSE`.

- notyet:

  A logical value which declares if silos that are treated later should
  be used as controls before their treatment, in addition to the
  never-treated silos. Defaults to `FALSE`.

- nperm:

  Number of random permutations of treatment assignment to use when
  calculating the randomization inference p-value. Defaults to `999`. If
  there are fewer, all of them are used.

- verbose:

  A numeric value (or `NULL`) which toggles messages showing the
  progress of the randomization inference once every `verbose`
  iterations. Defaults to `500`. Only applies to staggered adoption.

- check_anon_size:

  A logical value, which if `TRUE` displays which silos enabled the
  `anonymize_weights` argument in stage two, and their respective
  `anonymize_size` values. Defaults to `FALSE`.

- hc:

  Specify which heteroskedasticity-consistent covariance matrix
  estimator (HCCME) should be used. Options are `0`, `1`, `2`, `3`, and
  `4` (or `"hc0"`, `"hc1"`, `"hc2"`, `"hc3"`, `"hc4"`). Defaults to
  `"hc1"`.

- only:

  A character vector of silos to include. Defaults to `NULL`.

- omit:

  A character vector of silos to omit. Defaults to `NULL`.

- ri_kernel_cutoff:

  The randomization inference p-values are kernel-smoothed if fewer than
  this number of permutations are used. Defaults to `99`. Use `NULL`,
  `FALSE` or `0` for no smoothing.

- implementation:

  Either `"blended"` or `"region"` (see Details). Defaults to `NULL`,
  which uses the choice made in
  [`create_diff_df()`](https://ebjamieson97.github.io/undidR/reference/create_diff_df.md)
  (the first one if both were chosen).

- treated_policies:

  For the policy options of `agg`: a vector with the policy of every
  treated silo, named by the silos, e.g. `c("71" = "A", "58" = "B")`.

- combine_policies:

  A logical value. For the policy options of `agg`, `TRUE` also computes
  a pooled ATT, the average of the ATTs of the policies. Defaults to
  `FALSE`.

- policy_weighting:

  The weights of the policies in the pooled ATT: `"equal"` (default),
  `"treated_obs"` (the numbers of treated observations),
  `"treated_cells"` (the numbers of ATT(r,t)'s), or `"treated_regions"`
  (the numbers of treated silos).

## Value

An UnDiDObj with S3 methods of
[`summary()`](https://rdrr.io/r/base/summary.html),
[`plot()`](https://rdrr.io/r/graphics/plot.default.html),
[`print()`](https://rdrr.io/r/base/print.html), and
[`coef()`](https://rdrr.io/r/stats/coef.html). It is a list with the
aggregate results (`$agg`), the subaggregate results (`$sub`), the
ATT(r,t)'s (`$att_rt`), the data that were used (`$diff` and `$trends`),
and the settings (`$specs`).

## Details

**Staggered adoption.** For every treated silo r and every period t from
its treatment on, ATT(r,t) is the change in the silo's outcome since the
period before treatment, minus the average change of its control silos.
The subaggregate ATTs chosen with `agg` are averages of ATT(r,t)'s, and
the aggregate ATT is an average of the subaggregate ATTs. See Karim,
Webb, Austin, and Strumpf (2026) and Karim and Webb (2026).

**Common adoption.** The aggregate ATT is the coefficient on the
treatment indicator in a regression of the time effects of every silo
(from the trends data CSV files) on silo and time fixed effects,
weighted by the number of observations of each silo and period. See
Section 5.1 of Karim, Webb, Austin, and Strumpf (2026). This is also
used under staggered adoption if all silos for which an ATT can be
computed have the same treatment time.

**Implementation.** `"blended"` uses the filled diff df CSV files, where
the effects of the covariates are estimated separately for every pair of
periods. `"region"` uses the trends data CSV files, where every silo has
one effect per covariate for all periods. Both are the same without
covariates and under common adoption. The results of `"region"` are
those of the didintR package with `ccc = "region"`.

**Inference.** The jackknife leaves out one silo at a time and is
centered at the mean of the resulting estimates. It needs at least two
treated and two control silos. The randomization inference p-value is
the share of assignments of the treatment times (counting the actual
one) with an estimate at least as large as the actual estimate in
absolute value (MacKinnon and Webb, 2020). It is kernel-smoothed (Racine
and MacKinnon, 2007) if there are few assignments. The standard error of
a single ATT(r,t) is not defined for `"hc2"`, `"hc3"`, and `"hc4"`.

## Examples

``` r

# Execute `undid_stage_three()`
dir <- system.file("extdata/staggered", package = "undidR")
# \donttest{
   # Recommended: nperm >= 399 for reasonable precision
   result <- undid_stage_three(dir, agg = "cohort", nperm = 399)

   # View the summary of results
   summary(result)
#> 
#>   Weighting: both
#>   Aggregation: cohort
#>   Adoption: staggered
#>   Not-yet-treated: FALSE
#>   Covariates: none
#>   Implementation: blended
#>   HCCME: hc1
#>   Period Length: 1 year
#>   First Period: 1989
#>   Last Period: 2000
#>   Permutations: 399
#> 
#> Aggregate Results:
#>         ATT Std. Error   p-value RI p-value Jackknife SE Jackknife p-value
#>  0.07585688 0.03580278 0.1014857       0.05   0.04066666         0.0890112
#> 
#> Subaggregate Results:
#> Treatment Time              ATT         SE    p-value   RI p-val      JK SE   JK p-val     Weight
#> ------------------------------------------------------------------------------------------------- 
#> 1991                     0.0334     0.0209     0.1437     0.4700         NA         NA     0.2428
#> 1993                     0.0316     0.0165     0.0977     0.6400         NA         NA     0.2305
#> 1996                     0.0682     0.0243     0.0485     0.5125         NA         NA     0.0910
#> 1997                     0.1478     0.0285     0.0013     0.0575     0.0455     0.0078     0.3863
#> 1998                    -0.0572     0.0429     0.3145     0.5425         NA         NA     0.0494

   # View the parallel trends plot
   plot(result)


   # View the event study plot
   plot(result, event = TRUE)

# }
```
