# undidR

``` r

library(undidR)
```

## Introduction

The **undidR** package implements difference-in-differences with
unpoolable data (UNDID); a framework that enables the estimation of the
average treatment effect on the treated (ATT) when the data from
different silos is not poolable. UNDID allows for staggered or common
adoption and the inclusion of covariates.

In addition, **undidR** also implements the randomization inference (RI)
procedure for difference-in-differences described in [MacKinnon and Webb
(2020)](https://doi.org/10.1016/j.jeconom.2020.04.024) to calculate RI
p-values.

Below is an overview of the **undidR** framework:

![Schematic of the UNDID framework.](figures/undidR_schematic.png)

Schematic of the UNDID framework.

The following sections detail some examples of implementing **undidR**
at each of its three stages for both staggered and common adoption
scenarios.

## 1. Stage One: Initialize

When calling
[`create_init_csv()`](https://ebjamieson97.github.io/undidR/reference/create_init_csv.md)
silo names must be specified along with their corresponding treatment
times. Consequently, the `silos_names` vector must be the same length as
the `treatment_times` vector.

All dates must be entered in the same date format. To see valid date
formats within the **undidR** package call
[`undid_date_formats()`](https://ebjamieson97.github.io/undidR/reference/undid_date_formats.md).

Covariates may be specified when calling either
[`create_init_csv()`](https://ebjamieson97.github.io/undidR/reference/create_init_csv.md)
or when calling
[`create_diff_df()`](https://ebjamieson97.github.io/undidR/reference/create_diff_df.md)
via the `covariates` parameter.

The choice of weights is also set during the initialization stage. The
options of weights are one of: `"none"`, `"diff"`, `"att"`, or `"both"`.
Each of these options describes levels at which the weights are applied.
The `"diff"` option uses weights based off of the number of observations
(treated and untreated) associated with each contrast (difference) at
each silo. The weights are used when computing the subaggregate ATTs
from the differences. The counts of these observations are recorded
during stage two and kept in the `n` column of the `diff_df` CSV files.
Likewise, the number of observations after treatment time are stored in
the `n_t` column. The `"att"` weighting option uses the number of
post-treatment observations from treated silos associated with each
subaggregate ATT as weights when computing the aggregate ATT from the
subaggregate ATTs.

The `implementation` argument of
[`create_diff_df()`](https://ebjamieson97.github.io/undidR/reference/create_diff_df.md)
sets how the silos adjust for covariates under staggered adoption. With
`"blended"` (the default), each silo estimates the effects of the
covariates separately for every pair of periods. With `"region"`, each
silo estimates one effect per covariate from all of its periods, as the
**didintR** package does with `ccc = "region"`. With `"both"`, the silos
compute both, and the choice is made in stage three. Without covariates,
the two are the same.

### 1.1 Common Treatment Time (Stage One)

``` r

# First, an initializing CSV is created detailing the silos
# and their treatment times. Control silos (here, 73 and 46)
# should be labelled with "control".
init <- create_init_csv(silo_names = c("73", "46", "71", "58"),
                        start_times = "1989",
                        end_times = "2000",
                        treatment_times = c("control", "control",
                                            "1991", "1991"))
#> init.csv saved to: /tmp/RtmpoaPe0f/init.csv
init
#>   silo_name start_time end_time treatment_time
#> 1        73       1989     2000        control
#> 2        46       1989     2000        control
#> 3        71       1989     2000           1991
#> 4        58       1989     2000           1991

# After the initializing CSV file is created, `create_diff_df()`
# can be called. This creates the empty differences data frame which
# will then be filled out at each individual silo for its respective portion.
init_filepath <- normalizePath(file.path(tempdir(), "init.csv"),
                               winslash = "/", mustWork = FALSE)
empty_diff_df <- create_diff_df(init_filepath, date_format = "yyyy",
                                freq = "yearly", weights = "both")
#> empty_diff_df.csv saved to: /tmp/RtmpoaPe0f/empty_diff_df.csv
empty_diff_df
#>   silo_name treat common_treatment_time start_time end_time weights
#> 1        73     0                  1991       1989     2000    both
#> 2        46     0                  1991       1989     2000    both
#> 3        71     1                  1991       1989     2000    both
#> 4        58     1                  1991       1989     2000    both
#>   diff_estimate diff_var diff_estimate_covariates diff_var_covariates
#> 1            NA       NA                       NA                  NA
#> 2            NA       NA                       NA                  NA
#> 3            NA       NA                       NA                  NA
#> 4            NA       NA                       NA                  NA
#>   covariates date_format   freq  n n_t anonymize_size implementation
#> 1       none        yyyy 1 year NA  NA             NA        blended
#> 2       none        yyyy 1 year NA  NA             NA        blended
#> 3       none        yyyy 1 year NA  NA             NA        blended
#> 4       none        yyyy 1 year NA  NA             NA        blended
```

### 1.2 Staggered Adoption (Stage One)

``` r

# The initializing CSV for staggered adoption is created in the same way.
# When `create_diff_df()` is run, it will automatically detect whether or not
# the initial setup is for a common adoption or staggered adoption scenario.
init <- create_init_csv(silo_names = c("73", "46", "54", "23", "86", "32",
                                       "71", "58", "64", "59", "85", "57"),
                        start_times = "1989",
                        end_times = "2000",
                        treatment_times = c(rep("control", 6),
                                            "1991", "1993", "1996", "1997",
                                            "1997", "1998"))
#> init.csv saved to: /tmp/RtmpoaPe0f/init.csv
init
#>    silo_name start_time end_time treatment_time
#> 1         73       1989     2000        control
#> 2         46       1989     2000        control
#> 3         54       1989     2000        control
#> 4         23       1989     2000        control
#> 5         86       1989     2000        control
#> 6         32       1989     2000        control
#> 7         71       1989     2000           1991
#> 8         58       1989     2000           1993
#> 9         64       1989     2000           1996
#> 10        59       1989     2000           1997
#> 11        85       1989     2000           1997
#> 12        57       1989     2000           1998

# Creating the empty differences data frame and associated CSV file is
# the same for the case of staggered adoption as it is for common adoption.
init_filepath <- normalizePath(file.path(tempdir(), "init.csv"),
                               winslash = "/", mustWork = FALSE)
empty_diff_df <- create_diff_df(init_filepath, date_format = "yyyy",
                                freq = "yearly", weights = "both",
                                covariates = c("asian", "black", "male"))
#> empty_diff_df.csv saved to: /tmp/RtmpoaPe0f/empty_diff_df.csv
head(empty_diff_df, 4)
#>   silo_name gvar treat diff_times        gt RI start_time end_time weights
#> 1        73 1991     0  1991;1990 1991;1991  0       1989     2000    both
#> 2        73 1991     0  1992;1990 1991;1992  0       1989     2000    both
#> 3        73 1991     0  1993;1990 1991;1993  0       1989     2000    both
#> 4        73 1991     0  1994;1990 1991;1994  0       1989     2000    both
#>   diff_estimate diff_var diff_estimate_covariates diff_var_covariates
#> 1            NA       NA                       NA                  NA
#> 2            NA       NA                       NA                  NA
#> 3            NA       NA                       NA                  NA
#> 4            NA       NA                       NA                  NA
#>         covariates date_format   freq  n n_t anonymize_size
#> 1 asian;black;male        yyyy 1 year NA  NA             NA
#> 2 asian;black;male        yyyy 1 year NA  NA             NA
#> 3 asian;black;male        yyyy 1 year NA  NA             NA
#> 4 asian;black;male        yyyy 1 year NA  NA             NA
#>            treatment_times implementation
#> 1 1991;1993;1996;1997;1998        blended
#> 2 1991;1993;1996;1997;1998        blended
#> 3 1991;1993;1996;1997;1998        blended
#> 4 1991;1993;1996;1997;1998        blended
```

## 2. Stage Two: Silos

The second stage function,
[`undid_stage_two()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_two.md),
creates two CSV files. The first is the filled portion of the
differences data frame for the respective silo. The second captures the
mean of the outcome variable (and, with covariates, the
covariate-adjusted time effects) from the `start_time` to the `end_time`
in intervals of `freq`. In the case of common adoption, or if only
`implementation = "region"` was chosen, the second CSV file is all that
is needed, so the first one is not created.

These are returned from
[`undid_stage_two()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_two.md)
as a list of two data frames which can be accessed by the suffixes of
`$diff_df` and `$trends_data`, respectively.

In order to accommodate silos that might have very stringent data
sharing policies, there is an option of `anonymize_weights` (defaults to
`FALSE`) during the second stage. If selected, it will round the counts
in the `n` column (in the trends data and diff matrix) as well as the
`n_t` column to the closest value of `anonymize_size` (which defaults to
5).

The
[`undid_stage_two()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_two.md)
looks for covariates based on how they are spelled in the
`empty_diff_df.csv` file. This means that silos may have to rename their
covariate columns.

Covariates may be numeric or categorical. Character and factor
covariates are automatically converted into dummy variables, omitting
one reference category: the lowest level for factor columns, or
otherwise the first category after sorting. Categorical covariates that
are stored as numeric codes (e.g. an education variable coded `1`, `2`,
`3`) can be declared with the `factor` argument, either as a character
vector (`factor = c("educ", "race")`) or as formula(s)
(`factor = ~educ + race`).

Rows with missing values in the time, outcome, or covariate columns are
dropped with a warning that reports how many values were missing in each
column. Values that are empty or contain only whitespace are treated as
missing.

### 2.1 Common Treatment Time (Stage Two)

``` r

# When calling `undid_stage_two()`, ensure that the `time_column` of
# the `silo_df` contains only character values, i.e. date strings.
silo_data <- silo71
silo_data$year <- as.character(silo_data$year)
empty_diff_filepath <- system.file("extdata/common", "empty_diff_df.csv",
                                   package = "undidR")
stage2 <- undid_stage_two(empty_diff_filepath, silo_name = "71",
                          silo_df = silo_data, time_column = "year",
                          outcome_column = "coll", silo_date_format = "yyyy")
#> trends_data_71.csv saved to: /tmp/RtmpoaPe0f/trends_data_71.csv
#> This is the only file needed from this silo for common adoption. There is no filled_diff_df_71.csv.
head(stage2$trends_data, 4)
#>   silo_name treatment_time time mean_outcome lambda_covariates       covariates
#> 1        71           1991 1989    0.3061224         0.3632076 asian;black;male
#> 2        71           1991 1990    0.2708333         0.3471528 asian;black;male
#> 3        71           1991 1991    0.4000000         0.4660177 asian;black;male
#> 4        71           1991 1992    0.3400000         0.4187409 asian;black;male
#>   date_format   freq  n diff_var diff_var_covariates weights anonymize_size
#> 1        yyyy 1 year 49       NA                  NA    both             NA
#> 2        yyyy 1 year 48       NA                  NA    both             NA
#> 3        yyyy 1 year 45       NA                  NA    both             NA
#> 4        yyyy 1 year 50       NA                  NA    both             NA
#>   implementation
#> 1        blended
#> 2        blended
#> 3        blended
#> 4        blended
```

### 2.2 Staggered Adoption (Stage Two)

``` r

# Here we can see that calling `undid_stage_two()` for staggered adoption
# is no different than calling `undid_stage_two()` for common adoption.
# It also returns the filled differences data frame.
silo_data <- silo71
silo_data$year <- as.character(silo_data$year)
empty_diff_filepath <- system.file("extdata/staggered", "empty_diff_df.csv",
                                    package = "undidR")
stage2 <- undid_stage_two(empty_diff_filepath, silo_name = "71",
                          silo_df = silo_data, time_column = "year",
                          outcome_column = "coll", silo_date_format = "yyyy")
#> filled_diff_df_71.csv saved to: /tmp/RtmpoaPe0f/filled_diff_df_71.csv
#> trends_data_71.csv saved to: /tmp/RtmpoaPe0f/trends_data_71.csv
head(stage2$diff_df, 4)
#>   silo_name gvar treat diff_times        gt RI start_time end_time weights
#> 1        71 1991     1  1991;1990 1991;1991  0       1989     2000    both
#> 2        71 1991     1  1992;1990 1991;1992  0       1989     2000    both
#> 3        71 1991     1  1993;1990 1991;1993  0       1989     2000    both
#> 4        71 1991     1  1994;1990 1991;1994  0       1989     2000    both
#>   diff_estimate    diff_var diff_estimate_covariates diff_var_covariates
#> 1    0.12916667 0.009655194              0.116348472         0.009930942
#> 2    0.06916667 0.008781435              0.069515594         0.008624581
#> 3    0.02546296 0.008134930              0.005133291         0.008084684
#> 4    0.02703901 0.008748277              0.029958108         0.008704568
#>         covariates date_format   freq   n n_t anonymize_size
#> 1 asian;black;male        yyyy 1 year  93  45             NA
#> 2 asian;black;male        yyyy 1 year  98  50             NA
#> 3 asian;black;male        yyyy 1 year 102  54             NA
#> 4 asian;black;male        yyyy 1 year  95  47             NA
#>            treatment_times implementation
#> 1 1991;1993;1996;1997;1998 blended;region
#> 2 1991;1993;1996;1997;1998 blended;region
#> 3 1991;1993;1996;1997;1998 blended;region
#> 4 1991;1993;1996;1997;1998 blended;region
head(stage2$trends_data, 4)
#>   silo_name treatment_time time mean_outcome lambda_covariates       covariates
#> 1        71           1991 1989    0.3061224         0.3632076 asian;black;male
#> 2        71           1991 1990    0.2708333         0.3471528 asian;black;male
#> 3        71           1991 1991    0.4000000         0.4660177 asian;black;male
#> 4        71           1991 1992    0.3400000         0.4187409 asian;black;male
#>   date_format   freq  n diff_var diff_var_covariates weights anonymize_size
#> 1        yyyy 1 year 49       NA                  NA    both             NA
#> 2        yyyy 1 year 48       NA                  NA    both             NA
#> 3        yyyy 1 year 45       NA                  NA    both             NA
#> 4        yyyy 1 year 50       NA                  NA    both             NA
#>   implementation
#> 1 blended;region
#> 2 blended;region
#> 3 blended;region
#> 4 blended;region
```

## 3. Stage Three: Analysis

The third stage of **undidR** produces the aggregate ATT estimate, its
standard errors, and its p-values, as well as group level ATT estimates
for staggered adoption.

In the case of staggered adoption, the first step is ATT(r,t), the
effect on treated silo r in period t. It is the change in the silo’s
outcome since the period before treatment, minus the average change of
its control silos. The group level ATTs are averages of these. They can
be grouped by treatment time (`agg = "cohort"`), by silo
(`agg = "region"`), by treatment time and period (`agg = "simple"`), by
time since treatment (`agg = "time"`), or by period
(`agg = "calendar"`). `agg = "rgt"` shows each ATT(r,t). The aggregate
ATT is the average of the group level ATTs.

If the silos adopted different policies, `agg = "policy"` computes one
ATT per policy. The policies are given with `treated_policies`, for
example `c("71" = "A", "58" = "B")`. See
[`?undid_stage_three`](https://ebjamieson97.github.io/undidR/reference/undid_stage_three.md)
for all options.

In the case of common adoption only the aggregate ATT is computed. It is
the coefficient on the treatment indicator in a regression of the time
effects of every silo (from the trends data) on silo and time fixed
effects, weighted by the number of observations of each silo and period.

[`undid_stage_three()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_three.md)
returns an object with the class `UnDiDObj` which has four S3 methods:
[`summary()`](https://rdrr.io/r/base/summary.html),
[`print()`](https://rdrr.io/r/base/print.html),
[`coef()`](https://rdrr.io/r/stats/coef.html), and
[`plot()`](https://rdrr.io/r/graphics/plot.default.html).
[`summary()`](https://rdrr.io/r/base/summary.html) and
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) are likely the
most useful.

With the [`plot()`](https://rdrr.io/r/graphics/plot.default.html) method
for `UnDiDObj`, you can specify the `event` parameter as `event = TRUE`
in order to produce an event study plot. You can specify the confidence
intervals on the event study plot with `ci` (defaults to 0.95) and the
window for which you want to observe the event study plot can be
restricted by setting `event_window = c(start, end)` where `start` and
`end` are numeric values describing the periods before and after
treatment time. The
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) method also
inherits standard parameters normally used in
[`plot()`](https://rdrr.io/r/graphics/plot.default.html).

With `plot_type = "conditional2"`, the
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) method shows
the change in the outcome of each treated silo since the period before
its treatment, next to the average change of its control silos.

Further, for staggered adoption, you can access the ATT(r,t)’s with
`UnDiDObj$att_rt` and, for `implementation = "blended"`, the diff matrix
that they are computed from with `UnDiDObj$diff`. Likewise, you can
access the trends data with `UnDiDObj$trends`.

### 3.1 Common Treatment Time (Stage Three)

``` r

# `undid_stage_three()`, given a `dir_path`, will search that folder
# for all CSV files that begin with "filled_diff_df_" (not needed
# for common adoption) or "trends_data_" and stitch them together in order to compute the group level ATTs,
# aggregate ATT and associated standard errors and p-values.
dir_path <- system.file("extdata/common", package = "undidR")
results <- undid_stage_three(dir_path, covariates = FALSE, nperm = 399)
#> Warning in .ri_assignments(observed, nperm): 'nperm' was set to 399 but only 5 exist.
#> Setting nperm =  5
#> Warning in .ri_assignments(observed, nperm): 'nperm' is less than 399.
summary(results)
#> 
#>   Weighting: both
#>   Aggregation: none
#>   Adoption: common
#>   Not-yet-treated: FALSE
#>   Covariates: none
#>   Implementation: blended
#>   HCCME: hc1
#>   Period Length: 1 year
#>   First Period: 1989
#>   Last Period: 2000
#>   Permutations: 5
#> 
#> Aggregate Results:
#>         ATT Std. Error   p-value RI p-value Jackknife SE Jackknife p-value
#>  0.02179189 0.03649504 0.5546297  0.6208194   0.04421929         0.6559589
#> 
#> No sub-aggregate estimates available.
plot(results)
```

![](undidR_files/figure-html/unnamed-chunk-6-1.png)

### 3.2 Staggered Adoption (Stage Three)

``` r

# When calling `undid_stage_three()` for staggered adoption it is
# important to specify the aggregation method, `agg`.
dir_path <- system.file("extdata/staggered", package = "undidR")
results <- undid_stage_three(dir_path, agg = "region", covariates = TRUE,
                             nperm = 399)
head(results$diff, 4)
#>    silo_name       gvar treat diff_times        gt RI start_time   end_time
#> 1         23 1991-01-01     0  1991;1990 1991;1991  0 1989-01-01 2000-01-01
#> 31        32 1991-01-01     0  1991;1990 1991;1991  0 1989-01-01 2000-01-01
#> 61        46 1991-01-01     0  1991;1990 1991;1991  0 1989-01-01 2000-01-01
#> 91        54 1991-01-01     0  1991;1990 1991;1991  0 1989-01-01 2000-01-01
#>    weights diff_estimate    diff_var diff_estimate_covariates
#> 1     both    0.04995599 0.003043494               0.04003924
#> 31    both    0.15384615 0.010838138               0.10568820
#> 61    both    0.09447415 0.009542786               0.09122789
#> 91    both   -0.13125000 0.009396742              -0.12815145
#>    diff_var_covariates       covariates date_format   freq   n n_t
#> 1          0.003095877 asian;black;male        yyyy 1 year 334 142
#> 31         0.011408907 asian;black;male        yyyy 1 year  92  40
#> 61         0.009400278 asian;black;male        yyyy 1 year 106  51
#> 91         0.009625202 asian;black;male        yyyy 1 year 109  45
#>    anonymize_size          treatment_times implementation diff_times_post
#> 1              NA 1991;1993;1996;1997;1998 blended;region      1991-01-01
#> 31             NA 1991;1993;1996;1997;1998 blended;region      1991-01-01
#> 61             NA 1991;1993;1996;1997;1998 blended;region      1991-01-01
#> 91             NA 1991;1993;1996;1997;1998 blended;region      1991-01-01
#>    diff_times_pre          t
#> 1      1990-01-01 1991-01-01
#> 31     1990-01-01 1991-01-01
#> 61     1990-01-01 1991-01-01
#> 91     1990-01-01 1991-01-01

head(results$trends, 4)
#>   silo_name treatment_time       time mean_outcome lambda_covariates
#> 1        23        control 1989-01-01    0.3963415         0.4285904
#> 2        23        control 1990-01-01    0.4218750         0.4585632
#> 3        23        control 1991-01-01    0.4718310         0.4980372
#> 4        23        control 1992-01-01    0.4625850         0.4820022
#>         covariates date_format   freq   n diff_var diff_var_covariates weights
#> 1 asian;black;male        yyyy 1 year 164       NA                  NA    both
#> 2 asian;black;male        yyyy 1 year 192       NA                  NA    both
#> 3 asian;black;male        yyyy 1 year 142       NA                  NA    both
#> 4 asian;black;male        yyyy 1 year 147       NA                  NA    both
#>   anonymize_size implementation time_label treatment_date         y period
#> 1             NA blended;region       1989           <NA> 0.4285904      1
#> 2             NA blended;region       1990           <NA> 0.4585632      2
#> 3             NA blended;region       1991           <NA> 0.4980372      3
#> 4             NA blended;region       1992           <NA> 0.4820022      4
#>   time_since_treatment
#> 1                   NA
#> 2                   NA
#> 3                   NA
#> 4                   NA

summary(results)
#> 
#>   Weighting: both
#>   Aggregation: region
#>   Adoption: staggered
#>   Not-yet-treated: FALSE
#>   Covariates: asian, black, male
#>   Implementation: blended
#>   HCCME: hc1
#>   Period Length: 1 year
#>   First Period: 1989
#>   Last Period: 2000
#>   Permutations: 399
#> 
#> Aggregate Results:
#>         ATT Std. Error    p-value RI p-value Jackknife SE Jackknife p-value
#>  0.07249575 0.02620402 0.03952472       0.06   0.03568103        0.06704623
#> 
#> Subaggregate Results:
#> Silo                        ATT         SE    p-value   RI p-val      JK SE   JK p-val     Weight
#> ------------------------------------------------------------------------------------------------- 
#> 57                      -0.0751     0.0698     0.3947     0.2925         NA         NA     0.0494
#> 58                       0.0474     0.0176     0.0309     0.4775         NA         NA     0.2305
#> 59                       0.1428     0.0377     0.0323     0.0850         NA         NA     0.2922
#> 64                       0.0454     0.0232     0.1222     0.5750         NA         NA     0.0910
#> 71                       0.0426     0.0205     0.0678     0.3200         NA         NA     0.2428
#> 85                       0.0966     0.0225     0.0231     0.3250         NA         NA     0.0941

plot(results, main = "My Parallel Trends Plot")
```

![](undidR_files/figure-html/unnamed-chunk-7-1.png)

``` r

plot(results, event = TRUE, ci = 0.9, event_window = c(-2, 5),
     main = "My Event Study Plot")
```

![](undidR_files/figure-html/unnamed-chunk-8-1.png)

``` r

plot(results, plot_type = "conditional2", treated_silos = "71")
```

![](undidR_files/figure-html/unnamed-chunk-9-1.png)

### 3.3 Same Results as didintR

If the data can be pooled, `didint()` from the **didintR** package can
be used instead. With `implementation = "region"`, **undidR** gives the
same results as `didint()` with `ccc = "region"`, although no silo
shares its data. The example below repeats [the first example of the
didintR
website](https://ebjamieson97.github.io/didintR/articles/didintR.html#running-didint),
which uses all 51 silos and three covariates.

Here, the silos compute both implementations (`implementation = "both"`
in stage one), and `implementation` in stage three sets which one is
used.

``` r

merit <- read.csv("https://raw.githubusercontent.com/ebjamieson97/DiDInt.jl/main/test/data/merit.csv")
treated <- c("34" = 2000, "57" = 1998, "58" = 1993, "59" = 1997, "61" = 1999,
             "64" = 1996, "71" = 1991, "72" = 1998, "85" = 1997, "88" = 2000)
silos <- as.character(unique(merit$state))
times <- ifelse(silos %in% names(treated), treated[silos], "control")

# Stage one
dir <- file.path(tempdir(), "merit")
dir.create(dir)
create_init_csv(silos, "1989", "2000", times, filepath = dir)
create_diff_df(file.path(dir, "init.csv"), date_format = "yyyy",
               freq = "yearly", covariates = c("male", "asian", "black"),
               implementation = "both", filepath = dir)

# Stage two, which every silo would run on its own data
for (silo in silos) {
  undid_stage_two(file.path(dir, "empty_diff_df.csv"), silo_name = silo,
                  silo_df = merit[merit$state == silo, ], time_column = "year",
                  outcome_column = "coll", filepath = dir)
}

# Stage three
set.seed(1234)
region <- undid_stage_three(dir, covariates = TRUE, implementation = "region",
                            nperm = 399)
summary(region)
```

``` text
  Weighting: both
  Aggregation: cohort
  Adoption: staggered
  Not-yet-treated: FALSE
  Covariates: male, asian, black
  Implementation: region
  HCCME: hc1
  Period Length: 1 year
  First Period: 1989
  Last Period: 2000
  Permutations: 399

Aggregate Results:
        ATT  Std. Error      p-value RI p-value Jackknife SE Jackknife p-value
 0.04624138 0.007698811 0.0009592368     0.1475   0.01235155      0.0004690204

Subaggregate Results:
Treatment Time              ATT         SE    p-value   RI p-val      JK SE   JK p-val     Weight
------------------------------------------------------------------------------------------------- 
1991                     0.0553     0.0222     0.0343     0.4850         NA         NA     0.2018
1993                     0.0504     0.0162     0.0169     0.5275         NA         NA     0.1915
1996                     0.0424     0.0256     0.1725     0.6225         NA         NA     0.0757
1997                     0.0607     0.0236     0.0370     0.2550     0.0329     0.0708     0.3211
1998                     0.0398     0.0407     0.3725     0.4975     0.0813     0.6266     0.1086
1999                     0.0017     0.0035     0.7073     0.9750         NA         NA     0.0355
2000                    -0.0253     0.0333     0.5862     0.7475     0.0971     0.7953     0.0658
```

The estimates and standard errors are those on the didintR website, also
for each treatment time. The RI p-values differ a little, because the
two packages draw different permutations.

|  | ATT | Standard error | Jackknife standard error |
|----|----|----|----|
| `didint()` with `ccc = "region"` | 0.0462414 | 0.0076988 | 0.0123516 |
| [`undid_stage_three()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_three.md) with `implementation = "region"` | 0.0462414 | 0.0076988 | 0.0123516 |

The other implementation uses the same files. Its aggregate ATT is
0.0429:

``` r

blended <- undid_stage_three(dir, covariates = TRUE,
                             implementation = "blended", nperm = 399)
```

## References

You can access citations by calling `citation("undidR")`.

``` r

citation("undidR")
#> To cite the UN-DID paper, please use:
#> 
#>   Karim S, Webb M, Austin N, Strumpf E (2026).
#>   "Difference-in-Differences with Unpoolable Data." _arXiv preprint
#>   arXiv:2403.15910_. <https://arxiv.org/abs/2403.15910>.
#> 
#> If you are using randomization inference p-values, please also cite:
#> 
#>   MacKinnon J, Webb M (2020). "Randomization inference for
#>   difference-in-differences with few treated clusters." _Journal of
#>   Econometrics_, *218*(2), 435-450.
#>   <https://doi.org/10.1016/j.jeconom.2020.04.024>.
#> 
#> To cite the undidR software package:
#> 
#>   Jamieson E (2025). "undidR: Difference-in-Differences with Unpoolable
#>   Data." R package version 4.0.0,
#>   <https://doi.org/10.32614/CRAN.package.undidR>.
#> 
#> To see these entries in BibTeX format, use 'print(<citation>,
#> bibtex=TRUE)', 'toBibtex(.)', or set
#> 'options(citation.bibtex.max=999)'.
```

You can also call `print(citation("undidR"), bibtex = TRUE)`.

``` r

print(citation("undidR"), bibtex = TRUE)
#> To cite the UN-DID paper, please use:
#> 
#>   Karim S, Webb M, Austin N, Strumpf E (2026).
#>   "Difference-in-Differences with Unpoolable Data." _arXiv preprint
#>   arXiv:2403.15910_. <https://arxiv.org/abs/2403.15910>.
#> 
#> A BibTeX entry for LaTeX users is
#> 
#>   @Article{,
#>     title = {Difference-in-Differences with Unpoolable Data},
#>     author = {Sunny Karim and Matthew D. Webb and Nichole Austin and Erin Strumpf},
#>     year = {2026},
#>     journal = {arXiv preprint arXiv:2403.15910},
#>     url = {https://arxiv.org/abs/2403.15910},
#>   }
#> 
#> If you are using randomization inference p-values, please also cite:
#> 
#>   MacKinnon J, Webb M (2020). "Randomization inference for
#>   difference-in-differences with few treated clusters." _Journal of
#>   Econometrics_, *218*(2), 435-450.
#>   <https://doi.org/10.1016/j.jeconom.2020.04.024>.
#> 
#> A BibTeX entry for LaTeX users is
#> 
#>   @Article{,
#>     title = {Randomization inference for difference-in-differences with few treated clusters},
#>     author = {James G. MacKinnon and Matthew D. Webb},
#>     year = {2020},
#>     journal = {Journal of Econometrics},
#>     volume = {218},
#>     number = {2},
#>     pages = {435-450},
#>     url = {https://doi.org/10.1016/j.jeconom.2020.04.024},
#>   }
#> 
#> To cite the undidR software package:
#> 
#>   Jamieson E (2025). "undidR: Difference-in-Differences with Unpoolable
#>   Data." R package version 4.0.0,
#>   <https://doi.org/10.32614/CRAN.package.undidR>.
#> 
#> A BibTeX entry for LaTeX users is
#> 
#>   @Misc{,
#>     title = {undidR: Difference-in-Differences with Unpoolable Data},
#>     author = {Eric Jamieson},
#>     year = {2025},
#>     note = {R package version 4.0.0},
#>     url = {https://doi.org/10.32614/CRAN.package.undidR},
#>   }
```

Karim, S., Webb, M., Austin, N., and Strumpf, E. 2024.
Difference-in-Differences with Unpoolable Data.
<https://arxiv.org/abs/2403.15910>

MacKinnon, J. and Webb, M. 2020. Randomization inference for
difference-in-differences with few treated clusters. Journal of
Econometrics. <https://doi.org/10.1016/j.jeconom.2020.04.024>
