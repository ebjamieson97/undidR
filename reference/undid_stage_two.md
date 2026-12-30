# Runs UNDID stage two procedures

Based on the information given in the received `empty_diff_df.csv`,
computes the appropriate differences in mean outcomes at the local silo
and saves as `filled_diff_df_$silo_name.csv`. Also stores trends data as
`trends_data_$silo_name.csv`. For common adoption, and if only
`implementation = "region"` was chosen in
[`create_diff_df()`](https://ebjamieson97.github.io/undidR/reference/create_diff_df.md),
the trends data are all that is needed: only
`trends_data_$silo_name.csv` is saved.

## Usage

``` r
undid_stage_two(
  empty_diff_filepath,
  silo_name,
  silo_df,
  time_column,
  outcome_column,
  silo_date_format = NULL,
  consider_covariates = TRUE,
  filepath = tempdir(),
  anonymize_weights = FALSE,
  anonymize_size = 5,
  factor = NULL
)
```

## Arguments

- empty_diff_filepath:

  A character filepath to the `empty_diff_df.csv`.

- silo_name:

  A character indicating the name of the local silo. Ensure spelling is
  the same as it is written in the `empty_diff_df.csv`.

- silo_df:

  A data frame of the local silo's data. Ensure any covariates are
  spelled the same in this data frame as they are in the
  `empty_diff_df.csv`.

- time_column:

  A character which indicates the name of the column in the `silo_df`
  which contains the date data. Ensure the `time_column` references a
  column of character, `Date`, or `POSIXct` values, or of numeric years.

- outcome_column:

  A character which indicates the name of the column in the `silo_df`
  which contains the outcome of interest. Ensure the `outcome_column`
  references a column of numeric values.

- silo_date_format:

  A character which indicates the date format which the date strings in
  the `time_column` are written in.

- consider_covariates:

  An optional logical parameter which if set to `FALSE` ignores any of
  the computations involving the covariates. Defaults to `TRUE`.

- filepath:

  Character value indicating the filepath to save the CSV files.
  Defaults to [`tempdir()`](https://rdrr.io/r/base/tempfile.html).

- anonymize_weights:

  A logical value (defaults `FALSE`) which determines if the counts of n
  (# of obs. used to calculate a contrast/difference) and n_t (# of
  treated obs. used in the calculation of a contrast/difference) should
  be rounded.

- anonymize_size:

  A numeric value. Counts will be rounded to the nearest multiple of
  this value if `anonymize_weights` is `TRUE` (with a minimum value for
  any count being set as the value given for `anonymize_size`).

- factor:

  An optional character vector (e.g. `c("educ", "race")`) or formula(s)
  (e.g. `~educ + race`, `~educ ~race`, or `c(~educ, ~race)`) naming
  covariates that should be treated as categorical even though they are
  not character or factor columns, such as numerically coded categories.
  Character and factor covariates are always treated as categorical.
  Defaults to `NULL`.

## Value

A list of data frames. The first being the filled differences data
frame, and the second being the trends data data frame. Use the suffix
\$diff_df to access the filled differences data frame, and use
\$trends_data to access the trends data data frame. If only the trends
data are needed (see above), the list only has the trends data data
frame.

## Details

Covariates at the local silo should be renamed to match the spelling
used in the `empty_diff_df.csv`.

Covariates may be numeric, logical, character, or factor columns.
Character and factor covariates (and any covariates named in `factor`)
are treated as categorical and are automatically converted into dummy
variables, omitting one reference category. For factor columns, unused
levels are dropped and the reference category is the lowest remaining
level. For all other categorical columns, the categories are ordered
with `sort(method = "radix")` and the first is used as the reference.

Rows with missing values in the time, outcome, or covariate columns are
dropped with a warning that reports the number of missing values in each
affected column. Values in character or factor columns that are empty or
contain only whitespace are treated as missing. Other values are not
modified (e.g. leading or trailing whitespace is not removed).

Infinite values count as missing. Covariates that are collinear with
earlier ones are left out, with a warning.

The trends data have one row per period. Their main columns are:

- `mean_outcome`: the mean of the outcome.

- `lambda_covariates`: the covariate-adjusted time effects of the silo,
  which are estimated from all of its periods.

- `n`: the number of observations.

- `diff_var` and `diff_var_covariates`: the variance of the difference
  between the two periods, without and with covariates. Only for common
  adoption with two periods.

- `weights`, `implementation`, `anonymize_size`: the choices made in
  [`create_diff_df()`](https://ebjamieson97.github.io/undidR/reference/create_diff_df.md)
  and `undid_stage_two()`.

## Examples

``` r
# Load data
silo_data <- silo71
empty_diff_path <- system.file("extdata/staggered", "empty_diff_df.csv",
                               package = "undidR")

# Run `undid_stage_two()`
results <- undid_stage_two(
  empty_diff_filepath = empty_diff_path,
  silo_name = "71",
  silo_df = silo_data,
  time_column = "year",
  outcome_column = "coll",
  silo_date_format = "yyyy"
)
#> filled_diff_df_71.csv saved to: /tmp/RtmpbWQtQ2/filled_diff_df_71.csv
#> trends_data_71.csv saved to: /tmp/RtmpbWQtQ2/trends_data_71.csv

# View results
head(results$diff_df)
#>   silo_name gvar treat diff_times        gt RI start_time end_time weights
#> 1        71 1991     1  1991;1990 1991;1991  0       1989     2000    both
#> 2        71 1991     1  1992;1990 1991;1992  0       1989     2000    both
#> 3        71 1991     1  1993;1990 1991;1993  0       1989     2000    both
#> 4        71 1991     1  1994;1990 1991;1994  0       1989     2000    both
#> 5        71 1991     1  1995;1990 1991;1995  0       1989     2000    both
#> 6        71 1991     1  1996;1990 1991;1996  0       1989     2000    both
#>   diff_estimate    diff_var diff_estimate_covariates diff_var_covariates
#> 1    0.12916667 0.009655194              0.116348472         0.009930942
#> 2    0.06916667 0.008781435              0.069515594         0.008624581
#> 3    0.02546296 0.008134930              0.005133291         0.008084684
#> 4    0.02703901 0.008748277              0.029958108         0.008704568
#> 5    0.17361111 0.008860429              0.168621303         0.008320531
#> 6    0.13594633 0.008360492              0.146360101         0.008139201
#>         covariates date_format   freq   n n_t anonymize_size
#> 1 asian;black;male        yyyy 1 year  93  45             NA
#> 2 asian;black;male        yyyy 1 year  98  50             NA
#> 3 asian;black;male        yyyy 1 year 102  54             NA
#> 4 asian;black;male        yyyy 1 year  95  47             NA
#> 5 asian;black;male        yyyy 1 year 102  54             NA
#> 6 asian;black;male        yyyy 1 year 107  59             NA
#>            treatment_times implementation
#> 1 1991;1993;1996;1997;1998 blended;region
#> 2 1991;1993;1996;1997;1998 blended;region
#> 3 1991;1993;1996;1997;1998 blended;region
#> 4 1991;1993;1996;1997;1998 blended;region
#> 5 1991;1993;1996;1997;1998 blended;region
#> 6 1991;1993;1996;1997;1998 blended;region
head(results$trends_data)
#>   silo_name treatment_time time mean_outcome lambda_covariates       covariates
#> 1        71           1991 1989    0.3061224         0.3632076 asian;black;male
#> 2        71           1991 1990    0.2708333         0.3471528 asian;black;male
#> 3        71           1991 1991    0.4000000         0.4660177 asian;black;male
#> 4        71           1991 1992    0.3400000         0.4187409 asian;black;male
#> 5        71           1991 1993    0.2962963         0.3593793 asian;black;male
#> 6        71           1991 1994    0.2978723         0.3767391 asian;black;male
#>   date_format   freq  n diff_var diff_var_covariates weights anonymize_size
#> 1        yyyy 1 year 49       NA                  NA    both             NA
#> 2        yyyy 1 year 48       NA                  NA    both             NA
#> 3        yyyy 1 year 45       NA                  NA    both             NA
#> 4        yyyy 1 year 50       NA                  NA    both             NA
#> 5        yyyy 1 year 54       NA                  NA    both             NA
#> 6        yyyy 1 year 47       NA                  NA    both             NA
#>   implementation
#> 1 blended;region
#> 2 blended;region
#> 3 blended;region
#> 4 blended;region
#> 5 blended;region
#> 6 blended;region

# Clean up temporary files
unlink(file.path(tempdir(), c("filled_diff_df_71.csv",
                              "trends_data_71.csv")))
```
