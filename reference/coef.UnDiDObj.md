# Extract coefficients from `UnDiDObj`

Extract coefficients from `UnDiDObj`

## Usage

``` r
# S3 method for class 'UnDiDObj'
coef(object, level = c("agg", "sub"), ...)
```

## Arguments

- object:

  A `UnDiDObj` object

- level:

  Specify either `"agg"` or `"sub"` to view the aggregate or
  sub-aggregate results.

- ...:

  other arguments

## Value

The aggregate ATT (one per policy for the policy aggregations), or a
data frame of the sub-aggregate ATTs
