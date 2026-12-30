# Plot method for `UnDiDObj`

Draws a parallel trends plot or an event study plot of the silos'
outcomes in every period, which come from the trends data CSV files.

## Usage

``` r
# S3 method for class 'UnDiDObj'
plot(
  x,
  event = FALSE,
  event_window = NULL,
  ci = 0.95,
  lwd = 1,
  legend = "topright",
  ...,
  plot_type = "conditional",
  treated_silos = NULL,
  controls = "average",
  weights = NULL,
  groupmin = 3
)
```

## Arguments

- x:

  A `UnDiDObj` object

- event:

  Logical. `event = TRUE` is the same as `plot_type = "event"`. Defaults
  to `FALSE`.

- event_window:

  Numeric vector of length 2 specifying the event window as c(start,
  end). Default is `NULL` (use all available periods).

- ci:

  Numeric between 0 and 1 specifying confidence level. Default is 0.95.
  No intervals are drawn with `ci = 0`.

- lwd:

  Linewidth arg passed to
  [`lines()`](https://rdrr.io/r/graphics/lines.html),
  [`abline()`](https://rdrr.io/r/graphics/abline.html), and
  [`segments()`](https://rdrr.io/r/graphics/segments.html). Defaults to
  `1`.

- legend:

  Keywords for indicating desired legend location. Defaults to
  `"topright"`. Other options include any of the keywords used as x in
  `legend(x, ...)` or `NULL` to omit a legend.

- ...:

  other arguments passed to plot

- plot_type:

  The plot to draw:

  - `"conditional"` (the default): parallel trends, the average outcome
    of every silo in every period.

  - `"conditional2"`: parallel trends as changes since the period before
    treatment, one panel per treated silo, next to its control silos.
    Only for staggered adoption.

  - `"event"`: event study, the average outcome of the treated silos by
    period relative to treatment.

- treated_silos:

  A character vector of the treated silos to show. Defaults to `NULL`
  (all of them).

- controls:

  For `"conditional2"`: `"average"` (the default) draws the average of
  the control silos, `"separate"` a line for each of them.

- weights:

  Logical. Whether averages across silos are weighted by their numbers
  of observations. Defaults to `NULL`, which follows the `weights` used
  in
  [`undid_stage_three()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_three.md).

- groupmin:

  The smallest number of treated silos behind an estimate of the event
  study for its confidence interval to be drawn. Defaults to `3`.

## Value

`NULL`, invisibly.

## Details

With covariates, the plots show the covariate-adjusted outcomes of each
silo (`lambda_covariates` in the trends data CSV files). These are the
estimates behind `implementation = "region"`. With
`implementation = "blended"` and covariates, the ATTs can therefore
differ somewhat from what the plots show.

In the plot of `"conditional2"`, both lines are zero in the period
before treatment. With `implementation = "region"`, or without
covariates, the gap between them is the ATT of the treated silo in every
treated period. Before treatment, the gap should be close to zero if the
trends were parallel.

## Examples

``` r
dir <- system.file("extdata/staggered", package = "undidR")
result <- undid_stage_three(dir, nperm = 1)
#> Warning: 'nperm' is less than 399.
plot(result)

plot(result, plot_type = "conditional2", treated_silos = c("71", "58"))

plot(result, plot_type = "event", event_window = c(-3, 3))
```
