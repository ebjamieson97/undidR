# Under the hood

The method is described in the [UN-DID
paper](https://arxiv.org/abs/2403.15910). This page shows how **undidR**
implements it.

## Five Step Estimation Procedure

Under staggered adoption, where treated silos have different treatment
times, the ATT is computed in five steps. Every silo does step 1 (and,
with `implementation = "blended"`, step 2) on its own data. The other
steps only need the CSV files that the silos send back.

1.  Every silo computes its mean outcome in each period, adjusted for
    covariates if there are any.
2.  Every silo computes the changes in these means since the period
    before treatment (long differences).
3.  For each treated silo \\r\\ and each period \\t\\ from its treatment
    on, \\\mathrm{ATT}(r,t)\\ is the change of the treated silo minus
    the (weighted) mean change of its control silos.
4.  The (weighted) means of the \\\mathrm{ATT}(r,t)\\ values within
    groups give the subaggregate ATTs.
5.  The (weighted) mean of the subaggregate ATTs gives the aggregate
    ATT.

More explicitly:

Steps 1 and 2. Let \\g\\ be the first treated period of treated silo
\\r\\, and let \\\hat{\lambda}\_{r,t}\\ be the mean outcome of silo
\\r\\ in period \\t\\. The change since the period before treatment is

\\ \widehat{\Delta}\_{r,t} = \hat{\lambda}\_{r,t} -
\hat{\lambda}\_{r,g-1} \\

Every control silo \\c\\ computes the same change between the same two
periods, \\\widehat{\Delta}\_{c,t} = \hat{\lambda}\_{c,t} -
\hat{\lambda}\_{c,g-1}\\. How covariates enter is described in
[Covariates](#covariates).

Step 3. The effect of treatment on silo \\r\\ in period \\t\\ is

\\ \widehat{\mathrm{ATT}}(r,t) = \widehat{\Delta}\_{r,t} -
\frac{\sum\_{c \in C(r,t)} v\_{c}\\ \widehat{\Delta}\_{c,t}}{\sum\_{c
\in C(r,t)} v\_{c}} \\

where \\C(r,t)\\ are the control silos: the never-treated silos and,
with `notyet = TRUE`, the silos that are treated later than period
\\t\\. The weights \\v_c\\ are described in [Weighting](#weighting).

Step 4. Each subaggregate ATT is a weighted mean of the
\\\widehat{\mathrm{ATT}}(r,t)\\ values in its group \\j\\ (see
[Aggregation](#aggregation)):

\\ \widehat{\mathrm{ATT}}\_{j} = \frac{\sum\_{(r,t) \in j} u\_{r,t}\\
\widehat{\mathrm{ATT}}(r,t)}{\sum\_{(r,t) \in j} u\_{r,t}} \\

Step 5. The aggregate ATT is a weighted mean of the \\J\\ subaggregate
ATTs:

\\ \widehat{\mathrm{ATT}} = \sum^{J}\_{j = 1} w\_{j}\\
\widehat{\mathrm{ATT}}\_{j}, \qquad \sum^{J}\_{j = 1} w\_{j} = 1 \\

> *Note: Common Adoption.*
>
> If all treated silos are treated at the same time, one regression
> replaces steps 2 to 5. See [Estimation Under Common
> Adoption](#estimation-under-common-adoption).

An \\\widehat{\mathrm{ATT}}(r,t)\\ is only computed if the treated silo
and at least one control silo have observations in both period \\t\\ and
period \\g-1\\. Control silos that miss one of the two periods are left
out of that \\\widehat{\mathrm{ATT}}(r,t)\\.

## Covariates

Without covariates, \\\hat{\lambda}\_{r,t}\\ is the mean outcome of silo
\\r\\ in period \\t\\. With covariates, the `implementation` argument of
[`create_diff_df()`](https://ebjamieson97.github.io/undidR/reference/create_diff_df.md)
sets how every silo adjusts for them under staggered adoption. In both
cases, the effects of the covariates can differ between silos.

### Region

With `implementation = "region"`, every silo \\r\\ estimates one effect
per covariate from all of its periods, in a regression on its own
observations \\i\\ (equation 40 of the UN-DID paper):

\\ Y\_{i,r,t} = \sum\_{t} \lambda\_{r,t}\\ I(t) + \sum\_{k} \gamma^k_r
X^k\_{i,r,t} + \epsilon\_{i,r,t} \\

where \\I(t)\\ is 1 for observations in period \\t\\. The
\\\hat{\lambda}\_{r,t}\\ values are in the column `lambda_covariates` of
the trends data. The results are the same as those of
[didintR](https://ebjamieson97.github.io/didintR/) with
`ccc = "region"`.

### Blended

With `implementation = "blended"` (the default), every silo estimates
the effects of the covariates separately for each pair of periods. For
periods \\g-1\\ and \\t\\, it uses its observations in these two periods
in the regression

\\ Y\_{i} = \beta_0 + \beta_1\\ I_i(t) + \sum\_{k} \gamma^k X^k\_{i} +
\epsilon\_{i} \\

and the change is \\\widehat{\Delta}\_{r,t} = \hat{\beta}\_1\\. These
changes are in the column `diff_estimate_covariates` of the filled diff
file.

Without covariates, both implementations give the same results. They
also do under common adoption, which always uses the
\\\hat{\lambda}\_{r,t}\\ values of `"region"`.

### Categorical and Collinear Covariates

Covariates with text are turned into dummy variables, leaving out one
category. If a covariate is collinear with earlier ones, the silo drops
it and gives a warning. The order in which the covariates are listed
therefore decides which of them is dropped, and the estimates can depend
on it.

## Aggregation

Under staggered adoption, the `agg` argument of
[`undid_stage_three()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_three.md)
sets which \\\widehat{\mathrm{ATT}}(r,t)\\ values are averaged together
in step 4:

| Grouping | \\\widehat{\mathrm{ATT}}(r,t)\\ values averaged in each subaggregate ATT | `agg` |
|:---|:---|:---|
| By treatment time, \\g\\ | Those of the silos treated at \\g\\, in every period | `"cohort"` (default) |
| By treated silo, \\r\\ | Those of silo \\r\\, in every period | `"region"` |
| By treatment time, \\g\\, and period, \\t\\ | Those of the silos treated at \\g\\, in period \\t\\ | `"simple"` |
| By treated silo, \\r\\, and period, \\t\\ | None: each \\\widehat{\mathrm{ATT}}(r,t)\\ is reported | `"rgt"` |
| By periods since treatment, \\p\\ | Those with \\t - g = p\\ | `"time"` |
| By period, \\t\\ | Those in period \\t\\ | `"calendar"` |
| By policy (and within policy) | See [Policies](#policies) | `"policy"`, `"policy_cohort"`, `"policy_gt"`, `"policy_time"`, `"policy_calendar"` |

Under common adoption, there is only an aggregate ATT, or one ATT per
policy with a policy option. The other `agg` options have no effect.

## Weighting

The averages in steps 3, 4 and 5 can each be weighted by numbers of
observations. The `weights` argument is set in
[`create_diff_df()`](https://ebjamieson97.github.io/undidR/reference/create_diff_df.md)
and can be changed in
[`undid_stage_three()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_three.md):

| `weights`          | Step 3: control silos | Steps 4 and 5: ATTs |
|:-------------------|:----------------------|:--------------------|
| `"both"` (default) | weighted              | weighted            |
| `"diff"`           | weighted              | not weighted        |
| `"att"`            | not weighted          | weighted            |
| `"none"`           | not weighted          | not weighted        |

Let \\n\_{r,t}\\ be the number of observations of silo \\r\\ in period
\\t\\. If they are weighted, the weights are:

- Step 3: \\v_c = n\_{c,t} + n\_{c,g-1}\\, the number of observations
  behind the change of control silo \\c\\.
- Step 4: \\u\_{r,t} = n\_{r,t}\\, the number of treated observations of
  silo \\r\\ in period \\t\\.
- Step 5: \\w_j = N_j / \sum_l N_l\\ with \\N_j = \sum\_{(r,t) \in j}
  n\_{r,t}\\, the share of the treated observations that are in group
  \\j\\.

Otherwise, all of them have the same weight. With `"both"` and `"att"`,
the aggregate ATT is the same for every `agg` option that is not a
policy option.

If a silo uses `anonymize_weights = TRUE`, its numbers of observations
are rounded to multiples of `anonymize_size` before they are shared, and
the weights use the rounded numbers.

## Policies

If the treated silos adopted different policies, the policy options of
`agg` compute one ATT for each policy. The policy of each treated silo
is given with `treated_policies`, such as `c("71" = "A", "58" = "B")`.
Policies do not change which silos are controls.

With `combine_policies = TRUE`, there is also a pooled ATT across the
policies:

\\ \widehat{\mathrm{ATT}}\_{pool} = \sum\_{p} \omega_p\\
\widehat{\mathrm{ATT}}\_p, \qquad \sum_p \omega_p = 1 \\

`policy_weighting` sets the weights:

| `policy_weighting` | \\\omega_p\\ is proportional to |
|:---|:---|
| `"equal"` (default) | 1 |
| `"treated_obs"` | the number of treated observations under policy \\p\\ |
| `"treated_cells"` | the number of \\\widehat{\mathrm{ATT}}(r,t)\\ values of policy \\p\\ |
| `"treated_regions"` | the number of treated silos with policy \\p\\ |

## Estimation Under Common Adoption

If all treated silos are first treated in the same period \\g\\, the ATT
comes from one regression (Section 5.1 of the UN-DID paper, equation
42). The mean outcomes of all silos \\j\\ and periods \\t\\ are
regressed on silo effects, period effects and a treatment indicator
\\D\_{j,t}\\, which is 1 for treated silos from period \\g\\ on:

\\ \hat{\lambda}\_{j,t} = \alpha_j + \theta_t + \beta\\ D\_{j,t} +
u\_{j,t}, \qquad \widehat{\mathrm{ATT}} = \hat{\beta} \\

Every \\\hat{\lambda}\_{j,t}\\ is weighted by its share of the
observations (equation 41), unless `weights = "none"`:

\\ w\_{j,t} = \frac{n\_{j,t}}{\sum\_{k} \sum\_{\tau} n\_{k,\tau}} \\

Without weights, and if every silo is observed in every period,
\\\hat{\beta}\\ is the change of the treated silos between the mean of
all periods before treatment and the mean of all periods after it, minus
the same change of the control silos. Under staggered adoption, by
contrast, the changes are measured from the period just before
treatment.

With a policy option of `agg`, there is one regression for each policy,
on the treated silos with that policy and the control silos.

## Periods and Dates

[`create_diff_df()`](https://ebjamieson97.github.io/undidR/reference/create_diff_df.md)
divides the time between the start time and the end time into periods of
the length `freq` (times `freq_multiplier`). Every silo then matches its
observations to these periods:

1.  An observation belongs to the last period that starts at or before
    its date.
2.  If a treatment time falls inside a period, the observations from the
    treatment time on belong to the next period, which is the first
    treated period. No period therefore mixes observations from before
    and after that treatment time.

For example, with yearly periods from January 1 and a treatment on July
1, 2005, the first treated period is 2006, and it includes the second
half of 2005.

A year stands for January 1 of that year, and observations after the end
time are not used. If the silos have daily dates, write the end time
with a day, such as 2000-12-31.

If two silos are treated at different times within one period, rule 2
uses the earlier of the two times. This can bias the estimates, so
**undidR** gives a warning. Use a shorter period length to avoid it.

Silos that are treated at or before the start time are left out. Silos
that are treated after the end time are used as controls. Both give a
warning.

## Standard Errors and P-Values

There are two kinds of standard errors and three kinds of p-values:

- heteroskedasticity-consistent (HC) standard errors with p-values from
  a \\t\\-distribution. HC1 is the default, and `hc` sets another one
  (HC0 to HC4).
- jackknife standard errors with p-values (see [Jackknife](#jackknife)).
- randomization inference p-values (see [Randomization
  Inference](#randomization-inference)).

The HC standard errors come from these regressions:

- Each \\\widehat{\mathrm{ATT}}(r,t)\\: the changes of the treated silo
  and of its control silos on an intercept and a treatment indicator.
  The \\t\\-distribution has the number of these silos minus two degrees
  of freedom. HC2, HC3 and HC4 are not defined here, because the treated
  silo has a leverage of one.
- Subaggregate, aggregate and pooled ATTs: the ATTs that are averaged on
  a constant. The degrees of freedom are the number of these ATTs minus
  one. An average of a single ATT has the standard error of that ATT.
- Common adoption: the regression in [Estimation Under Common
  Adoption](#estimation-under-common-adoption). The degrees of freedom
  are the number of silo-period observations minus the number of
  coefficients.

These regressions treat the estimates as independent, although
\\\widehat{\mathrm{ATT}}(r,t)\\ values from the same period share
control silos. The jackknife and the randomization inference do not rely
on this.

### With a Single Control Silo

If an \\\widehat{\mathrm{ATT}}(r,t)\\ has only one control silo, its
regression fits perfectly and gives no standard error. With HC1 and
`implementation = "blended"`, **undidR** then uses the variances of the
changes that the two silos estimated from their own data:

\\ \widehat{\mathrm{se}} =
\sqrt{\widehat{\mathrm{Var}}(\widehat{\Delta}\_{r,t}) +
\widehat{\mathrm{Var}}(\widehat{\Delta}\_{c,t})} \\

There is no p-value in this case. The same formula is used under common
adoption if there are only two silos and two periods.

## Jackknife

The jackknife computes every estimate again without each of the silos in
turn. The standard error is

\\ \widehat{\mathrm{se}}\_{\mathrm{jack}} = \sqrt{\frac{N-1}{N}
\sum\_{i=1}^{N}\left(\hat{\beta}\_{(-i)} - \overline{\beta}\right)^2},
\qquad \overline{\beta} = \frac{1}{N} \sum\_{i=1}^{N}
\hat{\beta}\_{(-i)} \\

where \\\hat{\beta}\_{(-i)}\\ is the ATT without silo \\i\\ and \\N\\ is
the number of silos that can be left out. The p-value uses a
\\t\\-distribution with \\N - 1\\ degrees of freedom. The silos do not
have to do anything for this, because the results of one silo do not
depend on the data of the others.

At least two treated and two control silos are needed. The same holds
for each subaggregate ATT and for the ATT of each policy. Otherwise, the
jackknife standard error is `NA`. For example, the ATT of a treatment
time with a single treated silo has none, and neither do the
subaggregate ATTs of `agg = "region"` and `"rgt"`.

## Randomization Inference

The randomization inference follows [MacKinnon and Webb
(2020)](https://doi.org/10.1016/j.jeconom.2020.04.024). The treatment
times (together with the policies) are assigned to other silos, and the
ATTs are computed again for each of these assignments:

1.  The number of other assignments is \\\frac{N!}{(N-n)!\\ \prod\_{m}
    n_m!} - 1\\, where \\N\\ is the number of silos, \\n\\ the number of
    treated silos, and \\n_m\\ the number of silos treated at time
    \\m\\.
2.  If there are at most `nperm` of them, all are used. Otherwise,
    `nperm` different ones are drawn at random.
3.  With \\B\\ assignments, the p-value is the share of assignments,
    counting the actual one, with an estimate at least as large as the
    actual one in absolute value:

\\ p\_{RI} = \frac{1 + \sum\_{b=1}^{B} \mathbf{1}\left(\|ATT\_{RI,b}\|
\geq \|ATT\_{Actual}\|\right)}{B + 1} \\

[`set.seed()`](https://rdrr.io/r/base/Random.html) makes the draws
reproducible. The packages for R, Stata, Python and Julia draw different
random numbers, so their randomization inference p-values differ a
little unless all assignments are used.

For `agg = "region"` and `"rgt"`, each treated silo is replaced in every
assignment by a random one of the silos that were given its treatment
time.

Every silo needs observations in all the periods that are compared
(under common adoption, both before and after treatment). Otherwise, the
randomization inference p-values are `NA`, with a warning.

### Kernel-Smoothed P-Values

With few assignments, the p-value above can only take a few values. If
fewer than `ri_kernel_cutoff` assignments are used (99 by default),
**undidR** reports the kernel-smoothed p-value of [Racine and MacKinnon
(2007)](https://doi.org/10.1016/j.csda.2006.11.013) instead:

\\ p\_{RI} = 1 - \frac{1}{B} \sum\_{b=1}^{B}
\Phi\\\left(\frac{\|ATT\_{Actual}\| - \|ATT\_{RI,b}\|}{h}\right), \qquad
h = 1.575\\ \hat{\sigma}\_{RI}\\ B^{-4/9} \\

where \\\Phi\\ is the standard normal cumulative distribution function
and \\\hat{\sigma}\_{RI}\\ is the standard deviation of the
\\ATT\_{RI,b}\\ values. `ri_kernel_cutoff = 0` turns the smoothing off.

### Ties

An estimate under another assignment can be equal to the actual one. For
example, the ATT of one treatment time does not change if only silos
with other treatment times are exchanged. Such ties count as at least as
large. Estimates that differ only by rounding error are treated as
equal.

## Plots

The plots only use the trends data. With covariates, they show the
covariate-adjusted means \\\hat{\lambda}\_{r,t}\\, and otherwise the
mean outcomes.

- `plot_type = "conditional"` (the default) shows
  \\\hat{\lambda}\_{r,t}\\ for every silo and period.
- `plot_type = "conditional2"` shows the changes since the period before
  treatment, \\\hat{\lambda}\_{r,t} - \hat{\lambda}\_{r,g-1}\\, for each
  treated silo and for the average of its control silos. From the
  treatment on, the gap between the two lines is
  \\\widehat{\mathrm{ATT}}(r,t)\\ (with covariates, the one of
  `implementation = "region"`). Before treatment, the gap should be
  close to zero if the trends were parallel. It is only for staggered
  adoption.
- `event = TRUE` shows the mean of the treated silos by periods since
  treatment, \\t - g\\. The confidence intervals use a
  \\t\\-distribution with the number of silos minus one degrees of
  freedom. They are only drawn for estimates from at least `groupmin`
  silos (3 by default).

## What the Silos Share

These CSV files are all that leaves a silo. The trends data have one row
for each period:

| Column | Content |
|:---|:---|
| `mean_outcome` | the mean outcome |
| `lambda_covariates` | the covariate-adjusted mean outcome, \\\hat{\lambda}\_{r,t}\\ |
| `n` | the number of observations |
| `diff_var`, `diff_var_covariates` | the variance of the silo’s change, without and with covariates, only if there are two periods (see [With a Single Control Silo](#with-a-single-control-silo)) |

The filled diff file has one row for each pair of periods that is
compared. It is not needed under common adoption or with
`implementation = "region"`.

| Column | Content |
|:---|:---|
| `diff_estimate`, `diff_estimate_covariates` | the change \\\widehat{\Delta}\_{r,t}\\, without and with covariates |
| `diff_var`, `diff_var_covariates` | its variance |
| `n` | the number of observations in the two periods |
| `n_t` | the number of observations in period \\t\\ |

The other columns repeat the settings from the `empty_diff_df.csv`.
