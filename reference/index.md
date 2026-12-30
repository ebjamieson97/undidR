# Package index

## Stage One: Initialize

The coordinator creates the CSV file that is sent to every silo.

- [`create_init_csv()`](https://ebjamieson97.github.io/undidR/reference/create_init_csv.md)
  :

  Creates the `init.csv`

- [`create_diff_df()`](https://ebjamieson97.github.io/undidR/reference/create_diff_df.md)
  :

  Creates the `empty_diff_df.csv`

- [`undid_date_formats()`](https://ebjamieson97.github.io/undidR/reference/undid_date_formats.md)
  : Shows valid date formats

## Stage Two: Silos

Every silo runs this function on its own data and sends the CSV files
back.

- [`undid_stage_two()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_two.md)
  : Runs UNDID stage two procedures

## Stage Three: Analysis

The coordinator computes the results from the CSV files of all silos.

- [`undid_stage_three()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_three.md)
  : Computes UNDID results

## Results and Plots

[`undid_stage_three()`](https://ebjamieson97.github.io/undidR/reference/undid_stage_three.md)
returns its results as an `UnDiDObj`, which has these methods.

- [`summary(`*`<UnDiDObj>`*`)`](https://ebjamieson97.github.io/undidR/reference/summary.UnDiDObj.md)
  :

  Summary method for `UnDiDObj`

- [`print(`*`<UnDiDObj>`*`)`](https://ebjamieson97.github.io/undidR/reference/print.UnDiDObj.md)
  :

  Print method for `UnDiDObj`

- [`coef(`*`<UnDiDObj>`*`)`](https://ebjamieson97.github.io/undidR/reference/coef.UnDiDObj.md)
  :

  Extract coefficients from `UnDiDObj`

- [`plot(`*`<UnDiDObj>`*`)`](https://ebjamieson97.github.io/undidR/reference/plot.UnDiDObj.md)
  :

  Plot method for `UnDiDObj`

## Example Data

- [`silo71`](https://ebjamieson97.github.io/undidR/reference/silo71.md)
  : Example merit data
