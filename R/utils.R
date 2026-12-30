#' @keywords internal
#' Two-sided p-value of a t statistic
.t_pvalue <- function(statistic, df) {
  # Without degrees of freedom there is no p-value
  df[!is.na(df) & df <= 0] <- NA_real_
  2 * pt(-abs(statistic), df)
}

#' @keywords internal
#' Diagonal of omega for the given type of HCCME: the squared residuals with
#' the adjustment for the number of observations n and of coefficients k (HC1)
#' or for the leverages h (HC2, HC3 and HC4)
.hc_omega <- function(resid, h, n, k, hc) {
  if (hc == "hc0") {
    omega_diag <- resid^2
  } else if (hc == "hc1") {
    omega_diag <- (n / (n - k)) * (resid^2)
  } else if (hc == "hc2") {
    omega_diag <- (resid^2) / (1 - h)
  } else if (hc == "hc3") {
    omega_diag <- (resid^2) / ((1 - h)^2)
  } else if (hc == "hc4") {
    h_bar <- mean(h)
    delta <- pmin(4, h / h_bar)
    omega_diag <- (resid^2) / ((1 - h)^delta)
  }
  return(omega_diag)
}

#' @keywords internal
#' Checks that input is given as TRUE or FALSE
.validate_logical_args <- function(logical, arg_name) {
  if (!(identical(logical, TRUE) || identical(logical, FALSE))) {
    stop(paste(arg_name, "must be a single `TRUE` or `FALSE` value."))
  }
}
