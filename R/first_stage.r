# What every silo estimates from its own data.
#
# With covariates, the slopes are estimated from outcomes and covariates in
# deviations from their period means (the Frisch-Waugh-Lovell theorem). There
# are two implementations:
#   "region"   one set of slopes for all periods. The silo's estimates are its
#              time effects lambda_{r,t}, the covariate-adjusted mean outcome of
#              every period (Karim, Webb, Austin & Strumpf 2026, eq. 40).
#   "blended"  one set of slopes for every pair of periods that is compared.
#              The silo's estimates are the differences between these pairs.

#' @keywords internal
#' Number of observations and means by period, and the outcome and covariates in
#' deviations from the period means
.demean_by_period <- function(silo_df, covariate_cols, starts) {
  period <- match(silo_df$.time, starts)
  n <- tabulate(period, length(starts))
  period_sums <- function(v) {
    sums <- matrix(0, length(starts), ncol(v))
    totals <- rowsum(v, period)
    sums[as.integer(rownames(totals)), ] <- totals
    sums
  }
  x <- vapply(covariate_cols, function(col) as.numeric(silo_df[[col]]),
              numeric(nrow(silo_df)))
  values <- cbind(as.numeric(silo_df$.outcome),
                  matrix(x, nrow(silo_df), length(covariate_cols)))
  means <- period_sums(values) / n
  deviations <- values - means[period, , drop = FALSE]

  # A variable that is constant within a period has deviations of exactly zero.
  # Rounding could otherwise leave noise that passes for variation.
  first_row <- match(seq_along(starts), period)
  changes <- values != values[first_row[period], , drop = FALSE]
  constant <- period_sums(changes + 0) == 0
  deviations[constant[period, , drop = FALSE]] <- 0

  return(list(period = period, n = n, y_mean = means[, 1],
              x_mean = means[, -1, drop = FALSE], y_dev = deviations[, 1],
              x_dev = deviations[, -1, drop = FALSE]))
}

#' @keywords internal
#' Decides which covariates to keep, going through the columns of `x` in order,
#' and orthogonalizes these. A column is dropped as collinear if the columns
#' kept before it explain all of it but a share of 1e-7 of its norm. A column of
#' zeros (a covariate that does not vary within periods) is dropped as well, but
#' is not reported as collinear.
.orthogonalize <- function(x, tolerance = 1e-7) {
  p <- ncol(x)
  kept <- integer()
  collinear <- integer()
  q <- matrix(0, nrow(x), 0)
  r <- matrix(0, p, p)
  for (j in seq_len(p)) {
    column <- x[, j]
    norm <- sqrt(sum(column^2))
    if (norm == 0) next
    # Twice, which keeps nearly collinear columns accurate
    for (pass in 1:2) {
      coefficients <- as.vector(crossprod(q, column))
      column <- column - as.vector(q %*% coefficients)
      r[seq_along(kept), j] <- r[seq_along(kept), j] + coefficients
    }
    remainder <- sqrt(sum(column^2))
    if (remainder > tolerance * norm) {
      kept <- c(kept, j)
      r[length(kept), j] <- remainder
      q <- cbind(q, column / remainder)
    } else {
      collinear <- c(collinear, j)
    }
  }
  k <- seq_along(kept)
  return(list(kept = kept, collinear = collinear, q = unname(q),
              r = r[k, kept, drop = FALSE]))
}

#' @keywords internal
#' Time effects lambda_t of the silo ("region"): the coefficients on the period
#' indicators in a regression of the outcome on them and the covariates. Also
#' returns the covariates that were dropped as collinear.
.time_effects <- function(data) {
  fit <- .orthogonalize(data$x_dev)
  lambda <- data$y_mean
  if (length(fit$kept) > 0) {
    gamma <- backsolve(fit$r, crossprod(fit$q, data$y_dev))
    lambda <- lambda - as.vector(data$x_mean[, fit$kept, drop = FALSE] %*%
                                   gamma)
  }
  return(list(lambda = lambda, collinear = fit$collinear))
}

#' @keywords internal
#' The difference in the mean outcome between the periods numbered `pre` and
#' `post`, adjusted for the covariates in `data$x_dev` ("blended"). It is the
#' coefficient on an indicator for `post` in a regression with an intercept and
#' the covariates on the observations of the two periods. Also returns its HC1
#' variance and the covariates that were dropped as collinear.
.two_period_difference <- function(data, pre, post) {
  rows <- which(data$period == pre | data$period == post)
  fit <- .orthogonalize(data$x_dev[rows, , drop = FALSE])

  # The difference is a sum of a_i y_i over the observations i, which gives its
  # variance
  a <- ifelse(data$period[rows] == post, 1 / data$n[post], -1 / data$n[pre])
  difference <- data$y_mean[post] - data$y_mean[pre]
  resid <- data$y_dev[rows]
  if (length(fit$kept) > 0) {
    x_change <- (data$x_mean[post, ] - data$x_mean[pre, ])[fit$kept]
    b <- backsolve(fit$r, x_change, transpose = TRUE)
    q_y <- crossprod(fit$q, resid)
    a <- a - as.vector(fit$q %*% b)
    difference <- difference - sum(b * q_y)
    resid <- resid - as.vector(fit$q %*% q_y)
  }
  n <- length(rows)
  k <- 2 + length(fit$kept)
  variance <- if (n > k) sum(a^2 * resid^2) * n / (n - k) else NA_real_
  return(list(diff = difference, var = variance,
              collinear = fit$collinear))
}

#' @keywords internal
#' One warning naming the covariates that were dropped as collinear. `where` has
#' one character vector per covariate, saying in which regressions it was
#' dropped.
.warn_collinear <- function(covariate_cols, where, implementation) {
  dropped <- lengths(where) > 0
  if (!any(dropped)) {
    return(invisible(NULL))
  }
  places <- vapply(where[dropped], function(places) {
    if (identical(unique(places), "")) {
      return("")
    }
    more <- length(places) - 3
    paste0(" (", paste(places[seq_len(min(3, length(places)))],
                       collapse = ", "),
           if (more > 0) paste0(" and ", more, " more"), ")")
  }, character(1))
  warning(paste0(
    "Collinear covariates were dropped for `implementation = \"",
    implementation, "\"`: ",
    paste0(covariate_cols[dropped], places, collapse = "; "),
    ". Which of them is dropped depends on the order in which the covariates ",
    "are listed, and the estimates can depend on that choice."
  ))
}
