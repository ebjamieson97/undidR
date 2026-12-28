# Stage three under common adoption.
#
# Every silo exports its estimated time effects lambda_{s,t} and the number of
# observations behind each of them (in trends_data_$silo_name.csv). The ATT is
# beta in one regression of these estimates on silo effects, time effects and
# the treatment indicator D_{s,t} = 1(s is treated, t >= treatment time):
#   lambda_{s,t} = alpha_s + delta_t + beta * D_{s,t} + u_{s,t}
# (Karim, Webb, Austin & Strumpf 2026, Section 5.1, eq. 42), weighted by the
# number of observations of each silo and period (eq. 41) unless
# `weights = "none"`.

#' @keywords internal
#' Arranges the silos' time effects into one row per silo and period
.common_adoption_cells <- function(diff_df, trends, covariates, weights) {

  no_trends <- setdiff(diff_df$silo_name, trends$silo_name)
  if (length(no_trends) > 0) {
    stop(paste("No trends data CSV file found for:",
               paste(no_trends, collapse = ", "),
               "\nCommon adoption requires both the filled diff df and the",
               "trends data CSV file of every silo."))
  }
  trends <- trends[trends$silo_name %in% diff_df$silo_name, ]
  lambda <- if (covariates) trends$lambda_covariates else trends$mean_outcome
  if (is.null(lambda)) {
    lambda <- rep(NA_real_, nrow(trends))
  }
  no_lambda <- setdiff(trends$silo_name, trends$silo_name[!is.na(lambda)])
  if (covariates && length(no_lambda) > 0) {
    stop(paste("No values of `lambda_covariates` found in the trends data of:",
               paste(no_lambda, collapse = ", "),
               "\nThese silos need to run `undid_stage_two()` with covariates,",
               "using this version of undidR, or set `covariates = FALSE`."))
  }

  treatment_time <- as.Date(diff_df$common_treatment_time[1],
                            origin = "1970-01-01")
  if (!treatment_time %in% trends$time) {
    stop(paste("No period in the trends data CSV files starts at the treatment",
               "time.\nRerun `undid_stage_two()` with this version of undidR."))
  }

  if (weights != "none" && all(is.na(trends$n))) {
    warning(paste("Selected weights require values for n but all n values",
                  "are missing. Setting `weights = \"none\"`."))
    weights <- "none"
  }
  cells <- data.frame(
    silo_name = trends$silo_name,
    time = trends$time,
    lambda = lambda,
    w = if (weights == "none") 1 else trends$n,
    treated = trends$silo_name %in% diff_df$silo_name[diff_df$treat == 1],
    post = trends$time >= treatment_time
  )

  # Silos without observations in some period have no estimate for it
  empty <- is.na(cells$lambda) | is.na(cells$w) | cells$w <= 0
  if (any(empty)) {
    warning(paste("No estimate or number of observations for the following",
                  "silos and periods, which are left out:",
                  paste0(cells$silo_name[empty], " (",
                         trends$time_label[empty], ")", collapse = ", ")))
    cells <- cells[!empty, ]
  }
  return(list(cells = cells, weights = weights))
}

#' @keywords internal
#' Weighted projection on silo and time effects. Returns a function giving what
#' the effects leave unexplained of a variable (or of each column of a matrix),
#' scaled by the square roots of the weights, the leverages of the effects, and
#' the number of independent effects. The time effects are removed by taking
#' deviations from the weighted mean of each period, which leaves a regression
#' on as many columns as there are silos.
.two_way_effects <- function(cells) {
  time <- match(cells$time, unique(cells$time))
  period_weight <- as.vector(rowsum(cells$w, time))
  within_period <- function(v) {
    v <- as.matrix(v)
    means <- rowsum(cells$w * v, time) / period_weight
    sqrt(cells$w) * (v - means[time, , drop = FALSE])
  }
  silo_dummies <- outer(cells$silo_name, unique(cells$silo_name), "==") + 0
  silo_columns <- within_period(silo_dummies)
  # A silo that is alone in all of its periods has no variation left
  alone <- colSums(silo_columns^2) <= 1e-14 * colSums(cells$w * silo_dummies)
  qr_silos <- qr(silo_columns[, !alone, drop = FALSE])
  q <- qr.Q(qr_silos)[, seq_len(qr_silos$rank), drop = FALSE]
  return(list(
    residuals = function(v) {
      v <- within_period(v)
      v - q %*% crossprod(q, v)
    },
    leverage = cells$w / period_weight[time] + rowSums(q^2),
    n_effects = length(period_weight) + qr_silos$rank
  ))
}

#' @keywords internal
#' Computes beta and, if `hc` is given, its standard error and p-value
.common_adoption_regression <- function(cells, hc = NULL) {
  result <- list(beta_hat = NA_real_, beta_hat_se = NA_real_,
                 beta_hat_pval = NA_real_)
  if (length(unique(cells$treated)) < 2) {
    return(result)
  }

  # beta after partialling out the silo and time effects. It is not identified
  # if the effects explain all of the treatment indicator.
  effects <- .two_way_effects(cells)
  d <- cells$treated * cells$post
  d_resid <- as.vector(effects$residuals(d))
  ss_d <- sum(d_resid^2)
  if (ss_d <= 1e-11 * sum(cells$w * d)) {
    return(result)
  }
  y_resid <- as.vector(effects$residuals(cells$lambda))
  result$beta_hat <- sum(d_resid * y_resid) / ss_d

  # The element of the HC sandwich that belongs to beta
  n <- nrow(cells)
  k <- effects$n_effects + 1
  if (is.null(hc) || n <= k) {
    return(result)
  }
  resid <- y_resid - result$beta_hat * d_resid
  h <- effects$leverage + d_resid^2 / ss_d
  omega <- .hc_omega(resid, h, n, k, hc)
  if (hc %in% c("hc2", "hc3", "hc4")) {
    omega[h > 1 - 1e-10] <- NA # undefined for an observation of leverage one
  }
  result$beta_hat_se <- sqrt(sum(d_resid^2 * omega)) / ss_d
  result$beta_hat_pval <- 2 * (1 - pt(abs(result$beta_hat /
                                            result$beta_hat_se), n - k))
  return(result)
}

#' @keywords internal
#' Runs stage three calculations for common adoption
.common_adoption_compute <- function(diff_df, cells, nperm, hc) {

  reg <- .common_adoption_regression(cells, hc = hc)
  if (is.na(reg$beta_hat)) {
    stop("Unable to compute the aggregate ATT from the available periods.")
  }

  # With two silos and two periods the regression fits perfectly, so the
  # standard error comes from the variances of the two silos' differences
  if (nrow(cells) == 4 && length(unique(cells$silo_name)) == 2 &&
        length(unique(cells$time)) == 2 && hc == "hc1") {
    reg$beta_hat_se <- sqrt(sum(diff_df$y_var))
  }

  jackknife <- .common_adoption_jackknife(cells, reg$beta_hat)
  ri <- .common_adoption_ri(cells, reg$beta_hat, nperm)
  return(data.frame(agg_att = reg$beta_hat, agg_att_se = reg$beta_hat_se,
                    agg_att_pval = reg$beta_hat_pval,
                    agg_att_jknife_se = jackknife$se,
                    agg_att_jknife_pval = jackknife$pval,
                    agg_att_ri_pval = ri$pval, nperm = ri$nperm))
}

#' @keywords internal
#' Cluster jackknife: re-estimates beta without each of the silos in turn
.common_adoption_jackknife <- function(cells, att) {
  atts <- vapply(unique(cells$silo_name), function(silo) {
    .common_adoption_regression(cells[cells$silo_name != silo, ])$beta_hat
  }, numeric(1))
  atts <- atts[!is.na(atts)]
  n <- length(atts)
  if (n < 2) {
    return(list(se = NA_real_, pval = NA_real_))
  }
  se <- sqrt(sum((atts - att)^2) * ((n - 1) / n))
  return(list(se = se, pval = 2 * (1 - pt(abs(att / se), n - 1))))
}

#' @keywords internal
#' Randomization inference: reassigns treatment to other sets of silos, as many
#' as were actually treated
.common_adoption_ri <- function(cells, att, nperm) {
  silos <- unique(cells$silo_name)
  has_both <- vapply(silos, function(silo) {
    length(unique(cells$post[cells$silo_name == silo])) == 2
  }, logical(1))
  if (!all(has_both)) {
    warning(paste("The following silos do not have estimates both before and",
                  "after treatment, as required for randomization inference:",
                  paste(silos[!has_both], collapse = ", ")))
    return(list(pval = NA_real_, nperm = NA_real_))
  }

  observed <- which(silos %in% cells$silo_name[cells$treated])
  k <- length(observed)
  n_unique_assignments <- choose(length(silos), k) - 1
  if (nperm > n_unique_assignments) {
    warning(paste("'nperm' was set to", nperm, "but only",
                  n_unique_assignments, "exist.\nSetting nperm = ",
                  n_unique_assignments))
    nperm <- n_unique_assignments
  }
  if (nperm < 399) {
    warning("'nperm' is less than 399.")
  }
  draws <- .draw_treated_silos(length(silos), observed, nperm)

  # The treatment indicator of an assignment is the sum over its treated silos
  # of 1(silo, post), so beta for every assignment follows from the residuals
  # of these silo-specific indicators
  effects <- .two_way_effects(cells)
  e_resid <- effects$residuals(outer(cells$silo_name, silos, "==") * cells$post)
  y_resid <- effects$residuals(cells$lambda)
  assigned <- matrix(0, nrow = length(silos), ncol = nperm)
  assigned[cbind(as.vector(draws), rep(seq_len(nperm), each = k))] <- 1
  att_ri <- as.vector(crossprod(assigned, crossprod(e_resid, y_resid))) /
    colSums(assigned * (crossprod(e_resid) %*% assigned))

  # The tolerance keeps rounding from turning ties into larger values
  larger <- abs(att_ri) > abs(att) * (1 + sqrt(.Machine$double.eps))
  return(list(pval = mean(larger), nperm = nperm))
}

#' @keywords internal
#' Draws `nperm` different sets of treated silos (one per column), none of them
#' the observed set
.draw_treated_silos <- function(n_silos, observed, nperm) {
  k <- length(observed)
  if (choose(n_silos, k) <= 10 * nperm + 1) {
    sets <- utils::combn(n_silos, k)
    sets <- sets[, colSums(sets != observed) > 0, drop = FALSE]
    return(sets[, sample.int(ncol(sets), nperm), drop = FALSE])
  }
  seen <- new.env(hash = TRUE, parent = emptyenv())
  seen[[paste(observed, collapse = "-")]] <- TRUE
  sets <- matrix(0L, nrow = k, ncol = nperm)
  i <- 1
  while (i <= nperm) {
    set <- sort(sample.int(n_silos, k))
    key <- paste(set, collapse = "-")
    if (is.null(seen[[key]])) {
      seen[[key]] <- TRUE
      sets[, i] <- set
      i <- i + 1
    }
  }
  return(sets)
}
