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
#' Arranges the silos' time effects into one row per silo and period. `policies`
#' gives the policy of every treated silo. Treated silos are left out if they
#' are not observed both before and after treatment.
.common_adoption_cells <- function(trends, weights, policies) {

  treated <- !is.na(trends$treatment_date)
  if (all(treated) || !any(treated)) {
    stop(paste("Found", length(unique(trends$silo_name[!treated])),
               "untreated silos and", length(unique(trends$silo_name[treated])),
               "treated silos.\nUnable to compute aggregate ATT."))
  }
  cells <- data.frame(
    silo_name = trends$silo_name,
    time = trends$time,
    lambda = trends$y,
    w = if (weights == "none") 1 else trends$n,
    n = trends$n,
    treated = treated,
    policy = unname(policies[trends$silo_name]),
    post = trends$time >= trends$treatment_date[treated][1]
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

  has_both <- .observed_on_both_sides(cells)
  drop <- setdiff(cells$silo_name[cells$treated], has_both)
  if (length(drop) > 0) {
    warning(paste("The following treated silos are not observed both before",
                  "and after treatment. They are left out of the analysis:",
                  paste(drop, collapse = ", ")))
    cells <- cells[!cells$silo_name %in% drop, ]
  }
  return(cells)
}

#' @keywords internal
#' The silos observed both before and after treatment
.observed_on_both_sides <- function(cells) {
  intersect(cells$silo_name[cells$post], cells$silo_name[!cells$post])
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
  result$beta_hat_pval <- .t_pvalue(result$beta_hat / result$beta_hat_se,
                                    n - k)
  return(result)
}

#' @keywords internal
#' Computes everything for common adoption: the aggregate ATT or, with
#' `by_policy`, the ATT of every policy, from the regression on the silos with
#' that policy and the control silos. `pool` is the weighting of the policies in
#' the pooled ATT (`NULL` for none).
.common_adoption_compute <- function(trends, cells, by_policy, pool, nperm, hc,
                                     ri_kernel_cutoff) {

  policy_names <- sort(unique(cells$policy[cells$treated]), method = "radix")
  estimates <- lapply(policy_names, function(policy) {
    own <- cells[!cells$treated | cells$policy %in% policy, ]
    reg <- .common_adoption_regression(own, hc = hc)
    # With two silos and two periods the regression fits perfectly, so the
    # standard error comes from the variances of the two silos' differences
    if (nrow(own) == 4 && length(unique(own$silo_name)) == 2 &&
          length(unique(cells$time)) == 2 && hc == "hc1" &&
          !is.na(reg$beta_hat)) {
      var <- trends$var[match(unique(own$silo_name), trends$silo_name)]
      reg$beta_hat_se <- .two_silo_se(var[1], var[2])
    }
    reg
  })
  column <- function(name) vapply(estimates, `[[`, numeric(1), name)
  att <- column("beta_hat")
  if (length(att) == 0 || all(is.na(att))) {
    stop("Unable to compute the aggregate ATT from the available periods.")
  }
  agg <- data.frame(att = att, se = column("beta_hat_se"),
                    pval = column("beta_hat_pval"))

  # The pooled ATT across policies
  post <- cells[cells$treated & cells$post, ]
  names(post)[names(post) == "n"] <- "n_t"
  omega <- .policy_weights(post, policy_names, pool)
  if (!is.null(pool)) {
    known <- !is.na(att)
    pooled <- .mean_estimate(att[known], omega[known], hc, agg$se[known],
                             agg$pval[known])
  }

  silos <- unique(cells$silo_name)
  position <- match(silos, cells$silo_name)
  own_policy <- match(cells$policy[position], policy_names, nomatch = 0)
  own_policy[!cells$treated[position]] <- 0
  products <- .silo_products(cells, silos)
  jackknife <- .common_adoption_jackknife(products, own_policy, att, by_policy,
                                          pool)
  ri <- .common_adoption_ri(cells, silos, products, own_policy, pool, nperm)
  pvalue <- function(estimates, att) {
    if (is.null(ri)) NA_real_ else .ri_pvalue(estimates, att, ri_kernel_cutoff)
  }
  agg$ri_pval <- vapply(seq_along(att), function(p) {
    pvalue(ri$policies[, p], att[p])
  }, numeric(1))
  agg[c("jknife_se", "jknife_pval")] <- jackknife$policies
  if (!is.null(pool)) {
    jknife <- jackknife$pool(pooled[["att"]])
    agg <- rbind(data.frame(t(pooled),
                            ri_pval = pvalue(ri$pool, pooled[["att"]]),
                            jknife_se = jknife$se, jknife_pval = jknife$pval),
                 agg)
  }
  if (by_policy) {
    agg <- .label_policies(agg, policy_names, pool, omega)
  }
  return(list(agg = agg, sub = NULL, att_rt = NULL,
              nperm = if (is.null(ri)) NA_real_ else ri$nperm))
}

#' @keywords internal
#' What every silo adds to the sums of squares and products behind beta. After
#' taking deviations from the silo means, the regression on time effects and
#' treatment depends on such sums over the silos only, so any set of silos, and
#' any assignment of treatment to them, amounts to adding up these parts.
#' Every silo's part is computed as if the silo were treated.
.silo_products <- function(cells, silos) {
  times <- unique(cells$time)
  z <- cbind(outer(cells$time, times, "==") + 0, cells$post + 0, cells$lambda)
  silo <- match(cells$silo_name, silos)
  silo_means <- rowsum(cells$w * z, silo) / as.vector(rowsum(cells$w, silo))
  z <- sqrt(cells$w) * (z - silo_means[silo, , drop = FALSE])
  parts <- vapply(seq_along(silos), function(s) {
    as.vector(crossprod(z[silo == s, , drop = FALSE]))
  }, numeric(ncol(z)^2))
  observations <- rowsum(cbind(cells$n, 1) * cells$post, silo)
  return(list(parts = parts, n_periods = length(times),
              weight = as.vector(rowsum(cells$w * cells$post, silo)),
              treated_obs = observations[, 1],
              treated_cells = observations[, 2]))
}

#' @keywords internal
#' beta for every assignment. `treated` and `control` have one row per silo and
#' one column per assignment, and say which silos are used as such.
.betas <- function(products, treated, control) {
  size <- products$n_periods + 2
  periods <- seq_len(products$n_periods)
  d <- size - 1
  y <- size
  used <- products$parts %*% (treated + control)
  own <- products$parts %*% treated
  # Treatment is not identified if the effects explain (almost) all of it
  minimum <- 1e-11 * as.vector(products$weight %*% treated)

  return(vapply(seq_len(ncol(treated)), function(b) {
    if (sum(treated[, b]) == 0 || sum(control[, b]) == 0) {
      return(NaN)
    }
    m <- matrix(used[, b], size)
    m_own <- matrix(own[, b], size)
    # The time effects are collinear, as the silo means are taken out
    coefs <- qr.coef(qr(m[periods, periods, drop = FALSE], tol = 1e-10),
                     cbind(m_own[periods, d], m[periods, y]))
    coefs[is.na(coefs)] <- 0
    ss_d <- m_own[d, d] - sum(m_own[periods, d] * coefs[, 1])
    if (ss_d <= minimum[b]) {
      return(NaN)
    }
    (m_own[d, y] - sum(m_own[periods, d] * coefs[, 2])) / ss_d
  }, numeric(1)))
}

#' @keywords internal
#' The ATT of every policy, and the pooled ATT, for every assignment. `policy`
#' has one row per silo and one column per assignment: the number of the silo's
#' policy, 0 for control silos, and `NA` for silos that are left out.
.policy_betas <- function(products, policy, n_policies, pool) {
  control <- (!is.na(policy) & policy == 0) + 0
  policies <- vapply(seq_len(n_policies), function(p) {
    .betas(products, (!is.na(policy) & policy == p) + 0, control)
  }, numeric(ncol(policy)))
  policies <- matrix(policies, ncol(policy))
  pooled <- NULL
  if (!is.null(pool)) {
    silo_weight <- switch(pool, equal = NULL,
                          treated_obs = products$treated_obs,
                          treated_cells = products$treated_cells,
                          treated_regions = products$treated_cells > 0)
    omega <- if (pool == "equal") {
      matrix(1, ncol(policy), n_policies)
    } else {
      matrix(vapply(seq_len(n_policies), function(p) {
        as.vector(silo_weight %*% (!is.na(policy) & policy == p))
      }, numeric(ncol(policy))), ncol(policy))
    }
    pooled <- .mean_of_defined(policies, omega)
  }
  return(list(policies = policies, pool = pooled))
}

#' @keywords internal
#' Cluster jackknife: every estimate without each of the silos in turn
.common_adoption_jackknife <- function(products, own_policy, att, by_policy,
                                       pool) {
  none <- data.frame(se = rep(NA_real_, length(att)), pval = NA_real_)
  if (!.enough_silos_for_jackknife(sum(own_policy > 0), sum(own_policy == 0))) {
    return(list(policies = none, pool = function(att) none[1, ]))
  }
  n <- length(own_policy)
  policy <- matrix(own_policy, n, n)
  diag(policy) <- NA
  estimates <- .policy_betas(products, policy, length(att), pool)
  for (p in seq_along(att)) {
    without <- estimates$policies[, p]
    # The ATT of a policy needs two treated silos and an estimate without any
    # one silo. The aggregate and the pooled ATT use the silos that can be left
    # out.
    if (by_policy && (sum(own_policy == p) < 2 || any(is.nan(without)))) next
    none[p, ] <- .jackknife_se_pval(without[!is.nan(without)], att[p])
  }
  return(list(policies = none, pool = function(att) {
    .jackknife_se_pval(estimates$pool[!is.nan(estimates$pool)], att)
  }))
}

#' @keywords internal
#' Randomization inference: assigns treatment (and the policies) to other sets of
#' silos, as many as were actually treated. Returns the estimates.
.common_adoption_ri <- function(cells, silos, products, own_policy, pool,
                                nperm) {
  missing <- setdiff(silos, .observed_on_both_sides(cells))
  if (length(missing) > 0) {
    warning(paste("Randomization inference is not possible. The following",
                  "silos do not have estimates both before and after",
                  "treatment:", paste(missing, collapse = ", ")))
    return(NULL)
  }
  n_policies <- max(own_policy)
  assigned <- .ri_label_assignments(as.numeric(own_policy > 0), own_policy,
                                    nperm)
  if (n_policies > 1) {
    estimates <- .policy_betas(products, t(assigned$policy), n_policies, pool)
    return(c(estimates, nperm = nrow(assigned$g)))
  }

  # With one policy, every assignment uses all silos. The treatment indicator is
  # the sum over the treated silos of 1(silo, post), so beta for every assignment
  # follows from the residuals of these silo-specific indicators.
  treated <- t(assigned$g)
  effects <- .two_way_effects(cells)
  silo_post <- outer(cells$silo_name, silos, "==") * cells$post
  e_resid <- effects$residuals(silo_post)
  y_resid <- effects$residuals(cells$lambda)
  ss_d <- colSums(treated * (crossprod(e_resid) %*% treated))
  ss_d[ss_d <= 1e-11 * colSums(treated * colSums(cells$w * silo_post))] <- NA
  att_ri <- as.vector(crossprod(treated, crossprod(e_resid, y_resid))) / ss_d
  return(list(policies = matrix(att_ri), pool = att_ri,
              nperm = ncol(treated)))
}
