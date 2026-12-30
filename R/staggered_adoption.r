# Stage three under staggered adoption.
#
# 1. Differences. For every treatment time g and period t >= g, each silo has
#    the change in its outcome between t and g - 1, the period before g. They
#    come from the filled diff df CSV files ("blended") or are differences of
#    the time effects in the trends data CSV files ("region"). A pair (g, t) is
#    called a cell below.
# 2. ATT(r,t), the effect on treated silo r in period t, is its difference minus
#    the (weighted) mean of the differences of its control silos (Karim, Webb,
#    Austin & Strumpf 2026, eq. 45; Karim & Webb 2026, eq. 48).
# 3. Every subaggregate ATT is a weighted mean of ATT(r,t)'s, and the aggregate
#    ATT a weighted mean of subaggregate ATTs (Karim, Webb, Austin & Strumpf
#    2026, eq. 46; Karim & Webb 2026, eq. 49).
#
# The jackknife and the randomization inference repeat steps 2 and 3 for many
# assignments of the treatment times to the silos. The differences do not depend
# on the assignment, so this is done with matrix products for all assignments at
# once.

#' @keywords internal
#' What each aggregation averages over: the columns of the ATT(r,t) table that
#' define its groups, and what the groups are called in the output
.agg_options <- list(
  cohort = list(keys = "g", title = "Treatment Time"),
  region = list(keys = "silo_name", title = "Silo"),
  simple = list(keys = c("g", "t"), title = "Treatment Time;Period"),
  rgt = list(keys = c("silo_name", "g", "t"),
             title = "Silo: Treatment Time;Period"),
  time = list(keys = "event_time", title = "Periods Post Treatment"),
  calendar = list(keys = "t", title = "Period"),
  policy = list(keys = character(), title = "Policy"),
  policy_gt = list(keys = c("g", "t"), title = "Policy: Treatment Time;Period"),
  policy_cohort = list(keys = "g", title = "Policy: Treatment Time"),
  policy_calendar = list(keys = "t", title = "Policy: Period"),
  policy_time = list(keys = "event_time",
                     title = "Policy: Periods Post Treatment")
)

#' @keywords internal
.is_policy_agg <- function(agg) startsWith(agg, "policy")

#' @keywords internal
#' The differences in the filled diff df CSV files ("blended"), one row per silo
#' and cell. `treat` is 1 for treated silos in the cells of their own treatment
#' time, 0 for never-treated silos, and -1 for treated silos in the cells of
#' other treatment times.
.blended_differences <- function(diff_df, covariates) {
  # t is the first, second, ... period from g on
  event_time <- ave(as.numeric(diff_df$t), diff_df$gvar,
                    FUN = function(t) match(t, sort(unique(t))) - 1)
  suffix <- if (covariates) "_covariates" else ""
  return(data.frame(
    silo_name = diff_df$silo_name, g = diff_df$gvar, t = diff_df$t,
    event_time = event_time, treat = diff_df$treat,
    diff = diff_df[[paste0("diff_estimate", suffix)]],
    var = diff_df[[paste0("diff_var", suffix)]],
    n = diff_df$n, n_t = diff_df$n_t
  ))
}

#' @keywords internal
#' The same differences from the time effects in the trends data ("region")
.region_differences <- function(trends) {
  silos <- unique(trends$silo_name)
  starts <- sort(unique(trends$time))
  position <- cbind(match(trends$silo_name, silos), match(trends$time, starts))
  lambda <- n <- matrix(NA_real_, length(silos), length(starts))
  lambda[position] <- trends$y
  n[position] <- trends$n
  own <- match(trends$treatment_date[match(silos, trends$silo_name)], starts)

  cells <- do.call(rbind, lapply(sort(unique(own[!is.na(own)])), function(g) {
    data.frame(g = g, t = g:length(starts))
  }))
  s <- rep(seq_along(silos), each = nrow(cells))
  g <- rep(cells$g, length(silos))
  t <- rep(cells$t, length(silos))
  return(data.frame(
    silo_name = silos[s], g = starts[g], t = starts[t], event_time = t - g,
    treat = ifelse(is.na(own[s]), 0, ifelse(own[s] == g, 1, -1)),
    diff = lambda[cbind(s, t)] - lambda[cbind(s, g - 1)], var = NA_real_,
    n = n[cbind(s, t)] + n[cbind(s, g - 1)], n_t = n[cbind(s, t)]
  ))
}

#' @keywords internal
#' Selects the differences that enter the estimates, for which the columns
#' `needed` must not be missing. Returns the differences, the treatment time of
#' every silo (`NA` for never-treated silos), and the silos that are missing
#' differences needed for randomization inference.
.prepare_differences <- function(differences, notyet, needed) {
  treated_rows <- differences[differences$treat == 1, ]
  if (nrow(treated_rows) == 0) {
    stop("No treated silos found.\nUnable to compute any ATTs.")
  }
  silos <- unique(differences$silo_name)
  own_g <- treated_rows$g[match(silos, treated_rows$silo_name)]

  # With `notyet`, silos treated later are controls until their treatment
  if (notyet) {
    later <- own_g[match(differences$silo_name, silos)]
    differences$treat[differences$treat == -1 & differences$t < later] <- 0
  }

  available <- rowSums(is.na(differences[needed])) == 0
  if (!all(available)) {
    missing <- differences[!available, ]
    labels <- paste0(missing$silo_name, " (", format(missing$g), ";",
                     format(missing$t), ")")
    more <- length(labels) - 5
    warning(paste0(
      "No difference is available for ", length(labels), " of the ",
      nrow(differences), " combinations of silo and (treatment time;period): ",
      paste(labels[seq_len(min(5, length(labels)))], collapse = ", "),
      if (more > 0) paste0(", and ", more, " more"), ". These are left out."
    ))
    differences <- differences[available, ]
  }

  # A cell needs both a treated and a control silo
  cell <- paste(as.numeric(differences$g), as.numeric(differences$t))
  complete <- intersect(cell[differences$treat == 1],
                        cell[differences$treat == 0])
  if (length(complete) == 0) {
    stop(paste("No treated silo has a difference for the same treatment time",
               "and period as a control silo.\nUnable to compute any ATTs."))
  }
  differences <- differences[cell %in% complete, ]

  # Treated silos that enter no estimate, as treated or as control silo
  used <- silos %in% differences$silo_name[differences$treat != -1]
  unused <- silos[!is.na(own_g) & !used]
  if (length(unused) > 0) {
    warning(paste0("No ATT can be computed for the following treated silos. ",
                   "They are left out of the analysis: ",
                   paste(unused, collapse = ", ")))
    differences <- differences[!differences$silo_name %in% unused, ]
  }
  keep <- silos %in% differences$silo_name
  silos <- silos[keep]
  own_g <- own_g[keep]

  # Randomization inference gives every silo every treatment time, so it needs
  # the difference of every silo in every cell. Every treated silo also needs
  # to be observed in the period before its own treatment.
  n_rows <- table(match(differences$silo_name, silos))
  no_own <- !is.na(own_g) &
    !silos %in% treated_rows$silo_name[!is.na(treated_rows$diff)]
  incomplete <- silos[n_rows < length(complete) | no_own]
  return(list(differences = differences,
              treatment = structure(own_g, names = silos),
              incomplete = incomplete))
}

#' @keywords internal
#' The ATT(r,t) of every treated silo and period, with the standard error and
#' p-value of the coefficient on treatment in a regression of the differences of
#' the treated silo and of its controls on an intercept and treatment.
.estimate_att_rt <- function(differences, control_weight, hc, policies) {
  treated <- differences[differences$treat == 1, ]
  treated <- treated[order(treated$silo_name, treated$g, treated$t,
                           method = "radix"), ]
  controls <- differences[differences$treat == 0, ]
  cell <- match(paste(controls$g, controls$t), paste(treated$g, treated$t))
  cells <- paste(treated$g, treated$t)
  sums <- function(v) as.vector(rowsum(v, cell)[as.character(match(cells,
                                                                   cells)), ])

  v <- if (control_weight) controls$n else rep(1, nrow(controls))
  weight <- sums(v)
  mean_control <- sums(v * controls$diff) / weight
  resid <- controls$diff - mean_control[cell]
  n <- 1 + sums(rep(1, nrow(controls)))
  att <- treated$diff - mean_control

  # The treated silo is fitted exactly, so it has leverage one, and HC2, HC3
  # and HC4 are not defined
  variance <- sums((v * resid)^2) / weight^2
  if (hc == "hc1") variance <- variance * n / (n - 2)
  if (hc %in% c("hc2", "hc3", "hc4")) variance[] <- NA_real_
  se <- sqrt(variance)
  pval <- .t_pvalue(att / se, n - 2)

  # With one control silo there are no residuals. The standard error then comes
  # from the variances that the two silos estimated for their differences.
  single <- n == 2
  se[single] <- pval[single] <- NA_real_
  if (hc == "hc1") {
    var_c <- controls$var[match(cells[single], paste(controls$g, controls$t))]
    se[single] <- .two_silo_se(treated$var[single], var_c)
  }
  return(data.frame(
    silo_name = treated$silo_name, g = treated$g, t = treated$t,
    event_time = treated$event_time, policy = unname(policies[treated$silo_name]),
    att = att, se = se, pval = pval, n_t = treated$n_t, n_controls = n - 1
  ))
}

#' @keywords internal
#' Standard error of the difference between two silos' estimates from their
#' variances. A variance of zero is not a sensible estimate, so it gives `NA`.
.two_silo_se <- function(var_1, var_2) {
  zero <- pmin(var_1, var_2) <= 1e-20 * pmax(var_1, var_2)
  return(ifelse(is.na(zero) | zero, NA_real_, sqrt(var_1 + var_2)))
}

#' @keywords internal
#' The weighted mean of estimates `x`, with the standard error and p-value from
#' a regression of them on a constant. The mean of a single estimate keeps the
#' estimate's own standard error `se` and p-value `pval`.
.mean_estimate <- function(x, w, hc, se = NA_real_, pval = NA_real_) {
  n <- length(x)
  if (n == 1) {
    return(c(att = x[[1]], se = se[[1]], pval = pval[[1]]))
  }
  w <- w / sum(w)
  att <- sum(w * x)
  se <- sqrt(sum(w^2 * .hc_omega(x - att, w, n, 1, hc)))
  return(c(att = att, se = se, pval = .t_pvalue(att / se, n - 1)))
}

#' @keywords internal
#' Computes everything for staggered adoption. `weights` says at which levels
#' weights are used, `policies` gives the policy of every treated silo, and
#' `pool` is the weighting of the policies in the pooled ATT (`NULL` for none).
.staggered_compute <- function(prepared, agg, weights, hc, notyet, nperm,
                               ri_kernel_cutoff, verbose, policies, pool,
                               date_format) {
  by_policy <- .is_policy_agg(agg)
  weigh_controls <- weights %in% c("diff", "both")
  weigh_atts <- weights %in% c("att", "both")
  att_rt <- .estimate_att_rt(prepared$differences, weigh_controls, hc, policies)
  u <- if (weigh_atts) att_rt$n_t else rep(1, nrow(att_rt))

  # The groups of ATT(r,t)'s that are averaged, in the order of the output
  keys <- c("policy", .agg_options[[agg]]$keys)
  groups <- unique(att_rt[keys])
  sorted <- lapply(keys, function(key) {
    if (key == "silo_name" && agg == "region") {
      return(.silo_rank(groups[[key]]))
    }
    if (is.character(groups[[key]])) groups[[key]] else
      as.numeric(groups[[key]])
  })
  groups <- groups[do.call(order, c(sorted, method = "radix")), , drop = FALSE]
  key_string <- function(df) do.call(paste, c(lapply(df[keys], as.character),
                                              sep = "\r"))
  group_of <- match(key_string(att_rt), key_string(groups))

  # Subaggregate ATTs, and the aggregate ATT (one per policy for the policy
  # aggregations)
  sub <- t(vapply(seq_len(nrow(groups)), function(i) {
    rows <- which(group_of == i)
    .mean_estimate(att_rt$att[rows], u[rows], hc, att_rt$se[rows],
                   att_rt$pval[rows])
  }, numeric(3)))
  n_t <- as.vector(rowsum(att_rt$n_t, group_of))
  policy_names <- unique(groups$policy)
  policy_of <- match(groups$policy, policy_names)
  sub_weight <- if (weigh_atts) n_t else rep(1, nrow(groups))
  agg_rows <- t(vapply(seq_along(policy_names), function(p) {
    rows <- which(policy_of == p)
    .mean_estimate(sub[rows, "att"], sub_weight[rows], hc, sub[rows, "se"],
                   sub[rows, "pval"])
  }, numeric(3)))
  omega <- .policy_weights(att_rt, policy_names, pool)

  # Jackknife and randomization inference for all of these
  model <- .staggered_model(prepared, att_rt, groups, agg, weigh_controls,
                            weigh_atts, notyet, policies, policy_names, pool)
  jackknife <- .staggered_jackknife(model, att_rt, group_of, sub[, "att"],
                                    agg_rows[, "att"])
  ri <- NULL
  if (length(prepared$incomplete) == 0) {
    ri <- .staggered_ri(model, sub[, "att"], agg_rows[, "att"], nperm,
                        ri_kernel_cutoff, verbose)
  } else {
    warning(paste("Randomization inference is not possible. The following",
                  "silos are missing differences that it needs:",
                  paste(prepared$incomplete, collapse = ", ")))
  }

  inference <- function(estimates, level) {
    out <- data.frame(estimates, ri_pval = NA_real_, jknife_se = NA_real_,
                      jknife_pval = NA_real_, row.names = NULL)
    if (!is.null(ri)) out$ri_pval <- ri[[level]]
    out[c("jknife_se", "jknife_pval")] <- jackknife[[level]]
    out
  }
  agg_df <- inference(agg_rows, "agg")
  if (!is.null(pool)) {
    pooled <- .mean_estimate(agg_rows[, "att"], omega, hc, agg_rows[, "se"],
                             agg_rows[, "pval"])
    pooled <- data.frame(t(pooled), ri_pval = NA_real_)
    if (!is.null(ri)) pooled$ri_pval <- ri$pool(pooled$att)
    jknife <- jackknife$pool(pooled$att)
    pooled$jknife_se <- jknife$se
    pooled$jknife_pval <- jknife$pval
    agg_df <- rbind(pooled, agg_df)
  }
  if (by_policy) {
    agg_df <- .label_policies(agg_df, policy_names, pool, omega)
  }

  # Labels of the groups
  as_string <- function(date) .parse_date_to_string(date, date_format)
  labels <- vapply(.agg_options[[agg]]$keys, function(key) {
    values <- groups[[key]]
    if (inherits(values, "Date")) as_string(values) else as.character(values)
  }, character(nrow(groups)))
  labels <- matrix(labels, nrow = nrow(groups))
  sub_df <- NULL
  if (agg != "policy") {
    label <- if (agg == "rgt") {
      paste0(labels[, 1], ": ", labels[, 2], ";", labels[, 3])
    } else if (agg == "time") {
      as.numeric(labels[, 1])
    } else {
      do.call(paste, c(as.data.frame(labels), sep = ";"))
    }
    if (weigh_atts) {
      sub_weight <- sub_weight / ave(sub_weight, policy_of, FUN = sum)
    } else {
      sub_weight <- NA_real_
    }
    sub_df <- cbind(data.frame(group = label), inference(sub, "sub"),
                    weights = sub_weight)
    if (by_policy) {
      sub_df$group <- paste0(groups$policy, ": ", sub_df$group)
      sub_df <- cbind(policy = groups$policy, sub_df)
    }
  }
  if (!by_policy) att_rt$policy <- NULL
  return(list(agg = agg_df, sub = sub_df, att_rt = att_rt,
              nperm = if (is.null(ri)) NA_real_ else ri$nperm))
}

#' @keywords internal
#' Order of silo names: names first, then numbers in numerical order
.silo_rank <- function(silos) {
  number <- grepl("^[+-]?[0-9]+$", silos)
  value <- numeric(length(silos))
  value[number] <- as.numeric(silos[number])
  return(match(seq_along(silos),
               order(number, ifelse(number, "", tolower(silos)), value,
                     method = "radix")))
}

#' @keywords internal
#' Weights of the policies in the pooled ATT, which sum to one
.policy_weights <- function(att_rt, policy_names, pool) {
  if (is.null(pool)) {
    return(NULL)
  }
  omega <- vapply(policy_names, function(policy) {
    rows <- att_rt$policy == policy
    switch(pool, equal = 1, treated_obs = sum(att_rt$n_t[rows]),
           treated_cells = sum(rows),
           treated_regions = length(unique(att_rt$silo_name[rows]))) + 0
  }, numeric(1), USE.NAMES = FALSE)
  return(omega / sum(omega))
}

#' @keywords internal
#' Adds the names of the policies, and their weights, to the table of estimates
.label_policies <- function(agg_df, policy_names, pool, omega) {
  if (is.null(pool)) {
    return(cbind(policy = policy_names, agg_df))
  }
  return(cbind(policy = c("Pooled", policy_names), agg_df,
               policy_weight = c(NA_real_, omega)))
}

#' @keywords internal
#' What the estimates of any assignment of treatment times are computed from:
#' the differences as silo by cell matrices, and the group of every cell. The
#' periods are numbered, and 0 stands for never treated.
.staggered_model <- function(prepared, att_rt, groups, agg, weigh_controls,
                             weigh_atts, notyet, policies, policy_names,
                             pool) {
  differences <- prepared$differences
  silos <- names(prepared$treatment)
  dates <- sort(unique(c(differences$g, differences$t, prepared$treatment)))
  cells <- unique(att_rt[c("g", "t", "event_time")])
  cells <- cells[order(cells$g, cells$t), ]
  position <- cbind(match(differences$silo_name, silos),
                    match(paste(differences$g, differences$t),
                          paste(cells$g, cells$t)))
  by_cell <- function(values) {
    out <- matrix(0, length(silos), nrow(cells))
    out[position] <- values
    out
  }
  valid <- by_cell(1)
  d <- by_cell(differences$diff)
  needs_n_t <- weigh_atts || identical(pool, "treated_obs")
  n_t <- if (needs_n_t) by_cell(differences$n_t) else valid
  u <- if (weigh_atts) n_t else valid
  v <- if (weigh_controls) by_cell(differences$n) else valid

  # The group of every cell, for the aggregations that group cells
  keys <- setdiff(.agg_options[[agg]]$keys, "silo_name")
  key_string <- function(df) {
    if (length(keys) == 0) return(rep("", nrow(df)))
    do.call(paste, lapply(df[keys], as.numeric))
  }
  cell_groups <- unique(key_string(cells))

  own_g <- match(prepared$treatment, dates, nomatch = 0)
  # Policies without any estimate come after the others
  own_policy <- match(policies[silos], unique(c(policy_names, sort(policies))),
                      nomatch = 0)
  return(list(
    agg = agg, notyet = notyet, weigh_atts = weigh_atts, pool = pool,
    silos = silos, g = match(cells$g, dates), t = match(cells$t, dates),
    own_g = own_g, own_policy = own_policy,
    d = d, n_t = n_t, valid = valid, u = u, ud = u * d, v = v, vd = v * d,
    cell_group = match(key_string(cells), cell_groups),
    n_groups = length(cell_groups), n_policies = length(policy_names),
    # The cell of every ATT(r,t)
    att_cell = match(paste(att_rt$g, att_rt$t), paste(cells$g, cells$t)),
    # The group and policy, silo, and cell of every subaggregate ATT
    sub_group = match(key_string(groups), cell_groups),
    sub_policy = match(groups$policy, policy_names),
    sub_silo = if (agg %in% c("region", "rgt")) match(groups$silo_name, silos),
    sub_cell = if (agg == "rgt") match(paste(groups$g, groups$t),
                                       paste(cells$g, cells$t))
  ))
}

#' @keywords internal
#' For every assignment (row of `g`, the period from which each silo is treated,
#' or 0) and cell, the mean of the control silos' differences, and whether there
#' is any control silo
.control_means <- function(model, g) {
  if (model$notyet) {
    weight <- total <- matrix(0, nrow(g), length(model$t))
    for (t in unique(model$t)) {
      at_t <- which(model$t == t)
      is_control <- (g == 0 | g > t) + 0
      weight[, at_t] <- is_control %*% model$v[, at_t, drop = FALSE]
      total[, at_t] <- is_control %*% model$vd[, at_t, drop = FALSE]
    }
  } else {
    is_control <- (g == 0) + 0
    weight <- is_control %*% model$v
    total <- is_control %*% model$vd
  }
  defined <- weight > 0
  means <- total / weight
  means[!defined] <- 0
  return(list(means = means, defined = defined + 0))
}

#' @keywords internal
#' Row by row, the weighted mean of the values that are defined (not `NaN`)
.mean_of_defined <- function(values, weights) {
  weights[is.nan(values)] <- 0
  values[is.nan(values)] <- 0
  return(rowSums(weights * values) / rowSums(weights))
}

#' @keywords internal
#' The estimates for every assignment, for the aggregations that group cells:
#' subaggregate ATTs, the ATT of every policy (with one policy, the aggregate
#' ATT), and the pooled ATT across policies. Undefined estimates are `NaN`.
.cell_estimates <- function(model, g, policy) {
  controls <- .control_means(model, g)
  empty <- array(0, c(nrow(g), model$n_groups, model$n_policies))
  total <- weight <- n_t <- empty
  pool_weight <- matrix(0, nrow(g), model$n_policies)
  for (period in unique(model$g)) {
    k <- which(model$g == period)
    defined <- controls$defined[, k, drop = FALSE]
    in_group <- outer(model$cell_group[k], seq_len(model$n_groups), "==") + 0
    for (p in seq_len(model$n_policies)) {
      treated <- (g == period & policy == p) + 0
      sum_of <- function(values) {
        (treated %*% values[, k, drop = FALSE]) * defined
      }
      cell_weight <- sum_of(model$u)
      cell_total <- sum_of(model$ud) -
        controls$means[, k, drop = FALSE] * cell_weight
      total[, , p] <- total[, , p] + cell_total %*% in_group
      weight[, , p] <- weight[, , p] + cell_weight %*% in_group
      n_t[, , p] <- n_t[, , p] + sum_of(model$n_t) %*% in_group
      if (identical(model$pool, "treated_cells")) {
        pool_weight[, p] <- pool_weight[, p] + rowSums(sum_of(model$valid))
      } else if (identical(model$pool, "treated_regions")) {
        has_att <- tcrossprod(defined, model$valid[, k, drop = FALSE]) > 0
        pool_weight[, p] <- pool_weight[, p] + rowSums(treated * has_att)
      }
    }
  }
  groups <- total / weight
  groups[weight <= 0] <- NaN
  slice <- function(values, p) {
    matrix(values[, , p], nrow(g), model$n_groups)
  }
  by_policy <- vapply(seq_len(model$n_policies), function(p) {
    .mean_of_defined(slice(groups, p),
                     if (model$weigh_atts) slice(n_t, p) else slice(empty, p) + 1)
  }, numeric(nrow(g)))
  by_policy <- matrix(by_policy, nrow(g))
  if (identical(model$pool, "equal")) {
    pool_weight[] <- 1
  } else if (identical(model$pool, "treated_obs")) {
    pool_weight <- matrix(vapply(seq_len(model$n_policies), function(p) {
      rowSums(slice(n_t, p))
    }, numeric(nrow(g))), nrow(g))
  }
  index <- cbind(rep(seq_len(nrow(g)), length(model$sub_group)),
                 rep(model$sub_group, each = nrow(g)),
                 rep(model$sub_policy, each = nrow(g)))
  return(list(sub = matrix(groups[index], nrow(g)), agg = by_policy,
              pool = if (!is.null(model$pool)) {
                .mean_of_defined(by_policy, pool_weight)
              }))
}

#' @keywords internal
#' For every assignment and silo, the sum of the silo's ATT(r,t)'s (times their
#' weights), of these weights, and of the numbers of treated observations. They
#' are zero for silos that the assignment does not treat.
.silo_sums <- function(model, g, controls) {
  total <- weight <- n_t <- matrix(0, nrow(g), ncol(g))
  for (period in unique(model$g)) {
    k <- which(model$g == period)
    treated <- g == period
    defined <- controls$defined[, k, drop = FALSE]
    own <- function(values) treated * tcrossprod(defined,
                                                 values[, k, drop = FALSE])
    weight <- weight + own(model$u)
    n_t <- n_t + own(model$n_t)
    total <- total + own(model$ud) - treated *
      tcrossprod(controls$means[, k, drop = FALSE],
                 model$u[, k, drop = FALSE])
  }
  return(list(total = total, weight = weight, n_t = n_t))
}

#' @keywords internal
#' Aggregate ATT of agg = "region" or "rgt" for every assignment
.silo_aggregate <- function(model, g) {
  sums <- .silo_sums(model, g, .control_means(model, g))
  if (model$agg == "rgt") {
    # The mean of all ATT(r,t)'s
    return(rowSums(sums$total) / rowSums(sums$weight))
  }
  return(.mean_of_defined(
    sums$total / sums$weight,
    if (model$weigh_atts) sums$n_t else matrix(1, nrow(g), ncol(g))
  ))
}

#' @keywords internal
#' Jackknife standard errors and p-values: every estimate is computed again
#' without each of the silos in turn
.staggered_jackknife <- function(model, att_rt, group_of, sub_att, agg_att) {
  none <- function(n) {
    data.frame(se = rep(NA_real_, n), pval = rep(NA_real_, n))
  }
  out <- list(sub = none(length(sub_att)), agg = none(length(agg_att)),
              pool = function(att) none(1))
  # Numbers of treated and of control silos behind a set of ATT(r,t)'s
  is_control <- model$valid == 1 &
    (model$own_g == 0 | (model$notyet & outer(model$own_g, model$t, ">")))
  n_treated <- function(rows) length(unique(att_rt$silo_name[rows]))
  n_control <- function(rows) {
    sum(rowSums(is_control[, model$att_cell[rows], drop = FALSE]) > 0)
  }
  enough <- function(rows) n_treated(rows) >= 2 && n_control(rows) >= 2
  all_rows <- rep(TRUE, nrow(att_rt))
  if (!.enough_silos_for_jackknife(n_treated(all_rows), n_control(all_rows))) {
    return(out)
  }

  # Row s leaves out silo s, as a treated and as a control silo
  n <- length(model$silos)
  g <- matrix(model$own_g, n, n, byrow = TRUE)
  policy <- matrix(model$own_policy, n, n, byrow = TRUE)
  diag(g) <- -1
  if (model$agg %in% c("region", "rgt")) {
    estimates <- .silo_aggregate(model, g)
    out$agg[1, ] <- .jackknife_se_pval(estimates[is.finite(estimates)], agg_att)
    return(out)
  }
  estimates <- .cell_estimates(model, g, policy)

  # A subaggregate ATT, or the ATT of a policy, needs two treated and two control
  # silos, and an estimate without any one silo. The aggregate and the pooled
  # ATT use the silos that can be left out.
  for (i in seq_along(sub_att)) {
    if (all(is.finite(estimates$sub[, i])) && enough(group_of == i)) {
      out$sub[i, ] <- .jackknife_se_pval(estimates$sub[, i], sub_att[i])
    }
  }
  if (!.is_policy_agg(model$agg)) {
    out$agg[1, ] <- .jackknife_se_pval(
      estimates$agg[is.finite(estimates$agg)], agg_att
    )
    return(out)
  }
  for (p in seq_along(agg_att)) {
    if (all(is.finite(estimates$agg[, p])) &&
          enough(model$sub_policy[group_of] == p)) {
      out$agg[p, ] <- .jackknife_se_pval(estimates$agg[, p], agg_att[p])
    }
  }
  out$pool <- function(att) {
    .jackknife_se_pval(estimates$pool[is.finite(estimates$pool)], att)
  }
  return(out)
}

#' @keywords internal
#' Picks one of the `TRUE` columns in every row of `candidate`, given a uniform
#' random number per row. Returns 0 for rows without any.
.pick_silos <- function(candidate, u) {
  left <- floor(u * rowSums(candidate)) + 1
  pick <- integer(nrow(candidate))
  for (s in seq_len(ncol(candidate))) {
    left <- left - candidate[, s]
    pick[left == 0 & candidate[, s]] <- s
  }
  return(pick)
}

#' @keywords internal
#' Estimates of agg = "region" and "rgt" for every assignment. An assignment does
#' not say which silo takes the place of which treated silo. One of the silos
#' that it gives the same treatment time is therefore picked at random (with the
#' random numbers `u`, one per assignment and treated silo), and stands in for
#' the treated silo in all of its periods.
.silo_placebos <- function(model, g, u) {
  controls <- .control_means(model, g)
  sums <- .silo_sums(model, g, controls)
  treated <- unique(model$sub_silo)
  sub <- matrix(NaN, nrow(g), length(model$sub_silo))
  weight <- matrix(0, nrow(g), length(model$sub_silo))
  for (j in seq_along(treated)) {
    candidate <- g == model$own_g[treated[j]] & sums$weight > 0
    pick <- .pick_silos(candidate, u[, j])
    rows <- which(pick > 0)
    own <- cbind(rows, pick[rows])
    for (i in which(model$sub_silo == treated[j])) {
      if (model$agg == "region") {
        sub[rows, i] <- sums$total[own] / sums$weight[own]
        weight[rows, i] <- sums$n_t[own]
      } else {
        k <- model$sub_cell[i]
        att <- model$d[pick[rows], k] - controls$means[rows, k]
        att[controls$defined[rows, k] == 0 | model$valid[pick[rows], k] == 0] <-
          NaN
        sub[rows, i] <- att
        weight[rows, i] <- model$n_t[pick[rows], k]
      }
    }
  }
  if (!model$weigh_atts) weight[] <- 1
  return(list(sub = sub, agg = matrix(.mean_of_defined(sub, weight))))
}

#' @keywords internal
#' Randomization inference p-values: every estimate is computed again for other
#' assignments of the treatment times (and policies) to the silos
.staggered_ri <- function(model, sub_att, agg_att, nperm, ri_kernel_cutoff,
                          verbose) {
  assignments <- .ri_label_assignments(model$own_g, model$own_policy, nperm)
  nperm <- nrow(assignments$g)
  silo_level <- model$agg %in% c("region", "rgt")
  u <- if (silo_level) {
    matrix(runif(nperm * length(unique(model$sub_silo))), nperm)
  }

  # In batches of at most 500, to limit the memory used. A batch also ends
  # wherever a progress message is due.
  message_at <- if (is.null(verbose)) {
    numeric(0)
  } else {
    round(verbose) * seq_len(nperm %/% round(verbose))
  }
  ends <- sort(unique(c(500 * seq_len(nperm %/% 500), message_at, nperm)))
  starts <- c(1, ends[-length(ends)] + 1)
  placebos <- lapply(seq_along(ends), function(i) {
    batch <- starts[i]:ends[i]
    g <- assignments$g[batch, , drop = FALSE]
    estimates <- if (silo_level) {
      .silo_placebos(model, g, u[batch, , drop = FALSE])
    } else {
      .cell_estimates(model, g, assignments$policy[batch, , drop = FALSE])
    }
    if (ends[i] %in% message_at) {
      message(sprintf("Completed %d of %d permutations", ends[i], nperm))
    }
    estimates
  })
  collect <- function(level) do.call(rbind, lapply(placebos, `[[`, level))
  pvalues <- function(estimates, att) {
    vapply(seq_along(att), function(i) {
      .ri_pvalue(estimates[, i], att[i], ri_kernel_cutoff)
    }, numeric(1))
  }
  return(list(
    sub = pvalues(collect("sub"), sub_att),
    agg = pvalues(collect("agg"), agg_att),
    pool = function(att) {
      .ri_pvalue(unlist(lapply(placebos, `[[`, "pool")), att, ri_kernel_cutoff)
    },
    nperm = nperm
  ))
}
