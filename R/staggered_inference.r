# Jackknife and randomization inference under staggered adoption.
#
# Every subaggregate ATT is a difference between the (weighted) mean of the
# treated silos' differences and that of the control silos, taken within a set
# of (gvar, t) pairs, here called cells. The sums behind these means are matrix
# products of an indicator matrix (one row per deleted silo, or per assignment
# of the treatment times, and one column per silo) and the silo by cell matrix
# of the differences.

#' @keywords internal
#' Arranges the differences into silo by cell matrices, and describes which
#' cells and silos make up each subaggregate ATT
.staggered_inference_data <- function(diff_df, agg, weights, iterable) {
  silos <- unique(diff_df$silo_name)
  cells <- diff_df[!duplicated(diff_df[, c("gvar", "t")]), ]
  position <- cbind(match(diff_df$silo_name, silos),
                    match(paste(diff_df$gvar, diff_df$t),
                          paste(cells$gvar, cells$t)))
  silo_by_cell <- function(values) {
    out <- matrix(0, length(silos), nrow(cells))
    out[position] <- values
    out
  }
  w <- if (weights %in% c("diff", "both")) diff_df$n else rep(1, nrow(diff_df))
  n_t <- if (weights %in% c("att", "both")) diff_df$n_t else 0

  # The treated and the control mean are taken within strata, which are sets
  # of cells. For "silo" and "sgt" the treated mean is that of one silo.
  treated_rows <- diff_df[diff_df$treat == 1, ]
  stratum_silo <- NULL
  if (agg == "g") {
    in_stratum <- outer(cells$gvar, iterable, "==")
    group <- seq_along(iterable)
  } else if (agg %in% c("gt", "time")) {
    in_stratum <- diag(nrow(cells)) == 1
    group <- match(if (agg == "gt") cells$gt else cells$time_since_treatment,
                   iterable)
  } else if (agg == "silo") {
    gvar <- treated_rows$gvar[match(iterable, treated_rows$silo_name)]
    in_stratum <- outer(cells$gvar, gvar, "==")
    stratum_silo <- match(iterable, silos)
    group <- seq_along(iterable)
  } else if (agg == "sgt") {
    rows <- treated_rows[match(iterable, treated_rows$sgt), ]
    in_stratum <- outer(paste(cells$gvar, cells$t),
                        paste(rows$gvar, rows$t), "==")
    stratum_silo <- match(rows$silo_name, silos)
    group <- seq_along(iterable)
  }
  used <- !is.na(group)
  return(list(
    silos = silos, gvar = as.numeric(cells$gvar), t = as.numeric(cells$t),
    sums = list(wy = silo_by_cell(w * diff_df$y), w = silo_by_cell(w),
                n_t = silo_by_cell(n_t)),
    treated = silo_by_cell(diff_df$treat == 1),
    control = silo_by_cell(diff_df$treat == 0),
    in_stratum = in_stratum[, used, drop = FALSE] + 0,
    in_group = outer(group[used], seq_along(iterable), "==") + 0,
    stratum_silo = stratum_silo,
    # Treatment time of every silo, Inf for the never treated
    label = ifelse(silos %in% treated_rows$silo_name,
                   treated_rows$gvar[match(silos, treated_rows$silo_name)],
                   Inf)
  ))
}

#' @keywords internal
#' Subaggregate and aggregate ATTs from the treated and control sums of every
#' stratum: one row per deleted silo or assignment
.staggered_estimates <- function(treated, control, data, weights) {
  # Within a group of several strata (agg = "time") the ATT is the coefficient
  # on treatment in a regression with an intercept for every stratum, which is
  # the mean of the strata's differences with weights w1 * w0 / (w1 + w0)
  defined <- treated$w > 0 & control$w > 0
  difference <- treated$wy / treated$w - control$wy / control$w
  h <- treated$w * control$w / (treated$w + control$w)
  difference[!defined] <- 0
  h[!defined] <- 0
  sub <- ((h * difference) %*% data$in_group) / (h %*% data$in_group)

  # The aggregate ATT is the mean of the subaggregate ATTs that are defined
  w <- if (weights %in% c("att", "both")) {
    treated$n_t %*% data$in_group
  } else {
    matrix(1, nrow(sub), ncol(sub))
  }
  w[is.nan(sub)] <- 0
  weighted <- w * sub
  weighted[is.nan(sub)] <- 0
  return(list(sub = sub, agg = rowSums(weighted) / rowSums(w)))
}

#' @keywords internal
#' Fills in the jackknife standard errors and p-values
.staggered_jackknife <- function(results, data, agg, weights) {
  if (!.enough_silos_for_jackknife(sum(rowSums(data$treated) > 0),
                                   sum(rowSums(data$control) > 0))) {
    return(results)
  }

  # Row s of the estimates leaves out silo s, as treated and as control silo
  observed <- rowSums(data$treated + data$control) > 0
  keep <- (1 - diag(length(data$silos)))[observed, , drop = FALSE]
  control <- lapply(data$sums, function(values) {
    keep %*% ((data$control * values) %*% data$in_stratum)
  })
  treated <- lapply(data$sums, function(values) {
    own <- (data$treated * values) %*% data$in_stratum
    if (is.null(data$stratum_silo)) {
      return(keep %*% own)
    }
    own <- own[cbind(data$stratum_silo, seq_len(ncol(own)))]
    sweep(keep[, data$stratum_silo, drop = FALSE], 2, own, "*")
  })
  estimates <- .staggered_estimates(treated, control, data, weights)

  # Aggregate ATT, from the silos that can be left out
  jackknife <- .jackknife_se_pval(estimates$agg[!is.nan(estimates$agg)],
                                  results$agg_att[1])
  results$agg_att_jknife_se[1] <- jackknife$se
  results$agg_att_jknife_pval[1] <- jackknife$pval

  # Subaggregate ATTs with at least two treated and two control silos that
  # remain defined without any one silo. Those of single silos never do.
  if (agg %in% c("g", "gt", "time")) {
    n_silos <- function(mask) {
      colSums((mask %*% data$in_stratum %*% data$in_group) > 0)
    }
    possible <- n_silos(data$treated) >= 2 & n_silos(data$control) >= 2 &
      colSums(is.nan(estimates$sub)) == 0
    for (i in which(possible)) {
      jackknife <- .jackknife_se_pval(estimates$sub[, i], results$sub_att[i])
      results$sub_jknife_se[i] <- jackknife$se
      results$sub_jknife_pval[i] <- jackknife$pval
    }
  }
  return(results)
}

#' @keywords internal
#' For agg = "silo" and "sgt". An assignment does not say which silo takes the
#' place of which treated silo, so one of the silos that it gives the same
#' treatment time is picked at random, and used for all of the periods of the
#' treated silo. Returns one row per assignment and one column per stratum.
.stand_in_silos <- function(labels, data) {
  if (is.null(data$stratum_silo)) {
    return(NULL)
  }
  treated_silos <- unique(data$stratum_silo)
  picks <- vapply(data$label[treated_silos], function(g) {
    score <- matrix(runif(length(labels)), nrow(labels))
    max.col((labels == g) * (1 + score), ties.method = "first")
  }, integer(nrow(labels)))
  picks <- matrix(picks, nrow(labels))
  return(picks[, match(data$stratum_silo, treated_silos), drop = FALSE])
}

#' @keywords internal
#' Estimates under other assignments of the treatment times: `labels` has one
#' row per assignment and one column per silo, Inf for the never treated.
#' `picks` are the silos from .stand_in_silos().
.staggered_placebos <- function(labels, picks, data, weights, notyet) {
  # Sums over the control silos: never treated or, with `notyet`, not treated
  # at time t either
  control <- lapply(data$sums, function(values) {
    out <- matrix(0, nrow(labels), ncol(values))
    if (!notyet) {
      return((labels == Inf) %*% values)
    }
    for (t in unique(data$t)) {
      at_t <- data$t == t
      out[, at_t] <- (labels > t) %*% values[, at_t, drop = FALSE]
    }
    out
  })
  control <- lapply(control, function(values) values %*% data$in_stratum)

  if (is.null(data$stratum_silo)) {
    treated <- lapply(data$sums, function(values) {
      out <- matrix(0, nrow(labels), ncol(values))
      for (g in unique(data$gvar)) {
        of_g <- data$gvar == g
        out[, of_g] <- (labels == g) %*% values[, of_g, drop = FALSE]
      }
      out %*% data$in_stratum
    })
  } else {
    treated <- lapply(data$sums, function(values) {
      own <- values %*% data$in_stratum
      matrix(own[cbind(as.vector(picks), as.vector(col(picks)))], nrow(picks))
    })
  }
  return(.staggered_estimates(treated, control, data, weights))
}

#' @keywords internal
#' Fills in the randomization inference p-values
.staggered_ri <- function(results, data, weights, notyet, nperm,
                          ri_kernel_cutoff, verbose) {
  labels <- .ri_assignments(data$label, nperm)
  nperm <- nrow(labels)
  picks <- .stand_in_silos(labels, data)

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
    estimates <- .staggered_placebos(labels[batch, , drop = FALSE],
                                     picks[batch, , drop = FALSE],
                                     data, weights, notyet)
    if (ends[i] %in% message_at) {
      message(sprintf("Completed %d of %d permutations", ends[i], nperm))
    }
    estimates
  })
  sub <- do.call(rbind, lapply(placebos, `[[`, "sub"))
  agg <- unlist(lapply(placebos, `[[`, "agg"))

  for (i in seq_len(nrow(results))) {
    results$sub_ri_pval[i] <- .ri_pvalue(sub[, i], results$sub_att[i],
                                         ri_kernel_cutoff)
  }
  results$agg_att_ri_pval[1] <- .ri_pvalue(agg, results$agg_att[1],
                                           ri_kernel_cutoff)
  results$nperm[1] <- nperm
  return(results)
}
