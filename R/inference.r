# Jackknife standard errors and randomization inference p-values, for common
# and for staggered adoption.
#
# Both recompute every estimate many times: once without each silo, and once
# for every other assignment of the treatment times to the silos. The silos'
# own estimates do not depend on the assignment, so all of these are computed
# at once with matrix products instead of one at a time.

#' @keywords internal
#' Cluster jackknife standard error and p-value from the estimates without each
#' of the silos, centered at their mean (Karim, Webb, Austin & Strumpf 2026,
#' eq. 10). The p-value is that of the full-sample estimate `att`, from a
#' t distribution with n - 1 degrees of freedom.
.jackknife_se_pval <- function(estimates, att) {
  n <- length(estimates)
  if (n < 2) {
    return(list(se = NA_real_, pval = NA_real_))
  }
  se <- sqrt(sum((estimates - mean(estimates))^2) * ((n - 1) / n))
  return(list(se = se, pval = .t_pvalue(att / se, n - 1)))
}

#' @keywords internal
#' The jackknife needs at least two treated and two control silos
.enough_silos_for_jackknife <- function(n_treated, n_control) {
  enough <- n_treated >= 2 && n_control >= 2
  if (!enough) {
    warning(paste("At least 2 treated silos and 2 control silos are needed",
                  "for the jackknife."))
  }
  return(enough)
}

#' @keywords internal
#' Randomization inference p-value of the estimate `att`, given the estimates
#' `att_ri` under other assignments. It is kernel-smoothed if fewer than
#' `ri_kernel_cutoff` assignments were used.
.ri_pvalue <- function(att_ri, att, ri_kernel_cutoff) {
  smooth <- length(att_ri) >= 2 && length(att_ri) < ri_kernel_cutoff
  att_ri <- att_ri[is.finite(att_ri)]
  n <- length(att_ri)
  if (n == 0 || !is.finite(att)) {
    return(NA_real_)
  }
  att <- abs(att)
  abs_ri <- abs(att_ri)
  # Estimates that differ by less than this are equal up to rounding error
  tolerance <- sqrt(.Machine$double.eps) * max(att, abs_ri)

  # Racine and MacKinnon (2007): smooths the indicator |att_ri| >= |att|, as
  # few assignments give only a few possible p-values. It needs estimates that
  # vary.
  if (smooth && n >= 2 &&
        sd(att_ri) > sqrt(.Machine$double.eps) * max(abs_ri)) {
    h <- 1.575 * sd(att_ri) * n^(-4 / 9)
    return(1 - mean(pnorm((att - abs_ri) / h)))
  }
  # MacKinnon and Webb (2020). Ties count as at least as large.
  return((1 + sum(abs_ri >= att - tolerance)) / (1 + n))
}

#' @keywords internal
#' Checks the `ri_kernel_cutoff` argument
.parse_ri_kernel_cutoff <- function(ri_kernel_cutoff) {
  if (is.null(ri_kernel_cutoff) || identical(ri_kernel_cutoff, FALSE)) {
    return(0)
  }
  if (!is.numeric(ri_kernel_cutoff) || length(ri_kernel_cutoff) != 1 ||
        is.na(ri_kernel_cutoff) || ri_kernel_cutoff < 0) {
    stop(paste("'ri_kernel_cutoff' must be a single non-negative number, or",
               "`NULL` or `FALSE` for no smoothing."))
  }
  return(ri_kernel_cutoff)
}

#' @keywords internal
#' Draws other assignments of the `labels` to the silos.
#' Returns a matrix with one row per assignment and one column per silo. The
#' rows are all different, and none is the actual assignment. If there are at
#' most `nperm` other assignments, all of them are returned.
.ri_assignments <- function(labels, nperm) {
  # Assignments are the arrangements of a multiset. They are numbered 0, 1, ...
  # in lexicographic order, so different numbers give different assignments.
  times <- sort(unique(labels))
  observed <- match(labels, times)
  counts <- tabulate(observed, length(times))
  n_other <- .n_arrangements(counts) - 1
  if (nperm > n_other) {
    warning(paste("'nperm' was set to", nperm, "but only", n_other,
                  "exist.\nSetting nperm = ", n_other))
    nperm <- n_other
  }
  if (nperm < 399) {
    warning("'nperm' is less than 399.")
  }
  if (is.finite(n_other)) {
    ranks <- if (nperm == n_other) {
      seq_len(nperm) - 1
    } else {
      sample.int(n_other, nperm) - 1
    }
    # Skip the number of the actual assignment
    ranks <- ranks + (ranks >= .rank_arrangement(observed, counts))
    drawn <- .unrank_arrangements(ranks, counts)
  } else {
    drawn <- .shuffle_arrangements(observed, nperm)
  }
  return(matrix(times[drawn], nrow = nrow(drawn)))
}

#' @keywords internal
#' Draws other assignments of the treatment times and policies to the silos. A
#' silo's treatment time and policy move together. `g` is the period from which
#' each silo is treated (0 for never) and `policy` the number of its policy (0
#' for control silos). Returns both as matrices, with one row per assignment.
.ri_label_assignments <- function(g, policy, nperm) {
  labels <- unique(cbind(g, policy))
  labels <- labels[order(labels[, 1], labels[, 2]), , drop = FALSE]
  observed <- match(paste(g, policy), paste(labels[, 1], labels[, 2]))
  drawn <- .ri_assignments(observed, nperm)
  return(list(g = matrix(labels[drawn, 1], nrow(drawn)),
              policy = matrix(labels[drawn, 2], nrow(drawn))))
}

#' @keywords internal
#' Number of arrangements of a multiset with these counts, or Inf if it is too
#' large for exact arithmetic in double precision
.n_arrangements <- function(counts) {
  total <- 1
  position <- 0
  for (count in counts) {
    for (i in seq_len(count)) {
      position <- position + 1
      if (total * position > 2^53) {
        return(Inf)
      }
      total <- total * position / i
    }
  }
  return(if (total * sum(counts) > 2^53) Inf else total)
}

#' @keywords internal
#' The arrangements with numbers `k`, one per row. Of the arrangements of what
#' is left, the share counts[j] / sum(counts) starts with label j, so blocks of
#' that size are skipped until k falls inside one (Knuth, The Art of Computer
#' Programming, Vol. 4A, Section 7.2.1.2).
.unrank_arrangements <- function(k, counts) {
  n <- length(k)
  left <- matrix(counts, n, length(counts), byrow = TRUE)
  total <- rep(.n_arrangements(counts), n)
  arrangement <- matrix(0L, n, sum(counts))
  for (position in seq_len(ncol(arrangement))) {
    remaining <- ncol(arrangement) - position + 1
    undecided <- rep(TRUE, n)
    new_total <- total
    for (j in seq_along(counts)) {
      block <- total * left[, j] / remaining
      here <- undecided & k < block
      arrangement[here, position] <- j
      left[here, j] <- left[here, j] - 1
      new_total[here] <- block[here]
      undecided <- undecided & !here
      k[undecided] <- k[undecided] - block[undecided]
    }
    total <- new_total
  }
  return(arrangement)
}

#' @keywords internal
#' The number of an arrangement in the order of .unrank_arrangements()
.rank_arrangement <- function(arrangement, counts) {
  remaining <- sum(counts)
  total <- .n_arrangements(counts)
  rank <- 0
  for (label in arrangement) {
    for (j in seq_len(label - 1)) {
      rank <- rank + total * counts[j] / remaining
    }
    total <- total * counts[label] / remaining
    counts[label] <- counts[label] - 1
    remaining <- remaining - 1
  }
  return(rank)
}

#' @keywords internal
#' Draws `n` different arrangements by shuffling, for the case of too many
#' arrangements to number them
.shuffle_arrangements <- function(observed, n) {
  seen <- new.env(hash = TRUE, parent = emptyenv())
  seen[[paste(observed, collapse = "-")]] <- TRUE
  drawn <- matrix(0L, n, length(observed))
  i <- 1
  while (i <= n) {
    arrangement <- observed[sample.int(length(observed))]
    key <- paste(arrangement, collapse = "-")
    if (is.null(seen[[key]])) {
      seen[[key]] <- TRUE
      drawn[i, ] <- arrangement
      i <- i + 1
    }
  }
  return(drawn)
}
