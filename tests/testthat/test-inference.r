# Jackknife and randomization inference

staggered_dir <- system.file("extdata/staggered", package = "undidR")

test_that("the staggered jackknife equals leaving out one silo at a time", {
  silos <- c("23", "32", "46", "54", "57", "58", "59", "64", "71", "73", "85",
             "86")
  specs <- list(list("g", "both", FALSE), list("gt", "none", TRUE),
                list("silo", "att", TRUE), list("sgt", "diff", FALSE),
                list("time", "both", TRUE), list("time", "none", FALSE))
  run <- function(spec, ...) {
    suppressWarnings(undid_stage_three(staggered_dir, agg = spec[[1]],
                                       weights = spec[[2]], notyet = spec[[3]],
                                       nperm = 1, ...))
  }
  for (spec in specs) {
    result <- run(spec)
    without <- lapply(silos, function(silo) run(spec, omit = silo))
    jack <- vapply(without, function(x) x$agg$att, numeric(1))
    n <- length(jack)
    se <- sqrt(sum((jack - mean(jack))^2) * (n - 1) / n)
    expect_equal(result$agg$jknife_se, se)
    expect_equal(result$agg$jknife_pval,
                 2 * pt(-abs(result$agg$att / se), n - 1))

    # Subaggregate ATTs, defined without any one silo
    for (i in seq_len(nrow(result$sub))) {
      jack <- unlist(lapply(without, function(x) {
        x$sub$att[x$sub$group == result$sub$group[i]]
      }))
      se <- if (length(jack) == n && !spec[[1]] %in% c("silo", "sgt")) {
        sqrt(sum((jack - mean(jack))^2) * (n - 1) / n)
      } else {
        NA_real_
      }
      expect_equal(result$sub$jknife_se[i], se)
    }
  }
})

test_that("staggered randomization inference matches a computation by hand", {
  only <- c("85", "59", "58", "46", "73", "32") # 85 and 59 share a time
  result <- function(agg, notyet, ...) {
    suppressWarnings(undid_stage_three(staggered_dir, agg = agg, only = only,
                                       weights = "none", notyet = notyet, ...))
  }
  diff_df <- result("g", FALSE)$diff
  treated <- unique(diff_df[diff_df$treat == 1, c("silo_name", "gvar")])
  silos <- unique(diff_df$silo_name)
  times <- c(treated$gvar, rep(Inf, length(silos) - nrow(treated)))
  names(times) <- c(treated$silo_name, setdiff(silos, treated$silo_name))

  # All assignments of the treatment times, by going through all orders
  orders <- expand.grid(rep(list(seq_along(silos)), length(silos)))
  orders <- orders[apply(orders, 1, function(o) !anyDuplicated(o)), ]
  assignments <- unique(t(apply(orders, 1, function(o) times[o])))
  colnames(assignments) <- names(times)
  is_actual <- apply(assignments, 1, function(a) all(a == times))
  expect_equal(sum(is_actual), 1)
  assignments <- assignments[!is_actual, ]

  for (notyet in c(FALSE, TRUE)) {
    for (agg in c("g", "gt")) {
      group <- if (agg == "g") diff_df$gvar else diff_df$gt
      groups <- unique(group[diff_df$treat == 1])
      placebo <- apply(assignments, 1, function(a) {
        time <- a[diff_df$silo_name]
        control <- if (notyet) time > diff_df$t else time == Inf
        vapply(groups, function(g) {
          mean(diff_df$y[group == g & time == diff_df$gvar]) -
            mean(diff_df$y[group == g & control])
        }, numeric(1))
      })
      p <- function(att_ri, att) {
        (1 + sum(abs(att_ri) >= abs(att) * (1 - 1e-8))) / (1 + length(att_ri))
      }
      res <- result(agg, notyet, nperm = 1e5, ri_kernel_cutoff = 0)
      expect_equal(res$specs$nperm, nrow(assignments))
      expect_equal(res$agg$ri_pval, p(colMeans(placebo), res$agg$att))
      expect_equal(res$sub$ri_pval,
                   vapply(seq_along(groups), function(i) {
                     p(placebo[i, ], res$sub$att[i])
                   }, numeric(1)))
    }
  }
})

test_that("one silo stands in for a treated silo in all of its periods", {
  # Two silos treated at time 1 and one at time 2, three never treated. The
  # difference of a silo is its number, plus 10 times the period.
  diff_df <- expand.grid(silo_name = paste0("s", 1:6), t = 1:3, gvar = 1:2,
                         stringsAsFactors = FALSE)
  diff_df <- diff_df[diff_df$t >= diff_df$gvar, ]
  treatment <- c(s1 = 1, s2 = 1, s3 = 2, s4 = Inf, s5 = Inf, s6 = Inf)
  own <- treatment[diff_df$silo_name]
  diff_df$treat <- ifelse(own == Inf, 0, ifelse(own == diff_df$gvar, 1, -1))
  number <- as.numeric(substr(diff_df$silo_name, 2, 2))
  diff_df$y <- number * 10^diff_df$t
  diff_df$gt <- paste(diff_df$gvar, diff_df$t, sep = ";")
  diff_df$sgt <- paste0(diff_df$silo_name, ": ", diff_df$gt)
  iterable <- unique(diff_df$sgt[diff_df$treat == 1])
  data <- .staggered_inference_data(diff_df, "sgt", "none", iterable)

  set.seed(1)
  labels <- suppressWarnings(.ri_assignments(data$label, 59))
  picks <- .stand_in_silos(labels, data)
  sub <- .staggered_placebos(labels, picks, data, "none", FALSE)$sub
  # The stand-in's number follows from the estimate of any period
  controls <- apply(labels, 1, function(l) mean((1:6)[l == Inf]))
  period <- as.numeric(sub(".*;", "", iterable))
  stand_in <- sweep(sub, 2, 10^period, "/") + controls
  silo <- sub(":.*", "", iterable)
  for (s in unique(silo)) {
    picks <- round(stand_in[, silo == s, drop = FALSE], 8)
    expect_true(all(picks == picks[, 1]))
    expect_true(all(labels[cbind(seq_len(nrow(labels)), picks[, 1])] ==
                      treatment[[s]]))
  }
})

test_that("assignments are distinct and exclude the actual one", {
  set.seed(1)
  # All of them, a sample, and too many to number
  cases <- list(list(c(1, 1, 2, Inf, Inf), 29), list(rep(1:3, 4), 500),
                list(rep(c(1:9, Inf), 6), 500))
  for (case in cases) {
    labels <- case[[1]]
    drawn <- suppressWarnings(.ri_assignments(labels, case[[2]]))
    keys <- apply(drawn, 1, paste, collapse = "-")
    expect_equal(dim(drawn), c(case[[2]], length(labels)))
    expect_false(anyDuplicated(keys) > 0)
    expect_false(paste(labels, collapse = "-") %in% keys)
    expect_true(all(apply(drawn, 1, sort) == sort(labels)))
  }
  expect_true(is.infinite(.n_arrangements(rep(6, 10))))
  expect_warning(expect_warning(.ri_assignments(c(1, Inf, Inf), 10),
                                "only 2"), "less than 399")
})

test_that("randomization inference p-values", {
  placebo <- c(-3, 1, 2, -2, 0.5)
  # Ties count, also up to rounding error
  expect_equal(.ri_pvalue(placebo, 2, 0), 4 / 6)
  expect_equal(.ri_pvalue(placebo, 2 + 1e-14, 0), 4 / 6)
  expect_equal(.ri_pvalue(rep(1e-17, 5), 1e-16, 0), 1 / 6)
  # Kernel-smoothed with fewer than `ri_kernel_cutoff` assignments
  h <- 1.575 * sd(placebo) * 5^(-4 / 9)
  expect_equal(.ri_pvalue(placebo, -2, 6),
               1 - mean(pnorm((2 - abs(placebo)) / h)))
  expect_equal(.ri_pvalue(placebo, 2, 5), 4 / 6)
  # Nothing to smooth
  expect_equal(.ri_pvalue(1, 2, 99), 1 / 2)
  expect_equal(.ri_pvalue(c(3, 3, 3), 2, 99), 1)
  expect_true(is.na(.ri_pvalue(NaN, 2, 99)))
  expect_true(is.na(.ri_pvalue(placebo, NaN, 99)))

  expect_equal(.parse_ri_kernel_cutoff(NULL), 0)
  expect_equal(.parse_ri_kernel_cutoff(FALSE), 0)
  expect_equal(.parse_ri_kernel_cutoff(50), 50)
  expect_error(.parse_ri_kernel_cutoff(TRUE), "'ri_kernel_cutoff' must be")
  expect_error(.parse_ri_kernel_cutoff(-1), "'ri_kernel_cutoff' must be")
})

test_that("progress messages of the randomization inference", {
  run <- function(...) {
    messages <- character()
    withCallingHandlers(
      result <- undid_stage_three(staggered_dir, ...),
      message = function(m) {
        messages <<- c(messages, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    )
    list(messages = messages, result = result)
  }
  expect_equal(run()$messages, "Completed 500 of 999 permutations\n")
  expect_equal(run(nperm = 700, verbose = 300)$messages,
               sprintf("Completed %d of 700 permutations\n", c(300, 600)))
  expect_length(run(verbose = NULL)$messages, 0)
  # The messages do not change the results
  p <- lapply(list(NULL, 70), function(verbose) {
    set.seed(1)
    run(verbose = verbose, agg = "sgt")$result$agg$ri_pval
  })
  expect_equal(p[[1]], p[[2]])
  expect_error(undid_stage_three(staggered_dir, verbose = 0), "'verbose' must")
})
