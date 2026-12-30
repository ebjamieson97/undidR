# The common adoption results are checked against regressions run with lm() on
# simulated silos

# Simulates silos observed in `times`; the first `n_treated` are treated
simulate_silos <- function(n_silos, n_treated, times, seed = 1) {
  set.seed(seed)
  silos <- lapply(seq_len(n_silos), function(s) {
    n <- sample(8:15, length(times), replace = TRUE)
    df <- data.frame(time = rep(times, n), x1 = rnorm(sum(n)),
                     x2 = sample(c("a", "b", "c"), sum(n), replace = TRUE))
    df$y <- s + 0.3 * match(df$time, times) + s / 4 * df$x1 +
      (df$x2 == "b") + rnorm(sum(n))
    df
  })
  names(silos) <- paste0("s", seq_len(n_silos))
  silos
}

# Runs stages one and two for the simulated silos in a new folder
run_silos <- function(silos, n_treated, start, end, treatment_time,
                      date_format = "yyyy", freq = "yearly",
                      weights = "both", ...) {
  dir <- tempfile("common_")
  dir.create(dir)
  suppressMessages({
    create_init_csv(names(silos), start, end,
                    rep(c(treatment_time, "control"),
                        c(n_treated, length(silos) - n_treated)),
                    filepath = dir)
    create_diff_df(file.path(dir, "init.csv"), date_format, freq,
                   covariates = c("x1", "x2"), weights = weights,
                   filepath = dir)
    for (silo in names(silos)) {
      undid_stage_two(file.path(dir, "empty_diff_df.csv"), silo, silos[[silo]],
                      "time", "y", date_format, filepath = dir, ...)
    }
  })
  dir
}

# One row per silo and period with the first stage estimated by lm()
first_stage_lm <- function(silos, n_treated, treatment_time, covariates) {
  cells <- lapply(names(silos), function(silo) {
    df <- silos[[silo]]
    formula <- if (covariates) y ~ 0 + time + x1 + x2 else y ~ 0 + time
    times <- sort(unique(df$time))
    data.frame(silo = silo, time = times,
               lambda = unname(coef(lm(formula, df))[seq_along(times)]),
               n = as.vector(table(df$time)))
  })
  cells <- do.call(rbind, cells)
  cells$d <- as.numeric(cells$silo %in% names(silos)[seq_len(n_treated)] &
                          cells$time >= treatment_time)
  cells
}

test_that("common adoption matches the two-way fixed effects regression", {
  silos <- simulate_silos(6, 2, as.character(2000:2005))
  silos$s4 <- silos$s4[silos$s4$time != "2004", ] # a silo with a missing period
  dir <- suppressWarnings(run_silos(silos, 2, "2000", "2005", "2003"))

  for (covariates in c(FALSE, TRUE)) {
    cells <- first_stage_lm(silos, 2, "2003", covariates)
    for (weights in c("both", "none")) {
      cells$w <- if (weights == "none") 1 else cells$n
      fit <- lm(lambda ~ d + silo + time, cells, weights = w)
      expect_warning(
        expect_warning(
          expect_warning(
            result <- undid_stage_three(dir, covariates = covariates,
                                        weights = weights),
            "left out: s4 (2004)", fixed = TRUE
          ),
          "less than 399"
        ),
        "only 14"
      )
      expect_equal(result$agg$att, unname(coef(fit)["d"]))

      # HC standard errors
      x <- model.matrix(fit) * sqrt(cells$w)
      e <- residuals(fit) * sqrt(cells$w)
      h <- hatvalues(fit)
      bread <- solve(crossprod(x))
      omega <- list(hc0 = e^2, hc1 = e^2 * nrow(x) / (nrow(x) - ncol(x)),
                    hc2 = e^2 / (1 - h), hc3 = e^2 / (1 - h)^2,
                    hc4 = e^2 / (1 - h)^pmin(4, h / mean(h)))
      for (hc in names(omega)) {
        se <- sqrt((bread %*% crossprod(x, omega[[hc]] * x) %*% bread)[2, 2])
        res <- suppressWarnings(undid_stage_three(dir, covariates = covariates,
                                                  weights = weights, hc = hc))
        expect_equal(res$agg$se, se)
        expect_equal(res$agg$pval,
                     2 * pt(-abs(res$agg$att / se), df.residual(fit)))
      }

      # Jackknife over silos
      jack <- vapply(names(silos), function(silo) {
        coef(lm(lambda ~ d + silo + time, cells[cells$silo != silo, ],
                weights = w))["d"]
      }, numeric(1))
      expect_equal(result$agg$jknife_se,
                   sqrt(sum((jack - mean(jack))^2) * 5 / 6))

      # Randomization inference over all 14 other assignments
      placebo <- apply(combn(names(silos), 2)[, -1], 2, function(treated) {
        cells$d <- as.numeric(cells$silo %in% treated & cells$time >= "2003")
        coef(lm(lambda ~ d + silo + time, cells, weights = w))["d"]
      })
      expect_equal(result$specs$nperm, 14)
      exceeds <- abs(placebo) >= abs(result$agg$att) * (1 - 1e-8)
      h <- 1.575 * sd(placebo) * 14^(-4 / 9)
      expect_equal(result$agg$ri_pval,
                   mean(pnorm((abs(placebo) - abs(result$agg$att)) / h)))
      result <- suppressWarnings(undid_stage_three(dir, covariates = covariates,
                                                   weights = weights,
                                                   ri_kernel_cutoff = NULL))
      expect_equal(result$agg$ri_pval, (1 + sum(exceeds)) / 15)
    }
  }
})

test_that("without covariates common adoption equals pooled estimation", {
  silos <- simulate_silos(5, 2, as.character(2000:2004))
  dir <- run_silos(silos, 2, "2000", "2004", "2002")
  pooled <- do.call(rbind, Map(cbind, silos, silo = names(silos)))
  pooled$d <- as.numeric(pooled$silo %in% c("s1", "s2") & pooled$time >= "2002")
  result <- suppressWarnings(undid_stage_three(dir))
  expect_equal(result$agg$att,
               unname(coef(lm(y ~ d + silo + time, pooled))["d"]))
})

test_that("two silos and two periods use the variances of the differences", {
  silos <- simulate_silos(2, 1, c("2000", "2001"))
  dir <- run_silos(silos, 1, "2000", "2001", "2001")
  expect_equal(sort(list.files(dir, "data|filled")),
               c("trends_data_s1.csv", "trends_data_s2.csv"))
  result <- suppressWarnings(undid_stage_three(dir))
  diffs <- vapply(silos, function(df) {
    mean(df$y[df$time == "2001"]) - mean(df$y[df$time == "2000"])
  }, numeric(1))
  expect_equal(result$agg$att, unname(diffs[1] - diffs[2]))
  for (covariates in c(FALSE, TRUE)) {
    result <- suppressWarnings(undid_stage_three(dir, covariates = covariates))
    variances <- vapply(silos, function(df) {
      formula <- if (covariates) y ~ time + x1 + x2 else y ~ time
      fit <- lm(formula, df)
      x <- model.matrix(fit)
      bread <- solve(crossprod(x))
      omega <- residuals(fit)^2 * nrow(x) / (nrow(x) - ncol(x))
      (bread %*% crossprod(x, omega * x) %*% bread)[2, 2]
    }, numeric(1))
    expect_equal(result$agg$se, sqrt(sum(variances)))
  }
  # The jackknife needs two treated and two control silos
  expect_true(is.na(result$agg$jknife_se))
})

test_that("periods are counted from a treatment time between two periods", {
  # Quarterly dates, yearly periods, treatment in July 2002
  dates <- as.character(seq(as.Date("2000-01-01"), as.Date("2004-10-01"),
                            by = "quarter"))
  silos <- simulate_silos(4, 2, dates)
  dir <- run_silos(silos, 2, "2000-01-01", "2004-12-31", "2002-07-01",
                   date_format = "yyyy-mm-dd")
  result <- suppressWarnings(undid_stage_three(dir))
  starts <- c("2000-01-01", "2000-07-01", "2001-07-01", "2002-07-01",
              "2003-07-01", "2004-07-01")
  expect_equal(sort(unique(result$trends$time_label)), starts)

  pooled <- do.call(rbind, Map(cbind, silos, silo = names(silos)))
  pooled$period <- factor(findInterval(as.Date(pooled$time), as.Date(starts)))
  pooled$d <- as.numeric(pooled$silo %in% c("s1", "s2") &
                           pooled$time >= "2002-07-01")
  expect_equal(result$agg$att,
               unname(coef(lm(y ~ d + silo + period, pooled))["d"]))
})

test_that("stage three only needs the trends data for common adoption", {
  silos <- simulate_silos(4, 2, as.character(2000:2003))
  dir <- run_silos(silos, 2, "2000", "2003", "2002", weights = "none",
                   anonymize_weights = TRUE, anonymize_size = 3)
  result <- suppressWarnings(undid_stage_three(dir, weights = NULL))
  expect_equal(result$specs$weighting, "none")
  expect_equal(result$specs[c("start_date", "end_date")],
               list(start_date = "2000", end_date = "2003"))
  expect_null(result$diff)
  expect_output(
    suppressMessages(suppressWarnings(undid_stage_three(
      dir, check_anon_size = TRUE
    ))),
    "s4 +3"
  )

  # Filled diff files that earlier versions wrote are ignored
  diff_df <- read.csv(file.path(dir, "empty_diff_df.csv"))
  write.csv(diff_df[1, ], file.path(dir, "filled_diff_df_s1.csv"),
            row.names = FALSE, quote = FALSE)
  expect_equal(suppressWarnings(undid_stage_three(dir, weights = NULL))$agg$att,
               result$agg$att)

  # Covariates that some silo did not consider
  path <- file.path(dir, "trends_data_s3.csv")
  trends <- read.csv(path)
  trends$lambda_covariates <- NULL
  write.csv(trends, path, row.names = FALSE, quote = FALSE)
  expect_error(undid_stage_three(dir, covariates = TRUE),
               "`lambda_covariates` found in the trends data of: s3")
  expect_error(undid_stage_three(dir, only = c("s1", "s2")),
               "Found 0 untreated silos and 2 treated silos")
})

test_that("trends data alone are not enough for staggered adoption", {
  dir <- tempfile("staggered_")
  dir.create(dir)
  expect_error(undid_stage_three(dir), "No filled diff df CSV files found")
  files <- list.files(system.file("extdata/staggered", package = "undidR"),
                      "^trends_data", full.names = TRUE)
  file.copy(files, dir)
  expect_error(undid_stage_three(dir), "No filled diff df CSV files found")
})

test_that("the jackknife p-value has one degree of freedom less than silos", {
  silos <- simulate_silos(5, 3, as.character(2000:2003))
  dir <- run_silos(silos, 3, "2000", "2003", "2002")
  cells <- first_stage_lm(silos, 3, "2002", FALSE)
  result <- suppressWarnings(undid_stage_three(dir))
  jack <- vapply(names(silos), function(silo) {
    coef(lm(lambda ~ d + silo + time, cells[cells$silo != silo, ],
            weights = n))["d"]
  }, numeric(1))
  expect_equal(result$agg$jknife_se,
               sqrt(sum((jack - mean(jack))^2) * 4 / 5))
  expect_equal(result$agg$jknife_pval,
               2 * pt(-abs(result$agg$att / result$agg$jknife_se), 4))
})

test_that("covariates that are constant within periods or collinear are left
          out of the time effects", {
  silo <- simulate_silos(1, 1, as.character(2000:2003))[[1]]
  names(silo)[names(silo) == "y"] <- "outcome"
  silo$trend <- match(silo$time, unique(silo$time)) * 1000
  silo$x3 <- 2 * silo$x1 + 5
  periods <- as.character(2000:2003)
  fit <- lm(outcome ~ 0 + time + x1, silo)
  expect_equal(.time_effects(silo, c("trend", "x1", "x3"), periods),
               unname(coef(fit)[1:4]))
  expect_equal(.time_effects(silo, "trend", periods),
               as.vector(tapply(silo$outcome, silo$time, mean)))
})
