# What the silos compute from their data

test_that("covariates that are collinear or constant within periods are left
          out", {
  silo <- simulate_staggered()$a
  silo$trend <- match(silo$time, unique(silo$time)) * 1000
  silo$x3 <- 2 * silo$x1 + 5
  data <- transform(silo, .time = time, .outcome = y)
  starts <- as.character(2000:2006)
  effects <- function(covariates) {
    .time_effects(.demean_by_period(data, covariates, starts))
  }
  fit <- lm(y ~ 0 + time + x1, silo)
  result <- effects(c("trend", "x1", "x3"))
  expect_equal(result$lambda, unname(coef(fit)[1:7]))
  expect_equal(result$collinear, 3)
  # The first of them is kept
  expect_equal(effects(c("x3", "x1"))$collinear, 2)
  result <- effects("trend")
  expect_equal(result$lambda, as.vector(tapply(silo$y, silo$time, mean)))
  expect_length(result$collinear, 0)
})

test_that("the difference between two periods and its variance match lm()", {
  silo <- simulate_staggered()$b
  silo$x2v <- as.numeric(silo$x2 == "v")
  data <- transform(silo, .time = time, .outcome = y)
  data <- .demean_by_period(data, c("x1", "x2v"), as.character(2000:2006))
  result <- .two_period_difference(data, 2, 5)
  fit <- lm(y ~ time + x1 + x2v, silo[silo$time %in% c("2001", "2004"), ])
  x <- model.matrix(fit)
  bread <- solve(crossprod(x))
  omega <- residuals(fit)^2 * nrow(x) / (nrow(x) - ncol(x))
  expect_equal(result$diff, coef(fit)[["time2004"]])
  expect_equal(result$var,
               (bread %*% crossprod(x, omega * x) %*% bread)[2, 2])
})

test_that("stage two warns about collinear covariates and infinite values", {
  silos <- simulate_staggered()
  dir <- run_stages(silos, staggered_times, "2000", "2006",
                    covariates = c("x1", "x3"), implementation = "region",
                    stage_two = list(consider_covariates = FALSE))
  silo <- transform(silos$a, x3 = 3 * x1 - 1)
  run <- function(silo) {
    suppressMessages(undid_stage_two(file.path(dir, "empty_diff_df.csv"), "a",
                                     silo, "time", "y", "yyyy",
                                     filepath = dir))$trends_data
  }
  expect_warning(trends <- run(silo), "Collinear covariates were dropped.*x3")
  silo$x3 <- silo$x1^2
  silo$y[2] <- Inf
  expect_warning(expect_warning(with_inf <- run(silo), "nfinite"),
                 "missing values")
  silo <- silo[-2, ]
  expect_equal(with_inf$lambda_covariates, run(silo)$lambda_covariates)
})

test_that("observations are matched to periods", {
  as_dates <- function(...) as.Date(c(...))
  # A treatment time inside a period: the observations from then on belong to
  # the next period
  treatment <- as_dates("2002-07-01")
  periods <- .analysis_periods(as.Date("2000-01-01"), as.Date("2004-12-31"),
                               "1 year", treatment)
  expect_equal(format(periods$starts, "%Y"), as.character(2000:2004))
  expect_equal(.match_treatment_times(treatment, periods$starts),
               as.Date("2003-01-01"))
  dates <- as_dates("2000-01-01", "2001-12-31", "2002-06-30", "2002-07-01",
                    "2003-05-05", "2004-12-31")
  expect_equal(.match_dates(dates, periods, treatment),
               as_dates("2000-01-01", "2001-01-01", "2002-01-01",
                        "2003-01-01", "2003-01-01", "2004-01-01"))

  # Dates before the start and after the end are not used
  expect_equal(.match_dates(as_dates("1999-12-31", "2005-01-01"), periods,
                            treatment), as.Date(c(NA, NA)))
  periods <- .analysis_periods(as.Date("2000-01-01"), as.Date("2004-01-01"),
                               "1 year", treatment)
  expect_equal(.match_dates(as_dates("2004-01-01", "2004-01-02"), periods,
                            treatment), as_dates("2004-01-01", NA))
  expect_warning(.warn_after_end(as_dates("2004-01-01", "2004-06-30"), periods),
                 "1 observation(s) shortly after the end time (2004-01-01)",
                 fixed = TRUE)
  expect_silent(.warn_after_end(as_dates("2004-01-01", "2006-06-30"), periods))

  # A treatment time inside the last period adds a period
  treatment <- as_dates("2004-03-01")
  periods <- .analysis_periods(as.Date("2000-01-01"), as.Date("2004-12-31"),
                               "1 year", treatment)
  expect_equal(format(periods$starts, "%Y"), as.character(2000:2005))

  # Last days of months
  periods <- .analysis_periods(as.Date("2000-01-31"), as.Date("2000-04-30"),
                               "1 month", as_dates("2000-03-31"))
  expect_equal(periods$starts, as_dates("2000-01-31", "2000-02-29",
                                        "2000-03-31", "2000-04-30"))
})
