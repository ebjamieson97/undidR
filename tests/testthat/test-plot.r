# The numbers behind the plots, and that all plots can be drawn

staggered_plots <- function(...) {
  suppressWarnings(undid_stage_three(
    system.file("extdata/staggered", package = "undidR"), nperm = 1,
    verbose = NULL, ...
  ))
}

test_that("the gap in the plot of changes is the ATT", {
  for (notyet in c(FALSE, TRUE)) {
    for (weights in c("both", "none")) {
      result <- staggered_plots(implementation = "region", covariates = TRUE,
                                notyet = notyet, weights = weights)
      for (silo in unique(result$att_rt$silo_name)) {
        shown <- .changes_since_treatment(result$trends, silo, notyet,
                                          weights == "both")
        gap <- shown$treated - shown$average
        att <- result$att_rt$att[result$att_rt$silo_name == silo]
        expect_equal(gap[shown$g:12], att)
        expect_equal(unname(gap[shown$g - 1]), 0)
      }
    }
  }
})

test_that("event study estimates", {
  treated <- data.frame(time_since_treatment = c(0, 0, 0, 1, 1),
                        y = c(1, 2, 6, 3, 5), n = c(1, 1, 2, 3, 1))
  result <- .event_study(treated, TRUE, "hc1", 0.9, 3)
  expect_equal(result$y, c(15 / 4, 3.5))
  fit <- lm(y ~ 1, treated[1:3, ], weights = n)
  se <- sqrt(sum((c(1, 1, 2) * residuals(fit))^2) / 16 * 3 / 2)
  expect_equal(result$se[1], se)
  expect_equal(result$ci_upper[1], 15 / 4 + qt(0.95, 2) * se)
  # No interval with fewer than `groupmin` silos
  expect_true(is.na(result$ci_lower[2]))
  expect_false(is.na(.event_study(treated, TRUE, "hc1", 0.9, 2)$ci_lower[2]))
})

test_that("all plots can be drawn", {
  result <- staggered_plots(covariates = TRUE, notyet = TRUE)
  pdf(NULL)
  on.exit(dev.off())
  expect_silent({
    plot(result, main = "A title", xlab = "Year", legend = NULL)
    plot(result, treated_silos = c("71", "58"), ylim = c(0, 1))
    plot(result, plot_type = "conditional2", main = "A title")
    plot(result, plot_type = "conditional2", treated_silos = "71",
         controls = "separate", weights = FALSE)
    plot(result, plot_type = "event", treated_silos = c("71", "58", "64"),
         weights = FALSE, groupmin = 2)
  })
  # The layout of the plots is restored
  expect_equal(par("mfrow"), c(1, 1))

  expect_error(plot(result, plot_type = "trends"), "'plot_type' must be")
  expect_error(plot(result, treated_silos = "73"), "not treated silos")
  common <- suppressWarnings(undid_stage_three(
    system.file("extdata/common", package = "undidR")
  ))
  expect_error(plot(common, plot_type = "conditional2"),
               "only available for staggered")
})
