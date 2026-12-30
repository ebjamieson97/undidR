test_that("undid_stage_three() works with one treated and one control silo",
  {
    dir <- system.file("extdata/common", package = "undidR")
    # Expect the warnings and correct result
    expect_warning(
      expect_warning(
        expect_warning(
          {
            result <- undid_stage_three(dir, agg = "none", weights = "diff",
                                        only = c("71", "73"))
            expect_equal(round(result$agg$se, 3), 0.037)
          },
          "'nperm' is less than 399."
        ),
        "nperm.*only 1"
      ),
      "At least 2 treated silos and 2 control silos"
    )
  }
)

test_that("undid_stage_three() edge case SE computation staggered",
  { expect_warning(expect_warning({
    dir <- system.file("extdata/staggered", package = "undidR")
    result <- undid_stage_three(dir, agg = "rgt", nperm = 1, verbose =  NULL,
                                only = c("57", "73"))
    expect_equal(any(is.na(result$sub$se)), FALSE)
  }, "'nperm' is less than 399."
  ), "At least 2 treated silos and 2 control silos")
  }
)

test_that("undid_stage_three() works for common adoption and nperm warnings",
  {
    dir <- system.file("extdata/common", package = "undidR")
    # Expect both warnings and correct result
    expect_warning(
      expect_warning(
        {
          result <- undid_stage_three(dir, agg = "none", weights = "diff")
          expect_equal(round(result$agg$att, 6), round(0.02179189, 6))
        },
        "'nperm' is less than 399."
      ),
      "nperm.*only 5"
    )
  }
)

test_that("undid_stage_three() works for staggered adoption, agg = simple",
  { expect_warning({
    dir <- system.file("extdata/staggered", package = "undidR")
    result <- undid_stage_three(dir, agg = "simple", nperm = 10, verbose =  NULL)
    expect_equal(round(result$agg$att[1], 6), round(0.07585688, 6))
  }, "'nperm' is less than 399."
  )
  }
)

test_that("undid_stage_three() works for staggered adoption, agg = cohort",
  { expect_warning({
    dir <- system.file("extdata/staggered", package = "undidR")
    result <- undid_stage_three(dir, agg = "cohort", nperm = 10, verbose = NULL)
    expect_equal(round(result$agg$att[1], 6), round(0.07585688, 6))
  }, "'nperm' is less than 399."
  )
  }
)

test_that("undid_stage_three() works for staggered adoption, agg = region",
  { expect_warning({
    dir <- system.file("extdata/staggered", package = "undidR")
    result <- undid_stage_three(dir, agg = "region", nperm = 10, verbose = NULL)
    expect_equal(round(result$agg$att[1], 6), round(0.07585688, 6))
  }, "'nperm' is less than 399."
  )
  }
)

test_that("undid_stage_three() works for staggered adoption, agg = rgt",
  { expect_warning({
    dir <- system.file("extdata/staggered", package = "undidR")
    result <- undid_stage_three(dir, agg = "rgt", nperm = 10, verbose = NULL)
    expect_equal(round(result$agg$att[1], 6), round(0.07585688, 6))
  }, "'nperm' is less than 399."
  )
  }
)

test_that("undid_stage_three() works for staggered adoption, agg = time",
  { expect_warning({
    dir <- system.file("extdata/staggered", package = "undidR")
    result <- undid_stage_three(dir, agg = "time", nperm = 10, verbose = NULL)
    expect_equal(round(result$agg$att[1], 6), round(0.07585688, 6))
  }, "'nperm' is less than 399."
  )
  }
)

test_that("covariates argument works",
  { expect_warning({
    dir <- system.file("extdata/staggered", package = "undidR")
    result <- undid_stage_three(dir, agg = "region", nperm = 10,
                                covariates = TRUE, verbose = NULL)
    expect_equal(round(result$agg$att[1], 6), round(0.07249575, 6))
  }, "'nperm' is less than 399."
  )
  }
)

test_that("works with some missing data", {
  dir <- system.file("extdata/errors/missingdata", package = "undidR")
  data_list <- list()
  # Each agg method will produce warnings about missing data and RI
  for (i in seq_along(c("cohort", "simple", "rgt", "region", "time"))) {
    agg <- c("cohort", "simple", "rgt", "region", "time")[i]
    expect_warning(
      expect_warning(
        {
          result <- undid_stage_three(dir, agg = agg, nperm = 10,
                                      weights = "none",
                                      covariates = TRUE, verbose = NULL)
          data_list[[i]] <- result
        },
        "No difference is available for"
      ),
      "Randomization inference is not possible"
    )
    # Check that each result is valid
    expect_s3_class(data_list[[i]], "UnDiDObj")
  }
  # Test specific value from last result (agg = "none")
  expect_equal(round(data_list[[5]]$agg$att[1], 6), round(0.05108831, 6))
  # Verify all 5 methods produced results
  expect_equal(length(data_list), 5)
})

test_that("undid_stage_three() works with atypical options",
  { expect_warning({
    dir <- system.file("extdata/staggered", package = "undidR")
    result <- undid_stage_three(dir, agg = "simple", nperm = 10, verbose = NULL,
                                weights = "none", notyet = TRUE, omit = "71")
    expect_equal(round(result$agg$att[1], 6), round(0.04880939, 6))
  }, "'nperm' is less than 399."
  )
  }
)

test_that("S3 methods work for all aggregation methods", {
  # Test with (missing) staggered adoption data
  dir_staggered <- system.file("extdata/errors/missingdata", package = "undidR")

  agg_methods <- c("cohort", "simple", "rgt", "region", "time")

  for (agg in agg_methods) {
    # Expect warnings about missing data and RI
    # For agg = "none", there's an additional warning about weights
    expect_warning(
      expect_warning(
        {
          obj <- undid_stage_three(dir_staggered, agg = agg, nperm = 10,
                                   covariates = TRUE, verbose = NULL)
        },
        "No difference is available for"
      ),
      "Randomization inference is not possible"
    )

    # Test print method
    expect_output(print(obj, level = "agg"), "Aggregate ATT")
    expect_output(print(obj, level = "agg"), agg)

    expect_output(print(obj, level = "sub"), "Sub-Aggregate ATTs")

    # Test summary method
    expect_output(summary(obj, level = "agg"), "Aggregate Results")
    expect_output(summary(obj, level = "agg"), "ATT")
    expect_output(summary(obj, level = "all"), "Weighting")

    expect_output(summary(obj, level = "sub"), "Subaggregate Results")
    expect_output(summary(obj, level = "all"), "Weight")

    # Test coef method
    coef_agg <- coef(obj, level = "agg")
    expect_true(is.numeric(coef_agg))
    expect_length(coef_agg, 1)

    coef_sub <- coef(obj, level = "sub")
    expect_s3_class(coef_sub, "data.frame")
    expect_true("Group" %in% names(coef_sub))
    expect_true("ATT" %in% names(coef_sub))
    expect_true(nrow(coef_sub) > 0)

  }
})

test_that("S3 methods work for common adoption", {
  dir_common <- system.file("extdata/common", package = "undidR")

  expect_warning(
    expect_warning(
      {
        obj_none <- undid_stage_three(dir_common, agg = "region", nperm = 10)
      },
      "'nperm' is less than 399."
    ),
    "nperm.*only 5"
  )

  expect_output(print(obj_none, level = "agg"), "Aggregate ATT")
  expect_output(print(obj_none, level = "sub"), "No sub-aggregate estimates")
  expect_output(summary(obj_none, level = "agg"), "Aggregate Results")

  coef_agg <- coef(obj_none, level = "agg")
  expect_true(is.numeric(coef_agg))

  expect_output(coef(obj_none, level = "sub"), "No sub-aggregate estimates")
})

test_that("plot method works for parallel trends", {
  dir <- system.file("extdata/errors/missingdata", package = "undidR")

  expect_warning(
    expect_warning(
      {
        result <- undid_stage_three(dir, agg = "cohort", nperm = 10,
                                    covariates = TRUE, verbose = NULL)
      },
      "No difference is available for"
    ),
    "Randomization inference is not possible"
  )

  # Test that plot runs without error
  expect_silent(plot(result, event = FALSE))

  # Test that it returns the object invisibly (or nothing)
  expect_invisible(plot(result, event = FALSE))
})

test_that("plot method works for event study", {
  dir <- system.file("extdata/errors/missingdata", package = "undidR")

  expect_warning(
    expect_warning(
      {
        result <- undid_stage_three(dir, agg = "cohort", nperm = 10,
                                    covariates = TRUE, verbose = NULL)
      },
      "No difference is available for"
    ),
    "Randomization inference is not possible"
  )

  # Test that event study plot runs (may produce NaNs for single obs)
  expect_silent(
    plot(result, event = TRUE)
  )

  # Test with event window
  expect_silent(
    plot(result, event = TRUE, event_window = c(-2, 5))
  )

  # Test with custom CI
  expect_silent(
    plot(result, event = TRUE, ci = 0.90)
  )
})

test_that("plot method validates inputs correctly", {
  dir <- system.file("extdata/errors/missingdata", package = "undidR")

  expect_warning(
    expect_warning(
      {
        result <- undid_stage_three(dir, agg = "cohort", nperm = 10,
                                    covariates = TRUE, verbose = NULL)
      },
      "No difference is available for"
    ),
    "Randomization inference is not possible"
  )

  # Test invalid CI
  expect_error(plot(result, ci = 1.5), "`ci` must be at least 0 and less than 1")
  expect_silent(plot(result, event = TRUE, ci = 0))
  expect_error(plot(result, ci = -0.5), "`ci` must be at least 0 and less than 1")

  # Test invalid event_window
  expect_error(plot(result, event = TRUE, event_window = c(1, 2, 3)),
               "`event_window` must be a numeric vector of length 2")

  # Test event_window with no observations
  expect_error(plot(result, event = TRUE, event_window = c(100, 200)),
               "No obs. after applying 'event_window'")
})

test_that("plot method works with common adoption data", {
  dir <- system.file("extdata/common", package = "undidR")

  expect_warning(
    expect_warning(
      {
        result <- undid_stage_three(dir, nperm = 10)
      },
      "'nperm' is less than 399."
    ),
    "nperm.*only 5"
  )

  # Parallel trends should work
  expect_silent(plot(result, event = FALSE))

  # Event study should work
  expect_silent(plot(result, event = TRUE))
})
test_that("the weights default to the choice made in stage one", {
  for (weights in c("both", "none", "att")) {
    # staggered, and common adoption, which only uses the trends data
    for (times in list(staggered_times,
                       replace(staggered_times, 1:4, "2002"))) {
      dir <- run_stages(simulate_staggered(), times, "2000", "2006",
                        weights = weights)
      default <- undid_stage_three(dir, nperm = 399, verbose = NULL)
      chosen <- undid_stage_three(dir, weights = weights, nperm = 399,
                                  verbose = NULL)
      expect_equal(default$specs$weighting, weights)
      expect_equal(default$agg$att, chosen$agg$att)
    }
  }
  # Trends data from earlier versions do not have the column
  dir <- run_stages(simulate_staggered(), staggered_times, "2000", "2006",
                    weights = "none")
  for (file in list.files(dir, "^trends_data_", full.names = TRUE)) {
    trends <- read.csv(file, colClasses = "character", na.strings = character())
    trends$weights <- NULL
    write.csv(trends, file, row.names = FALSE, quote = FALSE)
  }
  expect_equal(undid_stage_three(dir, verbose = NULL)$specs$weighting, "none")
})
