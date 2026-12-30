# Staggered adoption: comparison with didintR, and with computations by hand

quiet_stage_three <- function(...) {
  suppressWarnings(undid_stage_three(..., verbose = NULL))
}

test_that("implementation = \"region\" gives the results of didintR", {
  # See data/make_didintR_reference.R
  reference <- readRDS(test_path("data", "didintR_reference.rds"))
  silos <- split(reference$data[c("time", "x1", "x2", "x3", "y")],
                 reference$data$silo)
  dirs <- lapply(reference$treated, function(g) {
    times <- ifelse(names(silos) %in% names(g), g[names(silos)], "control")
    suppressWarnings(run_stages(
      silos, times, "2000-01-01", "2005-12-31", "yyyy-mm-dd",
      covariates = c("x1", "x2", "x3"), implementation = "region"
    ))
  })
  for (i in seq_len(nrow(reference$calls))) {
    call <- reference$calls[i, ]
    expected <- reference$results[[i]]
    result <- quiet_stage_three(
      dirs[[call$adoption]], agg = call$agg, weights = call$weights,
      covariates = call$covariates, notyet = call$notyet, hc = call$hc,
      combine_policies = call$combine_policies,
      policy_weighting = call$policy_weighting,
      treated_policies = if (startsWith(call$agg, "policy")) reference$policies
    )
    label <- paste(call, collapse = " ")
    expect_equal(result$specs$adoption, call$adoption, label = label)
    columns <- c("att", "se", "pval", "ri_pval", "jknife_se", "jknife_pval")
    if (call$agg %in% c("region", "rgt")) {
      # A random silo stands in for each treated silo in every permutation
      columns <- setdiff(columns, "ri_pval")
    }
    for (column in columns) {
      expect_equal(result$agg[[column]], unname(expected$agg[, column]),
                   tolerance = 1e-9, label = paste(label, column))
      # For agg = "policy", the ATTs of the policies are in `agg`
      if (!is.null(expected$sub) && call$agg != "policy") {
        expect_equal(result$sub[[column]], unname(expected$sub[, column]),
                     tolerance = 1e-9, label = paste(label, "sub", column))
      }
    }
    if (call$adoption == "staggered") {
      expect_equal(result$att_rt$att, expected$att_rt, tolerance = 1e-9)
    }
  }
})

test_that("implementation = \"blended\" matches a computation with lm()", {
  silos <- simulate_staggered()
  dir <- run_stages(silos, staggered_times, "2000", "2006",
                    covariates = c("x1", "x2"))
  g <- suppressWarnings(as.numeric(staggered_times))
  names(g) <- names(staggered_times)
  treated <- names(g)[!is.na(g)]

  # The change of a silo between two years, from the data of these years
  change <- function(silo, year, before) {
    df <- silos[[silo]]
    df <- df[df$time %in% c(year, before), ]
    fit <- lm(y ~ I(time == year) + x1 + x2, df)
    c(coef(fit)[[2]], nrow(df))
  }
  for (notyet in c(FALSE, TRUE)) {
    att_rt <- do.call(rbind, lapply(treated, function(r) {
      do.call(rbind, lapply(g[[r]]:2006, function(t) {
        controls <- names(g)[is.na(g) | (notyet & !is.na(g) & g > t)]
        delta <- vapply(controls, change, numeric(2), t, g[[r]] - 1)
        data.frame(
          r = r, g = g[[r]], t = t, event = t - g[[r]],
          att = change(r, t, g[[r]] - 1)[1] -
            weighted.mean(delta[1, ], delta[2, ]),
          n_t = sum(silos[[r]]$time == t)
        )
      }))
    }))
    # Weighted mean, and its HC1 standard error
    mean_se <- function(x, w) {
      w <- w / sum(w)
      m <- sum(w * x)
      c(m, sqrt(sum(w^2 * (x - m)^2) * length(x) / (length(x) - 1)))
    }
    groups <- list(cohort = "g", region = "r", time = "event", calendar = "t")
    for (agg in names(groups)) {
      result <- quiet_stage_three(dir, agg = agg, covariates = TRUE,
                                  notyet = notyet, nperm = 1)
      expect_equal(result$specs$implementation, "blended")
      expect_equal(result$att_rt$att, att_rt$att)
      by_group <- split(att_rt, att_rt[[groups[[agg]]]])
      sub <- vapply(by_group, function(x) mean_se(x$att, x$n_t), numeric(2))
      weight <- vapply(by_group, function(x) sum(x$n_t), numeric(1))
      expect_equal(as.character(result$sub$group), names(by_group))
      expect_equal(result$sub$att, unname(sub[1, ]))
      several <- vapply(by_group, nrow, 1L) > 1
      expect_equal(result$sub$se[several], unname(sub[2, several]))
      expect_equal(result$sub$weights, unname(weight / sum(weight)))
      expect_equal(unlist(result$agg[c("att", "se")], use.names = FALSE),
                   mean_se(sub[1, ], weight))
    }
  }
})

test_that("common changes over time do not end up in the ATTs", {
  # Large common changes, no effect, and no noise. The numbers of observations
  # differ, and with `notyet` so do the control silos of the periods.
  set.seed(1)
  silos <- lapply(seq_along(staggered_times), function(s) {
    time <- rep(2000:2006, sample(1:20, 7, replace = TRUE))
    data.frame(time = as.character(time), y = s + (time - 2000)^2)
  })
  names(silos) <- names(staggered_times)
  dir <- run_stages(silos, staggered_times, "2000", "2006",
                    implementation = "both")
  for (agg in setdiff(names(.agg_options), "policy")) {
    for (notyet in c(FALSE, TRUE)) {
      for (implementation in c("blended", "region")) {
        result <- quiet_stage_three(dir, agg = agg, notyet = notyet, nperm = 1,
                                    implementation = implementation)
        expect_equal(result$agg$att, 0)
        expect_equal(result$sub$att, rep(0, nrow(result$sub)))
      }
    }
  }
})

test_that("both implementations are the same without covariates", {
  dir <- run_stages(simulate_staggered(), staggered_times, "2000", "2006",
                    covariates = "x1", implementation = "both")
  run <- function(implementation, ...) {
    set.seed(1)
    quiet_stage_three(dir, nperm = 50, implementation = implementation, ...)
  }
  expect_equal(run(NULL)$specs$implementation, "blended")
  for (agg in c("cohort", "region", "rgt", "time")) {
    for (weights in c("both", "none")) {
      blended <- run("blended", agg = agg, weights = weights)
      region <- run("region", agg = agg, weights = weights)
      expect_equal(blended$agg, region$agg)
      expect_equal(blended$sub, region$sub)
      expect_equal(blended$att_rt, region$att_rt)
    }
  }
  with_covariates <- lapply(c("blended", "region"), run, covariates = TRUE)
  expect_gt(abs(with_covariates[[1]]$agg$att - with_covariates[[2]]$agg$att),
            1e-4)
})

test_that("only the trends data are needed for \"region\"", {
  silos <- simulate_staggered()
  dir <- run_stages(silos, staggered_times, "2000", "2006", covariates = "x1",
                    implementation = "region")
  expect_length(list.files(dir, "^trends_data"), 7)
  expect_length(list.files(dir, "^filled_diff"), 0)
  expect_message(
    expect_message(
      stage_two <- undid_stage_two(file.path(dir, "empty_diff_df.csv"), "a",
                                   silos$a, "time", "y", "yyyy",
                                   filepath = dir),
      "trends_data_a.csv saved to"
    ),
    "only file needed"
  )
  expect_equal(names(stage_two), "trends_data")
  result <- quiet_stage_three(dir, nperm = 1)
  expect_equal(result$specs$implementation, "region")
  expect_null(result$diff)
  expect_error(undid_stage_three(dir, implementation = "blended"),
               "No filled diff df CSV files found")
  expect_error(undid_stage_three(dir, implementation = "int"),
               "'implementation' must be")
})

test_that("the trends data use all observations of a period", {
  silos <- lapply(simulate_staggered(), function(df) {
    df$time <- paste0(df$time, "-", c("01-01", "06-15", "12-31"))
    df
  })
  times <- ifelse(staggered_times == "control", "control",
                  paste0(staggered_times, "-01-01"))
  dir <- run_stages(silos, times, "2000-01-01", "2006-12-31", "yyyy-mm-dd")
  trends <- read.csv(file.path(dir, "trends_data_b.csv"))
  year <- substr(silos$b$time, 1, 4)
  expect_equal(trends$mean_outcome, as.vector(tapply(silos$b$y, year, mean)))
  expect_equal(trends$n, as.vector(table(year)))
  # They give the same estimates as the filled diff df
  expect_equal(quiet_stage_three(dir, nperm = 1)$agg$att,
               quiet_stage_three(dir, nperm = 1,
                                 implementation = "region")$agg$att)
})

test_that("two treatment times within one period give a warning", {
  silos <- lapply(simulate_staggered(), function(df) {
    df$time <- paste0(df$time, c("m1", "m7"))
    df
  })
  times <- c("2002m1", "2002m1", "2003m2", "2003m9", rep("control", 3))
  expect_warning(
    dir <- run_stages(silos, times, "2000m1", "2006m12", "yyyym00"),
    "THE ESTIMATES MAY BE BIASED"
  )
  result <- quiet_stage_three(dir, nperm = 1)
  expect_equal(result$sub$group, c("2002m1", "2004m1"))
})

test_that("treated silos without an ATT are left out", {
  silos <- simulate_staggered()
  # c is not observed in the period before its treatment, and neither is d
  silos$c <- silos$c[silos$c$time != "2003", ]
  silos$d <- silos$d[silos$d$time != "2004", ]
  # e is still a control silo, although it is missing a period
  silos$e <- silos$e[silos$e$time != "2003", ]
  dir <- suppressWarnings(run_stages(silos, staggered_times, "2000", "2006"))
  expect_warning(
    expect_warning(
      expect_warning(
        expect_warning(
          expect_warning(result <- undid_stage_three(dir),
                         "No difference is available"),
          "left out of the analysis: c, d"
        ),
        "e (2003)", fixed = TRUE
      ),
      "only 9 exist"
    ),
    "less than 399"
  )
  # A single treatment time is left, so this is common adoption
  expect_equal(result$specs$adoption, "common")
  cells <- result$trends[!is.na(result$trends$y), ]
  expect_setequal(cells$silo_name, c("a", "b", "e", "f", "g"))
  cells$d <- cells$silo_name %in% c("a", "b") & cells$time_label >= "2002"
  fit <- lm(y ~ d + silo_name + time_label, cells, weights = n)
  expect_equal(result$agg$att, coef(fit)[["dTRUE"]])
})

test_that("policies", {
  dir <- run_stages(simulate_staggered(), staggered_times, "2000", "2006")
  policies <- c(a = "X", b = "Y", c = "Y", d = "X")
  result <- quiet_stage_three(dir, agg = "policy", treated_policies = policies,
                              combine_policies = TRUE,
                              policy_weighting = "treated_cells", nperm = 20)
  att_rt <- result$att_rt
  expect_equal(att_rt$policy, unname(policies[att_rt$silo_name]))
  att <- vapply(split(att_rt, att_rt$policy),
                function(x) weighted.mean(x$att, x$n_t), numeric(1))
  expect_equal(result$agg$policy, c("Pooled", "X", "Y"))
  expect_equal(result$agg$att, c(weighted.mean(att, c(7, 8)), unname(att)))
  expect_equal(coef(result)[["Y"]], att[["Y"]])
  expect_output(print(result), "ATT by policy")
  expect_output(summary(result), "Pooled")

  expect_error(undid_stage_three(dir, agg = "policy",
                                 treated_policies = policies[-1]),
               "no policy for the following treated silos: a")
  expect_error(undid_stage_three(dir, agg = "policy",
                                 treated_policies = c(policies, e = "X")),
               "not treated silos in the data: e")
  expect_error(undid_stage_three(dir, agg = "policy",
                                 treated_policies = unname(policies)),
               "named by the silos")
  expect_error(undid_stage_three(dir, policy_weighting = "treated_obs"),
               "only applies when")
})

test_that("not a valid aggregation", {
  dir <- system.file("extdata/staggered", package = "undidR")
  expect_error(undid_stage_three(dir, agg = "silos"), "'agg' must be")
})
