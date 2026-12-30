# Creates didintR_reference.rds: the results of didintR with `ccc = "region"`
# for two small simulated panels, which `implementation = "region"` must
# reproduce. Run from this folder, with didintR 1.0.0 or later installed:
#   Rscript make_didintR_reference.R
set.seed(2026)

# Quarterly dates and yearly periods. In the staggered panel, one treatment
# time falls inside a year. x2 is categorical, and x3 is collinear with x1.
dates <- as.character(seq(as.Date("2000-01-01"), as.Date("2005-10-01"),
                          by = "quarter"))
silos <- c("a", "b", "c", "d", "5", "12", "31")
data <- do.call(rbind, lapply(seq_along(silos), function(s) {
  n <- sample(1:6, length(dates), replace = TRUE)
  data.frame(silo = silos[s], time = rep(dates, n),
             x1 = round(rnorm(sum(n)), 4),
             x2 = sample(c("u", "v", "w"), sum(n), replace = TRUE))
}))
data$x3 <- 2 * data$x1 + 5
data$y <- round(match(data$silo, silos) * (1 + data$x1 / 4) +
                  (data$x2 == "v") + match(data$time, dates) / 9 +
                  rnorm(nrow(data)), 4)

treated <- list(
  staggered = c(a = "2002-01-01", b = "2002-01-01", "5" = "2003-07-01"),
  common = c(a = "2003-01-01", b = "2003-01-01", "5" = "2003-01-01")
)
policies <- c(a = "A", b = "B", "5" = "A")

calls <- rbind(
  expand.grid(adoption = "staggered",
              agg = c("cohort", "region", "simple", "rgt", "time", "calendar",
                      "policy", "policy_cohort", "policy_gt", "policy_time",
                      "policy_calendar"),
              weights = c("both", "none"), covariates = c(TRUE, FALSE),
              notyet = c(TRUE, FALSE), stringsAsFactors = FALSE),
  expand.grid(adoption = "common", agg = c("cohort", "policy"),
              weights = c("both", "none"), covariates = c(TRUE, FALSE),
              notyet = FALSE, stringsAsFactors = FALSE)
)
calls$hc <- rep_len(paste0("hc", c(1, 0, 2, 3, 4)), nrow(calls))
calls$combine_policies <- startsWith(calls$agg, "policy") &
  rep_len(c(TRUE, FALSE), nrow(calls))
calls$policy_weighting <- ifelse(
  calls$combine_policies,
  rep_len(c("equal", "treated_obs", "treated_cells", "treated_regions"),
          nrow(calls)), "equal"
)

results <- lapply(seq_len(nrow(calls)), function(i) {
  call <- calls[i, ]
  g <- treated[[call$adoption]]
  result <- suppressWarnings(didintR::didint(
    "y", "silo", "time", data, treated_regions = names(g),
    treatment_times = unname(g), date_format = "yyyy-mm-dd", freq = "year",
    covariates = if (call$covariates) c("x1", "x2", "x3"), ccc = "region",
    agg = call$agg, weighting = call$weights, notyet = call$notyet,
    hc = call$hc, combine_policies = call$combine_policies,
    policy_weighting = call$policy_weighting,
    treated_policies = if (startsWith(call$agg, "policy")) {
      unname(policies[names(g)])
    }
  ))
  columns <- c("att", "se", "pval", "ri_pval", "jknife_se", "jknife_pval")
  list(agg = as.matrix(result$agg[columns]),
       sub = if (nrow(result$sub) > 0) as.matrix(result$sub[columns]),
       att_rt = result$att_rt$att)
})
saveRDS(list(data = data, treated = treated, policies = policies,
             calls = calls, results = results),
        "didintR_reference.rds", version = 2)
