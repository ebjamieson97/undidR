# Runs stages one and two for the silos in the list `silos` (data frames with the
# columns time and y, and the covariates) in a new folder. `treatment_times` has
# one element per silo. Returns the folder.
run_stages <- function(silos, treatment_times, start, end,
                       date_format = "yyyy", freq = "yearly",
                       covariates = FALSE, ..., stage_two = list()) {
  dir <- tempfile("silos_")
  dir.create(dir)
  suppressMessages({
    create_init_csv(names(silos), start, end, unname(treatment_times),
                    filepath = dir)
    create_diff_df(file.path(dir, "init.csv"), date_format, freq,
                   covariates = covariates, filepath = dir, ...)
    for (silo in names(silos)) {
      do.call(undid_stage_two, c(
        list(file.path(dir, "empty_diff_df.csv"), silo, silos[[silo]], "time",
             "y", date_format, filepath = dir), stage_two
      ))
    }
  })
  dir
}

# Seven silos observed yearly from 2000 to 2006 with two covariates. a and b are
# treated in 2002, c in 2004, and d in 2005.
staggered_times <- c(a = "2002", b = "2002", c = "2004", d = "2005",
                     e = "control", f = "control", g = "control")
simulate_staggered <- function(seed = 1) {
  set.seed(seed)
  silos <- lapply(seq_along(staggered_times), function(s) {
    n <- sample(6:12, 7, replace = TRUE)
    df <- data.frame(time = rep(as.character(2000:2006), n),
                     x1 = rnorm(sum(n)),
                     x2 = sample(c("u", "v", "w"), sum(n), replace = TRUE))
    df$y <- s + 0.2 * as.numeric(df$time) + s / 3 * df$x1 + (df$x2 == "v") +
      rnorm(sum(n))
    df
  })
  names(silos) <- names(staggered_times)
  silos
}
