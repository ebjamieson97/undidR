# The CSV files that the stages exchange: names and dates stay as they are, and
# files that were changed by a spreadsheet program can still be read

quietly <- function(code) suppressMessages(suppressWarnings(code))

# Runs the three stages for silos with these names. The first two are treated.
run_stages <- function(silos, treatment_times = c("1995", "1997"),
                       edit = identity) {
  folder <- tempfile()
  dir.create(folder)
  times <- c(treatment_times, rep("control", length(silos) - 2))
  quietly(create_init_csv(silos, "1990", "2000", times, filepath = folder))
  quietly(create_diff_df(file.path(folder, "init.csv"), "yyyy", "yearly",
                         filepath = folder))
  empty <- file.path(folder, "empty_diff_df.csv")
  writeLines(edit(readLines(empty, encoding = "UTF-8")), empty, useBytes = TRUE)
  set.seed(1)
  for (silo in silos) {
    df <- data.frame(year = rep(1990:2000, each = 4), y = rnorm(44))
    quietly(undid_stage_two(empty, silo, df, "year", "y", filepath = folder))
  }
  return(folder)
}

estimate <- function(folder, ...) {
  quietly(undid_stage_three(folder, agg = "region", nperm = 5, ...))
}

test_that("names that look like numbers stay as they are", {
  silos <- c("01", "1.50", "3e2", "NA", "TRUE")
  folder <- run_stages(silos)
  result <- estimate(folder)
  expect_setequal(result$sub$group, c("01", "1.50"))
  expect_setequal(unique(result$trends$silo_name), silos)
  fit <- estimate(folder, omit = "3e2")
  expect_setequal(unique(fit$trends$silo_name), setdiff(silos, "3e2"))
  by_policy <- quietly(undid_stage_three(
    folder, agg = "policy", nperm = 5,
    treated_policies = c("01" = "A", "1.50" = "B")
  ))
  expect_equal(by_policy$agg$policy, c("A", "B"))
})

test_that("names can have commas, quotes, and accents", {
  silos <- c("Qu\u00e9bec", "Washington, DC", "d", "a b", "c")
  folder <- run_stages(silos)
  result <- estimate(folder)
  expect_setequal(result$sub$group, silos[1:2])
  plain <- estimate(run_stages(c("p", "q", "r", "s", "t")))
  expect_equal(sort(result$sub$att), sort(plain$sub$att))
  # Only the values that need them are in quotes (a file name cannot have one)
  lines <- readLines(file.path(folder, "init.csv"), encoding = "UTF-8")
  expect_equal(lines[c(2, 3, 5)],
               c("Qu\u00e9bec,1990,2000,1995",
                 "\"Washington, DC\",1990,2000,1997", "a b,1990,2000,control"))
  path <- tempfile()
  df <- data.frame(silo_name = "the \"north\", b", x = 1.5)
  .write_csv(df, path)
  expect_equal(readLines(path)[2], "\"the \"\"north\"\", b\",1.5")
  expect_equal(.read_csv(path)$silo_name, df$silo_name)
})

test_that("empty rows, empty columns, and a byte order mark are ignored", {
  silos <- c("a", "b", "c", "d")
  edit <- function(lines) {
    lines <- paste0(lines, ",,")
    lines[1] <- paste0("\ufeff", lines[1])
    enc2utf8(c(lines, strrep(",", 22), ""))
  }
  expect_equal(estimate(run_stages(silos, edit = edit))$sub,
               estimate(run_stages(silos))$sub)
})

test_that("a second copy of a silo's file is an error", {
  folder <- run_stages(c("a", "b", "c", "d"))
  file.copy(file.path(folder, "trends_data_c.csv"),
            file.path(folder, "trends_data_c (1).csv"))
  expect_error(undid_stage_three(folder),
               "The silo c is in more than one CSV file: trends_data_c")
  unlink(file.path(folder, "trends_data_c (1).csv"))
  file.copy(file.path(folder, "filled_diff_df_a.csv"),
            file.path(folder, "filled_diff_df_a_new.csv"))
  expect_error(undid_stage_three(folder),
               "The silo a is in more than one CSV file: filled_diff_df_a")
})

test_that("unknown names in only and omit give a warning", {
  silos <- c("a", "b", "c")
  expect_warning(.match_silos(c("c", "x"), "omit", silos),
                 "The following names in 'omit' are not silos in the data: x")
  expect_silent(.match_silos(c("a ", "c"), "only", silos))
  folder <- run_stages(c("a", "b", "c", "d"))
  warnings <- capture_warnings(suppressMessages(
    undid_stage_three(folder, omit = "x", nperm = 5)
  ))
  expect_match(warnings, "not silos in the data: x", all = FALSE)
})

test_that("dates that start with a zero, and months, can be read", {
  folder <- tempfile()
  dir.create(folder)
  for (format in c("ddmmyyyy", "mmyyyy", "mm/yyyy", "mm-yyyy")) {
    day <- if (format == "ddmmyyyy") "01"
    separator <- gsub("[dmy]", "", format)
    date <- function(year) paste0(day, "01", separator, year)
    quietly(create_init_csv(c("a", "b", "c"), date(1990), date(1995),
                            c(date(1992), date(1993), "control"),
                            filepath = folder))
    diff_df <- quietly(create_diff_df(file.path(folder, "init.csv"),
                                      toupper(format), "Years",
                                      filepath = folder))
    expect_equal(diff_df$gvar[1], date(1992))
    expect_equal(diff_df$freq[1], "1 year")
    df <- data.frame(t = date(1990:1995), y = as.numeric(1:6))
    result <- quietly(undid_stage_two(file.path(folder, "empty_diff_df.csv"),
                                      "a", df, "t", "y", format,
                                      filepath = folder))
    expect_equal(result$trends_data$mean_outcome, 1:6)
  }
})

test_that("times of day in the dates of the silo are ignored", {
  folder <- run_stages(c("a", "b", "c", "d"))
  empty <- file.path(folder, "empty_diff_df.csv")
  df <- data.frame(t = as.Date(paste0(1990:2000, "-07-01")), y = rnorm(11))
  dates <- quietly(undid_stage_two(empty, "a", df, "t", "y"))
  df$t <- as.POSIXct(paste(df$t, "23:30:00"), tz = "America/Halifax")
  times <- quietly(undid_stage_two(empty, "a", df, "t", "y"))
  expect_equal(times, dates)
})

test_that("an init.csv can have other columns and an empty covariates column", {
  path <- tempfile(fileext = ".csv")
  writeLines(c("silo_name,start_time,end_time,treatment_time,covariates,note",
               "a,1990,2000, 1995,,x", "b,1990,2000,Control ,,y"), path)
  diff_df <- quietly(create_diff_df(path, "yyyy", "yearly"))
  expect_equal(diff_df$covariates, c("none", "none"))
})
