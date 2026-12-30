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

test_that("dates can have days and months with one digit", {
  path <- tempfile(fileext = ".csv")
  writeLines(c("silo_name,start_time,end_time,treatment_time,covariates",
               "a,1/1/2010,12/31/2017,7/1/2013,\"age, educ\"",
               "b,1/1/2010,12/31/2017,10/15/2014,", "c,1/1/2010,12/31/2017,control,"),
             path)
  diff_df <- quietly(create_diff_df(path, "mm/dd/yyyy", "yearly"))
  expect_equal(diff_df$gvar[1], "01/01/2014")
  expect_equal(diff_df$covariates[1], "age;educ")
  expect_equal(.covariate_list("age; educ ;code"), "age;educ;code")
  expect_equal(.parse_dates(c("1jan2010", "01jan2010"), "ddmonyyyy"),
               as.Date(c("2010-01-01", "2010-01-01")))
  expect_error(quietly(create_init_csv(c("a", "b"), "1/1/2010", "2017",
                                       c("7/1/2013", "control"))),
               "same format")
  expect_error(quietly(create_init_csv(c("a/b", "b"), "2010", "2017",
                                       c("2013", "control"))),
               "silo names have a slash: a/b")
})

test_that("files that do not belong to the analysis are not used silently", {
  # A silo without one of its two files
  folder <- run_stages(c("a", "b", "c", "d"))
  warnings_of <- function(...) {
    capture_warnings(suppressMessages(undid_stage_three(folder, nperm = 5, ...)))
  }
  file.rename(file.path(folder, "filled_diff_df_c.csv"),
              file.path(folder, "c.csv"))
  expect_match(warnings_of(), paste("a trends_data CSV file but no",
                                    "filled_diff_df CSV file in the folder, so",
                                    "they are left out: c"), all = FALSE)
  expect_no_match(warnings_of(implementation = "region"), "left out")
  file.rename(file.path(folder, "c.csv"),
              file.path(folder, "filled_diff_df_c.csv"))
  file.rename(file.path(folder, "trends_data_a.csv"),
              file.path(folder, "a.csv"))
  expect_match(warnings_of(implementation = "region"),
               "no trends_data CSV file in the folder, so they are left out: a",
               all = FALSE)

  # A silo whose files have other periods. An earlier end is not a problem.
  lines <- gsub("1 year", "2 years", readLines(file.path(folder, "a.csv")))
  writeLines(lines[c(1, seq(2, 12, 2))], file.path(folder, "trends_data_a.csv"))
  expect_error(undid_stage_three(folder), paste("made with another",
                                                "`empty_diff_df.csv`.*other",
                                                "periods: a\\."))
  longer <- quietly(undid_stage_three(folder, nperm = 5, omit = "a"))
  expect_equal(longer$specs$adoption, "common")
  trends <- .combine_trends_data(folder, FALSE)
  trends <- trends[trends$silo_name != "a", ]
  expect_silent(.check_same_periods(trends))
  expect_silent(.check_same_periods(trends[trends$silo_name != "b" |
                                             trends$time < "1998-01-01", ]))
  expect_error(.check_same_periods(trends[trends$silo_name != "b" |
                                            trends$time != "1998-01-01", ]),
               "other periods: b")
})

test_that("files that cannot be read give a clear message", {
  path <- tempfile(fileext = ".csv")
  expect_error(.read_csv(path), "could not be found")
  writeLines("silo_name;start_time", path)
  expect_error(.read_csv(path), "semicolons between the values")
  writeBin(c(charToRaw("silo_name,x\nQu"), as.raw(0xe9), charToRaw("bec,1\n")),
           path)
  expect_error(.read_csv(path), "not saved as UTF-8")
  writeLines(c("Silo,Start", "a,2000"), path)
  expect_error(create_diff_df(path, "yyyy", "yearly"),
               "Not found: silo_name, start_time, end_time, treatment_time")
  expect_error(.read_diff_df(path), "is not a diff_df CSV file")
  folder <- tempfile()
  dir.create(folder)
  file.copy(path, file.path(folder, "trends_data_summary.csv"))
  expect_error(undid_stage_three(folder), "is not a trends data CSV file")
  expect_error(.as_numbers(data.frame(n = c("1", NA, "n/a")), "n"),
               "The column n has a value that is not a number: n/a")
})

test_that("the covariates are those of a silo that used them", {
  expect_equal(.used_covariates(data.frame(covariates = c("none", "a;b"))),
               "a, b")
  expect_equal(.used_covariates(data.frame(covariates = "none")), "none")
})
