test_that("init.csv missing column throws error",
  {
    init_filepath <- system.file("extdata/errors", "init_3columns.csv",
                                 package = "undidR")
    init_df <- read.csv(init_filepath, header = TRUE, sep = ",",
                        stringsAsFactors = FALSE)
    expect_error(.init_checks(init_df))
  }
)

test_that("init.csv improperly named column throws error",
  {
    init_filepath <- system.file("extdata/errors", "init_badnames.csv",
                                 package = "undidR")
    init_df <- read.csv(init_filepath, header = TRUE, sep = ",",
                        stringsAsFactors = FALSE)
    expect_error(.init_checks(init_df))
  }
)

test_that("treatment times outside of the start and end times", {
  path <- function(file) {
    system.file("extdata/errors", file, package = "undidR")
  }
  expect_error(create_diff_df(path("init_badchronology2.csv"), "yyyy",
                              "yearly"),
               "Start times must be earlier than end times")

  # Treated after the end time: a control silo
  expect_warning(
    suppressMessages(
      diff_df <- create_diff_df(path("init_badchronology.csv"), "yyyy",
                                "yearly")
    ), "after the end time (2000), so they are used as controls: 71",
    fixed = TRUE
  )
  expect_equal(diff_df$treat[diff_df$silo_name == "71"], 0)
  expect_equal(unique(diff_df$common_treatment_time), "1991")

  # Treated from the start: left out
  init <- read.csv(path("init_badchronology.csv"))
  init$treatment_time[3] <- "1989"
  file <- tempfile(fileext = ".csv")
  write.csv(init, file, row.names = FALSE, quote = FALSE)
  expect_warning(
    suppressMessages(diff_df <- create_diff_df(file, "yyyy", "yearly")),
    "They are left out: 71"
  )
  expect_setequal(diff_df$silo_name, c(73, 46, 58))
  init$treatment_time[4] <- "2001"
  write.csv(init, file, row.names = FALSE, quote = FALSE)
  expect_error(suppressWarnings(create_diff_df(file, "yyyy", "yearly")),
               "No silo is treated between")
})

test_that(".read_diff_df() throws error if named silo not found",
  {
    diff_df_filepath <- system.file("extdata/staggered", "empty_diff_df.csv",
                                    package = "undidR")
    expect_error(.read_diff_df(diff_df_filepath, silo_name = "Ontario",
                               stage = 2))
  }
)

test_that(".read_diff_df() throws error if column structure unexpected",
  {
    diff_df_filepath <- system.file("extdata/errors",
                                    "empty_diff_df_badcolumns_staggered.csv",
                                    package = "undidR")
    expect_error(.read_diff_df(diff_df_filepath, silo_name = "71",
                               stage = 2))

    diff_df_filepath <- system.file("extdata/errors",
                                    "empty_diff_df_badcolumns_common.csv",
                                    package = "undidR")
    expect_error(.read_diff_df(diff_df_filepath, silo_name = "71",
                               stage = 3))
  }
)

test_that(".read_diff_df() reads .csv generated from Julia correctly",
  {
    diff_df_filepath <- system.file("extdata/julia",
                                    "empty_diff_df_jl.csv",
                                    package = "undidR")
    expect_equal(.read_diff_df(diff_df_filepath, silo_name = "11",
                               stage = 2)$diff_estimate[1], NA_real_)
  }
)

test_that("check .parse_date_to_string() for ddmonyyyy format",
  {
    date_str <- .parse_date_to_string(as.Date("1991-01-01"), "ddmonyyyy")
    expect_equal(date_str, "01jan1991")
  }
)

test_that(".parse_string_to_date() works in many contexts",
  {
    # Ensure mm/yyyy (or mm-yyyy) format is processed correctly
    # (other formats are tested implicitly through other tests)
    date_str <- .parse_string_to_date("04/1991", "mm/yyyy")
    expect_equal(date_str, as.Date("1991-04-01"))

    expect_error({
      .parse_string_to_date("25 Sept 1997", "dd month year")
    }, "Please enter a valid date format.")
  }
)
