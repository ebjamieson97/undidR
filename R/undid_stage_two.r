#' Runs UNDID stage two procedures
#'
#' Based on the information given in the received `empty_diff_df.csv`,
#' computes the appropriate differences in mean outcomes at the local silo
#' and saves as `filled_diff_df_$silo_name.csv`. Also stores trends data
#' as `trends_data_$silo_name.csv`. For common adoption, and if only
#' `implementation = "region"` was chosen in [create_diff_df()], the trends data
#' are all that is needed: only `trends_data_$silo_name.csv` is saved.
#'
#' @details Covariates at the local silo should be renamed to match the
#' spelling used in the `empty_diff_df.csv`.
#'
#' Covariates may be numeric, logical, character, or factor columns.
#' Character and factor covariates (and any covariates named in `factor`) are
#' treated as categorical and are automatically converted into dummy
#' variables, omitting one reference category. For factor columns, unused
#' levels are dropped and the reference category is the lowest remaining
#' level. For all other categorical columns, the categories are ordered with
#' `sort(method = "radix")` and the first is used as the reference.
#'
#' Rows with missing values in the time, outcome, or covariate columns are
#' dropped with a warning that reports the number of missing values in each
#' affected column. Values in character or factor columns that are empty or
#' contain only whitespace are treated as missing. Other values are not
#' modified (e.g. leading or trailing whitespace is not removed).
#'
#' Infinite values count as missing. Covariates that are collinear with earlier
#' ones are left out, with a warning.
#'
#' The trends data have one row per period. Their main columns are:
#' * `mean_outcome`: the mean of the outcome.
#' * `lambda_covariates`: the covariate-adjusted time effects of the silo, which
#'   are estimated from all of its periods.
#' * `n`: the number of observations.
#' * `diff_var` and `diff_var_covariates`: the variance of the difference between
#'   the two periods, without and with covariates. Only for common adoption with
#'   two periods.
#' * `weights`, `implementation`, `anonymize_size`: the choices made in
#'   [create_diff_df()] and `undid_stage_two()`.
#'
#' @param empty_diff_filepath A character filepath to the `empty_diff_df.csv`.
#' @param silo_name A character indicating the name of the local silo. Ensure
#'  spelling is the same as it is written in the `empty_diff_df.csv`.
#' @param silo_df A data frame of the local silo's data. Ensure any covariates
#'  are spelled the same in this data frame as they are in the
#'  `empty_diff_df.csv`.
#' @param time_column A character which indicates the name of the column in
#'  the `silo_df` which contains the date data. Ensure the `time_column`
#'  references a column of character or `Date` values.
#' @param outcome_column A character which indicates the name of the column in
#'  the `silo_df` which contains the outcome of interest. Ensure the
#'  `outcome_column` references a column of numeric values.
#' @param silo_date_format A character which indicates the date format which
#'  the date strings in the `time_column` are written in.
#' @param consider_covariates An optional logical parameter which if set to
#' `FALSE` ignores any of the computations involving the covariates.
#'  Defaults to `TRUE`.
#' @param filepath Character value indicating the filepath to
#'  save the CSV files. Defaults to `tempdir()`.
#' @param anonymize_weights A logical value (defaults `FALSE`) which
#'  determines if the counts of n (# of obs. used to calculate a
#'  contrast/difference) and n_t (# of treated obs. used in the
#'  calculation of a contrast/difference) should be rounded.
#' @param anonymize_size A numeric value. Counts will be rounded to the nearest
#'  multiple of this value if `anonymize_weights` is `TRUE` (with a minimum
#'  value for any count being set as the value given for `anonymize_size`).
#' @param factor An optional character vector (e.g. `c("educ", "race")`) or
#'  formula(s) (e.g. `~educ + race`, `~educ ~race`, or `c(~educ, ~race)`)
#'  naming covariates that should be treated as categorical even though they
#'  are not character or factor columns, such as numerically coded
#'  categories. Character and factor covariates are always treated as
#'  categorical. Defaults to `NULL`.
#'
#' @returns A list of data frames. The first being the filled differences
#' data frame, and the second being the trends data data frame. Use
#' the suffix $diff_df to access the filled differences data frame, and
#' use $trends_data to access the trends data data frame. If only the trends data
#' are needed (see above), the list only has the trends data data frame.
#'
#' @examples
#' # Load data
#' silo_data <- silo71
#' empty_diff_path <- system.file("extdata/staggered", "empty_diff_df.csv",
#'                                package = "undidR")
#'
#' # Run `undid_stage_two()`
#' results <- undid_stage_two(
#'   empty_diff_filepath = empty_diff_path,
#'   silo_name = "71",
#'   silo_df = silo_data,
#'   time_column = "year",
#'   outcome_column = "coll",
#'   silo_date_format = "yyyy"
#' )
#'
#' # View results
#' head(results$diff_df)
#' head(results$trends_data)
#'
#' # Clean up temporary files
#' unlink(file.path(tempdir(), c("diff_df_71.csv",
#'                              "trends_data_71.csv")))
#' @importFrom stats complete.cases na.omit
#' @export
undid_stage_two <- function(empty_diff_filepath, silo_name, silo_df,
                            time_column, outcome_column,
                            silo_date_format = NULL,
                            consider_covariates = TRUE, filepath = tempdir(),
                            anonymize_weights = FALSE, anonymize_size = 5,
                            factor = NULL) {

  # Check anon args
  .validate_logical_args(anonymize_weights, "anonymize_weights")
  if (!is.numeric(anonymize_size)) {
    stop("'anonymize_size' must be numeric.")
  } else {
    anonymize_size <- round(anonymize_size)
    if (anonymize_size < 1) {
      stop("'anonymize_size' must be greater than or equal to 1.")
    }
  }

  # Run filepaths and filename checks
  silo_name <- as.character(silo_name)
  trends_filename <- paste0("trends_data_", silo_name, ".csv")
  diff_filename <- paste0("filled_diff_df_", silo_name, ".csv")
  filepath <- .filename_filepath_check(c(trends_filename, diff_filename),
                                       filepath)

  diff_df <- .read_diff_df(empty_diff_filepath, silo_name = silo_name,
                           stage = 2)
  common_adoption <- "common_treatment_time" %in% names(diff_df)

  # Parse the factor arg (validated against the covariates further below)
  factor_cols <- .parse_factor_arg(factor)

  # Check and process the outcome and time columns
  .time_and_outcome_check(silo_df, time_column, outcome_column)
  silo_df <- as.data.frame(silo_df)

  # If covariates are present, ensure the columns exist in silo_df
  if (identical(consider_covariates, FALSE)) {
    covariates <- "none"
  } else if (identical(consider_covariates, TRUE)) {
    covariates <- diff_df$covariates[1]
  } else {
    stop("`consider_covariates` must be entered as either `TRUE` or `FALSE`.")
  }
  if (covariates != "none") {
    covariates <- unique(unlist(strsplit(covariates, ";")))
    missing_covariates <- covariates[!covariates %in% colnames(silo_df)]
    if (length(missing_covariates) > 0) {
      stop(paste("Could not find:", paste(missing_covariates,
                                          collapse = ", "),
                 "in the local silo.\nEnsure covariates in the local silo are",
                 "spelled the same as they are in the `empty_diff_df.csv`."))
    }
  }

  # Only covariates can be declared as factors
  if (length(factor_cols) > 0) {
    active_covariates <- if (identical(covariates, "none")) {
      character()
    } else {
      covariates
    }
    not_covariates <- setdiff(factor_cols, active_covariates)
    if (length(not_covariates) > 0) {
      warning(paste("The following columns passed to 'factor' are not",
                    "covariates being considered and will be ignored:",
                    paste(not_covariates, collapse = ", ")))
    }
    factor_cols <- intersect(factor_cols, active_covariates)
  }

  # Only keep the columns that are used. `.outcome` and `.time` are names that
  # a covariate does not have.
  columns <- data.frame(.outcome = silo_df[[outcome_column]],
                        .time = silo_df[[time_column]])
  silo_df <- cbind(columns, silo_df[setdiff(covariates, "none")])
  user_names <- c(outcome_column, time_column, setdiff(covariates, "none"))

  # Treat infinite values as missing values
  infinite <- vapply(silo_df, function(col) sum(is.infinite(col)), integer(1))
  if (any(infinite > 0)) {
    warning(paste0("Infinite values are treated as missing values. Found: ",
                   paste0(infinite, " in ", user_names)[infinite > 0],
                   collapse = ", "))
    for (column in which(infinite > 0)) {
      silo_df[[column]][is.infinite(silo_df[[column]])] <- NA
    }
  }

  # Treat empty or whitespace-only strings as missing values
  blank_check <- .blank_strings_to_na(silo_df)
  silo_df <- blank_check$df
  n_blank <- blank_check$n_blank

  # Check columns for missing values, and drop any rows containing them
  n_missing <- vapply(silo_df, function(col) sum(is.na(col)), integer(1))
  n_missing <- n_missing[n_missing > 0]
  if (length(n_missing) > 0) {
    # Note how many of the missing values were blank strings
    blank_note <- ifelse(
      names(n_missing) %in% names(n_blank),
      paste0(" (", n_blank[names(n_missing)], " empty or whitespace-only)"),
      ""
    )
    # Report the user's original column names rather than the internal ones
    col_labels <- user_names[match(names(n_missing), names(silo_df))]
    incomplete_rows <- !complete.cases(silo_df)
    silo_df <- silo_df[!incomplete_rows, , drop = FALSE]
    warning(paste0(
      "Found missing values in the following columns:\n",
      paste0("  ", col_labels, ": ", n_missing, blank_note, collapse = "\n"),
      "\nDropped ", sum(incomplete_rows), " row(s) with missing values. ",
      nrow(silo_df), " row(s) remain."
    ))
    if (nrow(silo_df) == 0) {
      stop("No rows remain after dropping rows with missing values.")
    }
  }

  # Allow for time column to be numeric but only if it is 4 digits
  if (inherits(silo_df$.time, "Date")) {
    silo_df$.time <- format(silo_df$.time, "%Y-%m-%d")
    silo_date_format <- "yyyy-mm-dd"
  } else if (is.numeric(silo_df$.time)) {
    silo_df$.time <- as.character(silo_df$.time)
    if (!all(grepl("^[0-9]{4}$", silo_df$.time))) {
      stop(paste(time_column,
                 "must be numeric with 4 digits if not a character value."))
    }
    silo_date_format <- "yyyy"
  } else if (is.null(silo_date_format)) {
    stop(paste(
      "'silo_date_format' must be specified unless the time column is numeric",
      "and each value is 4 digits long."
    ))
  }

  if (!is.numeric(silo_df$.outcome)) {
    stop(paste("Please ensure that the", outcome_column,
               "column has only numeric values."))
  }
  if (!is.character(silo_df$.time)) {
    stop(paste("Please ensure that the", time_column,
               "column has only character values."))
  }
  silo_df$.time <- .parse_dates(silo_df$.time, silo_date_format)

  # Check covariate column types, then expand categorical covariates into
  # dummy columns. Covariates may be numeric, logical, character, or factor
  # (or any atomic type if declared via the `factor` arg).
  if (identical(covariates, "none")) {
    covariate_cols <- "none"
  } else {
    valid_type <- vapply(covariates, function(cov) {
      col <- silo_df[[cov]]
      is.numeric(col) || is.logical(col) || is.character(col) ||
        is.factor(col) || (cov %in% factor_cols && is.atomic(col))
    }, logical(1))
    if (!all(valid_type)) {
      stop(paste("Covariates must be numeric, logical, character, or factor",
                 "columns. Unsupported column type found for:",
                 paste(covariates[!valid_type], collapse = ", ")))
    }
    expanded <- .expand_covariates(silo_df, covariates, factor_cols)
    silo_df <- expanded$df
    covariate_cols <- expanded$covariate_cols
  }

  # Match the dates of the silo to the periods of the analysis
  treatment_times <- if (common_adoption) {
    unique(diff_df$common_treatment_time)
  } else if ("treatment_times" %in% names(diff_df)) {
    .parse_dates(strsplit(diff_df$treatment_times[1], ";")[[1]],
                 diff_df$date_format[1])
  } else {
    unique(diff_df$gvar)
  }
  periods <- .analysis_periods(diff_df$start_time[1], diff_df$end_time[1],
                               diff_df$freq[1], treatment_times)
  .warn_after_end(silo_df$.time, periods)
  silo_df$.time <- .match_dates(silo_df$.time, periods, treatment_times)
  silo_df <- silo_df[!is.na(silo_df$.time), , drop = FALSE]
  if (nrow(silo_df) == 0) {
    stop("The silo has no observations within the periods of the analysis.")
  }
  data <- .demean_by_period(silo_df, setdiff(covariate_cols, "none"),
                            periods$starts)
  .warn_missing_periods(data$n, periods$starts, diff_df$date_format[1])
  if (common_adoption) {
    treated_from <- .match_treatment_times(treatment_times, periods$starts)
    .check_both_sides(data$n, periods$starts, treated_from)
  }

  # The rounded number of observations, if requested
  count <- function(n) {
    if (!anonymize_weights) return(n)
    ifelse(n > 0, pmax(anonymize_size,
                       anonymize_size * round(n / anonymize_size)), 0)
  }
  if (anonymize_weights) {
    diff_df$anonymize_size <- anonymize_size
  }

  # The treatment time of the silo, as the period from which it is treated
  own <- diff_df[1, ]
  if (!common_adoption) {
    own <- diff_df[diff_df$RI == 0, ][1, ]
    treated_from <- own$gvar
  }
  treatment_time <- if (own$treat == 1) {
    .parse_date_to_string(treated_from, own$date_format)
  } else {
    "control"
  }

  implementation <- strsplit(own$implementation, ";")[[1]]
  trends_data <- .fill_trends_data(data, own, periods$starts, silo_name,
                                   treatment_time, covariates, covariate_cols,
                                   count, common_adoption,
                                   warn = common_adoption ||
                                     "region" %in% implementation)
  full_path_trends <- file.path(filepath, trends_filename)
  write.csv(trends_data, full_path_trends, row.names = FALSE, quote = FALSE,
            fileEncoding = "UTF-8")

  # Only the trends data are needed under common adoption or for "region"
  if (common_adoption || !"blended" %in% implementation) {
    message(trends_filename, " saved to: ", full_path_trends)
    message("This is the only file needed from this silo ",
            if (common_adoption) {
              "for common adoption"
            } else {
              "for `implementation = \"region\"`"
            }, ". There is no ", diff_filename, ".")
    return(list(trends_data = trends_data))
  }

  diff_df <- .fill_diff_df(data, diff_df, covariate_cols, periods$starts, count)
  full_path_diff <- file.path(filepath, diff_filename)
  write.csv(diff_df, full_path_diff, row.names = FALSE, quote = FALSE,
            fileEncoding = "UTF-8")
  message(diff_filename, " saved to: ", full_path_diff)
  message(trends_filename, " saved to: ", full_path_trends)

  return(list(diff_df = diff_df, trends_data = trends_data))
}

#' @keywords internal
# Checks that the time and outcome columns actually exist
.time_and_outcome_check <- function(silo_df, time_column, outcome_column) {
  if (!is.character(time_column)) {
    stop("Please enter the `time_column` as a character value.")
  }
  if (!is.character(outcome_column)) {
    stop("Please enter the `outcome_column` as a character value.")
  }
  if (!outcome_column %in% colnames(silo_df)) {
    stop(paste(outcome_column, "not found in local silo."))
  }
  if (!time_column %in% colnames(silo_df)) {
    stop(paste(time_column, "not found in local silo."))
  }
}

#' @keywords internal
#' Warns about observations that are after the end time but still within the
#' length of the last period, which may be an oversight
.warn_after_end <- function(dates, periods) {
  starts <- periods$starts
  last <- max(starts[starts <= periods$end])
  n <- sum(dates > periods$end &
             dates < last + max(as.numeric(diff(starts))))
  if (n > 0) {
    warning(paste0(n, " observation(s) shortly after the end time (",
                   format(periods$end), ") are not used. If they should be, ",
                   "the end time in the `init.csv` has to be later."))
  }
}

#' @keywords internal
#' Warns about periods without observations
.warn_missing_periods <- function(n, starts, date_format) {
  if (any(n == 0)) {
    warning(paste("No obs found for:",
                  paste(.parse_date_to_string(starts[n == 0], date_format),
                        collapse = ", ")))
  }
}

#' @keywords internal
#' Common adoption needs observations from before and after treatment
.check_both_sides <- function(n, starts, treated_from) {
  post <- starts >= treated_from
  if (sum(n[post]) == 0 || sum(n[!post]) == 0) {
    stop(paste("Pre-treatment n. obs:", sum(n[!post]),
               "\nPost-treatment n. obs:", sum(n[post]),
               "\nNeed at least one obs on both sides of treatment."))
  }
}

#' @keywords internal
#' Fills the empty_diff_df for staggered adoption: the difference between the
#' periods of every row, without and with covariates, its variance, and its
#' numbers of observations
.fill_diff_df <- function(data, diff_df, covariate_cols, starts, count) {
  has_covariates <- !identical(covariate_cols, "none")
  weights <- diff_df$weights[1]
  no_covariates <- data
  no_covariates$x_dev <- data$x_dev[, 0, drop = FALSE]
  collinear <- rep(list(character()), length(covariate_cols))

  # Rows with the same pair of periods have the same difference
  pre <- match(diff_df$diff_times_pre, starts)
  post <- match(diff_df$diff_times_post, starts)
  if (anyNA(pre) || anyNA(post)) {
    stop(paste("The `diff_times` in the `empty_diff_df.csv` are not periods of",
               "the analysis.\nThis version of undidR counts all periods from",
               "`start_time`. Create the file again with `create_diff_df()`."))
  }
  pairs <- unique(cbind(pre, post))
  for (i in seq_len(nrow(pairs))) {
    a <- pairs[i, "pre"]
    b <- pairs[i, "post"]
    if (data$n[a] == 0 || data$n[b] == 0) next
    rows <- which(pre == a & post == b)
    estimate <- .two_period_difference(no_covariates, a, b)
    diff_df$diff_estimate[rows] <- estimate$diff
    diff_df$diff_var[rows] <- estimate$var
    if (has_covariates) {
      estimate <- .two_period_difference(data, a, b)
      diff_df$diff_estimate_covariates[rows] <- estimate$diff
      diff_df$diff_var_covariates[rows] <- estimate$var
      collinear[estimate$collinear] <- lapply(
        collinear[estimate$collinear], c, diff_df$diff_times[rows[1]]
      )
    }
    if (weights %in% c("diff", "both")) {
      diff_df$n[rows] <- count(data$n[a] + data$n[b])
    }
    if (weights %in% c("att", "both")) {
      diff_df$n_t[rows] <- count(data$n[b])
    }
  }
  if (has_covariates) {
    .warn_collinear(covariate_cols, collinear, "blended")
  }

  date_format <- diff_df$date_format[1]
  for (column in c("gvar", "start_time", "end_time")) {
    diff_df[[column]] <- .parse_date_to_string(diff_df[[column]], date_format)
  }
  return(diff_df[, !names(diff_df) %in%
                   c("diff_times_post", "diff_times_pre", "t")])
}

#' @keywords internal
#' Fills the trends data: one row per period. `own` is a row of the empty
#' diff_df of the silo.
.fill_trends_data <- function(data, own, starts, silo_name, treatment_time,
                              covariates, covariate_cols, count,
                              common_adoption, warn) {
  observed <- data$n > 0
  trends_data <- data.frame(
    silo_name = silo_name,
    treatment_time = treatment_time,
    time = .parse_date_to_string(starts, own$date_format),
    mean_outcome = ifelse(observed, data$y_mean, NA_real_),
    lambda_covariates = NA_real_,
    covariates = paste(covariates, collapse = ";"),
    date_format = own$date_format,
    freq = own$freq,
    n = count(data$n),
    diff_var = NA_real_,
    diff_var_covariates = NA_real_,
    weights = own$weights,
    anonymize_size = own$anonymize_size,
    implementation = own$implementation
  )
  has_covariates <- !identical(covariate_cols, "none")
  if (has_covariates) {
    fit <- .time_effects(data)
    trends_data$lambda_covariates <- ifelse(observed, fit$lambda, NA_real_)
    if (warn) {
      where <- rep(list(character()), length(covariate_cols))
      where[fit$collinear] <- ""
      .warn_collinear(covariate_cols, where, "region")
    }
  }

  # With two silos and two periods, the standard error of the ATT under common
  # adoption comes from the variances of the silos' differences
  if (common_adoption && sum(observed) == 2) {
    pair <- which(observed)
    no_covariates <- data
    no_covariates$x_dev <- data$x_dev[, 0, drop = FALSE]
    trends_data$diff_var <- .two_period_difference(no_covariates, pair[1],
                                                   pair[2])$var
    if (has_covariates) {
      trends_data$diff_var_covariates <-
        .two_period_difference(data, pair[1], pair[2])$var
    }
  }
  return(trends_data)
}
