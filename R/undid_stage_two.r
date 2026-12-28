#' Runs UNDID stage two procedures
#'
#' Based on the information given in the received `empty_diff_df.csv`,
#' computes the appropriate differences in mean outcomes at the local silo
#' and saves as `filled_diff_df_$silo_name.csv`. Also stores trends data
#' as `trends_data_$silo_name.csv`. For common adoption with covariates, the
#' trends data include the silo's covariate-adjusted time effects in the
#' `lambda_covariates` column, which `undid_stage_three()` uses to compute the
#' ATT.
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
#' @param empty_diff_filepath A character filepath to the `empty_diff_df.csv`.
#' @param silo_name A character indicating the name of the local silo. Ensure
#'  spelling is the same as it is written in the `empty_diff_df.csv`.
#' @param silo_df A data frame of the local silo's data. Ensure any covariates
#'  are spelled the same in this data frame as they are in the
#'  `empty_diff_df.csv`.
#' @param time_column A character which indicates the name of the column in
#'  the `silo_df` which contains the date data. Ensure the `time_column`
#'  references a column of character values.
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
#' use $trends_data to access the trends data data frame.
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

  # Parse the factor arg (validated against the covariates further below)
  factor_cols <- .parse_factor_arg(factor)

  # Check and process the outcome and time columns
  .time_and_outcome_check(silo_df, time_column, outcome_column)
  silo_df <- as.data.frame(silo_df)
  colnames(silo_df)[colnames(silo_df) == time_column] <- "time"
  colnames(silo_df)[colnames(silo_df) == outcome_column] <- "outcome"

  # If covariates are present, ensure the columns exist in silo_df
  if (identical(consider_covariates, FALSE)) {
    covariates <- "none"
  } else if (identical(consider_covariates, TRUE)) {
    covariates <- diff_df$covariates[1]
  } else {
    stop("`consider_covariates` must be entered as either `TRUE` or `FALSE`.")
  }
  if (covariates != "none") {
    covariates <- unlist(strsplit(covariates, ";"))
    columns_to_keep <- c(covariates, "time", "outcome")
    missing_covariates <- covariates[!covariates %in% colnames(silo_df)]
    if (length(missing_covariates) > 0) {
      stop(paste("Could not find:", paste(missing_covariates,
                                          collapse = ", "),
                 "in the local silo.\nEnsure covariates in the local silo are",
                 "spelled the same as they are in the `empty_diff_df.csv`."))
    }
  } else {
    columns_to_keep <- c("time", "outcome")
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

  # Filter out unused columns
  silo_df <- silo_df[, colnames(silo_df) %in% columns_to_keep, drop = FALSE]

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
    col_labels <- names(n_missing)
    col_labels[col_labels == "outcome"] <- outcome_column
    col_labels[col_labels == "time"] <- time_column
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
  if (is.numeric(silo_df$time)) {
    silo_df$time <- as.character(silo_df$time)
    if (!all(grepl("^[0-9]{4}$", silo_df$time))) {
      stop(paste(time_column,
                 "must be numeric with 4 digits if not a character value."))
    }
    silo_date_format <- "yyyy"
  } else if (is.null(silo_df$time)) {
    stop(paste(
      "'silo_date_format' must be specified unless the time column is numeric",
      "and each value is 4 digits long."
    ))
  }

  if (!is.numeric(silo_df$outcome)) {
    stop(paste("Please ensure that the", outcome_column,
               "column has only numeric values."))
  }
  if (!is.character(silo_df$time)) {
    stop(paste("Please ensure that the", time_column,
               "column has only character values."))
  }
  silo_df$time <- mapply(.parse_string_to_date, silo_df$time,
                         silo_date_format)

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

  # Fill staggered adoption diff_df
  if ("diff_times" %in% names(diff_df)) {
    diff_df <- .fill_diff_df_staggered(silo_df, diff_df, covariate_cols,
                                       anonymize_size, anonymize_weights)
    periods <- seq.Date(as.Date(diff_df$start_time[1], origin = "1970-01-01"),
                        as.Date(diff_df$end_time[1], origin = "1970-01-01"),
                        by = diff_df$freq[1])
    if (as.character(as.integer(diff_df[diff_df$RI == 0, "treat"][1])) == "1") {
      treatment_time <- diff_df[diff_df$RI == 0, "gvar"][1]
    } else {
      treatment_time <- "control"
    }
    # Or fill common adoption diff_df
  } else if ("common_treatment_time" %in% names(diff_df)) {
    # Match the dates of the silo to the periods of the analysis
    periods <- .common_adoption_periods(diff_df)
    next_period <- seq.Date(max(periods), length.out = 2,
                            by = diff_df$freq[1])[2]
    date_dict <- .match_dates(c(periods, next_period),
                              as.Date(unique(silo_df$time),
                                      origin = "1970-01-01"), diff_df$freq[1])
    silo_df$time <- as.Date(sapply(silo_df$time,
                                   function(x) date_dict[[as.character(x)]]),
                            origin = "1970-01-01")
    diff_df <- .fill_diff_df_common(silo_df[silo_df$time %in% periods, ],
                                    diff_df, covariate_cols,
                                    anonymize_size, anonymize_weights)

    # Indicate treatment time for trends_data
    if (as.character(as.integer(diff_df$treat[1])) == "1") {
      treatment_time <- diff_df$common_treatment_time[1]
    } else {
      treatment_time <- "control"
    }
  }
  if (anonymize_weights) {
    diff_df$anonymize_size <- anonymize_size
  }

  # Fill trends_data
  trends_data <- .fill_trends_data(silo_df, diff_df, covariates,
                                   covariate_cols, silo_name, treatment_time,
                                   periods, anonymize_size, anonymize_weights)
  # Under common adoption, stage three uses the estimated time effects. Without
  # covariates these are the mean outcomes.
  if ("common_treatment_time" %in% names(diff_df)) {
    trends_data$lambda_covariates <- if (identical(covariate_cols, "none")) {
      NA_real_
    } else {
      .time_effects(silo_df, covariate_cols, periods)
    }
  }
  # Save as csv, print filepath, return dataframe
  date_format <- diff_df$date_format[1]
  diff_df$start_time <- .parse_date_to_string(
                                              as.Date(diff_df$start_time,
                                                      origin = "1970-01-01"),
                                              date_format)
  diff_df$end_time <- .parse_date_to_string(
                                            as.Date(diff_df$end_time,
                                                    origin = "1970-01-01"),
                                            date_format)
  full_path_diff <- file.path(filepath, diff_filename)
  full_path_trends <- file.path(filepath, trends_filename)
  write.csv(diff_df, full_path_diff, row.names = FALSE, quote = FALSE,
            fileEncoding = "UTF-8")
  message(diff_filename, " saved to: ", full_path_diff)
  write.csv(trends_data, full_path_trends, row.names = FALSE, quote = FALSE,
            fileEncoding = "UTF-8")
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
# Matches silo dates to the most recently passed dates in empty_diff
.match_dates <- function(empty_diff_dates, silo_dates, freq) {

  backward_dates <- as.Date(character(), origin = "1970-01-01")
  forward_dates <- as.Date(character(), origin = "1970-01-01")

  min_diff_date <- min(empty_diff_dates)
  max_diff_date <- max(empty_diff_dates)

  date_to_add <- seq.Date(min_diff_date, length.out = 2,
                          by = paste0("-", freq))[2]
  min_date_req <- seq.Date(min(silo_dates), length.out = 2,
                           by = paste0("-", freq))[2]
  while (date_to_add >= min_date_req) {
    backward_dates <- c(backward_dates, date_to_add)
    date_to_add <- seq.Date(date_to_add, length.out = 2,
                            by = paste0("-", freq))[2]
  }


  date_to_add <- seq.Date(max_diff_date, length.out = 2,
                          by = freq)[2]
  max_date_req <- seq.Date(max(silo_dates), length.out = 2,
                           by = freq)[2]
  while (date_to_add <= max_date_req) {
    forward_dates <- c(forward_dates, date_to_add)
    date_to_add <- seq.Date(date_to_add, length.out = 2,
                            by = freq)[2]
  }

  all_diff_dates <- sort(c(backward_dates, empty_diff_dates, forward_dates))
  date_dict <- list()

  # Match each date in silo_dates with the closest date in all_diff_dates
  for (date in silo_dates) {
    if (date >= min(all_diff_dates)) {
      matched_date <- max(all_diff_dates[all_diff_dates <= date])
      date_dict[[as.character(date)]] <- matched_date
    }
  }
  return(date_dict)
}

#' @keywords internal
# Fill the empty_diff_df for staggered adoption during stage two
.fill_diff_df_staggered <- function(silo_df, diff_df, covariates,
                                    anonymize_size, anonymize_weights) {

  # Do date matching procedure if necessary
  empty_diff_times <- unique(c(diff_df$diff_times_post, diff_df$diff_times_pre))
  silo_diff_times <- unique(silo_df$time)
  missing_times <- c(setdiff(silo_diff_times, empty_diff_times),
                     setdiff(empty_diff_times, silo_diff_times))
  if (length(missing_times > 0)) {
    freq <- diff_df$freq[1]
    date_dict <- .match_dates(as.Date(empty_diff_times, origin = "1970-01-01"),
                              as.Date(silo_diff_times,
                                      origin = "1970-01-01"), freq)
    silo_df$time <- as.Date(sapply(silo_df$time,
                                   function(x) date_dict[[as.character(x)]]),
                            origin = "1970-01-01")
  }

  # Check weighting type
  weights <- diff_df$weights[1]

  # Fill the staggered diff_df
  pre_periods <- as.Date(unique(diff_df$diff_times_pre), origin = "1970-01-01")
  missing_dates <- c()
  for (pre in pre_periods) {
    post_periods <- unique(diff_df[diff_df$diff_times_pre == pre,
                                   "diff_times_post"])
    for (post in post_periods) {
      time_filter <- (silo_df$time == pre) | (silo_df$time == post)
      x <- silo_df[time_filter, "time"]
      x <- ifelse(x == pre, 0, 1)
      count_pre <- sum(x == 0)
      count_post <- sum(x == 1)

      # Keep track of dates with no obs
      if (count_pre == 0 || count_post == 0) {
        # Values are already populated with NA, so if there isn't
        # a computation to be done for a pre & post pair, we can just skip it
        missing_dates <- .track_missing_dates(missing_dates, count_pre,
                                              count_post, pre, post)
      } else {
        x <- cbind(1, x)
        y <- as.numeric(silo_df[time_filter, ]$outcome)
        reg <- .regress(x, y)
        diff_df[(diff_df$diff_times_pre == pre) &
                  (diff_df$diff_times_post == post),
                "diff_estimate"] <- reg$beta_hat
        diff_df[(diff_df$diff_times_pre == pre) &
                  (diff_df$diff_times_post == post),
                "diff_var"] <- (reg$beta_hat_se)^2
        if (!identical(covariates, "none")) {
          x <- cbind(x, as.matrix(silo_df[time_filter, covariates,
                                          drop = FALSE]))
          x <- .ensure_full_rank(x)
          reg <- .regress(x, y)
          diff_df[(diff_df$diff_times_pre == pre) &
                    (diff_df$diff_times_post == post),
                  "diff_estimate_covariates"] <- reg$beta_hat
          diff_df[(diff_df$diff_times_pre == pre) &
                    (diff_df$diff_times_post == post),
                  "diff_var_covariates"] <- (reg$beta_hat_se)^2
        }
        if (weights %in% c("diff", "both")) {
          w <- count_post + count_pre
          if (anonymize_weights == TRUE) {
            w <- max(c(anonymize_size,
                       anonymize_size * round(w / anonymize_size)))
          }
          diff_df[(diff_df$diff_times_pre == pre) &
                    (diff_df$diff_times_post == post),
                  "n"] <- w
        }
        if (weights %in% c("att", "both")) {
          w <- count_post
          if (anonymize_weights == TRUE) {
            w <- max(c(anonymize_size,
                       anonymize_size * round(w / anonymize_size)))
          }
          diff_df[(diff_df$diff_times_pre == pre) &
                    (diff_df$diff_times_post == post),
                  "n_t"] <- w
        }
      }
    }
  }
  .warn_missing_dates(missing_dates)

  diff_df$gvar <- as.Date(diff_df$gvar, origin = "1970-01-01")
  diff_df$gvar <- .parse_date_to_string(diff_df$gvar,
                                        diff_df$date_format[1])
  diff_df <- diff_df[, !(names(diff_df) %in%
                           c("diff_times_post", "diff_times_pre", "t"))]
  return(diff_df)
}

#' @keywords internal
#' Keeps track of missing dates in `fill_diff_df_staggered()`
.track_missing_dates <- function(missing_dates, count_pre,
                                 count_post, pre, post) {
  if (count_pre == 0) {
    missing_dates <- c(missing_dates, pre)
  }
  if (count_post == 0) {
    missing_dates <- c(missing_dates, post)
  }
  return(missing_dates)
}

#' @keywords internal
#' Send a warning if there are any missing dates when running
#'`fill_diff_df_staggered()`
.warn_missing_dates <- function(missing_dates) {
  if (length(missing_dates) > 0) {
    warning(paste("No obs found for:",
                  paste(sort(unique(as.Date(missing_dates,
                                            origin = "1970-01-01"))),
                        collapse = ", ")))
  }
}

#' @keywords internal
# Start dates of the periods under common adoption. If no period would start at
# the treatment time, the periods are counted from the treatment time instead,
# so that no period mixes observations from before and after treatment.
.common_adoption_periods <- function(diff_df) {
  start <- as.Date(diff_df$start_time[1], origin = "1970-01-01")
  end <- as.Date(diff_df$end_time[1], origin = "1970-01-01")
  treatment_time <- as.Date(diff_df$common_treatment_time[1],
                            origin = "1970-01-01")
  freq <- diff_df$freq[1]
  periods <- seq.Date(start, end, by = freq)
  if (!treatment_time %in% periods) {
    before <- seq.Date(treatment_time, start, by = paste0("-", freq))
    after <- seq.Date(treatment_time, end, by = freq)
    periods <- sort(unique(c(start, before, after)))
  }
  return(periods)
}

#' @keywords internal
# Estimated time effects of a silo: the coefficients lambda_t of the regression
# of the outcome on a complete set of time indicators and the covariates, whose
# coefficients are the same in every period (Karim, Webb, Austin & Strumpf
# 2026, eq. 40)
.time_effects <- function(silo_df, covariate_cols, periods) {
  silo_df <- silo_df[silo_df$time %in% periods, ]
  time <- match(silo_df$time, periods)
  n <- as.vector(table(factor(time, levels = seq_along(periods))))
  period_means <- function(v) {
    sums <- matrix(0, nrow = length(periods), ncol = ncol(v))
    totals <- rowsum(v, time)
    sums[as.integer(rownames(totals)), ] <- totals
    sums / n
  }
  y <- as.matrix(as.numeric(silo_df$outcome))
  x <- as.matrix(silo_df[, covariate_cols, drop = FALSE])
  y_means <- period_means(y)
  x_means <- period_means(x)

  # Coefficients of the covariates from the deviations from the period means.
  # Covariates that do not vary within periods, or are collinear with earlier
  # ones, are left out.
  x_dev <- x - x_means[time, , drop = FALSE]
  varies <- colSums(x_dev^2) > 1e-20 * colSums(x^2)
  gamma <- rep(0, ncol(x))
  if (any(varies)) {
    gamma[varies] <- qr.coef(qr(x_dev[, varies, drop = FALSE]),
                             y - y_means[time, , drop = FALSE])
    gamma[is.na(gamma)] <- 0
  }
  return(as.vector(y_means - x_means %*% gamma))
}

#' @keywords internal
# Fill the empty_diff_df for common adoption during stage two
.fill_diff_df_common <- function(silo_df, diff_df, covariates,
                                 anonymize_size, anonymize_weights) {

  treatment_time <- diff_df$common_treatment_time[1]
  weights <- diff_df$weights[1]
  date_format <- diff_df$date_format[1]


  x <- silo_df$time
  x <- ifelse(x >= treatment_time, 1, 0)
  count_post <- sum(x == 1)
  count_pre <- sum(x == 0)
  x <- cbind(1, x)
  y <- as.numeric(silo_df$outcome)
  if (count_post == 0 || count_pre == 0) {
    stop(paste("Pre-treatment n. obs:", count_pre, "\nPost-treatment n. obs:",
               count_post,
               "\nNeed at least one obs on both sides of treatment."))
  }

  if (weights %in% c("diff", "both")) {
    w <- count_pre + count_post
    if (anonymize_weights == TRUE) {
      w <- max(c(anonymize_size,
                 anonymize_size * round(w / anonymize_size)))
    }
    diff_df$n[1] <- w
  }
  if (weights %in% c("att", "both")) {
    w <- count_post
    if (anonymize_weights == TRUE) {
      w <- max(c(anonymize_size,
                 anonymize_size * round(w / anonymize_size)))
    }
    diff_df$n_t[1] <- w
  }

  reg <- .regress(x, y)
  diff_df$diff_estimate[1] <- reg$beta_hat
  diff_df$diff_var[1] <- (reg$beta_hat_se)^2
  if (!identical(covariates, "none")) {
    x <- cbind(x, as.matrix(silo_df[, covariates, drop = FALSE]))
    x <- .ensure_full_rank(x)
    reg <- .regress(x, y)
    diff_df$diff_estimate_covariates[1] <- reg$beta_hat
    diff_df$diff_var_covariates[1] <- (reg$beta_hat_se)^2
  }

  diff_df$common_treatment_time <- .parse_date_to_string(
    as.Date(diff_df$common_treatment_time, origin = "1970-01-01"), date_format
  )
  diff_df$start_time <- as.Date(diff_df$start_time, origin = "1970-01-01")
  diff_df$end_time <- as.Date(diff_df$end_time, origin = "1970-01-01")
  return(diff_df)
}

#' @keywords internal
# Fill trends_data
# `covariates` holds the covariate names as written in the empty_diff_df.csv
# (used for labelling), while `covariate_cols` holds the (possibly dummy
# expanded) column names used in the residualizing regressions.
.fill_trends_data <- function(silo_df, diff_df, covariates, covariate_cols,
                              silo_name, treatment_time, silo_times,
                              anonymize_size, anonymize_weights) {
  ntimes <- length(silo_times)
  headers <- c("silo_name", "treatment_time", "time", "mean_outcome",
               "mean_outcome_residualized", "covariates", "date_format", "freq",
               "n")
  trends_data <- data.frame(matrix(ncol = length(headers), nrow = ntimes))
  colnames(trends_data) <- headers
  trends_data$silo_name <- rep(silo_name, ntimes)
  trends_data$treatment_time <- rep(treatment_time, ntimes)
  trends_data$time <- as.Date(silo_times, origin = "1970-01-01")
  trends_data$covariates <- rep(paste(covariates, collapse = ";"), ntimes)
  trends_data$date_format <- rep(diff_df$date_format[1], ntimes)
  trends_data$freq <- rep(diff_df$freq[1], ntimes)
  for (period in silo_times) {
    trends_data[trends_data$time == period, "mean_outcome"] <- mean(
      as.vector(
        silo_df[silo_df$time == period, ]$outcome
      )
    )
    w <- sum(silo_df$time == period)
    if (anonymize_weights == TRUE) {
      w <- max(c(anonymize_size,
                 anonymize_size * round(w / anonymize_size)))
    }
    trends_data[trends_data$time == period, "n"] <- w
  }
  if (!identical(covariate_cols, "none")) {
    for (period in silo_times) {
      x <- as.matrix(silo_df[silo_df$time == period, covariate_cols,
                             drop = FALSE])
      x <- .ensure_full_rank(x, protect = FALSE)
      y <- as.vector(silo_df[silo_df$time == period, ]$outcome)
      beta_hat <- .safe_solve(x, y)
      if (!all(is.na(beta_hat))) {
        resid <- y - x %*% beta_hat
        outcome_resid <- mean(resid)
      } else {
        outcome_resid <- NA
      }
      trends_data[trends_data$time == period,
                  "mean_outcome_residualized"] <- outcome_resid
    }
  } else {
    trends_data$mean_outcome_residualized <- rep(NA_real_, ntimes)
  }



  trends_data$time <- .parse_date_to_string(trends_data$time,
                                            trends_data$date_format[1])

  return(trends_data)
}