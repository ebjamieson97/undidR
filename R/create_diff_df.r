#' Creates the `empty_diff_df.csv`
#'
#' Creates the `empty_diff_df.csv` which lists all of the differences that
#' need to calculated at each silo in order to compute the aggregate ATT.
#' The `empty_diff_df.csv` is then to be sent out to each silo to be filled out.
#'
#' @details Ensure that dates in the `init.csv` are entered consistently
#' in the same date format. Call [undid_date_formats()] to see a list of valid
#' date formats. Covariates specified when calling `create_diff_df()` will
#' override any covariates specified in the `init.csv`.
#'
#' With `implementation = "blended"`, every silo estimates each difference from
#' the two periods that it compares, so the effects of the covariates are
#' estimated again for every pair of periods. With `implementation = "region"`,
#' every silo estimates one effect per covariate from all of its periods. The
#' results are then the same as those of the \pkg{didintR} package with
#' `ccc = "region"`. For `"region"`, [undid_stage_two()] only creates the trends
#' data CSV file, and no filled diff df CSV file, unless `"blended"` is chosen as
#' well. The two are the same without covariates and under common adoption. If
#' both are chosen, [undid_stage_three()] uses the first one by default.
#'
#' The periods start at `start_time` and have the length given by `freq` and
#' `freq_multiplier`. Observations after `end_time` are not used. A year such as
#' `2000` stands for January 1 of that year, so if the silos have dates within
#' the last year, `end_time` should be written with a day, such as `2000-12-31`.
#' If a treatment time falls inside a period, the observations from the treatment
#' time on belong to the next period, which is then the first treated period.
#'
#' Silos that are treated at or before `start_time` are left out, and silos that
#' are treated after `end_time` are used as controls, both with a warning.
#'
#' @param init_filepath A character filepath to the `init.csv`.
#' @param date_format A character specifying the date format used in the
#'  `init.csv`. Call [undid_date_formats()] to see a list of valid date formats.
#' @param freq A character indicating the length of the time periods to be used
#'  when computing the differences in mean outcomes between periods at each
#'  silo. Options are: `"yearly"`, `"monthly"`, `"weekly"`, or `"daily"`.
#' @param covariates A character vector specifying covariates to be considered
#'  at each silo. If `FALSE` (default) uses the covariates in the column
#'  `covariates` of the `init.csv`, separated by semicolons.
#' @param freq_multiplier A numeric value or `FALSE` (default).
#'  Specify if the frequency should be multiplied by a positive integer.
#' @param weights A character indicating the weighting to use. The options are
#'  `"none"`, `"diff"`, `"att"`, and `"both"`. The options reflect the levels at
#'   which weights are applied. `"diff"` uses weights based off of the number
#'   of observations (treated and untreated) when calculating the subaggregate
#'   ATTs. `"att"` uses weights based off of the number of treated observations
#'   associated with each subaggregate ATT when calculating the aggregate ATT.
#'   `"both"` applies weighting at both levels, and `"none"` does not use
#'   weights at all. Defaults to `"both"`.
#' @param filename A character filename for the created CSV file. Defaults to
#'  `"empty_diff_df.csv"`
#' @param filepath Filepath to save the CSV file. Defaults to `tempdir()`.
#' @param implementation A character (vector) specifying how the silos adjust
#'  for the covariates: `"blended"` (default), `"region"`, or both
#'  (`c("blended", "region")` or `"both"`). See Details.
#'
#' @returns A data frame detailing the silo and time combinations for which
#'  differences must be calculated in order to compute the aggregate ATT. A
#'  CSV copy is saved to the specified directory which is then to be sent out
#'  to each silo.
#'
#' @examples
#' file_path <- system.file("extdata/staggered", "init.csv",
#'                          package = "undidR")
#' create_diff_df(
#'   init_filepath = file_path,
#'   date_format = "yyyy",
#'   freq = "yearly"
#' )
#' unlink(file.path(tempdir(), "empty_diff_df.csv"))
#' @importFrom utils read.csv write.csv
#' @export
create_diff_df <- function(init_filepath, date_format, freq, covariates = FALSE,
                           freq_multiplier = FALSE, weights = "both",
                           filename = "empty_diff_df.csv",
                           filepath = tempdir(),
                           implementation = "blended") {

  # Run filepaths and filename checks
  filepath <- .filename_filepath_check(filename, filepath)
  implementation <- .parse_implementation(implementation)
  weights <- .check_option(weights, "weights",
                           c("none", "diff", "att", "both"))

  # Force freq and general date formats to lowercase
  freq <- trimws(tolower(freq))
  date_format <- .parse_date_format(date_format)

  # Read in the init.csv, ensure everything is a string
  init_df <- .read_csv(init_filepath)
  .check_init_columns(init_df)
  init_df$treatment_time <- tolower(init_df$treatment_time)

  # Run init logic checks
  .init_checks(init_df)

  # Convert the columns with dates to date objects (`NA` for control silos)
  if (length(unique(init_df$treatment_time)) < 2) {
    stop("Only one unique `treatment_time` value found (including controls).")
  }
  init_df$start_time <- .parse_dates(init_df$start_time, date_format)
  init_df$end_time <- .parse_dates(init_df$end_time, date_format)
  init_df$treatment_date <- as.Date(NA)
  treated <- init_df$treatment_time != "control"
  init_df$treatment_date[treated] <- .parse_dates(
    init_df$treatment_time[treated], date_format
  )
  init_df <- .check_treatment_dates(init_df, date_format)
  treated <- !is.na(init_df$treatment_date)

  # Process freq_multiplier and freq
  freq_string <- .parse_freq_freq_multiplier(freq, freq_multiplier)

  # The periods, and the period from which every silo is treated
  periods <- .analysis_periods(init_df$start_time[1], init_df$end_time[1],
                               freq_string, init_df$treatment_date[treated])
  init_df$gvar <- .match_treatment_times(init_df$treatment_date,
                                         periods$starts)
  .warn_shared_period(init_df[treated, ])

  # Under common adoption, every treated silo is treated in the same period
  common_adoption <- length(unique(init_df$gvar[treated])) == 1
  diff_df <- if (common_adoption) {
    .create_common_diff_df(init_df, date_format)
  } else {
    .create_staggered_diff_df(init_df, date_format, periods$starts)
  }

  # Add the diff_estimate columns, weights (and n & n_t), anon_size
  nrows <- nrow(diff_df)
  diff_df$diff_estimate <- rep(NA_real_, nrows)
  diff_df$diff_var <- rep(NA_real_, nrows)
  diff_df$diff_estimate_covariates <- rep(NA_real_, nrows)
  diff_df$diff_var_covariates <- rep(NA_real_, nrows)
  diff_df$weights <- rep(weights, nrows)
  diff_df$implementation <- rep(implementation, nrows)
  diff_df$n <- rep(NA, nrows)
  diff_df$n_t <- rep(NA, nrows)
  diff_df$anonymize_size <- rep(NA, nrows)

  # Add the covariates if they exist
  if (identical(covariates, FALSE)) {
    if ("covariates" %in% colnames(init_df)) {
      covariates <- .covariate_list(init_df[, "covariates"][1])
    }
    if (is.na(covariates) || identical(covariates, FALSE)) {
      covariates <- "none"
    }
  } else {
    covariates <- paste(covariates, collapse = ";")
  }
  diff_df$covariates <- rep(covariates, nrows)

  # Note date_format and freq info
  if (date_format %in% .undid_env$date_formats_r) {
    date_format <- .undid_env$date_format_dict_from_r[date_format]
  }
  diff_df$date_format <- rep(date_format, nrows)
  diff_df$freq <- rep(freq_string, nrows)

  # Re-organize columns
  if (common_adoption) {
    diff_df <- diff_df[, c("silo_name", "treat", "common_treatment_time",
                           "start_time", "end_time", "weights",
                           "diff_estimate", "diff_var",
                           "diff_estimate_covariates", "diff_var_covariates",
                           "covariates", "date_format", "freq",
                           "n", "n_t", "anonymize_size", "implementation")]
  } else {
    diff_df <- diff_df[, c("silo_name", "gvar", "treat", "diff_times",
                           "gt", "RI", "start_time", "end_time",
                           "weights", "diff_estimate", "diff_var",
                           "diff_estimate_covariates", "diff_var_covariates",
                           "covariates", "date_format", "freq",
                           "n", "n_t", "anonymize_size", "treatment_times",
                           "implementation")]
  }

  full_path <- file.path(filepath, filename)
  # Save as csv, print filepath, return dataframe
  .write_csv(diff_df, full_path)
  message(filename, " saved to: ", full_path)
  rownames(diff_df) <- NULL
  return(diff_df)

}

#' @keywords internal
# Process freq and freq_multiplier for create_diff_df
.parse_freq_freq_multiplier <- function(freq, freq_multiplier) {
  # Process freq_multiplier and freq
  if (!freq %in% names(.undid_env$freq_map)) {
    stop("Choose: `\"yearly\"`, `\"monthly\"`, `\"weekly\"`, or `\"daily\"`.")
  } else {
    freq <- .undid_env$freq_map[[freq]]
  }
  if (freq_multiplier == FALSE) {
    freq_multiplier <- "1"
  } else if (is.numeric(freq_multiplier)) {
    freq_multiplier <- as.character(as.integer(freq_multiplier))
    if (as.integer(freq_multiplier) < 1) {
      stop("Ensure `freq_multiplier` is set to `FALSE` or a positive integer.")
    }
    freq <- paste0(freq, "s")
  } else {
    stop("Ensure `freq_multiplier` is set to `FALSE` or a positive integer.")
  }
  freq_string <- paste0(freq_multiplier, " ", freq)
  return(freq_string)
}

#' @keywords internal
#' The covariates in an `init.csv`, which can be separated by semicolons or by
#' commas, in the form \"a;b\"
.covariate_list <- function(text) {
  separator <- if (grepl(";", text)) ";" else ","
  covariates <- trimws(strsplit(text, separator)[[1]])
  covariates <- covariates[!is.na(covariates) & covariates != ""]
  if (length(covariates) == 0) {
    return(NA_character_)
  }
  return(paste(covariates, collapse = ";"))
}

#' @keywords internal
#' Processes the `implementation` argument into the form that is written to the
#' CSV file, in which several options are separated by semicolons
.parse_implementation <- function(implementation) {
  options <- c("blended", "region")
  if (!is.character(implementation) || length(implementation) == 0) {
    implementation <- NA
  }
  implementation <- unique(trimws(tolower(implementation)))
  if (identical(implementation, "both") || identical(implementation, "all")) {
    implementation <- options
  }
  if (!all(implementation %in% options)) {
    stop("'implementation' must be \"blended\", \"region\", or both.")
  }
  return(paste(implementation, collapse = ";"))
}

#' @keywords internal
#' Warns if two silos are treated at different times within the same period
.warn_shared_period <- function(treated_df) {
  first <- vapply(as.character(treated_df$gvar), function(g) {
    min(as.numeric(treated_df$treatment_date)[treated_df$gvar == as.Date(g)])
  }, numeric(1))
  later <- as.numeric(treated_df$treatment_date) > first
  if (any(later)) {
    warning(paste0(
      "THE ESTIMATES MAY BE BIASED: the following silos are treated later ",
      "than another silo within the same period, so their observations from ",
      "between the two treatment times count as treated: ",
      paste(treated_df$silo_name[later], collapse = ", "),
      ". Use a shorter period length (`freq`) that keeps these treatment ",
      "times apart."
    ))
  }
}

#' @keywords internal
# Create empty_diff_df.csv for common treatment time
.create_common_diff_df <- function(init_df, date_format) {
  treated <- init_df$treatment_time != "control"
  as_string <- function(date) .parse_date_to_string(date, date_format)
  return(data.frame(
    silo_name = init_df$silo_name, treat = as.numeric(treated),
    common_treatment_time = as_string(min(init_df$treatment_date[treated])),
    start_time = as_string(init_df$start_time),
    end_time = as_string(init_df$end_time)
  ))
}

#' @keywords internal
#' Create empty_diff_df.csv for staggered adoption. Every silo needs the change
#' in its outcome between every period t from a treatment time g on and the
#' period before g. The rows with `RI = 1` are differences of treated silos for
#' the treatment times of other silos. They are used for the randomization
#' inference and, with `notyet`, for the silo's part as a control.
.create_staggered_diff_df <- function(init_df, date_format, starts) {
  as_string <- function(date) .parse_date_to_string(date, date_format)
  treatment_periods <- sort(unique(init_df$gvar))
  cells <- do.call(rbind, lapply(match(treatment_periods, starts),
                                 function(g) {
    data.frame(gvar = starts[g], t = starts[g:length(starts)],
               pre = starts[g - 1])
  }))

  # The rows of one silo for the treatment times `gvars`
  silo_rows <- function(silo, gvars, treat, ri) {
    rows <- cells[cells$gvar %in% gvars, ]
    data.frame(silo_name = silo, gvar = rows$gvar, treat = treat,
               diff_times = paste(as_string(rows$t), as_string(rows$pre),
                                  sep = ";"),
               gt = paste(as_string(rows$gvar), as_string(rows$t), sep = ";"),
               RI = ri)
  }
  treated <- !is.na(init_df$gvar)
  own <- do.call(rbind, lapply(seq_len(nrow(init_df)), function(i) {
    if (treated[i]) {
      silo_rows(init_df$silo_name[i], init_df$gvar[i], "1", 0)
    } else {
      silo_rows(init_df$silo_name[i], treatment_periods, "0", 0)
    }
  }))
  own <- own[order(own$gvar), ]
  other <- do.call(rbind, lapply(which(treated), function(i) {
    silo_rows(init_df$silo_name[i],
              treatment_periods[treatment_periods != init_df$gvar[i]], "-1", 1)
  }))
  diff_df <- rbind(own, other)
  diff_df$gvar <- as_string(diff_df$gvar)
  diff_df$start_time <- as_string(init_df$start_time[1])
  diff_df$end_time <- as_string(init_df$end_time[1])
  diff_df$treatment_times <- paste(
    as_string(sort(unique(init_df$treatment_date))), collapse = ";"
  )
  return(diff_df)
}
