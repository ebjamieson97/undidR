#' @keywords internal
#' Converts character objects to date objects
.parse_string_to_date <- function(date_string, date_format) {

  # Check if each argument is of type 'character'
  if (!is.character(date_string)) {
    stop("`date_string` must be of type character.")
  }
  if (!is.character(date_format)) {
    stop("`date_format` must be of type character.")
  }

  # Process the "yyyy" case for as.Date()
  if (date_format == "yyyy" || date_format == "%Y") {
    if (nchar(date_string) != 4) {
      stop(paste("Expected a date format with 4 characters,",
                 "but found", nchar(date_string)))
    }
    date_string <- paste0("01/01/", date_string)
    date_format <- "dd/mm/yyyy"
  }

  # Process the c("mm/yyyy", "mm-yyyy", "mmyyyy") cases for as.Date()
  if (any(date_format %in% c("mm/yyyy", "mm-yyyy", "mmyyyy"))) {
    date_string <- gsub("[/-]", "", date_string)
    date_string <- paste0("01/", substr(date_string, 1, 2), "/",
                          substr(date_string, 3, 6))
    date_format <- "dd/mm/yyyy"
  }

  # Process the "yyyym00" case for as.Date()
  if (date_format == "yyyym00") {
    date_string <- tolower(date_string)
    date_string <- strsplit(date_string, "m")
    date_string_year <- date_string[[1]][1]
    date_string_month <- date_string[[1]][2]
    date_string <- paste0("01/", date_string_month, "/", date_string_year)
    date_format <- "dd/mm/yyyy"
  }

  # Process the "ddmonyyyy" case for as.Date()
  if (date_format == "ddmonyyyy") {
    date_string <- tolower(date_string)
    date_string_day <- substr(date_string, 1, 2)
    date_string_month <- .undid_env$month_dict[substr(date_string, 3, 5)]
    date_string_year <- substr(date_string, 6, 9)
    date_string <- paste0(date_string_day, "/", date_string_month, "/",
                          date_string_year)
    date_format <- "dd/mm/yyyy"
  }

  # Converts general date formats to R specific formatting
  if (date_format %in% .undid_env$date_formats_general) {
    date_format <- .undid_env$date_format_dict_to_r[date_format]
  } else if (!date_format %in% .undid_env$date_formats_r) {
    stop(paste("Please enter a valid date format.",
               "Call `undid_date_formats()` to see a list",
               "of valid date formats."))
  }
  result <- as.Date(date_string, format = date_format)
  if (is.na(result)) {
    stop(paste("Tried converting date string:", date_string, "to date object",
               "using date format of", date_format, "which resulted in `NA`."))
  }
  return(result)
}

#' @keywords internal
#' Converts a vector of strings to dates, parsing every distinct string once
.parse_dates <- function(strings, date_format) {
  strings <- as.character(strings)
  distinct <- unique(strings)
  dates <- vapply(distinct, .parse_string_to_date, numeric(1),
                  date_format = date_format)
  return(as.Date(unname(dates)[match(strings, distinct)],
                 origin = "1970-01-01"))
}

#' @keywords internal
#' Checks an argument that is one of several options
.check_option <- function(value, name, options) {
  value <- trimws(tolower(value[1]))
  if (!value %in% options) {
    stop(paste0("'", name, "' must be one of: ",
                paste(options, collapse = ", ")))
  }
  return(value)
}

#' @keywords internal
#' Converts date objects to character objects
.parse_date_to_string <- function(date, date_format) {
  if (date_format %in% .undid_env$date_formats_r) {
    date_string <- format(date, date_format)
  } else if (date_format %in% .undid_env$date_formats_general) {
    date_string <- format(date, .undid_env$date_format_dict_to_r[date_format])
  } else if (date_format == "yyyy") {
    date_string <- format(date, "%Y")
  } else if (date_format == "mm/yyyy") {
    date_string <- substr(format(date, "%d/%m/%Y"), 4, 10)
  } else if (date_format == "mm-yyyy") {
    date_string <- substr(format(date, "%d-%m-%Y"), 4, 10)
  } else if (date_format == "mmyyyy") {
    date_string <- substr(format(date, "%d%m%Y"), 3, 8)
  } else if (date_format == "yyyym00") {
    date_string <- format(date, "%Y/%m/%d")
    year <- substr(date_string, 1, 4)
    month <- as.character(as.integer(substr(date_string, 6, 7)))
    date_string <- paste0(year, "m", month)
  } else if (date_format == "ddmonyyyy") {
    date_string <- format(date, "%Y/%m/%d")
    year <- substr(date_string, 1, 4)
    month <- .undid_env$month_dict_reverse[as.integer(substr(date_string,
                                                             6, 7))]
    day <- as.character(substr(date_string, 9, 10))
    date_string <- paste0(day, month, year)
  }

  return(date_string)
}

#' @keywords internal
#' Returns `character()` for `covariates` if covariates is `NULL` or `FALSE`
.init_covariates_check <- function(covariates) {
  if (is.null(covariates) || identical(covariates, FALSE) ||
        all(trimws(covariates) == "")) {
    covariates <- character()
  }
  return(covariates)
}

#' @keywords internal
#' Parses the `factor` argument of `undid_stage_two()` into a character vector
#' of column names. Accepts `NULL`, a character vector (e.g.
#' `c("educ", "race")`), a formula (e.g. `~educ`, `~educ + race`, or
#' `~educ ~race`), or a list of character values and/or formulas (e.g.
#' `c(~educ, ~race)`). Every variable named in a formula is used.
.parse_factor_arg <- function(factor) {
  if (is.null(factor)) {
    return(character())
  }
  if (inherits(factor, "formula")) {
    return(all.vars(factor))
  }
  if (is.character(factor)) {
    return(factor)
  }
  if (is.list(factor)) {
    valid <- vapply(factor, function(x) {
      is.character(x) || inherits(x, "formula")
    }, logical(1))
    if (length(factor) > 0 && all(valid)) {
      return(unique(unlist(lapply(factor, .parse_factor_arg))))
    }
  }
  stop(paste("'factor' must be NULL, a character vector of column names",
             "(e.g. c(\"educ\", \"race\")), or formula(s)",
             "(e.g. ~educ + race or c(~educ, ~race))."))
}

#' @keywords internal
#' Treats empty or whitespace-only values in character and factor columns as
#' `NA`. All other values are left untouched (no trimming of whitespace).
#' Returns the updated data frame and the number of blank values found in each
#' affected column.
.blank_strings_to_na <- function(df) {
  n_blank <- integer()
  for (col_name in names(df)) {
    col <- df[[col_name]]
    if (is.character(col)) {
      blank <- !is.na(col) & grepl("^\\s*$", col)
    } else if (is.factor(col)) {
      blank <- !is.na(col) & grepl("^\\s*$", as.character(col))
    } else {
      next
    }
    if (any(blank)) {
      col[blank] <- NA
      df[[col_name]] <- col
      n_blank[col_name] <- sum(blank)
    }
  }
  return(list(df = df, n_blank = n_blank))
}

#' @keywords internal
#' Expands categorical covariates into dummy (0/1) columns.
#' Character and factor covariates, as well as any covariate named in
#' `factor_cols`, are replaced by one dummy column per category, omitting a
#' reference category. For factors, unused levels are dropped and the
#' reference is the lowest remaining level. For all other columns the
#' categories are ordered with `sort(method = "radix")` (which does not depend
#' on the locale) and the first is the reference.
#' Logical covariates are converted to 0/1. Covariates with only one category
#' are dropped with a warning. Returns the updated data frame and the names of
#' the covariate columns to use in the regressions.
.expand_covariates <- function(df, covariates, factor_cols = character()) {
  covariate_cols <- character()
  single_category <- character()
  for (cov in covariates) {
    col <- df[[cov]]
    is_categorical <- cov %in% factor_cols || is.character(col) ||
      is.factor(col)
    if (!is_categorical) {
      if (is.logical(col)) {
        df[[cov]] <- as.numeric(col)
      }
      covariate_cols <- c(covariate_cols, cov)
      next
    }

    if (is.factor(col)) {
      col <- droplevels(col)
      categories <- levels(col)
    } else {
      categories <- sort(unique(col), method = "radix")
    }
    df[[cov]] <- NULL
    if (length(categories) < 2) {
      single_category <- c(single_category, cov)
      next
    }

    # Name dummies `<covariate>_<category>`, avoiding clashes with any
    # existing column names
    existing <- names(df)
    all_names <- make.unique(c(existing, paste0(cov, "_", categories[-1])))
    dummy_names <- all_names[length(existing) + seq_len(length(categories) - 1)]
    for (k in seq_along(dummy_names)) {
      df[[dummy_names[k]]] <- as.numeric(col == categories[k + 1])
    }
    covariate_cols <- c(covariate_cols, dummy_names)
  }

  if (length(single_category) > 0) {
    warning(paste("The following covariates have only one category in this",
                  "silo and were dropped:",
                  paste(single_category, collapse = ", ")))
  }
  return(list(df = df, covariate_cols = covariate_cols))
}

#' @keywords internal
#' Returns positions of dashes or slashes in a date string
.get_dash_or_slash_positions <- function(date_string, dash_or_slash) {
  if (!dash_or_slash %in% c("-", "/")) {
    stop(paste("`dash_or_slash` must be either '-' or '/'. Got",
               dash_or_slash, "instead."))
  }
  if (!(is.character(date_string))) {
    stop(paste("`date_string` must be a character. Got a",
               typeof(date_string), "instead."))
  }
  return(as.integer(gregexpr(dash_or_slash, date_string)[[1]]))
}

#' @keywords internal
#' Checks for consistent use of slashes and dashes in date strings in `init_df`
.slash_or_dash_check <- function(slash_or_dash, sample_date, init_df) {
  expectation <- sum(.get_dash_or_slash_positions(sample_date,
                                                  slash_or_dash)) *
    nrow(init_df)

  position_matrix <- sapply(init_df$start_time,
                            .get_dash_or_slash_positions, slash_or_dash)
  if (sum(unlist(position_matrix)) != expectation) {
    stop("Date formats are not consistent across `start_time`.")
  }
  position_matrix <- sapply(init_df$end_time,
                            .get_dash_or_slash_positions, slash_or_dash)
  if (sum(unlist(position_matrix)) != expectation) {
    stop("Inconsistent date format found in `end_time`.")
  }
  treatments <- init_df[init_df$treatment_time != "control", "treatment_time"]
  position_matrix <- sapply(treatments, .get_dash_or_slash_positions,
                            slash_or_dash)
  expectation <- sum(.get_dash_or_slash_positions(sample_date,
                                                  slash_or_dash)) *
    length(treatments)

  if (sum(unlist(position_matrix)) != expectation) {
    stop("Inconsistent date format found in `treatment_time`.")
  }
}

#' @keywords internal
#' Checks for consistent date formats across the `init.csv`
.init_checks_date_format <- function(init_df) {
  # Months such as 2000m1 can be written with one or two digits
  for (column in c("start_time", "end_time", "treatment_time")) {
    init_df[[column]] <- sub("^([0-9]{4}m)([0-9])$", "\\10\\2", init_df[[column]])
  }
  sample_date <- init_df$start_time[1]
  ncharacters <- nchar(sample_date)
  if (any(nchar(init_df$start_time) != ncharacters) ||
        any(nchar(init_df$end_time) != ncharacters)) {
    stop("All dates must be inputted in the same format.")
  }
  non_control_treatments <- init_df[init_df$treatment_time != "control",
                                    "treatment_time"]
  if (any(nchar(non_control_treatments) != ncharacters)) {
    stop("Inconsistent date format found in `treatment_time`.")
  }
  dash_positions <- as.integer(gregexpr("-", sample_date)[[1]])
  slash_positions <- as.integer(gregexpr("/", sample_date)[[1]])
  if (any(dash_positions != -1) && any(slash_positions != -1)) {
    stop("Date format should have use only /'s or -'s, not both.")
  }
  if (all(dash_positions != -1)) {
    .slash_or_dash_check("-", sample_date, init_df)
  }
  if (all(slash_positions != -1)) {
    .slash_or_dash_check("/", sample_date, init_df)
  }
  if (all(dash_positions == -1) && all(slash_positions == -1)) {
    .slash_or_dash_check("/", sample_date, init_df)
  }
}

#' @keywords internal
#' Run `init.csv` logic checks to ensure required structure
.init_checks <- function(init_df) {

  # Check columns
  columns <- colnames(init_df)
  required_columns <- c("silo_name", "start_time", "end_time", "treatment_time")
  if (!all(required_columns %in% columns)) {
    stop(paste0("Columns `silo_name`, `start_time`, `end_time`, ",
                "and `treatment_time` must be present."))
  }
  if (length(columns) > 4) {
    if (length(columns) > 5) {
      stop("More than five columns found.")
    } else {
      if (columns[5] != "covariates") {
        stop("The fifth column should be `covariates`.")
      }
    }
  }

  if (length(unique(init_df$start_time)) > 1) {
    stop("`start_time` must be the same across silos.")
  }

  if (length(unique(init_df$end_time)) > 1) {
    stop("`end_time` must be the same across silos.")
  }

  # If there are any entries in treatment_time, one has to be control
  if (length(init_df$treatment_time) > 0 &&
        !"control" %in% init_df$treatment_time) {
    stop("`treatment_time` must have at least one \"control\" entry.")
  }

  # Check that there is more than one unique silo
  if (nrow(init_df) > 0) {
    if (length(unique(init_df$silo_name)) < 2) {
      stop("There must be at least two unique silos.")
    }
    repeated <- unique(init_df$silo_name[duplicated(init_df$silo_name)])
    if (length(repeated) > 0) {
      stop(paste("The following silos are listed more than once:",
                 paste(repeated, collapse = ", ")))
    }

    # Check that the start_time and end_time are written in the same date_format
    .init_checks_date_format(init_df)
  }
}

#' @keywords internal
#' Ensures that the start time is before the end time, and compares both with the
#' treatment times (in the column `treatment_date`). As in the didint packages,
#' silos that are treated from the start are left out, and silos that are
#' treated after the end are controls.
.check_treatment_dates <- function(init_df, date_format) {
  start <- init_df$start_time[1]
  end <- init_df$end_time[1]
  if (start >= end) {
    stop("Start times must be earlier than end times.")
  }
  as_string <- function(date) .parse_date_to_string(date, date_format)
  always <- !is.na(init_df$treatment_date) & init_df$treatment_date <= start
  if (any(always)) {
    warning(paste0("The following silos are treated at or before the start ",
                   "time (", as_string(start), "), so they have no period ",
                   "before treatment and cannot serve as controls. They are ",
                   "left out: ",
                   paste(init_df$silo_name[always], collapse = ", ")))
    init_df <- init_df[!always, ]
  }
  later <- !is.na(init_df$treatment_date) & init_df$treatment_date > end
  if (any(later)) {
    warning(paste0("The following silos are treated after the end time (",
                   as_string(end), "), so they are used as controls: ",
                   paste(init_df$silo_name[later], collapse = ", ")))
    init_df$treatment_date[later] <- NA
    init_df$treatment_time[later] <- "control"
  }
  if (all(is.na(init_df$treatment_date))) {
    stop("No silo is treated between the start time and the end time.")
  }
  return(init_df)
}

#' @keywords internal
#' Ensures filepath and filename are formatted properly
.filename_filepath_check <- function(filenames, filepath) {
  for (filename in filenames) {
    if (!is.character(filename)) {
      stop("Please enter a character value for the filename.")
    } else if (!endsWith(filename, ".csv")) {
      stop("Ensure the filename ends with .csv")
    }
  }
  if (!is.character(filepath)) {
    stop("Ensure the custom filepath is entered as a character value.")
  }
  filepath <- normalizePath(filepath, winslash = "/")
  if (!dir.exists(filepath) || !file.access(filepath, 2) == 0) {
    stop("The specified filepath does not exist or is not writable.")
  }
  return(filepath)
}

#' @keywords internal
#' Read in `diff_df` for the second stage and third stages
.read_diff_df <- function(diff_df_filepath, silo_name = NULL, stage = 3) {

  diff_df <- read.csv(diff_df_filepath, header = TRUE, sep = ",",
                      stringsAsFactors = FALSE)
  diff_df$silo_name <- as.character(diff_df$silo_name)
  date_format <- diff_df$date_format[1]

  if (stage == 2) {
    if (!silo_name %in% unique(diff_df$silo_name)) {
      stop(paste(silo_name, "not found in `diff_df$silo_name`.\n",
                 "Only the following silos were found:",
                 paste(unique(diff_df$silo_name), collapse = ", ")))
    }
    diff_df <- diff_df[diff_df$silo_name == silo_name, ]
  }

  diff_df$treat <- as.integer(diff_df$treat)
  if (!"implementation" %in% names(diff_df)) {
    diff_df$implementation <- rep("blended", nrow(diff_df))
  }
  parse <- function(strings) .parse_dates(strings, date_format)
  diff_df$start_time <- parse(diff_df$start_time)
  diff_df$end_time <- parse(diff_df$end_time)

  if (all(.undid_env$staggered_columns %in% names(diff_df))) {
    diff_df$gvar <- parse(diff_df$gvar)
    diff_df$diff_times_post <- parse(sub(";.*", "", diff_df$diff_times))
    diff_df$diff_times_pre <- parse(sub(".*;", "", diff_df$diff_times))
    diff_df$t <- parse(sub(".*;", "", diff_df$gt))
  } else if (all(.undid_env$common_columns %in% names(diff_df))) {
    diff_df$common_treatment_time <- parse(diff_df$common_treatment_time)
  } else {
    stop(paste("diff_df does not match any expected structure.",
               "Expected to find either:",
               "- staggered_adoption: 'silo_name', 'gvar', 'treat',",
               "                      'diff_times', 'gt', 'RI',",
               "                      'start_time', 'end_time', 'weights',",
               "                      'diff_estimate',",
               "                      'diff_var', 'diff_estimate_covariates',",
               "                      'diff_var_covariates', 'covariates',",
               "                      'date_format', 'freq', 'n', 'n_t',",
               "                      'anonymize_size",
               "",
               "- common_adoption: 'silo_name', 'treat',",
               "                   'common_treatment_time', 'start_time',",
               "                   'end_time', 'weights', 'diff_estimate',",
               "                   'diff_var', 'diff_estimate_covariates',",
               "                   'diff_var_covariates', 'covariates',",
               "                   'date_format', 'freq', 'n', 'n_t',",
               "                   'anonymize_size'",
               sep = "\n"))
  }

  rownames(diff_df) <- NULL

  # Do conversion from Julia missing to R NA if necessary
  numeric_cols <- c("diff_estimate", "diff_var", "diff_estimate_covariates",
                    "diff_var_covariates", "n", "n_t", "anonymize_size")
  for (col_name in numeric_cols) {
    diff_df[[col_name]][diff_df[[col_name]] %in% c("missing", "NA")] <- NA
    diff_df[[col_name]] <- as.numeric(diff_df[[col_name]])
  }

  return(diff_df)
}