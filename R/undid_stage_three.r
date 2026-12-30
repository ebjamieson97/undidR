#' Computes UNDID results
#'
#' Takes in the filled diff df and trends data CSV files of all silos and
#' computes the aggregate ATT and the subaggregate ATTs, with their standard
#' errors and p-values. The results can be plotted with [plot.UnDiDObj()].
#'
#' @details
#' **Staggered adoption.** For every treated silo r and every period t from its
#' treatment on, ATT(r,t) is the change in the silo's outcome since the period
#' before treatment, minus the average change of its control silos. The
#' subaggregate ATTs chosen with `agg` are averages of ATT(r,t)'s, and the
#' aggregate ATT is an average of the subaggregate ATTs. See Karim, Webb, Austin,
#' and Strumpf (2026) and Karim and Webb (2026).
#'
#' **Common adoption.** The aggregate ATT is the coefficient on the treatment
#' indicator in a regression of the time effects of every silo (from the trends
#' data CSV files) on silo and time fixed effects, weighted by the number of
#' observations of each silo and period. See Section 5.1 of Karim, Webb, Austin,
#' and Strumpf (2026). This is also used under staggered adoption if all silos
#' for which an ATT can be computed have the same treatment time.
#'
#' **Implementation.** `"blended"` uses the filled diff df CSV files, where the
#' effects of the covariates are estimated separately for every pair of periods.
#' `"region"` uses the trends data CSV files, where every silo has one effect per
#' covariate for all periods. Both are the same without covariates and under
#' common adoption. The results of `"region"` are those of the \pkg{didintR}
#' package with `ccc = "region"`.
#'
#' **Inference.** The jackknife leaves out one silo at a time and is centered at
#' the mean of the resulting estimates. It needs at least two treated and two
#' control silos. The randomization inference p-value is the share of assignments
#' of the treatment times (counting the actual one) with an estimate at least as
#' large as the actual estimate in absolute value (MacKinnon and Webb, 2020). It
#' is kernel-smoothed (Racine and MacKinnon, 2007) if there are few assignments.
#' The standard error of a single ATT(r,t) is not defined for `"hc2"`, `"hc3"`,
#' and `"hc4"`.
#'
#' @param dir_path A character specifying the filepath to the folder containing
#'  all of the filled diff df and trends data CSV files.
#' @param agg A character which specifies how the ATTs are aggregated in the
#'  case of staggered adoption. Defaults to `"cohort"`. The options and their
#'  subaggregate ATTs are:
#'  * `"cohort"`: one for each treatment time.
#'  * `"region"`: one for each treated silo.
#'  * `"simple"`: one for each treatment time and period.
#'  * `"rgt"`: one for each treated silo and period, i.e. the ATT(r,t)'s.
#'  * `"time"`: one for each number of periods since treatment.
#'  * `"calendar"`: one for each period.
#'  * `"policy"`: none, but one ATT for each policy (see `treated_policies`).
#'  * `"policy_cohort"`, `"policy_gt"`, `"policy_time"`, `"policy_calendar"`: one
#'    ATT for each policy, with the subaggregate ATTs of `"cohort"`, `"simple"`,
#'    `"time"`, and `"calendar"` within each policy.
#'
#'  Under common adoption, there are no subaggregate ATTs. The policy options
#'  then all give one ATT for each policy.
#' @param weights A string, determines which of the weighting methodologies
#'  should be used. Options are: `"none"`, `"diff"`, `"att"`, or `"both"`.
#'  Defaults to the choice made in [create_diff_df()], which is `"both"` unless
#'  another one was given. `"diff"` weights the control silos of each ATT(r,t) by
#'  their numbers of observations, `"att"` weights the ATT(r,t)'s by the numbers
#'  of treated observations, and `"both"` does both. Under common adoption, every
#'  option other than `"none"` weights by the number of observations of each silo
#'  and period.
#' @param covariates A logical value (either `TRUE` or `FALSE`) which specifies
#'  whether to use the estimates that adjust for the covariates. Defaults to
#'  `FALSE`.
#' @param omit A character vector of silos to omit. Defaults to `NULL`.
#' @param only A character vector of silos to include. Defaults to `NULL`.
#' @param notyet A logical value which declares if silos that are treated later
#'  should be used as controls before their treatment, in addition to the
#'  never-treated silos. Defaults to `FALSE`.
#' @param nperm Number of random permutations of treatment assignment to use
#'  when calculating the randomization inference p-value. Defaults to `999`. If
#'  there are fewer, all of them are used.
#' @param verbose A numeric value (or `NULL`) which toggles messages showing
#'  the progress of the randomization inference once every `verbose` iterations.
#'  Defaults to `500`. Only applies to staggered adoption.
#' @param check_anon_size A logical value, which if `TRUE` displays which
#'  silos enabled the `anonymize_weights` argument in stage two, and their
#'  respective `anonymize_size` values. Defaults to `FALSE`.
#' @param hc Specify which heteroskedasticity-consistent covariance matrix
#'  estimator (HCCME) should be used. Options are `0`, `1`, `2`, `3`, and
#'  `4` (or `"hc0"`, `"hc1"`, `"hc2"`, `"hc3"`, `"hc4"`). Defaults to `"hc1"`.
#' @param ri_kernel_cutoff The randomization inference p-values are
#'  kernel-smoothed if fewer than this number of permutations are used. Defaults
#'  to `99`. Use `NULL`, `FALSE` or `0` for no smoothing.
#' @param implementation Either `"blended"` or `"region"` (see Details). Defaults
#'  to `NULL`, which uses the choice made in [create_diff_df()] (the first one if
#'  both were chosen).
#' @param treated_policies For the policy options of `agg`: a vector with the
#'  policy of every treated silo, named by the silos, e.g.
#'  `c("71" = "A", "58" = "B")`.
#' @param combine_policies A logical value. For the policy options of `agg`,
#'  `TRUE` also computes a pooled ATT, the average of the ATTs of the policies.
#'  Defaults to `FALSE`.
#' @param policy_weighting The weights of the policies in the pooled ATT:
#'  `"equal"` (default), `"treated_obs"` (the numbers of treated observations),
#'  `"treated_cells"` (the numbers of ATT(r,t)'s), or `"treated_regions"` (the
#'  numbers of treated silos).
#'
#' @returns An UnDiDObj with S3 methods of `summary()`, `plot()`,
#'  `print()`, and `coef()`. It is a list with the aggregate results (`$agg`),
#'  the subaggregate results (`$sub`), the ATT(r,t)'s (`$att_rt`), the data that
#'  were used (`$diff` and `$trends`), and the settings (`$specs`).
#'
#' @examples
#'
#' # Execute `undid_stage_three()`
#' dir <- system.file("extdata/staggered", package = "undidR")
#' \donttest{
#'    # Recommended: nperm >= 399 for reasonable precision
#'    result <- undid_stage_three(dir, agg = "cohort", nperm = 399)
#'
#'    # View the summary of results
#'    summary(result)
#'
#'    # View the parallel trends plot
#'    plot(result)
#'
#'    # View the event study plot
#'    plot(result, event = TRUE)
#' }
#' @importFrom stats ave na.omit pnorm pt runif sd
#' @export
undid_stage_three <- function(dir_path, agg = "cohort", weights = NULL,
                              covariates = FALSE, notyet = FALSE,
                              nperm = 999, verbose = 500,
                              check_anon_size = FALSE, hc = "hc1",
                              only = NULL, omit = NULL, ri_kernel_cutoff = 99,
                              implementation = NULL, treated_policies = NULL,
                              combine_policies = FALSE,
                              policy_weighting = "equal") {

  # Check logical args
  args <- list(
    notyet = notyet,
    covariates = covariates,
    check_anon_size = check_anon_size,
    combine_policies = combine_policies
  )
  for (arg_name in names(args)) {
    args[[arg_name]] <- args[[arg_name]][1]
    if (!(args[[arg_name]] %in% c(TRUE, FALSE))) {
      stop(paste0("'", arg_name, "' must be either TRUE or FALSE."))
    }
  }
  notyet <- args$notyet
  covariates <- args$covariates
  combine_policies <- args$combine_policies

  # Check verbose
  if (!is.null(verbose) &&
        !(is.numeric(verbose) && length(verbose) == 1 && verbose >= 1)) {
    stop("'verbose' must be a number of at least 1 or NULL.")
  }

  agg <- .parse_agg(agg)
  ri_kernel_cutoff <- .parse_ri_kernel_cutoff(ri_kernel_cutoff)
  if (!is.null(implementation)) {
    implementation <- .check_option(implementation, "implementation",
                                    c("blended", "region"))
  }
  policy_weighting <- .check_option(
    policy_weighting, "policy_weighting",
    c("equal", "treated_obs", "treated_cells", "treated_regions")
  )
  if (!combine_policies && policy_weighting != "equal") {
    stop("'policy_weighting' only applies when 'combine_policies = TRUE'.")
  }

  # Check nperm
  nperm <- nperm[1]
  if (is.numeric(nperm)) {
    nperm <- round(nperm)
  } else {
    stop("'nperm' must be numeric.")
  }
  if (nperm < 1) {
    stop("'nperm' must be greater than 0.")
  }

  # Check hc arg
  hc <- hc[1]
  if (is.numeric(hc)) {
    if (!hc %in% seq(0, 4)) {
      stop("'hc' must be 0, 1, 2, 3, or 4.")
    }
    hc <- paste0("hc", hc)
  }
  hc_options <- c("hc0", "hc1", "hc2", "hc3", "hc4")
  if (!hc %in% hc_options) {
    stop(paste("'hc' must be one of", paste(hc_options, collapse = ", ")))
  }

  # Check only and omit
  if (!is.null(only) && !is.character(only)) {
    stop("'only' must be NULL or a character value.")
  }
  if (!is.null(omit) && !is.character(omit)) {
    stop("'omit' must be NULL or a character value.")
  }

  # Read in and combine the CSV files
  diff_df <- .combine_diff_data(dir_path)
  trends <- .combine_trends_data(dir_path, covariates)
  if (is.null(diff_df) && is.null(trends)) {
    stop(paste("No filled diff df or trends data CSV files found in:",
               dir_path))
  }
  treated_silos <- unique(c(diff_df$silo_name[diff_df$treat == 1],
                            trends$silo_name[!is.na(trends$treatment_date)]))
  silos <- unique(c(diff_df$silo_name, trends$silo_name))
  only <- .match_silos(only, "only", silos)
  omit <- .match_silos(omit, "omit", silos)
  if (!is.null(only)) {
    diff_df <- diff_df[diff_df$silo_name %in% only, ]
    trends <- trends[trends$silo_name %in% only, ]
  }
  if (!is.null(omit)) {
    diff_df <- diff_df[!diff_df$silo_name %in% omit, ]
    trends <- trends[!trends$silo_name %in% omit, ]
  }
  if (max(nrow(diff_df), nrow(trends)) == 0) {
    stop("No data remaining after applying 'only'/'omit' filters. ",
         "Check that the silo names match those in the data.")
  }
  if (!is.null(diff_df)) {
    diff_df <- diff_df[order(diff_df$gvar, diff_df$t), ]
  }

  # Which estimates of the silos to use. Under common adoption, there are only
  # the trends data.
  source <- if (is.null(trends)) diff_df else trends
  listed <- strsplit(na.omit(c(source$implementation, "blended"))[1],
                     ";")[[1]]
  if (is.null(implementation)) {
    implementation <- listed[1]
  }
  one_treatment_time <-
    length(unique(na.omit(trends$treatment_date))) <= 1
  use_trends <- is.null(diff_df) || implementation == "region"
  if (use_trends) {
    .check_trends(trends, covariates, dir_path)
    if (implementation == "blended" && !one_treatment_time) {
      stop(paste0("No filled diff df CSV files found in: ", dir_path,
                  "\nThey are needed for `implementation = \"blended\"`. ",
                  "`implementation = \"region\"` only needs the trends data."))
    }
  }

  .check_same_periods(trends)
  if (use_trends) {
    .warn_missing_files(diff_df, trends, "filled_diff_df", "trends_data")
  } else {
    .warn_missing_files(trends, diff_df, "trends_data", "filled_diff_df")
  }

  # Policies, and the weights that can be used
  by_policy <- .is_policy_agg(agg)
  policies <- .parse_policies(treated_policies, treated_silos, by_policy)
  pool <- if (by_policy && combine_policies) policy_weighting
  if (is.null(weights)) {
    # (trends data from earlier versions do not have the choice of stage one)
    weights <- na.omit(c(trends$weights, diff_df$weights))[1]
  }
  weights <- .check_option(weights, "weights",
                           c("none", "diff", "att", "both"))

  # The differences of the silos under staggered adoption
  prepared <- NULL
  if (!use_trends) {
    weights <- .available_weights(weights, diff_df)
    needed <- c("diff",
                if (weights %in% c("diff", "both")) "n",
                if (weights %in% c("att", "both") ||
                      identical(pool, "treated_obs")) "n_t")
    prepared <- .prepare_differences(.blended_differences(diff_df, covariates),
                                     notyet, needed)
  } else if (!one_treatment_time) {
    prepared <- .prepare_differences(.region_differences(trends), notyet,
                                     c("diff", "n", "n_t"))
  }
  # Treated silos without an ATT are left out. If this leaves a single treatment
  # time, it is common adoption, which needs the trends data.
  if (!is.null(prepared) && "lambda_covariates" %in% names(trends) &&
        length(unique(na.omit(prepared$treatment))) == 1) {
    trends <- trends[is.na(trends$treatment_date) |
                       trends$silo_name %in% names(prepared$treatment), ]
    .check_trends(trends, covariates, dir_path)
    prepared <- NULL
  }

  # Display anon size if requested
  if (args$check_anon_size) {
    .display_anon_size(source)
  }

  # Common adoption: one regression on the time effects of all silos
  if (is.null(prepared)) {
    if (notyet) {
      warning(
        "'notyet' arg is not applicable to common treatment time setting."
      )
      notyet <- FALSE
    }
    agg <- if (by_policy) "policy" else "none"
    cells <- .common_adoption_cells(trends, weights, policies)
    results <- .common_adoption_compute(trends, cells, by_policy, pool, nperm,
                                        hc, ri_kernel_cutoff)
  } else {
    if (agg == "none") {
      warning(paste("'agg' cannot be 'none' for staggered adoption.",
                    "Setting 'agg = cohort'."))
      agg <- "cohort"
    }
    results <- .staggered_compute(prepared, agg, weights, hc, notyet, nperm,
                                  ri_kernel_cutoff, verbose, policies, pool,
                                  source$date_format[1])
  }

  specs <- list(
    period = source$freq[1],
    start_date = NA_character_,
    end_date = NA_character_,
    nperm = results$nperm,
    notyet = notyet,
    covariates = if (covariates) {
      .used_covariates(source)
    } else {
      "none"
    },
    weighting = weights,
    hc = hc,
    agg = agg,
    adoption = if (is.null(prepared)) "common" else "staggered",
    implementation = implementation,
    combine_policies = !is.null(pool),
    policy_weighting = policy_weighting
  )
  dates <- if (is.null(trends)) {
    c(diff_df$start_time[1], diff_df$end_time[1])
  } else {
    range(trends$time)
  }
  specs[c("start_date", "end_date")] <- as.list(
    .parse_date_to_string(dates, source$date_format[1])
  )
  trends$var <- NULL
  out <- list(
    agg = results$agg, sub = results$sub, att_rt = results$att_rt,
    diff = if (!use_trends) diff_df, trends = trends, specs = specs,
    group_title = if (agg != "none") .agg_options[[agg]]$title
  )
  class(out) <- "UnDiDObj"
  return(out)
}

#' @keywords internal
#' Checks the `agg` argument
.parse_agg <- function(agg) {
  agg <- trimws(tolower(agg[1]))
  # Names used before version 4.0.0
  earlier <- c(g = "cohort", gt = "simple", silo = "region", sgt = "rgt")
  if (agg %in% names(earlier)) {
    agg <- earlier[[agg]]
  }
  if (agg == "none") {
    return(agg)
  }
  return(.check_option(agg, "agg", names(.agg_options)))
}

#' @keywords internal
#' The silos in `only` or `omit`, with a warning about names that are not in the
#' data
.match_silos <- function(names, argument, silos) {
  if (is.null(names)) {
    return(NULL)
  }
  names <- enc2utf8(trimws(names))
  unknown <- setdiff(names, silos)
  if (length(unknown) > 0) {
    warning(paste0("The following names in '", argument, "' are not silos in ",
                   "the data: ", paste(unknown, collapse = ", ")))
  }
  return(names)
}

#' @keywords internal
#' The policy of every treated silo, as a vector named by the silos. Without
#' `treated_policies` all have the same policy.
.parse_policies <- function(treated_policies, treated_silos, by_policy) {
  policies <- structure(rep("1", length(treated_silos)), names = treated_silos)
  if (is.null(treated_policies) || !by_policy) {
    return(policies)
  }
  given <- names(treated_policies)
  if (!is.null(given)) given <- enc2utf8(trimws(given))
  if (is.null(given) || any(given == "") || anyDuplicated(given) > 0) {
    stop(paste("'treated_policies' must have one policy per treated silo,",
               "named by the silos, e.g. c(\"71\" = \"A\", \"58\" = \"B\")."))
  }
  labels <- enc2utf8(trimws(as.character(treated_policies)))
  unknown <- setdiff(given, treated_silos)
  if (length(unknown) > 0) {
    stop(paste("'treated_policies' names silos that are not treated silos in",
               "the data:", paste(unknown, collapse = ", ")))
  }
  policies[] <- labels[match(treated_silos, given)]
  without <- is.na(policies) | policies == ""
  if (any(without)) {
    stop(paste("'treated_policies' has no policy for the following treated",
               "silos:", paste(treated_silos[without], collapse = ", ")))
  }
  return(policies)
}

#' @keywords internal
#' Checks that the trends data have what the estimates need
.check_trends <- function(trends, covariates, dir_path) {
  if (is.null(trends) || !"lambda_covariates" %in% names(trends)) {
    stop(paste0("The trends data CSV files in ", dir_path, " are missing or ",
                "come from an earlier version of undidR.\nThe silos need to ",
                "run `undid_stage_two()` with this version."))
  }
  if (covariates) {
    has_lambda <- unique(trends$silo_name[!is.na(trends$lambda_covariates)])
    without <- setdiff(trends$silo_name, has_lambda)
    if (length(without) > 0) {
      stop(paste("No values of `lambda_covariates` found in the trends data",
                 "of:", paste(without, collapse = ", "),
                 "\nThese silos need to run `undid_stage_two()` with",
                 "covariates, or set `covariates = FALSE`."))
    }
  }
  treated <- na.omit(unique(trends$treatment_date))
  if (!all(treated %in% trends$time)) {
    stop(paste("No period in the trends data CSV files starts at the treatment",
               "time.\nRerun `undid_stage_two()` with this version of undidR."))
  }
}

#' @keywords internal
#' Stops if the files of some silos were made with another `empty_diff_df.csv`
#' than those of the others. Files made with the same one have the same length
#' of a period, and the same periods between the first and the last one that
#' they share. Files from earlier versions are not compared.
.check_same_periods <- function(trends) {
  if (is.null(trends) || !"implementation" %in% names(trends)) {
    return(invisible(NULL))
  }
  trends <- trends[!is.na(trends$implementation), ]
  if (nrow(trends) == 0) {
    return(invisible(NULL))
  }
  silos <- unique(trends$silo_name)
  rows <- lapply(silos, function(silo) trends[trends$silo_name == silo, ])
  freq <- vapply(rows, function(df) df$freq[1], "")
  times <- lapply(rows, function(df) sort(unique(df$time)))

  # The most common periods are the usual ones
  keys <- paste(freq, vapply(times, paste, "", collapse = " "))
  usual <- which.max(table(keys)[keys])
  different <- vapply(seq_along(silos), function(i) {
    first <- max(times[[i]][1], times[[usual]][1])
    last <- min(max(times[[i]]), max(times[[usual]]))
    shared <- lapply(times[c(i, usual)], function(t) t[t >= first & t <= last])
    freq[i] != freq[usual] || !identical(shared[[1]], shared[[2]])
  }, logical(1))
  if (any(different)) {
    stop(paste0("The files of the following silos were made with another ",
                "`empty_diff_df.csv` than those of the other silos, as they ",
                "have other periods: ",
                paste(silos[different], collapse = ", "),
                ". All silos need to run `undid_stage_two()` with the same ",
                "`empty_diff_df.csv`."))
  }
}

#' @keywords internal
#' Warns about silos that have only one of the two kinds of files, and not the
#' one that is used
.warn_missing_files <- function(df, used, name, used_name) {
  absent <- setdiff(df$silo_name, used$silo_name)
  if (length(absent) > 0) {
    warning(paste0("The following silos have a ", name, " CSV file but no ",
                   used_name, " CSV file in the folder, so they are left out: ",
                   paste(absent, collapse = ", ")))
  }
}

#' @keywords internal
#' The covariates, from a silo that ran stage two with covariates
.used_covariates <- function(source) {
  listed <- setdiff(source$covariates, c("none", NA))
  if (length(listed) == 0) {
    return("none")
  }
  return(paste(strsplit(listed[1], ";")[[1]], collapse = ", "))
}

#' @keywords internal
#' The weights that can be used given which numbers of observations are in the
#' filled diff df CSV files
.available_weights <- function(weights, diff_df) {
  levels <- list(none = character(), diff = "n", att = "n_t",
                 both = c("n", "n_t"))
  has <- c("n", "n_t")[c(!all(is.na(diff_df$n)), !all(is.na(diff_df$n_t)))]
  possible <- intersect(levels[[weights]], has)
  chosen <- names(levels)[vapply(levels, identical, logical(1), possible)]
  if (chosen != weights) {
    warning(paste0("Selected weights require values for ",
                   paste(setdiff(levels[[weights]], has), collapse = " and "),
                   " but all of these are missing. Setting `weights = \"",
                   chosen, "\"`."))
  }
  return(chosen)
}

#' @keywords internal
#' Prints the anonymize_size of each silo
.display_anon_size <- function(diff_df) {
  display_anon <- unique(diff_df[, c("silo_name", "anonymize_size")])
  message("Displaying each silo's choice of anonymize_size:\n")
  print(display_anon)
}

#' @title Print method for \code{UnDiDObj}
#'
#' @param x A \code{UnDiDObj} object.
#' @param level Specify either `"agg"` or `"sub"` to view the aggregate
#'   or sub-aggregate results.
#' @param ... other arguments
#' @export
print.UnDiDObj <- function(x, level = c("agg", "sub"), ...) {
  level <- match.arg(level)
  cat("\n")
  cat(sprintf("  Weighting: %s\n", x$specs$weighting))
  cat(sprintf("  Covariates: %s\n", x$specs$covariates))
  cat(sprintf("  Aggregation: %s\n\n", x$specs$agg))
  if (level == "agg") {
    if (is.null(x$agg$policy)) {
      cat(sprintf("  Aggregate ATT:  %.4f\n", x$agg$att[1]))
    } else {
      cat("  ATT by policy:\n")
      cat(sprintf("  %s:  %.4f\n", x$agg$policy, x$agg$att), sep = "")
    }
    if (!is.null(x$sub)) {
      cat(
        sprintf(
          "\n(%d sub-aggregate estimates available via print(., level='sub'))\n",
          nrow(x$sub)
        )
      )
    }
  } else {
    if (is.null(x$sub)) {
      cat("No sub-aggregate estimates available.\n")
    } else {
      cat("Sub-Aggregate ATTs:\n")
      cat("-------------------\n")
      sub_print <- data.frame(
        Group = x$sub$group,
        ATT = sprintf("%.4f", x$sub$att),
        stringsAsFactors = FALSE
      )
      names(sub_print)[1] <- x$group_title
      print(sub_print, row.names = FALSE, right = TRUE)
    }
  }
  invisible(x)
}

#' @title Summary method for \code{UnDiDObj}
#'
#' @param object A \code{UnDiDObj} object
#' @param level Specify either `"agg"`, `"sub"`, or `"all"`, to view the
#'   results at the aggregate level, the sub-aggregate level, or to view
#'   both simultaneously.
#' @param ... other arguments
#' @export
summary.UnDiDObj <- function(object, level = c("all", "agg", "sub"), ...) {
  level <- match.arg(level)
  if (level == "all") {
    level <- c("agg", "sub")
  }
  cat("\n")
  cat(sprintf("  Weighting: %s\n", object$specs$weighting))
  cat(sprintf("  Aggregation: %s\n", object$specs$agg))
  cat(sprintf("  Adoption: %s\n", object$specs$adoption))
  cat(sprintf("  Not-yet-treated: %s\n", object$specs$notyet))
  cat(sprintf("  Covariates: %s\n", object$specs$covariates))
  cat(sprintf("  Implementation: %s\n", object$specs$implementation))
  cat(sprintf("  HCCME: %s\n", object$specs$hc))
  cat(sprintf("  Period Length: %s\n", object$specs$period))
  cat(sprintf("  First Period: %s\n", object$specs$start_date))
  cat(sprintf("  Last Period: %s\n", object$specs$end_date))
  cat(sprintf("  Permutations: %d\n\n", object$specs$nperm))

  if ("agg" %in% level) {
    agg_display <- object$agg
    titles <- c(policy = "Policy", att = "ATT", se = "Std. Error",
                pval = "p-value", ri_pval = "RI p-value",
                jknife_se = "Jackknife SE", jknife_pval = "Jackknife p-value",
                policy_weight = "Weight")
    names(agg_display) <- titles[names(agg_display)]
    cat("Aggregate Results:\n")
    print(agg_display, row.names = FALSE, right = TRUE)
    cat("\n")
  }

  if ("sub" %in% level) {
    if (is.null(object$sub)) {
      cat("No sub-aggregate estimates available.\n")
    } else {
      cat("Subaggregate Results:\n")
      # Print header
      width <- max(20, nchar(c(object$group_title, object$sub$group)))
      cat(sprintf("%-*s %10s %10s %10s %10s %10s %10s %10s\n", width,
                  object$group_title, "ATT", "SE", "p-value",
                  "RI p-val", "JK SE", "JK p-val", "Weight"))
      cat(strrep("-", width + 77), "\n")
      # Print out sub-agg results
      cat(sprintf("%-*s %10.4f %10.4f %10.4f %10.4f %10.4f %10.4f %10.4f\n",
                  width, as.character(object$sub$group), object$sub$att,
                  object$sub$se, object$sub$pval, object$sub$ri_pval,
                  object$sub$jknife_se, object$sub$jknife_pval,
                  object$sub$weights), sep = "")
    }
  }
  invisible(object)
}

#' @title Extract coefficients from \code{UnDiDObj}
#'
#' @param object A \code{UnDiDObj} object
#' @param level Specify either `"agg"` or `"sub"` to view the aggregate
#'   or sub-aggregate results.
#' @param ... other arguments
#' @return The aggregate ATT (one per policy for the policy aggregations), or a
#'   data frame of the sub-aggregate ATTs
#' @export
coef.UnDiDObj <- function(object, level = c("agg", "sub"), ...) {
  level <- match.arg(level)
  if (level == "agg") {
    if (is.null(object$agg$policy)) {
      return(object$agg$att)
    }
    return(structure(object$agg$att, names = object$agg$policy))
  } else {
    if (is.null(object$sub)) {
      cat("No sub-aggregate estimates available.\n")
      return(NULL)
    } else {
      return(data.frame(Group = object$sub$group,
                        ATT = object$sub$att))
    }
  }
}

#' @keywords internal
#' Return a combined dataframe of all filled_diff_df csv files from a folder.
#' Files for common adoption, which earlier versions wrote, are left out.
#' Returns `NULL` if there are no others.
.combine_diff_data <- function(dir_path) {

  files <- list.files(dir_path,
                      pattern = "^filled_diff_df_.*\\.csv$", full.names = TRUE)
  diff_dfs <- lapply(files, .read_diff_df)
  is_common <- vapply(diff_dfs, function(diff_df) {
    "common_treatment_time" %in% names(diff_df)
  }, logical(1))
  .check_repeated_silos(diff_dfs[!is_common], files[!is_common])

  return(.bind_rows(diff_dfs[!is_common]))
}

#' @keywords internal
#' Combines data frames, with `NA` for the columns that some do not have, as is
#' the case for files from earlier versions
.bind_rows <- function(data_frames) {
  columns <- unique(unlist(lapply(data_frames, names)))
  return(do.call(rbind, lapply(data_frames, function(df) {
    df[setdiff(columns, names(df))] <- NA
    df[columns]
  })))
}

#' @keywords internal
# Combines trends data
.combine_trends_data <- function(dir_path, covariates) {

  files <- list.files(dir_path,
                      pattern = "^trends_data_.*\\.csv$", full.names = TRUE)
  if (length(files) == 0) return(NULL)

  trends <- lapply(files, .read_csv)
  for (i in seq_along(files)) {
    .check_columns(trends[[i]], c("silo_name", "treatment_time", "time",
                                  "mean_outcome", "covariates", "date_format",
                                  "freq", "n"), files[i], "trends data")
  }
  .check_repeated_silos(trends, files)
  trends <- .bind_rows(trends)
  date_format <- .parse_date_format(trends$date_format[1])
  trends$time_label <- trends$time
  trends$time <- .parse_dates(trends$time, date_format)
  treated <- trends$treatment_time != "control"
  trends$treatment_date <- as.Date(NA)
  trends$treatment_date[treated] <- .parse_dates(trends$treatment_time[treated],
                                                 date_format)

  trends <- .as_numbers(trends, c("n", "mean_outcome", "lambda_covariates",
                                  "mean_outcome_residualized", "diff_var",
                                  "diff_var_covariates", "anonymize_size"))

  # The silos' time effects, and the variance of their differences. Files from
  # earlier versions only have `mean_outcome_residualized`, which is only used
  # in plots.
  trends$y <- if (!covariates) {
    trends$mean_outcome
  } else if ("lambda_covariates" %in% names(trends)) {
    trends$lambda_covariates
  } else {
    trends$mean_outcome_residualized
  }
  var <- trends[[if (covariates) "diff_var_covariates" else "diff_var"]]
  trends$var <- if (is.null(var)) NA_real_ else var

  # Convert time to period index
  ordered_t <- sort(unique(trends$time))
  trends$period <- match(trends$time, ordered_t)
  trends$time_since_treatment <- trends$period -
    match(trends$treatment_date, ordered_t)

  return(trends)
}
