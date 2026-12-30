# The periods of the analysis, and which period every date belongs to.
#
# The periods start at `start_time` and follow each other in steps of `freq`.
# A treatment time belongs to the first period that starts at or after it. An
# observation belongs to the last period that starts at or before its date,
# unless a treatment time falls between the start of that period and its date:
# it then belongs to the next period. No period therefore mixes observations
# from before and after a treatment time. These are the rules of the didint
# packages, so that both give the same periods.

#' @keywords internal
#' Splits a frequency such as "2 years" into a number and a unit
.parse_freq_string <- function(freq) {
  parts <- strsplit(trimws(freq), "\\s+")[[1]]
  return(list(value = as.integer(parts[1]), unit = sub("s$", "", parts[2])))
}

#' @keywords internal
#' Is a date the last day of its month?
.is_month_end <- function(date) {
  format(date + 1, "%d") == "01"
}

#' @keywords internal
#' Dates from `start` to `end` in steps of `freq`. A step of months or years
#' that lands on a day that the month does not have goes to its last day. With
#' `month_ends` it always goes to the last day of the month.
.period_grid <- function(start, freq, end, month_ends = FALSE) {
  if (freq$unit %in% c("day", "week")) {
    step <- freq$value * if (freq$unit == "week") 7 else 1
    return(seq.Date(start, end, by = step))
  }
  first <- as.POSIXlt(start)
  last <- as.POSIXlt(end)
  step <- freq$value * if (freq$unit == "year") 12 else 1
  n_months <- (last$year - first$year) * 12 + last$mon - first$mon
  months <- first$year * 12 + first$mon + seq(0, n_months, by = step)
  first_of_month <- function(months) {
    as.Date(paste(1900 + months %/% 12, months %% 12 + 1, 1, sep = "-"))
  }
  days <- as.numeric(first_of_month(months + 1) - first_of_month(months))
  day <- if (month_ends) 31 else first$mday
  grid <- first_of_month(months) + pmin(day, days) - 1
  return(grid[grid <= end])
}

#' @keywords internal
#' The start dates of the periods, and the first date after the last of them
#' (`limit`). The last period is the one that contains `end`. A treatment time
#' inside that period adds one more period, for the observations from the
#' treatment time on.
.analysis_periods <- function(start, end, freq, treatment_times) {
  freq <- .parse_freq_string(freq)
  treatment_times <- as.Date(treatment_times, origin = "1970-01-01")
  month_ends <- all(.is_month_end(c(start, end, treatment_times)))
  longest <- freq$value * c(day = 1, week = 7, month = 31,
                            year = 366)[[freq$unit]]
  grid <- .period_grid(start, freq, end + longest, month_ends)
  n <- sum(grid <= end)
  if (n < 2) {
    stop(paste0("There is only one period of ", freq$value, " ", freq$unit,
                if (freq$value > 1) "s", " between ", start, " and ", end,
                "."))
  }
  extra <- any(treatment_times > grid[n])
  return(list(starts = grid[seq_len(n + extra)], limit = grid[n + 1]))
}

#' @keywords internal
#' The period that every treatment time belongs to
.match_treatment_times <- function(treatment_times, starts) {
  starts[findInterval(as.numeric(treatment_times), as.numeric(starts),
                      left.open = TRUE) + 1]
}

#' @keywords internal
#' The period that every date belongs to, or `NA` for dates outside of the
#' periods
.match_dates <- function(dates, periods, treatment_times) {
  starts <- periods$starts
  distinct <- unique(dates)
  position <- findInterval(as.numeric(distinct), as.numeric(starts))
  for (i in which(position > 0 & position < length(starts))) {
    between <- treatment_times[treatment_times > starts[position[i]] &
                                 treatment_times < starts[position[i] + 1]]
    if (length(between) > 0 && distinct[i] >= min(between)) {
      position[i] <- position[i] + 1
    }
  }
  position[position == 0 | distinct >= periods$limit] <- NA
  return(starts[position[match(dates, distinct)]])
}
