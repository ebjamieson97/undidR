#' @title Plot method for \code{UnDiDObj}
#'
#' @description Draws a parallel trends plot or an event study plot of the
#' silos' outcomes in every period, which come from the trends data CSV files.
#'
#' @details With covariates, the plots show the covariate-adjusted outcomes of
#' each silo (`lambda_covariates` in the trends data CSV files). These are the
#' estimates behind `implementation = "region"`. With
#' `implementation = "blended"` and covariates, the ATTs can therefore differ
#' somewhat from what the plots show.
#'
#' In the plot of `"conditional2"`, both lines are zero in the period before
#' treatment. With `implementation = "region"`, or without covariates, the gap
#' between them is the ATT of the treated silo in every treated period. Before
#' treatment, the gap should be close to zero if the trends were parallel.
#'
#' @param x A \code{UnDiDObj} object
#' @param event Logical. `event = TRUE` is the same as `plot_type = "event"`.
#'   Defaults to `FALSE`.
#' @param event_window Numeric vector of length 2 specifying the event window
#'   as c(start, end). Default is \code{NULL} (use all available periods).
#' @param ci Numeric between 0 and 1 specifying confidence level.
#'   Default is 0.95. No intervals are drawn with `ci = 0`.
#' @param lwd Linewidth arg passed to `lines()`, `abline()`, and `segments()`.
#'  Defaults to `1`.
#' @param legend Keywords for indicating desired legend location. Defaults to
#'  `"topright"`. Other options include any of the keywords used as
#'  x in `legend(x, ...)` or `NULL` to omit a legend.
#' @param ... other arguments passed to plot
#' @param plot_type The plot to draw:
#'   - `"conditional"` (the default): parallel trends, the average outcome of
#'     every silo in every period.
#'   - `"conditional2"`: parallel trends as changes since the period before
#'     treatment, one panel per treated silo, next to its control silos. Only
#'     for staggered adoption.
#'   - `"event"`: event study, the average outcome of the treated silos by
#'     period relative to treatment.
#' @param treated_silos A character vector of the treated silos to show.
#'   Defaults to `NULL` (all of them).
#' @param controls For `"conditional2"`: `"average"` (the default) draws the
#'   average of the control silos, `"separate"` a line for each of them.
#' @param weights Logical. Whether averages across silos are weighted by their
#'   numbers of observations. Defaults to `NULL`, which follows the `weights`
#'   used in `undid_stage_three()`.
#' @param groupmin The smallest number of treated silos behind an estimate of
#'   the event study for its confidence interval to be drawn. Defaults to `3`.
#'
#' @returns `NULL`, invisibly.
#' @examples
#' dir <- system.file("extdata/staggered", package = "undidR")
#' result <- undid_stage_three(dir, nperm = 1)
#' plot(result)
#' plot(result, plot_type = "conditional2", treated_silos = c("71", "58"))
#' plot(result, plot_type = "event", event_window = c(-3, 3))
#' @importFrom stats qt
#' @importFrom grDevices adjustcolor n2mfrow
#' @importFrom graphics plot plot.new lines segments abline legend axis par
#'   mtext strwidth
#' @export
plot.UnDiDObj <- function(x, event = FALSE,
                          event_window = NULL, ci = 0.95,
                          lwd = 1, legend = "topright", ...,
                          plot_type = "conditional", treated_silos = NULL,
                          controls = "average", weights = NULL,
                          groupmin = 3) {
  if (ci < 0 || ci >= 1) {
    stop("`ci` must be at least 0 and less than 1")
  }
  if (ci == 0) groupmin <- Inf
  if (isTRUE(event)) plot_type <- "event"
  plot_type <- .check_option(plot_type, "plot_type",
                             c("conditional", "conditional2", "event"))
  controls <- .check_option(controls, "controls", c("average", "separate"))

  trends <- x$trends
  if (is.null(trends)) {
    stop("The plots need the trends data CSV files.")
  }
  trends <- trends[!is.na(trends$y), ]
  if (!is.null(treated_silos)) {
    treated_silos <- as.character(treated_silos)
    treated <- unique(trends$silo_name[!is.na(trends$treatment_date)])
    unknown <- setdiff(treated_silos, treated)
    if (length(unknown) > 0) {
      stop(paste("The following are not treated silos in the data:",
                 paste(unknown, collapse = ", ")))
    }
  }

  ylab <- "Average Outcome"
  if (x$specs$covariates != "none") {
    ylab <- "Average Outcome (Covariate-Adjusted)"
  }
  draw <- switch(plot_type, conditional = .plot_conditional,
                 conditional2 = .plot_changes, event = .plot_event)
  draw(x, trends, treated_silos, ylab, lwd, legend, list(...),
       event_window = event_window, ci = ci, controls = controls,
       weights = weights, groupmin = groupmin)
  return(invisible(NULL))
}

#' @keywords internal
#' Starts an empty plot. What the user passed in `...` replaces the defaults.
.empty_plot <- function(defaults, given) {
  defaults[names(given)] <- given
  do.call(plot, c(list(NA), defaults))
}

#' @keywords internal
#' The number of columns with which the legend fits next to the axes, and the
#' limits of the vertical axis that leave room for a legend at the top or the
#' bottom
.legend_layout <- function(legend, labels, ylim) {
  if (is.null(legend)) {
    return(list(columns = 1, ylim = ylim))
  }
  # (strwidth() needs a started plot, which the actual plot then replaces)
  plot.new()
  par(new = TRUE)
  cex <- 0.7 * par("cex")
  width <- max(strwidth(labels, units = "inches", cex = 0.7)) +
    5 * cex * par("cin")[1]
  columns <- max(1, min(4, length(labels), floor(par("pin")[1] / width)))
  room <- cex * (ceiling(length(labels) / columns) + 1.5) *
    par("cin")[2] / par("pin")[2]
  room <- diff(ylim) * min(room, 0.5) / (1 - min(room, 0.5))
  if (grepl("^top", legend)) ylim[2] <- ylim[2] + room
  if (grepl("^bottom", legend)) ylim[1] <- ylim[1] - room
  return(list(columns = columns, ylim = ylim))
}

#' @keywords internal
#' Adds the periods as the labels of the horizontal axis
.period_axis <- function(trends, given) {
  if (identical(given$xaxt, "n")) return(invisible(NULL))
  labels <- unique(trends[, c("period", "time_label")])
  labels <- labels[order(labels$period), ]
  axis(1, at = labels$period, labels = labels$time_label)
}

#' @keywords internal
#' Parallel trends plot: one line per silo
.plot_conditional <- function(x, trends, treated_silos, ylab, lwd, legend,
                              given, ...) {
  # The control silos are grey and share one entry of the legend. Every treated
  # silo keeps its colour when only some of them are shown.
  first <- trends[!duplicated(trends$silo_name), ]
  first <- first[order(!is.na(first$treatment_date), first$treatment_date), ]
  silos <- first$silo_name
  is_treated <- !is.na(first$treatment_date)
  palette <- c("#2A78D6", "#EB6834", "#1BAF7A", "#EDA100", "#E87BA4", "#008300",
               "#6250D6", "#E34948", "#8C5A2B", "#12A5C9", "#9A9C00", "#A23B8F",
               "#0D366B", "#7AC74F", "#7B1F1F", "#00695C")
  number <- cumsum(is_treated) - 1
  colors <- ifelse(is_treated, palette[number %% length(palette) + 1],
                   "#B9B8B0")
  lty <- ifelse(is_treated, number %/% length(palette) %% 3 + 1, 1)
  widths <- ifelse(is_treated, 1.8, 1) * lwd
  shown <- which(!is_treated | is.null(treated_silos) |
                   silos %in% treated_silos)
  trends <- trends[trends$silo_name %in% silos[shown], ]

  # A legend at the top or the bottom gets its own room next to the lines
  entries <- shown[is_treated[shown] | !duplicated(is_treated[shown])]
  labels <- ifelse(is_treated[entries],
                   paste0(silos[entries], " (", first$treatment_time[entries],
                          ")"), "Control silos")
  layout <- .legend_layout(legend, labels, range(trends$y))
  ylim <- layout$ylim
  .empty_plot(list(xlim = range(trends$period), ylim = ylim,
                   xlab = "Time Period", ylab = ylab, xaxt = "n"), given)
  .period_axis(trends, given)
  for (i in shown) {
    silo_data <- trends[trends$silo_name == silos[i], ]
    silo_data <- silo_data[order(silo_data$period), ]
    lines(silo_data$period, silo_data$y, col = colors[i], lwd = widths[i],
          lty = lty[i])
  }

  # The first treated period of every treatment time
  starts <- unique(trends$period - trends$time_since_treatment)
  abline(v = starts[!is.na(starts)], lty = 3, col = "red", lwd = lwd / 1.2)
  if (!is.null(legend)) {
    legend(legend, col = colors[entries], lwd = widths[entries],
           lty = lty[entries], cex = 0.7, ncol = layout$columns, bg = "white",
           legend = labels)
  }
}

#' @keywords internal
#' The changes since the period before treatment of a treated silo and of its
#' control silos, which are those of `undid_stage_three()`. Returns the changes
#' as a period by silo matrix, `NA` where a silo is not a control, and the
#' average change of the controls.
.changes_since_treatment <- function(trends, silo, notyet, weights) {
  silos <- unique(trends$silo_name)
  periods <- seq_len(max(trends$period))
  position <- cbind(trends$period, match(trends$silo_name, silos))
  y <- n <- matrix(NA_real_, length(periods), length(silos),
                   dimnames = list(NULL, silos))
  y[position] <- trends$y
  n[position] <- if (weights) trends$n else 1
  starts <- (trends$period - trends$time_since_treatment)[
    match(silos, trends$silo_name)
  ]
  g <- starts[silos == silo]
  change <- sweep(y, 2, y[g - 1, ])

  # Controls: never-treated silos and, with `notyet`, silos that are treated
  # later than both this silo and the period
  is_control <- vapply(starts, function(start) {
    if (is.na(start)) rep(TRUE, length(periods)) else
      notyet & start > pmax(periods, g)
  }, logical(length(periods)))
  controls <- ifelse(is_control, change, NA_real_)
  w <- sweep(n, 2, n[g - 1, ], "+")
  w[is.na(controls)] <- NA_real_
  average <- rowSums(w * controls, na.rm = TRUE) / rowSums(w, na.rm = TRUE)
  average[is.nan(average)] <- NA_real_
  return(list(g = g, treated = change[, silo],
              controls = controls[, colSums(!is.na(controls)) > 0,
                                  drop = FALSE],
              average = average))
}

#' @keywords internal
#' Parallel trends as changes since the period before treatment: one panel per
#' treated silo
.plot_changes <- function(x, trends, treated_silos, ylab, lwd, legend, given,
                          controls, weights, ...) {
  if (x$specs$adoption == "common") {
    stop(paste("`plot_type = \"conditional2\"` is only available for staggered",
               "adoption. The ATT under common adoption is not a comparison",
               "with the period before treatment."))
  }
  if (is.null(weights)) weights <- x$specs$weighting %in% c("diff", "both")
  starts <- trends[!is.na(trends$treatment_date),
                   c("silo_name", "treatment_date", "treatment_time")]
  starts <- unique(starts[order(starts$treatment_date), ])
  if (!is.null(treated_silos)) {
    starts <- starts[starts$silo_name %in% treated_silos, ]
  }

  panels <- lapply(starts$silo_name, function(silo) {
    .changes_since_treatment(trends, silo, x$specs$notyet, weights)
  })
  has_data <- vapply(panels, function(p) any(!is.na(p$treated)), logical(1))
  if (!any(has_data)) {
    stop(paste("None of the treated silos is observed in the period before",
               "its treatment."))
  }
  panels <- panels[has_data]
  starts <- starts[has_data, ]
  control_lines <- function(p) {
    if (controls == "average") matrix(p$average) else p$controls
  }
  ylim <- range(unlist(lapply(panels, function(p) {
    c(p$treated, control_lines(p))
  })), na.rm = TRUE)

  if (length(panels) > 1) {
    old <- par(mfrow = n2mfrow(length(panels)), mar = c(3, 3, 2, 1),
               mgp = c(1.8, 0.6, 0),
               oma = c(0, 1.5, if (is.null(given$main)) 0 else 2, 0))
    on.exit(par(old))
  }
  labels <- c("Treated silo", if (controls == "average") {
    "Average of the control silos"
  } else {
    "Control silos"
  })
  layout <- .legend_layout(legend, labels, ylim)
  ylim <- layout$ylim
  ylab <- if (is.null(given$ylab)) paste("Change in", ylab) else given$ylab
  given$ylab <- NULL
  main <- given$main
  given$main <- NULL
  periods <- seq_len(max(trends$period))
  for (i in seq_along(panels)) {
    title <- paste0(starts$silo_name[i], " (treated ",
                    starts$treatment_time[i], ")")
    if (length(panels) == 1 && !is.null(main)) title <- main
    .empty_plot(list(xlim = range(periods), ylim = ylim, xlab = "Time Period",
                     ylab = if (length(panels) == 1) ylab else "",
                     xaxt = "n", main = title), given)
    .period_axis(trends, given)
    lines_of_controls <- control_lines(panels[[i]])
    for (j in seq_len(ncol(lines_of_controls))) {
      lines(periods, lines_of_controls[, j], col = "#7F7F7F", lwd = lwd,
            lty = 2)
    }
    lines(periods, panels[[i]]$treated, col = "#0072B2", lwd = lwd)
    abline(v = panels[[i]]$g, lty = 3, col = "red", lwd = lwd / 1.2)
    if (i == 1 && !is.null(legend)) {
      legend(legend, legend = labels, col = c("#0072B2", "#7F7F7F"),
             lty = 1:2, lwd = lwd, cex = 0.7, ncol = layout$columns,
             bg = "white")
    }
  }
  if (length(panels) > 1) {
    mtext(ylab, side = 2, outer = TRUE, cex = 0.8)
    if (!is.null(main)) mtext(main, outer = TRUE, font = 2)
  }
}

#' @keywords internal
#' The means of the treated silos by period relative to treatment, with their
#' confidence intervals
.event_study <- function(treated, weights, hc, ci, groupmin) {
  event_times <- sort(unique(treated$time_since_treatment))
  estimates <- lapply(event_times, function(event_time) {
    rows <- treated[treated$time_since_treatment == event_time, ]
    w <- if (weights) rows$n else rep(1, nrow(rows))
    estimate <- .mean_estimate(rows$y, w, hc)
    margin <- NA_real_
    if (nrow(rows) >= max(groupmin, 2)) {
      margin <- qt(1 - (1 - ci) / 2, nrow(rows) - 1) * estimate[["se"]]
    }
    data.frame(time_since_treatment = event_time, y = estimate[["att"]],
               se = estimate[["se"]], ci_lower = estimate[["att"]] - margin,
               ci_upper = estimate[["att"]] + margin, n_silos = nrow(rows))
  })
  return(do.call(rbind, estimates))
}

#' @keywords internal
#' Event study plot
.plot_event <- function(x, trends, treated_silos, ylab, lwd, legend, given,
                        event_window, ci, weights, groupmin, ...) {
  treated <- trends[!is.na(trends$time_since_treatment), ]
  if (!is.null(treated_silos)) {
    treated <- treated[treated$silo_name %in% treated_silos, ]
  }
  if (!is.null(event_window)) {
    if (length(event_window) != 2) {
      stop("`event_window` must be a numeric vector of length 2")
    }
    treated <- treated[treated$time_since_treatment >= event_window[1] &
                         treated$time_since_treatment <= event_window[2], ]
    if (nrow(treated) == 0) stop("No obs. after applying 'event_window'.")
  }
  if (is.null(weights)) weights <- x$specs$weighting != "none"
  if (all(is.na(trends$n)) && weights) {
    warning("'n' is missing. Setting 'weights = FALSE'.")
    weights <- FALSE
  }
  if (weights) {
    treated <- treated[!is.na(treated$n), ]
    if (nrow(treated) == 0) stop("No obs. after dropping missing 'n' values.")
  }
  event_data <- .event_study(treated, weights, x$specs$hc, ci, groupmin)

  .empty_plot(list(xlim = range(event_data$time_since_treatment),
                   ylim = range(event_data[c("y", "ci_lower", "ci_upper")],
                                na.rm = TRUE),
                   xlab = "Periods Since Treatment", ylab = ylab), given)

  # Confidence intervals, with horizontal caps
  shown <- event_data[!is.na(event_data$ci_lower), ]
  if (nrow(shown) > 0) {
    at <- shown$time_since_treatment
    segments(at, shown$ci_lower, at, shown$ci_upper, col = "skyblue",
             lwd = lwd / 1.2)
    for (end in c("ci_lower", "ci_upper")) {
      segments(at - 0.1, shown[[end]], at + 0.1, shown[[end]], col = "skyblue",
               lwd = lwd / 1.2)
    }
  }
  lines(event_data$time_since_treatment, event_data$y, type = "b", pch = 16,
        lwd = lwd)
  abline(v = 0, lty = 2, col = adjustcolor("red", alpha.f = 0.5),
         lwd = lwd / 1.2)
}
