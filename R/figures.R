# Arm colours. The five hues were checked for lightness, chroma, contrast on
# white (all above 3:1) and separation under colour-vision deficiency (worst
# adjacent pair 11.7 in OKLab x 100, target 8). Shapes repeat the coding, so
# arms can be told apart in a grey print. Doses are ordered and get one hue
# from light to dark, with placebo in orange.
arm_hues <- c("#1F66B0", "#E0691C", "#009681", "#7D52C9", "#C23B5E")
dose_hues <- c("#84B9F3", "#338CED", "#1B64BE", "#0E3D7E")
arm_shapes <- c(21, 24, 22, 23, 25)

#' Colours and shapes of the arms
#'
#' An arm keeps its colour in every figure of a trial, also when another arm is
#' left out. A dose escalation uses one hue from light to dark for the doses and
#' a second hue for the control.
#'
#' @inheritParams cover_page
#' @return A named character vector of colours, or numeric vector of point
#'   shapes, with the arm labels as names.
#' @export
#' @examples
#' read_study(example_study())
#' arm_colours()
arm_colours <- function(study = current_study()) {
  arms <- arm_labels(study)
  if (identical(study$design, "dose_escalation")) {
    control <- arms == control_arm(study)
    out <- character(length(arms))
    out[control] <- arm_hues[2]
    out[!control] <- grDevices::colorRampPalette(dose_hues)(sum(!control))
  } else {
    if (length(arms) > length(arm_hues)) {
      stop2("There are colours for ", length(arm_hues), " arms, and the trial has ",
            length(arms), ". Split the figure, or set colours yourself.")
    }
    out <- arm_hues[seq_along(arms)]
  }
  setNames(out, arms)
}

#' @rdname arm_colours
#' @export
arm_symbols <- function(study = current_study()) {
  arms <- arm_labels(study)
  setNames(rep(arm_shapes, length.out = length(arms)), arms)
}

#' ggplot2 theme for trial documents
#'
#' White ground, thin horizontal grid lines, legend above the plot.
#'
#' @param base_size Text size in points.
#' @return A ggplot2 theme.
#' @export
#' @examples
#' library(ggplot2)
#' ggplot(mtcars, aes(wt, mpg)) + geom_point() + theme_trial()
theme_trial <- function(base_size = 10) {
  ink <- "#1F2937"
  soft <- "#4B5563"
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = ink),
      axis.text = ggplot2::element_text(colour = soft, size = ggplot2::rel(0.9)),
      axis.title = ggplot2::element_text(size = ggplot2::rel(0.95)),
      axis.line.x = ggplot2::element_line(colour = "#9CA3AF", linewidth = 0.35),
      axis.ticks.x = ggplot2::element_line(colour = "#9CA3AF", linewidth = 0.35),
      panel.grid.major.y = ggplot2::element_line(colour = "#E5E7EB", linewidth = 0.35),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      panel.spacing.x = ggplot2::unit(16, "pt"),
      strip.text = ggplot2::element_text(face = "bold", hjust = 0, size = ggplot2::rel(0.95)),
      plot.title = ggplot2::element_text(face = "bold", size = ggplot2::rel(1.05)),
      plot.title.position = "plot",
      plot.subtitle = ggplot2::element_text(colour = soft, size = ggplot2::rel(0.92)),
      plot.caption = ggplot2::element_text(colour = soft, size = ggplot2::rel(0.82), hjust = 0),
      plot.caption.position = "plot",
      legend.position = "top",
      legend.justification = "left",
      legend.title = ggplot2::element_blank(),
      legend.margin = ggplot2::margin(0, 0, 0, 0),
      plot.margin = ggplot2::margin(6, 10, 6, 6)
    )
}

scale_arms <- function(study, arms) {
  list(
    ggplot2::scale_colour_manual(values = arm_colours(study)[arms], drop = FALSE),
    ggplot2::scale_fill_manual(values = arm_colours(study)[arms], drop = FALSE),
    ggplot2::scale_shape_manual(values = arm_symbols(study)[arms], drop = FALSE)
  )
}

# What a reader has to know about the numbers: invented for a layout, or
# simulated by example_trial_data()
data_note <- function(shell = FALSE) {
  if (shell) "Layout only: the values are invented." else
    if (isTRUE(the$simulated)) "Simulated data." else NULL
}

# A layout prints no invented number on the axis of the values: XX, apart from
# the reference line
layout_axis <- function(keep = NULL) {
  function(b) ifelse(is.na(b), "", ifelse(b %in% keep, as.character(b), "XX"))
}

# How a number with so many decimals looks in a layout
xx <- function(digits) paste0("XX", if (digits > 0) paste0(".", strrep("X", digits)))

join_notes <- function(...) {
  x <- c(...)
  if (length(x)) paste(x, collapse = "\n") else NULL
}

#' Mean profile over time by arm
#'
#' Means with error bars per visit or time point. Without data it draws the
#' layout for the analysis plan and says so under the figure.
#'
#' @param data Data frame with one row per participant and time point, or `NULL`
#'   for the layout.
#' @param value,time,arm Names of the columns with the value, the time point and
#'   the treatment. A numeric `time` gives a continuous axis; a factor or
#'   character gives one step per level.
#' @param error `"sd"`, `"se"` or `"ci"` (95% confidence interval of the mean).
#' @param xlab,ylab Axis titles.
#' @param zero Draw a line at zero? Useful for change from baseline.
#' @param visits Time points drawn in the layout.
#' @param increase Should the layout show an increase, for an endpoint that rises
#'   when the treatment works?
#' @param higher_better Should the layout show the treated arms above the control?
#'   It follows `increase` unless stated. With `increase = TRUE` and
#'   `higher_better = FALSE` the values rise in all arms and most in the control,
#'   as symptoms do in a challenge trial.
#' @inheritParams cover_page
#' @return A ggplot.
#' @export
#' @examples
#' read_study(example_study())
#' fig_profile(ylab = "Change from baseline")
fig_profile <- function(data = NULL, value = "CHG", time = "AVISIT", arm = "TRTP",
                        error = c("ci", "se", "sd"), xlab = "Visit", ylab = "Mean",
                        zero = TRUE, visits = c("Baseline", "Visit 2", "Visit 3", "Visit 4", "Visit 5"),
                        increase = FALSE, higher_better = increase, study = current_study()) {
  error <- match.arg(error)
  shell <- is.null(data)
  arms <- arm_labels(study)
  if (shell) {
    s <- expand.grid(time = factor(visits, unique(visits)), arm = factor(arms, arms))
    k <- as.integer(s$time) - 1
    # The control changes least, or most if the change is unwanted
    control <- control_arm(study)
    place <- match(as.character(s$arm), c(setdiff(arms, control), control))
    rank <- if (increase == higher_better) length(arms) - place else place - 1
    s$mean <- (if (increase) 1 else -1) * (1 + 0.6 * rank) * (1 - exp(-0.6 * k))
    s$half <- ifelse(k == 0, 0, 0.28)
  } else {
    need(data, c(value, time, arm))
    d <- data.frame(value = data[[value]], time = data[[time]], arm = as_arm(data[[arm]], study))
    d <- d[!is.na(d$value) & !is.na(d$arm), ]
    s <- aggregate(value ~ time + arm, d, function(v) {
      m <- length(v)
      se <- if (m > 1) sd(v) / sqrt(m) else NA
      half <- switch(error, sd = if (m > 1) sd(v) else NA, se = se,
                     ci = if (m > 1) qt(0.975, m - 1) * se else NA)
      c(mean(v), half)
    })
    s <- data.frame(s[c("time", "arm")], mean = s$value[, 1], half = s$value[, 2])
    s$half[is.na(s$half)] <- 0
    if (is.character(s$time)) s$time <- factor(s$time, unique(as.character(data[[time]])))
  }
  arms <- arms[arms %in% as.character(s$arm)]
  s$arm <- factor(as.character(s$arm), arms)
  numeric_time <- is.numeric(s$time)
  dodge <- ggplot2::position_dodge(width = if (numeric_time) diff(range(s$time)) / 45 else 0.22)
  bars <- c(ci = "Error bars: 95% confidence interval of the mean.",
            se = "Error bars: standard error of the mean.",
            sd = "Error bars: standard deviation.")[[error]]

  p <- ggplot2::ggplot(s, ggplot2::aes(.data$time, .data$mean, colour = .data$arm,
                                       fill = .data$arm, shape = .data$arm, group = .data$arm))
  if (zero) p <- p + ggplot2::geom_hline(yintercept = 0, colour = "#9CA3AF", linewidth = 0.35)
  if (shell) p <- p + ggplot2::scale_y_continuous(labels = layout_axis(0))
  p +
    ggplot2::geom_linerange(ggplot2::aes(ymin = .data$mean - .data$half, ymax = .data$mean + .data$half),
                            position = dodge, linewidth = 0.5, show.legend = FALSE) +
    ggplot2::geom_line(position = dodge, linewidth = 0.7, lineend = "round") +
    ggplot2::geom_point(position = dodge, size = 2.7, colour = "white", stroke = 0.7) +
    scale_arms(study, arms) +
    ggplot2::labs(x = xlab, y = ylab, caption = join_notes(bars, data_note(shell))) +
    theme_trial()
}

#' Profiles of single participants
#'
#' One thin line per participant, one panel per arm. With `log = TRUE` the
#' vertical axis is logarithmic, as for concentrations after a dose; zero and
#' negative values are then left out. The thick line is a mean per time point and
#' needs planned times; with the actual times use `centre = "none"`.
#'
#' @inheritParams fig_profile
#' @param id Name of the column that identifies the participant.
#' @param log Logarithmic vertical axis?
#' @param centre Add the `"mean"`, the geometric mean (`"geomean"`) or nothing
#'   (`"none"`)?
#' @param shell_times Time points drawn in the layout.
#' @return A ggplot.
#' @export
#' @examples
#' read_study(example_study("dose_escalation"))
#' fig_individual(xlab = "Hours after dose", ylab = "Concentration")
fig_individual <- function(data = NULL, value = "AVAL", time = "ATPTN", arm = "TRTP",
                           id = "USUBJID", log = FALSE, centre = c("mean", "geomean", "none"),
                           xlab = "Time", ylab = "Value",
                           shell_times = c(0.5, 1, 2, 4, 6, 8, 12, 24), study = current_study()) {
  centre <- match.arg(centre)
  shell <- is.null(data)
  arms <- arm_labels(study)
  if (shell) {
    if (identical(study$design, "dose_escalation")) arms <- setdiff(arms, control_arm(study))
    d <- expand.grid(time = shell_times, k = 1:6, arm = factor(arms, arms))
    # Participants differ in exposure and in elimination, so that the lines fan out
    size <- as.integer(d$arm) * exp(0.16 * (d$k - 3.5))
    ke <- 0.12 * exp(0.11 * ((5 * d$k) %% 7 - 3.5))
    d$value <- size * (exp(-ke * d$time) - exp(-1.1 * d$time))
    d$id <- paste(d$arm, d$k)
  } else {
    need(data, c(value, time, arm, id))
    d <- data.frame(value = data[[value]], time = data[[time]],
                    arm = as_arm(data[[arm]], study), id = data[[id]])
    d <- d[!is.na(d$value) & !is.na(d$arm), ]
    arms <- arms[arms %in% as.character(d$arm)]
    d$arm <- factor(as.character(d$arm), arms)
  }
  # The mean counts every value, also those that a logarithmic axis cannot show
  m <- NULL
  if (centre != "none") {
    f <- if (centre == "mean") mean else function(v) if (all(v > 0)) exp(mean(log(v))) else NA
    m <- aggregate(value ~ time + arm, d, f)
    m <- m[!is.na(m$value) & (!log | m$value > 0), ]
  }
  dropped <- 0
  if (log) {
    dropped <- if (shell) 0 else sum(d$value <= 0)
    d <- d[d$value > 0, ]
  }
  p <- ggplot2::ggplot(d, ggplot2::aes(.data$time, .data$value, group = .data$id)) +
    ggplot2::geom_line(ggplot2::aes(colour = .data$arm), linewidth = 0.35, alpha = 0.55, show.legend = FALSE)
  if (!is.null(m)) {
    p <- p +
      ggplot2::geom_line(data = m, ggplot2::aes(group = .data$arm), colour = "#1F2937", linewidth = 0.8)
  }
  note <- c(
    c(mean = "Thick line: arithmetic mean.", geomean = "Thick line: geometric mean, where all values are above zero.", none = "")[[centre]],
    if (dropped > 0) paste0(dropped, " value(s) at or below zero are not shown on the logarithmic axis."),
    data_note(shell)
  )
  p <- p +
    ggplot2::facet_wrap(~arm, nrow = if (length(arms) <= 3) 1 else NULL) +
    ggplot2::scale_colour_manual(values = arm_colours(study)[arms]) +
    ggplot2::labs(x = xlab, y = ylab, caption = join_notes(note[nzchar(note)])) +
    theme_trial()
  axis <- if (log) ggplot2::scale_y_log10 else ggplot2::scale_y_continuous
  if (shell) p + axis(labels = layout_axis(0)) else p + axis()
}

#' Estimates with confidence intervals
#'
#' Forest plot of treatment differences or ratios, for example the primary
#' estimate next to its sensitivity analyses, or one row per subgroup. The
#' numbers are printed beside the plot.
#'
#' @param data Data frame with one row per estimate, or `NULL` for the layout.
#' @param label,estimate,lower,upper Names of the columns with the row label, the
#'   estimate and the limits of its confidence interval.
#' @param group Name of a column that splits the figure into panels, one below
#'   the other. Use `"arm"` if several arms are compared with the control. With
#'   one value in the column there are no panels.
#' @param ratio Are the estimates ratios? The axis is then logarithmic with the
#'   reference line at 1 instead of 0.
#' @param margin Position of a second reference line, for example a
#'   non-inferiority margin.
#' @param xlab Axis title.
#' @param favours Two texts for the left and the right of the reference line,
#'   for example `c("Favours test", "Favours control")`.
#' @param digits Decimal places of the printed numbers.
#' @param shell_labels Row labels of the layout: the planned analyses and
#'   subgroups. A named list of labels gives one panel per name, for example one
#'   per dose.
#' @param increase Should the layout show differences above the reference line?
#' @inheritParams cover_page
#' @return A ggplot. [fig_height()] gives the height that suits it.
#' @export
#' @examples
#' est <- data.frame(label = c("Primary analysis", "Per-protocol set"),
#'                   estimate = c(-4.1, -4.4), lower = c(-6.3, -6.8), upper = c(-1.9, -2.0))
#' fig_forest(est, xlab = "Difference in EASI")
#' fig_forest(shell_labels = c("Primary analysis", "Per-protocol set", "Women", "Men"))
fig_forest <- function(data = NULL, label = "label", estimate = "estimate",
                       lower = "lower", upper = "upper", group = NULL, ratio = FALSE, margin = NULL,
                       xlab = "Difference between treatments (95% CI)", favours = NULL,
                       digits = 2,
                       shell_labels = c("Primary analysis", "Sensitivity analysis", "Per-protocol set",
                                        "Subgroup 1", "Subgroup 2"),
                       increase = FALSE, study = current_study()) {
  shell <- is.null(data)
  if (shell) {
    panel <- if (is.list(shell_labels)) rep(names(shell_labels), lengths(shell_labels))
    shell_labels <- unlist(shell_labels, use.names = FALSE)
    k <- length(shell_labels)
    d <- data.frame(label = shell_labels,
                    estimate = (if (increase) -1 else 1) * rep_len(c(-1, -0.95, -1.1, -0.8, -1.2), k),
                    half = rep_len(c(0.5, 0.52, 0.58, 0.8, 0.85), k))
    d$lower <- d$estimate - d$half
    d$upper <- d$estimate + d$half
    if (ratio) d[c("estimate", "lower", "upper")] <- exp(d[c("estimate", "lower", "upper")])
    d$text <- paste0(xx(digits), " (", xx(digits), " to ", xx(digits), ")")
    d$group <- if (is.null(panel)) "" else factor(panel, unique(panel))
    group <- if (is.null(panel)) NULL else "group"
  } else {
    need(data, c(label, estimate, lower, upper, group))
    d <- data.frame(label = as.character(data[[label]]), estimate = data[[estimate]],
                    lower = data[[lower]], upper = data[[upper]])
    d$group <- if (is.null(group)) "" else factor(data[[group]], unique(data[[group]]))
    # Two estimates on one line could not be told apart
    twice <- unique(d$label[duplicated(d[c("label", "group")])])
    if (length(twice)) {
      stop2("More than one estimate for ", paste(twice, collapse = ", "),
            ". Name the column that tells them apart as group, for example \"arm\".")
    }
    f <- function(v) fmt_num(v, digits)
    d$text <- paste0(f(d$estimate), " (", f(d$lower), " to ", f(d$upper), ")")
  }
  d$row <- factor(d$label, rev(unique(d$label)))
  ref <- if (ratio) 1 else 0
  span <- range(c(d$lower, d$upper, ref, margin), na.rm = TRUE)
  pal <- trial_palette()
  p <- ggplot2::ggplot(d, ggplot2::aes(.data$estimate, .data$row)) +
    ggplot2::geom_vline(xintercept = ref, colour = "#6B7280", linewidth = 0.45) +
    ggplot2::geom_linerange(ggplot2::aes(xmin = .data$lower, xmax = .data$upper),
                            colour = pal$main, linewidth = 0.7) +
    ggplot2::geom_point(shape = 22, size = 2.8, fill = pal$main, colour = "white", stroke = 0.6) +
    ggplot2::geom_text(ggplot2::aes(x = Inf, label = .data$text), hjust = 0, nudge_x = 0,
                       size = 3.1, colour = "#1F2937") +
    ggplot2::labs(x = xlab, y = NULL, caption = data_note(shell)) +
    theme_trial() +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_line(colour = "#E5E7EB", linewidth = 0.35),
      axis.text.y = ggplot2::element_text(colour = "#1F2937"),
      plot.margin = ggplot2::margin(6, 118, 6, 6)
    )
  if (!is.null(margin)) {
    p <- p + ggplot2::geom_vline(xintercept = margin, colour = "#6B7280", linewidth = 0.5, linetype = "42")
  }
  if (!is.null(favours)) {
    p <- p + ggplot2::labs(subtitle = paste0("\u2190 ", favours[1], "     |     ", favours[2], " \u2192"))
  }
  axis <- if (ratio) ggplot2::scale_x_log10 else ggplot2::scale_x_continuous
  p <- p + if (shell) axis(labels = layout_axis(ref)) else axis()
  panels <- if (is.null(group)) 1 else length(unique(d$group))
  if (panels > 1) p <- p + ggplot2::facet_wrap(~group, ncol = 1)
  p <- p + ggplot2::coord_cartesian(xlim = span, clip = "off")
  attr(p, "fig_height") <- 0.85 + 0.29 * nrow(d) + (if (panels > 1) 0.3 * panels else 0) +
    (if (!is.null(favours)) 0.2 else 0)
  p
}

#' Values of single participants by arm, with a box
#'
#' For pharmacokinetic parameters by dose, or any other single value per
#' participant.
#'
#' @inheritParams fig_individual
#' @param value,arm Names of the columns with the value and the treatment.
#' @param panel Name of a column that splits the figure into panels, for example
#'   `"PARAM"`, or `NULL`.
#' @return A ggplot.
#' @export
#' @examples
#' read_study(example_study("dose_escalation"))
#' fig_box(ylab = "Cmax (ng/mL)", log = TRUE)
fig_box <- function(data = NULL, value = "AVAL", arm = "TRTP", panel = NULL, log = FALSE,
                    xlab = NULL, ylab = "Value", study = current_study()) {
  shell <- is.null(data)
  arms <- arm_labels(study)
  if (shell) {
    if (identical(study$design, "dose_escalation")) arms <- setdiff(arms, control_arm(study))
    d <- expand.grid(k = 1:8, arm = factor(arms, arms))
    d$value <- 10 * 2.2^as.integer(d$arm) * exp(0.09 * (d$k - 4.5))
    panel <- NULL
  } else {
    need(data, c(value, arm, panel))
    d <- data.frame(value = data[[value]], arm = as_arm(data[[arm]], study))
    if (!is.null(panel)) d$panel <- data[[panel]]
    d <- d[!is.na(d$value) & !is.na(d$arm), ]
    arms <- arms[arms %in% as.character(d$arm)]
    d$arm <- factor(as.character(d$arm), arms)
  }
  p <- ggplot2::ggplot(d, ggplot2::aes(.data$arm, .data$value)) +
    ggplot2::geom_boxplot(width = 0.5, outlier.shape = NA, colour = "#6B7280",
                          fill = "white", linewidth = 0.4) +
    ggplot2::geom_point(ggplot2::aes(fill = .data$arm), shape = 21, colour = "white", size = 2.2,
                        stroke = 0.5, show.legend = FALSE,
                        position = ggplot2::position_jitter(width = 0.12, height = 0, seed = 1)) +
    ggplot2::scale_fill_manual(values = arm_colours(study)[arms]) +
    ggplot2::labs(x = xlab, y = ylab, caption = join_notes(
      "Box: quartiles and median. Whiskers: most distant value within 1.5 interquartile ranges. Points: participants.",
      data_note(shell))) +
    theme_trial()
  across <- 1
  if (!is.null(panel)) {
    p <- p + ggplot2::facet_wrap(~panel, scales = "free_y")
    across <- ggplot2::wrap_dims(length(unique(d$panel)))[2]
  }
  # Long labels are broken, so that neighbours do not run into each other
  room <- fits(5.6 / across / length(arms), 9)
  p <- p + ggplot2::scale_x_discrete(labels = function(x) wrap(x, room))
  axis <- if (log) ggplot2::scale_y_log10 else ggplot2::scale_y_continuous
  if (shell) p + axis(labels = layout_axis(0)) else p + axis()
}

#' Checks of a linear model
#'
#' Residuals against fitted values and against normal quantiles, side by side.
#'
#' @param fit A model with [stats::residuals()] and [stats::fitted()], for
#'   example from [stats::lm()] or [nlme::lme()]. For a mixed model these are the
#'   residuals within participants.
#' @return A ggplot.
#' @export
#' @examples
#' fig_residuals(lm(mpg ~ wt, data = mtcars))
fig_residuals <- function(fit) {
  r <- as.numeric(stats::residuals(fit))
  f <- as.numeric(stats::fitted(fit))
  ok <- is.finite(r) & is.finite(f)
  r <- r[ok]
  f <- f[ok]
  panels <- c("Residuals against fitted values", "Residuals against normal quantiles")
  z <- stats::qnorm(stats::ppoints(length(r)))[rank(r, ties.method = "first")]
  d <- data.frame(panel = factor(rep(panels, each = length(r)), panels), x = c(f, z), y = c(r, r))
  # The line through the quartiles, as in stats::qqline()
  slope <- diff(stats::quantile(r, c(0.25, 0.75))) / diff(stats::qnorm(c(0.25, 0.75)))
  line <- data.frame(panel = factor(panels, panels), slope = c(0, slope),
                     intercept = c(0, stats::quantile(r, 0.25) - slope * stats::qnorm(0.25)))
  ggplot2::ggplot(d, ggplot2::aes(.data$x, .data$y)) +
    ggplot2::geom_abline(data = line, ggplot2::aes(slope = .data$slope, intercept = .data$intercept),
                         colour = "#6B7280", linewidth = 0.45) +
    ggplot2::geom_point(shape = 21, size = 1.9, stroke = 0.3, colour = "white",
                        fill = trial_palette()$main, alpha = 0.75) +
    ggplot2::facet_wrap(~panel, scales = "free_x") +
    ggplot2::labs(x = NULL, y = "Residual", caption = data_note()) +
    theme_trial()
}
