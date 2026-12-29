# Tumour response and time to event. The functions also work for the arms of a
# randomised trial; the parts about the two stages then stay away.

# The two-stage design of the study: NULL if it has none, NA if its assumptions
# are still open
two_stages <- function(study) {
  n <- tryCatch(sample_size(study), error = function(e) NULL)
  if (!identical(n$type, "two_stage")) NULL else n$stages %||% NA
}

best_responses <- c(
  "Complete response" = "CR", "Partial response" = "PR", "Stable disease" = "SD",
  "Progressive disease" = "PD", "Not evaluable" = "NE"
)

limits_text <- function(lower, upper, digits = 1, missing = "-") {
  f <- function(x) ifelse(is.na(x), missing, fmt_num(x, digits))
  paste0(f(lower), " to ", f(upper))
}

#' Table of the best response and the response rate
#'
#' Number of participants with each best overall response, and the response rate
#' with its confidence interval. If `study.yml` describes a two-stage design, the
#' table has the unbiased estimate, the one-sided p-value and the criterion as
#' well, and the confidence interval takes the two stages into account; see
#' [two_stage_rate()]. Without such a design the interval is the exact one of
#' Clopper and Pearson.
#'
#' Every participant of the analysis set is in the denominator. A participant
#' without a tumour assessment after baseline has to be in the data as `"NE"`; a
#' missing value is an error, because leaving such participants out makes the
#' rate too high.
#'
#' A cohort with `r1` or fewer responses has ended after the first stage. If
#' participants who had already been enrolled at that time respond later, the
#' number of responses can be higher; name such a cohort in `ended`.
#'
#' @param data Data frame with one row per participant of the analysis set, or
#'   `NULL` for the shell.
#' @param value Column with the best overall response.
#' @param arm,id Columns with the cohort (or arm) and the participant.
#' @param categories Named character vector: the values of the best response, with
#'   the labels to print as names.
#' @param response Values that count as a response.
#' @param label Name of the response rate.
#' @param also Named character vector: columns with `"Y"` for further rates, with
#'   the labels to print as names, for example disease control.
#' @param ended Labels of cohorts that ended after the first stage although the
#'   number of responses has risen above `r1` since.
#' @param stages Two-stage design from [two_stage()], or `NULL` for none. The
#'   default is the design in `study.yml`.
#' @param level Confidence level.
#' @param notes Further footnotes.
#' @inheritParams cover_page
#' @return A flextable.
#' @export
#' @examples
#' study <- read_study(example_study("single_arm"))
#' tlf_response()
#' d <- example_trial_data(study)
#' tlf_response(d$adrs)
tlf_response <- function(data = NULL, value = "AVALC", arm = "TRT01A", id = "USUBJID",
                         categories = best_responses, response = c("CR", "PR"),
                         label = "Objective response", also = NULL, ended = NULL,
                         stages = two_stages(study), level = 0.95, notes = NULL,
                         study = current_study()) {
  shell <- is.null(data)
  staged <- !is.null(stages)
  known <- inherits(stages, "two_stage")
  interval <- paste0(format(100 * level), "% confidence interval (%)")
  labels <- c("n (%)", interval, if (staged) c(
    "Unbiased estimate (%)",
    if (known) paste0("One-sided p-value for a rate of ", format(100 * stages$p0), "%") else "One-sided p-value",
    "Stages completed",
    if (known) paste0("Criterion (", stages$r + 1, " or more of ", stages$n, ")") else "Criterion"
  ))
  note <- c(
    "n (%): number of participants (% of N). Participants without a tumour assessment are in N.",
    if (staged) paste("The confidence interval, the unbiased estimate and the p-value take the two stages into account;",
                      "after stage 1 only, the interval is that of Clopper and Pearson.")
  )
  part <- function(columns, best, rate, further) {
    rbind(
      heading_row("Best overall response, n (%)", columns), table_rows(names(categories), 1, best),
      heading_row(label, columns), table_rows(labels, 1, rate),
      do.call(rbind, lapply(names(also), function(z) {
        rbind(heading_row(z, columns), table_rows(labels[1:2], 1, further[[z]]))
      }))
    )
  }
  if (shell) {
    arms <- arm_labels(study)
    fill <- function(x) sapply(arms, function(k) x)
    two <- fill(c("XX (XX.X)", "XX.X to XX.X"))
    x <- part(arms, fill(rep("XX (XX.X)", length(categories))),
              fill(c("XX (XX.X)", "XX.X to XX.X", if (staged) c("XX.X", "0.XXX", "X", "Met or not met"))),
              setNames(rep(list(two), length(also)), names(also)))
    return(output_ft(x, shell_n(arms), shell = TRUE, notes = c(note, notes)))
  }

  need(data, c(value, arm, id, also))
  if (anyDuplicated(data[[id]])) stop2("The data have more than one row for a participant; keep the best response.")
  a <- as_arm(data[[arm]], study)
  if (anyNA(a)) stop2(sum(is.na(a)), " participant(s) have no arm in ", arm, ".")
  v <- as.character(data[[value]])
  if (any(is.na(v) | !nzchar(v))) {
    stop2(sum(is.na(v) | !nzchar(v)), " participant(s) have no best response in ", value,
          ". Without an assessment it is not evaluable (NE), and the participant stays in the denominator.")
  }
  unknown <- setdiff(v, categories)
  if (length(unknown)) stop2("Unknown best response: ", paste(unknown, collapse = ", "), ". Add it to categories.")
  extra <- setdiff(ended, arm_labels(study))
  if (length(extra)) stop2("ended names an unknown cohort: ", paste(extra, collapse = ", "), ".")
  arms <- levels(droplevels(a))
  N <- vapply(arms, function(k) sum(a == k), 1L)
  alpha <- tryCatch(sample_size(study)$alpha, error = function(e) NULL) %||% ((1 - level) / 2)

  exact <- function(x, n) {
    e <- 100 * exact_interval(x, n, level)
    c(n_pct(x, n), limits_text(e[1], e[2]))
  }
  other_n <- FALSE
  rate <- sapply(arms, function(k) {
    x <- sum(v[a == k] %in% response)
    n <- N[[k]]
    if (!staged) return(exact(x, n))
    # No number that does not take the stages into account
    if (!known) return(c(n_pct(x, n), rep("-", 4), "Open"))
    over <- k %in% ended || x <= stages$r1
    if (over && n < stages$n1) return(c(exact(x, n), "-", "-", "0", "Open"))
    if (!over && n <= stages$n1) return(c(exact(x, n), "-", "-", if (n < stages$n1) "0" else "1", "Open"))
    stage <- if (over) 1 else 2
    r <- two_stage_rate(x, n, stages, stage, level, alpha)
    if (stage == 2 && n != stages$n) other_n <<- TRUE
    c(n_pct(x, n), limits_text(100 * r$lower, 100 * r$upper), fmt_num(100 * r$unbiased), fmt_p(r$p),
      as.character(stage), if (r$met) "Met" else "Not met")
  })
  best <- sapply(arms, function(k) {
    n_pct(vapply(categories, function(z) sum(v[a == k] == z), 1L), N[[k]])
  })
  further <- lapply(also, function(z) {
    sapply(arms, function(k) exact(sum(data[[z]][a == k] %in% "Y"), N[[k]]))
  })
  if (staged && !known) note <- c(note, "[The two-stage design is still open: fill in sample_size in study.yml.]")
  if (other_n) {
    note <- c(note, paste0("The number of participants in stage 2 differs from the plan: the criterion is met if the p-value is at most ",
                           format(alpha), "."))
  }
  output_ft(part(arms, matrix(best, length(categories), dimnames = list(NULL, arms)), rate, further), N,
            notes = c(note, notes))
}

#' Response rate in several analyses
#'
#' For the sensitivity and supplementary analyses of a response rate, one block per
#' analysis. Each analysis is a column of the data with `"Y"` for a participant with
#' a response by its rule and `"N"` for one without. A missing value means that the
#' participant does not belong to the analysis, so each block prints its own number
#' of participants. The intervals are those of Clopper and Pearson; they do not take
#' the two stages into account.
#'
#' With a `goal` the table also has the one-sided p-value of the exact binomial test
#' against this rate. It is below 0.025 exactly if the lower limit of the 95% confidence
#' interval is above the goal.
#'
#' If clusters were randomised, leave the intervals out with `level = NULL`: they ignore
#' that participants of one cluster are alike, and are too short.
#'
#' @inheritParams tlf_response
#' @param level Confidence level, or `NULL` for no intervals.
#' @param analyses Named character vector: columns with `"Y"` and `"N"`, with the
#'   labels to print as names.
#' @param goal Performance goal between 0 and 1, or `NULL` for none. With `NA` the row
#'   holds a placeholder.
#' @param label What a `"Y"` is, for the row with the numbers.
#' @return A flextable.
#' @export
#' @examples
#' study <- read_study(example_study("single_arm"))
#' tlf_rates(analyses = c("Response-evaluable set" = "RESPEVAL"))
#' d <- example_trial_data(study)
#' x <- merge(d$adrs, d$adsl[c("USUBJID", "RESPFL")])
#' x$RESPEVAL <- ifelse(x$RESPFL == "Y", ifelse(x$AVALC %in% c("CR", "PR"), "Y", "N"), NA)
#' tlf_rates(x, c("Response-evaluable set" = "RESPEVAL"))
tlf_rates <- function(data = NULL, analyses, arm = "TRT01A", id = "USUBJID", level = 0.95, goal = NULL,
                      label = "With a response", notes = NULL, study = current_study()) {
  if (is.null(names(analyses))) names(analyses) <- analyses
  shell <- is.null(data)
  open <- is.null(goal) || is.na(goal)
  if (!open && (goal <= 0 || goal >= 1)) stop2("goal is a proportion between 0 and 1.")
  labels <- c("Participants", paste0(label, ", n (%)"), if (!is.null(level)) paste0(format(100 * level), "% confidence interval (%)"),
              if (!is.null(goal)) paste("p-value, rate above", if (open) "[performance goal]" else short_pct(goal)))
  note <- c(paste0("n (%): number of participants (% of the participants in the analysis).",
                   if (!is.null(level)) " Intervals of Clopper and Pearson."), notes)
  block <- function(z, columns, cells) rbind(heading_row(z, columns), table_rows(labels, 1, cells))
  if (shell) {
    arms <- arm_labels(study)
    cells <- sapply(arms, function(k) c("XX", "XX (XX.X)", if (!is.null(level)) "XX.X to XX.X", if (!is.null(goal)) "0.XXX"))
    x <- do.call(rbind, lapply(names(analyses), block, columns = arms, cells = cells))
    return(output_ft(x, shell_n(arms), shell = TRUE, notes = note))
  }
  need(data, c(analyses, arm, id))
  if (anyDuplicated(data[[id]])) stop2("The data have more than one row for a participant.")
  a <- as_arm(data[[arm]], study)
  if (anyNA(a)) stop2(sum(is.na(a)), " participant(s) have no arm in ", arm, ".")
  arms <- levels(droplevels(a))
  rows <- lapply(names(analyses), function(z) {
    v <- as.character(data[[analyses[[z]]]])
    if (!all(v %in% c("Y", "N", NA))) stop2(analyses[[z]], " holds values other than Y, N and missing.")
    cells <- sapply(arms, function(k) {
      n <- sum(a == k & !is.na(v))
      if (n == 0) return(c("0", "-", if (!is.null(level)) "-", if (!is.null(goal)) "-"))
      x <- sum(v[a == k] %in% "Y")
      e <- if (!is.null(level)) 100 * exact_interval(x, n, level)
      c(as.character(n), n_pct(x, n), if (!is.null(level)) limits_text(e[1], e[2]),
        if (!is.null(goal)) if (open) "[p-value]" else fmt_p(stats::pbinom(x - 1, n, goal, lower.tail = FALSE)))
    })
    block(z, arms, cells)
  })
  output_ft(do.call(rbind, rows), vapply(arms, function(k) sum(a == k), 1L), notes = note)
}

# Times and events of one arm, checked
event_data <- function(data, time, censor, arm, reason = NULL, study) {
  need(data, c(time, censor, arm, reason))
  d <- data.frame(time = data[[time]], censor = data[[censor]], arm = as_arm(data[[arm]], study))
  if (!is.null(reason)) d$reason <- as.character(data[[reason]])
  if (anyNA(d$arm)) stop2(sum(is.na(d$arm)), " record(s) have no arm in ", arm, ".")
  if (!is.numeric(d$time) || anyNA(d$time) || any(d$time < 0)) {
    stop2(time, " holds a time that is missing or negative.")
  }
  # ADaM: 0 is an event, any higher number a reason for censoring
  if (!is.numeric(d$censor) || anyNA(d$censor)) stop2(censor, " is a number: 0 for an event, 1 or higher if censored.")
  d$event <- d$censor == 0
  d$arm <- droplevels(d$arm)
  d
}

km_fit <- function(time, event, level = 0.95, weights = NULL) {
  survival::survfit(survival::Surv(time, event) ~ 1, conf.type = "log-log", conf.int = level, weights = weights)
}

# Estimate and limits at the times wanted; nothing after the end of follow-up,
# unless the curve has reached zero
km_at <- function(fit, times) {
  t(vapply(times, function(t) {
    if (t > max(fit$time)) return(if (utils::tail(fit$surv, 1) == 0) c(0, NA, NA) else rep(NA_real_, 3))
    s <- summary(fit, times = t)
    c(s$surv, s$lower, s$upper)
  }, numeric(3)))
}

#' Table of a time to event
#'
#' Numbers of participants with and without the event, with the reasons, and
#' Kaplan-Meier estimates: quartiles of the time, percentages without an event at
#' the times wanted and the median follow-up. All confidence limits come from the
#' log-log transformation, those of the quartiles by the method of Brookmeyer and
#' Crowley. The follow-up is the median of the reverse Kaplan-Meier curve, in
#' which being censored is the event.
#'
#' @param data Data frame with one row per participant for a single endpoint, or
#'   `NULL` for the shell.
#' @param time Column with the time from the start to the event or the censoring.
#' @param censor Column that is 0 for an event and 1 or higher for a censored
#'   time, as `CNSR` in ADaM. This is the reverse of the event indicator of the
#'   package survival.
#' @param arm Column with the cohort or arm.
#' @param reason Column with the kind of event or the reason for censoring, or
#'   `NULL`.
#' @param times Times at which the percentage without an event is given.
#' @param unit Unit of the times, for the labels.
#' @param least Fewest participants of an arm for which Kaplan-Meier estimates are
#'   given. They say little about the duration of three responses, for example.
#' @param followup Give the median follow-up?
#' @param level Confidence level.
#' @param shell_events,shell_censored Kinds of event and reasons for censoring
#'   printed in the shell.
#' @inheritParams tlf_response
#' @return A flextable.
#' @references
#' Brookmeyer R, Crowley J (1982). A confidence interval for the median survival
#' time. *Biometrics* 38, 29-41. \doi{10.2307/2530286}
#'
#' Schemper M, Smith TL (1996). A note on quantifying follow-up in studies of
#' failure time. *Controlled Clinical Trials* 17, 343-346.
#' \doi{10.1016/0197-2456(96)00075-X}
#' @export
#' @examples
#' study <- read_study(example_study("single_arm"))
#' tlf_survival(times = c(4, 8, 12))
#' d <- example_trial_data(study)
#' tlf_survival(d$adtte[d$adtte$PARAMCD == "PFS", ], times = c(4, 8, 12))
tlf_survival <- function(data = NULL, time = "AVAL", censor = "CNSR", arm = "TRT01A",
                         reason = "EVNTDESC", times = c(6, 12), unit = "months", least = 1,
                         followup = TRUE, level = 0.95, notes = NULL,
                         shell_events = c("Progression", "Death"),
                         shell_censored = c("<Reason 1>", "<Reason 2>"), study = current_study()) {
  shell <- is.null(data)
  ci <- paste0(" (", format(100 * level), "% CI)")
  quarts <- paste0(c("First quartile", "Median", "Third quartile"), ci)
  at <- paste0("At ", format(times, trim = TRUE), " ", unit, ci)
  build <- function(columns, counts, times_part, at_part, follow) {
    rbind(
      heading_row("Participants, n (%)", columns), counts,
      heading_row(paste0("Time to the event (", unit, ")"), columns), table_rows(quarts, 1, times_part),
      heading_row("Without an event (%)", columns), table_rows(at, 1, at_part),
      if (followup) rbind(heading_row(paste0("Follow-up (", unit, ")"), columns),
                          table_rows("Median, reverse Kaplan-Meier", 1, follow))
    )
  }
  note <- c("n (%): number of participants (% of N). CI: confidence interval; NR: not reached.",
            "Times and percentages without an event are Kaplan-Meier estimates.",
            if (least > 1) paste0("Estimates are given for ", least, " or more participants."))
  if (shell) {
    arms <- arm_labels(study)
    fill <- function(x) rep(x, length(arms))
    one <- function(x) as.list(setNames(fill(x), arms))
    row <- function(label, level) table_rows(label, level, one("XX (XX.X)"))
    several <- function(labels) do.call(rbind, lapply(labels, row, level = 2))
    counts <- rbind(row("With an event", 1), if (!is.null(reason)) several(shell_events),
                    row("Censored", 1), if (!is.null(reason)) several(shell_censored))
    empty <- function(k) matrix("XX.X (XX.X to XX.X)", k, length(arms), dimnames = list(NULL, arms))
    x <- build(arms, counts, empty(3), empty(length(times)), one("XX.X"))
    return(output_ft(x, shell_n(arms), shell = TRUE, notes = c(note, notes)))
  }

  d <- event_data(data, time, censor, arm, reason, study)
  arms <- levels(d$arm)
  N <- vapply(arms, function(k) sum(d$arm == k), 1L)
  count <- function(label, keep, level) {
    n <- vapply(arms, function(k) sum(keep & d$arm == k), 1L)
    table_rows(label, level, as.list(setNames(n_pct(n, N), arms)))
  }
  reasons <- function(among) {
    if (is.null(reason)) return(NULL)
    r <- ifelse(is.na(d$reason) | !nzchar(d$reason), "Not stated", d$reason)
    t <- sort(table(r[among]), decreasing = TRUE)
    # One row "Event" under "With an event" would only repeat it
    if (identical(tolower(names(t)), "event")) return(NULL)
    do.call(rbind, lapply(names(t), function(z) count(z, among & r == z, 2)))
  }
  counts <- rbind(count("With an event", d$event, 1), reasons(d$event),
                  count("Censored", !d$event, 1), reasons(!d$event))
  value <- function(est, lower, upper, missing) {
    # A curve that has reached zero has no limits
    limits <- ifelse(is.na(lower) & is.na(upper) & missing == "-", "-", limits_text(lower, upper, 1, missing))
    ifelse(is.na(est) & missing == "-", "-", paste0(ifelse(is.na(est), missing, fmt_num(est, 1)), " (", limits, ")"))
  }
  fits <- lapply(arms, function(k) if (N[[k]] >= least) km_fit(d$time[d$arm == k], d$event[d$arm == k], level))
  each <- function(f, k) matrix(vapply(fits, function(z) if (is.null(z)) rep("-", k) else f(z), character(k)),
                                k, dimnames = list(NULL, arms))
  times_part <- each(function(z) {
    q <- stats::quantile(z, c(0.25, 0.5, 0.75))
    value(q$quantile, q$lower, q$upper, "NR")
  }, 3)
  at_part <- each(function(z) {
    s <- 100 * km_at(z, times)
    value(s[, 1], s[, 2], s[, 3], "-")
  }, length(times))
  follow <- vapply(arms, function(k) {
    if (N[[k]] < least) return("-")
    i <- d$arm == k
    m <- stats::quantile(km_fit(d$time[i], !d$event[i]), 0.5)$quantile
    if (is.na(m)) "NR" else fmt_num(m, 1)
  }, "")
  output_ft(build(arms, counts, times_part, at_part, as.list(follow)), N, notes = c(note, notes))
}

#' Kaplan-Meier curves
#'
#' One step curve per cohort or arm, with marks for censored participants and the
#' numbers at risk below the axis. Without data it draws the shell.
#'
#' @inheritParams tlf_survival
#' @param by Distance between the ticks of the time axis; chosen from the longest
#'   time if not given.
#' @param xlab,ylab Axis titles.
#' @param least Fewest participants of an arm for which a curve is drawn.
#' @param medians Draw dashed lines at the median of each curve? With `NULL` they are drawn
#'   if they stand far enough apart to be read.
#' @param weights Name of a column of `data` with a weight for each participant, for
#'   weighted curves such as those of an external control; `NULL` draws unweighted curves.
#' @return A ggplot. [fig_height()] gives the height that suits it.
#' @export
#' @examples
#' study <- read_study(example_study("single_arm"))
#' fig_survival()
#' d <- example_trial_data(study)
#' fig_survival(d$adtte[d$adtte$PARAMCD == "PFS", ], ylab = "Alive without progression (%)")
fig_survival <- function(data = NULL, time = "AVAL", censor = "CNSR", arm = "TRT01A", by = NULL,
                         xlab = "Months after the first dose", ylab = "Without an event (%)",
                         least = 1, medians = NULL, weights = NULL, study = current_study()) {
  shell <- is.null(data)
  few <- character()
  if (shell) {
    labels <- arm_labels(study)
    p <- (seq_len(20) - 0.5) / 20
    d <- do.call(rbind, lapply(seq_along(labels), function(i) {
      t <- (4 + 2.6 * i) * (-log(1 - p))^0.8
      data.frame(time = pmin(t, 18), event = t < 18 & seq_along(p) %% 6 != 0, arm = labels[i])
    }))
    d$arm <- factor(d$arm, labels)
  } else {
    d <- event_data(data, time, censor, arm, NULL, study)
    if (!is.null(weights)) {
      need(data, weights)
      d$weights <- data[[weights]]
    }
    few <- names(which(table(d$arm) < least))
    d <- d[!d$arm %in% few, ]
    if (!nrow(d)) stop2("No arm has ", least, " or more participants.")
    d$arm <- droplevels(d$arm)
  }
  arms <- levels(d$arm)
  k <- length(arms)
  longest <- max(d$time)
  by <- by %||% time_step(longest)
  ticks <- seq(0, ceiling(longest / by - 1e-9) * by, by)
  end <- max(ticks)
  fits <- lapply(arms, function(a) {
    rows <- d$arm == a
    if (is.null(weights)) km_fit(d$time[rows], d$event[rows]) else
      km_fit(d$time[rows], d$event[rows], weights = d$weights[rows])
  })
  arm_of <- function(x) factor(x, arms)
  curve <- do.call(rbind, lapply(seq_len(k), function(i) {
    data.frame(time = c(0, fits[[i]]$time), surv = c(1, fits[[i]]$surv), arm = arm_of(arms[i]))
  }))
  marks <- do.call(rbind, lapply(seq_len(k), function(i) {
    hit <- fits[[i]]$n.censor > 0
    data.frame(time = fits[[i]]$time[hit], surv = fits[[i]]$surv[hit], arm = arm_of(rep(arms[i], sum(hit))))
  }))
  half <- vapply(fits, function(z) as.numeric(stats::quantile(z, 0.5)$quantile), 0)
  half <- sort(half[!is.na(half)])
  drop <- medians %||% (length(half) > 0 && all(diff(half) > 0.05 * end))
  risk <- expand.grid(time = ticks, i = seq_len(k))
  risk$at <- risk$time
  risk$arm <- arm_of(arms[risk$i])
  risk$text <- if (shell) "XX" else mapply(function(t, i) as.character(sum(d$arm == arms[i] & d$time >= t)), risk$time, risk$i)
  if (!is.null(ylab)) ylab <- wrap(ylab, 2.4, look$text, even = TRUE)
  below <- rows_below(risk, "Number at risk", xlab, ylab, "100")
  note <- c(
    if (nrow(marks)) "Vertical marks: censored participants.",
    if (drop && length(half)) "Dashed lines: median.",
    if (length(few)) paste0("Not drawn, with fewer than ", least, " participants: ", paste(few, collapse = ", "), ".")
  )
  rows <- if (k > 1) legend_rows(arms, 26) else 0
  grid <- seq(0, 1, 0.25)
  dashed <- function(x, xend, y, yend) {
    ggplot2::annotate("segment", x = x, xend = xend, y = y, yend = yend, colour = look$rule, linewidth = look$thin, linetype = "42")
  }
  out <- ggplot2::ggplot(curve, ggplot2::aes(.data$time, .data$surv)) +
    (if (drop && length(half)) list(dashed(0, max(half), 0.5, 0.5), dashed(half, half, 0.5, 0))) +
    ggplot2::geom_step(ggplot2::aes(colour = .data$arm, linetype = .data$arm), linewidth = look$data) +
    ggplot2::geom_linerange(data = marks, ggplot2::aes(ymin = .data$surv - 0.022, ymax = .data$surv + 0.022, colour = .data$arm),
                            linewidth = 0.6, show.legend = FALSE) +
    ggplot2::scale_colour_manual(values = arm_colours(study)[arms]) +
    ggplot2::scale_linetype_manual(values = arm_dashes(study)[arms]) +
    # The mark of someone censored before the first event reaches above 100%; without
    # oob it would be left out
    ggplot2::scale_y_continuous(breaks = grid, labels = 100 * grid, limits = c(0, 1), oob = function(x, ...) x,
                                expand = ggplot2::expansion(c(0, 0.02))) +
    ggplot2::scale_x_continuous(breaks = ticks, labels = axis_numbers(log = TRUE), limits = c(0, end),
                                expand = ggplot2::expansion(c(0.03, 0.03))) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(x = xlab, y = ylab) +
    theme_trial() +
    ggplot2::theme(legend.key.width = ggplot2::unit(26, "pt")) +
    legend_in(max(1, rows), c("colour", "linetype")) +
    below$layers
  if (k == 1) out <- out + ggplot2::theme(legend.position = "none")
  finish(out, note, shell, 2.4, legend = rows, xlab = length(xlab), other = below$depth)
}

# Blue for a response, grey for no change, orange for growth, no fill if nothing
# can be said. The letters at the zero line repeat the coding.
response_colours <- c(CR = "#0E3D7E", PR = "#338CED", SD = "#9CA3AF", PD = "#E0691C", NE = "#FFFFFF")

#' Change in tumour size of each participant
#'
#' Waterfall plot: one bar per participant with the best change of the sum of
#' diameters from baseline, sorted within the cohort, with the best overall
#' response as colour and as letters.
#'
#' @inheritParams tlf_response
#' @param data Data frame with one row per participant, or `NULL` for the shell.
#' @param value Column with the best change from baseline in percent. Participants
#'   without a value have no bar; the note under the figure gives their number.
#' @param arm Column with the cohort or arm.
#' @param best Column with the best overall response.
#' @param limits Reference lines: by RECIST 1.1 a reduction of 30% is needed for a
#'   partial response, and an increase of 20% for progression.
#' @param ylab Axis title.
#' @return A ggplot. [fig_height()] gives the height that suits it.
#' @export
#' @examples
#' study <- read_study(example_study("single_arm"))
#' fig_waterfall()
#' d <- example_trial_data(study)
#' fig_waterfall(d$adrs)
fig_waterfall <- function(data = NULL, value = "PCHGBEST", best = "AVALC", arm = "TRT01A",
                          categories = best_responses, limits = c(-30, 20),
                          ylab = "Best change in the sum of diameters (%)", study = current_study()) {
  shell <- is.null(data)
  arms <- arm_labels(study)
  if (shell) {
    d <- do.call(rbind, lapply(seq_along(arms), function(i) {
      v <- round(seq(48 - 6 * i, -72, length.out = 18 + 4 * (i %% 3)))
      data.frame(value = v, arm = factor(arms[i], arms),
                 best = ifelse(v >= 20, categories[4], ifelse(v > -30, categories[3], categories[2])))
    }))
    without <- 0
  } else {
    need(data, c(value, best, arm))
    d <- data.frame(value = data[[value]], arm = as_arm(data[[arm]], study), best = as.character(data[[best]]))
    if (anyNA(d$arm)) stop2(sum(is.na(d$arm)), " participant(s) have no arm in ", arm, ".")
    unknown <- setdiff(d$best, categories)
    if (length(unknown)) stop2("Unknown best response: ", paste(unknown, collapse = ", "), ". Add it to categories.")
    d$arm <- droplevels(d$arm)
    without <- tapply(is.na(d$value), d$arm, sum)
    d <- d[!is.na(d$value), ]
  }
  d <- d[order(d$arm, -d$value), ]
  d$x <- stats::ave(seq_len(nrow(d)), d$arm, FUN = seq_along)
  d$best <- factor(d$best, categories)
  cut <- d$value > 100
  d$shown <- pmin(d$value, 100)
  colours <- setNames(rep_len(response_colours, length(categories)), categories)
  used <- categories[categories %in% as.character(d$best)]
  labels <- paste0(names(used), " (", used, ")")
  note <- c(
    minus(paste0("Dashed lines: ", limits[1], "% and +", limits[2], "%.")),
    if (sum(without) > 0) paste0("Without a measurement after baseline: ",
                                 paste(paste(names(without), without), collapse = ", "), "."),
    if (any(cut)) paste0(sum(cut), " bar(s) above +100% are cut.")
  )
  breaks <- c(-100, -60, limits[1], 0, limits[2], 60, 100)
  # A landscape page is too low for more than two cohorts below each other
  k <- length(unique(d$arm))
  across <- if (figure_width() > 7 && k > 2) 2 else 1
  down <- ceiling(k / across)
  inches <- (figure_width() - 0.65) / across - 0.2 * (across - 1)
  # The letters stand upright if the bars are narrow, and are left out if there is no room
  pitch <- inches / max(d$x)
  upright <- pitch < text_width("PD", look$small) + 0.03
  letters <- if (pitch < 0.9 * look$small / 72) NULL else
    # On the free side of the zero line, where no reference line crosses them
    ggplot2::geom_text(ggplot2::aes(y = 0, label = .data$best,
                                    vjust = if (upright) 0.5 else ifelse(.data$shown >= 0, 1.5, -0.5),
                                    hjust = if (upright) ifelse(.data$shown >= 0, 1.08, -0.08) else 0.5),
                       angle = if (upright) 90 else 0, size = look$small / ggplot2::.pt, colour = look$ink, family = figure_font())
  rows <- legend_rows(labels, 9)
  p <- ggplot2::ggplot(d, ggplot2::aes(.data$x, .data$shown)) +
    ggplot2::geom_hline(yintercept = limits, colour = look$rule, linewidth = look$thin, linetype = "42") +
    ggplot2::geom_col(ggplot2::aes(fill = .data$best), width = 0.78, colour = look$rule, linewidth = 0.2) +
    ggplot2::geom_hline(yintercept = 0, colour = look$rule, linewidth = look$thin) +
    letters +
    ggplot2::facet_wrap(~arm, ncol = across,
                        labeller = ggplot2::as_labeller(function(x) wrap(x, inches, look$text, bold = TRUE))) +
    ggplot2::scale_fill_manual(values = colours[used], breaks = used, labels = labels) +
    ggplot2::scale_y_continuous(breaks = breaks, labels = axis_numbers(shell, c(limits, 0)),
                                expand = ggplot2::expansion(add = 14)) +
    ggplot2::scale_x_continuous(breaks = NULL, expand = ggplot2::expansion(add = 0.5)) +
    ggplot2::labs(x = "Participants, sorted by change", y = if (!is.null(ylab)) wrap(ylab, 1.4 * down + 0.2 * (down > 1), look$text, even = TRUE)) +
    theme_trial() +
    ggplot2::theme(axis.line.x = ggplot2::element_blank(), legend.key.size = ggplot2::unit(9, "pt"),
                   panel.spacing.y = ggplot2::unit(4, "pt")) +
    legend_in(rows, "fill")
  finish(p, note, shell, 1.4 * down, legend = rows, strips = down, labels = 0, other = 4 * (down - 1))
}

#' Course of single participants
#'
#' Swimmer plot: one bar per participant for the time on treatment, with marks for
#' the events. An arrow at the end of a bar stands for treatment that goes on.
#'
#' @inheritParams tlf_response
#' @param data Data frame with one row per participant, or `NULL` for the shell.
#' @param marks Data frame with one row per mark, or `NULL`. Participants that are
#'   not in `data` are left out.
#' @param end Column of `data` with the time on treatment.
#' @param ongoing Column of `data` with `"Y"` if the treatment goes on, or `NULL`.
#' @param time,mark Columns of `marks` with the time and the kind of mark. The
#'   levels of a factor give the order of the legend.
#' @param shell_marks Kinds of marks drawn in the shell.
#' @param xlab Axis title.
#' @return A ggplot. [fig_height()] gives the height that suits it.
#' @export
#' @examples
#' study <- read_study(example_study("single_arm"))
#' fig_swimmer()
#' d <- example_trial_data(study)
#' responders <- d$adrs$USUBJID[d$adrs$AVALC %in% c("CR", "PR")]
#' fig_swimmer(d$adex[d$adex$USUBJID %in% responders, ], d$admark)
fig_swimmer <- function(data = NULL, marks = NULL, end = "TRTDURM", ongoing = "ONGOFL",
                        time = "AVAL", mark = "EVENT", arm = "TRTA", id = "USUBJID",
                        shell_marks = c("First response", "Progression", "Death"),
                        xlab = "Months after the first dose", study = current_study()) {
  shell <- is.null(data)
  arms <- arm_labels(study)
  if (shell) {
    d <- expand.grid(k = 1:5, arm = factor(arms, arms))
    d$id <- sprintf("%d", seq_len(nrow(d)))
    d$end <- 3 + 1.9 * d$k + 0.7 * as.integer(d$arm)
    d$on <- d$k == 5
    m <- do.call(rbind, lapply(seq_along(shell_marks), function(j) {
      hit <- if (j == 1) rep(TRUE, nrow(d)) else !d$on & d$k %% 2 == j %% 2
      data.frame(id = d$id, at = if (j == 1) 1.8 + 0.4 * (d$k %% 3) else d$end + 0.9 * (j - 2), arm = d$arm,
                 mark = shell_marks[j])[hit, ]
    }))
    m$mark <- factor(m$mark, shell_marks)
  } else {
    need(data, c(end, ongoing, arm, id))
    if (anyDuplicated(data[[id]])) stop2("The data have more than one row for a participant.")
    d <- data.frame(id = as.character(data[[id]]), arm = as_arm(data[[arm]], study), end = data[[end]],
                    on = if (is.null(ongoing)) FALSE else data[[ongoing]] %in% "Y")
    if (anyNA(d$arm) || anyNA(d$end)) stop2("A participant has no arm or no time on treatment.")
    d$arm <- droplevels(d$arm)
    m <- NULL
    if (!is.null(marks)) {
      need(marks, c(time, mark, id))
      m <- data.frame(id = as.character(marks[[id]]), at = marks[[time]], mark = marks[[mark]])
      if (!is.factor(m$mark)) m$mark <- factor(m$mark, unique(m$mark))
      m <- m[m$id %in% d$id & !is.na(m$at), ]
      m$arm <- d$arm[match(m$id, d$id)]
    }
  }
  # Longest bar at the top of each cohort
  order <- d$id[order(d$arm, d$end)]
  d$row <- factor(d$id, order)
  if (!is.null(m)) m$row <- factor(m$id, order)
  if (!is.null(m) && nlevels(m$mark) > 5) stop2("There are shapes for 5 kinds of marks.")
  far <- max(d$end, m$at)
  shapes <- c(24, 21, 4, 22, 23)
  fills <- c("#0E3D7E", "#E0691C", look$ink, "#FFFFFF", "#009681")
  tints <- vapply(arm_colours(study)[levels(d$arm)], tint, "", amount = 0.55)
  # Thinner bars if there are many participants, and no numbers beside them if they would
  # run into each other. pitch: distance of the rows in points
  pitch <- min(13.7, 72 * (most_height() - 1.3) / nrow(d))
  cohort <- function(x) wrap(x, 1.15, look$text, bold = TRUE)
  strip <- max(text_width(cohort(levels(d$arm)), bold = TRUE))
  p <- ggplot2::ggplot(d, ggplot2::aes(y = .data$row)) +
    ggplot2::geom_segment(ggplot2::aes(x = 0, xend = .data$end, yend = .data$row, colour = .data$arm),
                          linewidth = 3.2 * pitch / 13.7, show.legend = FALSE) +
    ggplot2::scale_colour_manual(values = tints)
  if (any(d$on)) {
    p <- p + ggplot2::geom_segment(data = d[d$on, ], ggplot2::aes(x = .data$end, xend = .data$end + far * 0.035, yend = .data$row),
                                   arrow = ggplot2::arrow(length = ggplot2::unit(5, "pt"), type = "closed"),
                                   linewidth = 0.5, colour = look$ink)
  }
  rows <- 0
  if (!is.null(m) && nrow(m)) {
    kinds <- levels(m$mark)
    rows <- legend_rows(kinds, 12)
    p <- p + ggplot2::geom_point(data = m, ggplot2::aes(.data$at, .data$row, shape = .data$mark, fill = .data$mark),
                                 size = 2.3 * max(0.6, pitch / 13.7), stroke = 0.6, colour = look$ink) +
      ggplot2::scale_shape_manual(values = setNames(shapes[seq_along(kinds)], kinds), drop = FALSE) +
      ggplot2::scale_fill_manual(values = setNames(fills[seq_along(kinds)], kinds), drop = FALSE) +
      legend_in(rows, c("shape", "fill"))
  }
  p <- p +
    ggplot2::facet_grid(arm ~ ., scales = "free_y", space = "free_y", labeller = ggplot2::as_labeller(cohort)) +
    ggplot2::scale_x_continuous(breaks = function(l) seq(0, l[2], time_step(l[2])), labels = axis_numbers(log = TRUE),
                                expand = ggplot2::expansion(c(0, 0.04)), limits = c(0, NA)) +
    ggplot2::labs(x = xlab, y = "Participant") +
    theme_trial() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(),
                   panel.grid.major.x = ggplot2::element_line(colour = look$grid, linewidth = look$thin),
                   panel.spacing.y = ggplot2::unit(6, "pt"),
                   legend.key.width = ggplot2::unit(12, "pt"),
                   axis.text.y = if (pitch < 1.1 * look$small) ggplot2::element_blank() else ggplot2::element_text(size = look$small),
                   strip.text.y = ggplot2::element_text(angle = 0, hjust = 0, margin = ggplot2::margin(l = 6)))
  if (shell) p <- p + ggplot2::scale_y_discrete(labels = function(x) rep("XXXX", length(x)))
  # A cohort with one participant is lower than its name
  names <- tapply(d$id, d$arm, length)
  least <- 1.08 * look$text * lines_of(cohort(names(names))) + 2
  k <- length(names)
  finish(p, c("Bars: time on treatment.", if (any(d$on)) "Arrow: treatment goes on."), shell,
         sum(pmax(pitch * (names + 0.2), least)) / 72, legend = rows, other = 6 * (k - 1))
}
