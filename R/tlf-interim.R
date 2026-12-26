#' Tables and figures of a group sequential or adaptive design
#'
#' For the analysis plan and the protocol. `tlf_boundaries()` lists the bounds of each
#' analysis and `fig_boundaries()` draws them. `tlf_operating()` gives the operating
#' characteristics under several true differences, and `fig_second_stage()` the rule for
#' the size of the second stage of an adaptive design. All of them read the sections
#' `interim:` and `sample_size:` of `study.yml` ([interim_design()], [sample_size()]); while
#' a setting is a placeholder they show XX.
#'
#' The operating characteristics of a group sequential design are exact (numerical
#' integration). Those of an adaptive design come from a simulation of the z statistics of
#' the two stages, which are normal with the information of the planned numbers; for a
#' binary endpoint the information is that of the assumed proportions.
#'
#' @inheritParams cover_page
#' @param digits Decimal places of the bounds.
#' @return A flextable, or a ggplot that [fig_height()] knows the height of.
#' @export
#' @examples
#' study <- read_study(example_study())
#' study$interim <- list(type = "adaptive", information = 0.5, spending = "obf", futility = 0,
#'                       conditional_power = 0.9, promising = 0.3, max_increase = 2)
#' tlf_boundaries(study)
#' tlf_operating(study, nsim = 2000)
#' fig_boundaries(study)
#' fig_second_stage(study)
tlf_boundaries <- function(study = current_study(), digits = 3) {
  d <- design_of(study)
  n <- sample_size(study)
  K <- length(d$t)
  known <- !is.na(d$inflation)
  num <- function(x, k, small = FALSE) {
    if (known) fmt_num(x, k) else rep(if (small) paste0("X.", strrep("X", k)) else xx(k), length(x))
  }
  pct <- function(x) if (known) paste0(fmt_num(100 * x, 1), "%") else rep("XX%", K)
  fut <- any(is.finite(d$lower[-K])) || anyNA(d$futility)
  out <- data.frame(
    analysis = c(if (K == 2) "Interim" else paste("Interim", seq_len(K - 1)), "Final"),
    share = if (anyNA(d$t)) c(rep("XX%", K - 1), "100%") else short_pct(d$t),
    n = if (known && !is.na(n$per_arm)) as.character(n$looks_per_arm) else rep("XX", K),
    upper = num(d$upper, digits, TRUE),
    p = num(1 - stats::pnorm(d$upper), 4, TRUE),
    spent = num(d$spent, 4, TRUE)
  )
  if (fut) out$lower <- c(num(d$lower[-K], digits, TRUE), "-")
  out$h1 <- pct(d$h1$efficacy)
  ft <- flextable::flextable(out)
  ft <- flextable::set_header_labels(ft, values = list(
    analysis = "Analysis", share = "Share of the information", n = "Participants per arm",
    upper = "Efficacy bound (z)", p = "One-sided p-value at the bound", spent = "Alpha spent up to the analysis",
    lower = "Futility bound (z)", h1 = "Stop for efficacy if the assumed effect is true"))
  ft <- trial_ft(ft, "output", widths = c(0.8, 0.75, 0.75, 0.7, 0.8, 0.75, if (fut) 0.7, 0.95))
  ft <- flextable::align(ft, align = "center", part = "all")
  ft <- flextable::align(ft, j = 1, align = "left", part = "all")
  spending <- switch(d$spending, obf = "the O'Brien-Fleming type", pocock = "the Pocock type",
                     hsd = paste0("Hwang, Shih and DeCani with \u03b3 = ", minus(format(d$gamma))))
  notes <- paste0("Efficacy: the trial stops at an analysis if the combined z statistic is at or above the bound. The bounds come from ",
                  "the alpha-spending function of ", spending, " (Lan and DeMets 1983) at the one-sided level of ",
                  short_pct(d$alpha), ". The stages are combined with weights fixed in the plan, so bounds and weights stay ",
                  "as planned if an analysis comes at another share of the information.")
  if (fut) {
    notes <- c(notes, paste0(
      "Futility: the trial stops at an interim analysis if the z statistic is below the bound. The bound is non-binding: ",
      "the efficacy bounds do not count on it", if (known) paste0(
        ". If the assumed effect is true, the trial stops for futility with a probability of ",
        paste_and(paste0(fmt_num(100 * d$h1$futility[-K], 1), "%")), if (K > 2) " at the interim analyses"), "."))
  }
  notes <- c(notes, paste0(
    "Effect assumed for the sample size; the probabilities add up to the power of ",
    if (known) paste0(fmt_num(100 * d$h1$reject, 1), "%") else "XX%",
    if (d$type == "adaptive") ". Participants as planned, before a change of the size of the second stage." else "."))
  add_notes(ft, notes)
}

#' @rdname tlf_boundaries
#' @param effects True differences, on the scale of `delta` (or `p_test - p_control`) in
#'   `study.yml`. Default: 0, half, three quarters, all and one and a quarter of the assumed
#'   difference.
#' @param nsim Simulated trials for each difference (adaptive design only).
#' @param seed Seed of the random numbers.
#' @export
tlf_operating <- function(study = current_study(), effects = NULL, nsim = 100000, seed = 1) {
  d <- design_of(study)
  n <- sample_size(study)
  K <- length(d$t)
  adaptive <- d$type == "adaptive"
  fut <- any(is.finite(d$lower[-K])) || anyNA(d$futility)
  unit <- interim_unit(n)
  # Differences test product minus control, below 0 for a benefit if low values are better;
  # a positive z statistic favours the test product
  sign <- if (isFALSE(d$high_is_good)) -1 else 1
  assumed_gap <- sign * abs(switch(n$type, continuous = n$delta, binary = n$p_test - n$p_control, NA_real_))
  known <- !is.na(d$inflation) && !is.na(n$per_arm) && !is.na(unit)
  multiples <- c(0, 0.5, 0.75, 1, 1.25)
  effects <- effects %||% (multiples * assumed_gap)
  effects[effects %in% 0] <- 0
  if (known) {
    rows <- if (adaptive) {
      interim_simulation(d, n = n$per_arm, unit = unit, effects = sign * effects, nsim = nsim, seed = seed)
    } else {
      do.call(rbind, lapply(sign * effects, function(theta) {
        pr <- gs_probabilities(d, theta * sqrt(n$per_arm * unit))
        data.frame(effect = theta, reject = pr$reject, stop_efficacy = sum(pr$efficacy[-K]),
                   stop_futility = sum(pr$futility[-K]), larger = 0, expected_n = pr$expected * n$per_arm)
      }))
    }
    rows$effect <- effects
    pct <- function(x) paste0(fmt_num(100 * x, 1), "%")
    scale <- if (n$type == "binary") 100 else 1
    digits <- if (n$type == "binary") 0 else 1
    assumed <- abs(rows$effect - assumed_gap) < 1e-9
    out <- data.frame(
      effect = paste0(minus(fmt_num(scale * rows$effect, digits)), ifelse(assumed, " (assumed)", "")),
      reject = pct(rows$reject), stop_efficacy = pct(rows$stop_efficacy),
      stop_futility = pct(rows$stop_futility), larger = pct(rows$larger), expected_n = fmt_num(rows$expected_n, 0))
  } else {
    k <- length(effects)
    out <- data.frame(effect = rep("XX", k), reject = "XX%", stop_efficacy = "XX%", stop_futility = "XX%",
                      larger = "XX%", expected_n = "XX")
  }
  if (!fut) out$stop_futility <- NULL
  if (!adaptive) out$larger <- NULL
  unit_label <- if (n$type == "binary") " (percentage points)" else if (!is_blank(study$sample_size$unit)) paste0(" (", study$sample_size$unit, ")") else ""
  ft <- flextable::flextable(out)
  ft <- flextable::set_header_labels(ft, values = list(
    effect = paste0("True difference", unit_label), reject = "Null hypothesis rejected",
    stop_efficacy = if (K == 2) "Stop for efficacy at the interim analysis" else "Stop for efficacy at an interim analysis",
    stop_futility = if (K == 2) "Stop for futility at the interim analysis" else "Stop for futility at an interim analysis",
    larger = "Second stage enlarged", expected_n = "Expected participants per arm"))
  ft <- trial_ft(ft, "output", widths = c(1.5, rep(4.7 / (ncol(out) - 1), ncol(out) - 1)))
  ft <- flextable::align(ft, align = "center", part = "all")
  ft <- flextable::align(ft, j = 1, align = "left", part = "all")
  notes <- if (adaptive) {
    c(paste0(format(nsim, big.mark = ",", scientific = FALSE), " simulated trials for each difference (seed ", seed, "). The z statistics of the ",
             "two stages are normal with the information of the planned numbers", if (n$type == "binary") " and of the assumed proportions",
             "; the standard error of a probability near 50% is ", fmt_num(100 * sqrt(0.25 / nsim), 1), " percentage points."),
      if (known) paste0("The second stage has at most ", n$largest_per_arm - n$looks_per_arm[1], " participants per arm, the trial ",
                        n$largest_per_arm, " per arm."))
  } else {
    "Exact probabilities, by numerical integration."
  }
  notes <- c(notes, paste0("A true difference of 0 gives the type I error, one-sided; the futility bound counts as followed. ",
                           "Participants per arm with a value of the primary endpoint."))
  if (!fut) notes[length(notes)] <- "A true difference of 0 gives the type I error, one-sided. Participants per arm with a value of the primary endpoint."
  add_notes(ft, notes)
}

# Information that one participant per arm adds to the comparison
interim_unit <- function(n) {
  switch(n$type,
    continuous = 1 / (2 * n$sd^2),
    binary = 1 / (n$p_test * (1 - n$p_test) + n$p_control * (1 - n$p_control)),
    NA_real_)
}

design_of <- function(study) {
  d <- interim_design(study)
  if (is.null(d)) stop2("study.yml has no section interim:, so the trial has no interim analysis.")
  d
}

#' @rdname tlf_boundaries
#' @export
fig_boundaries <- function(study = current_study()) {
  d <- design_of(study)
  n <- sample_size(study)
  K <- length(d$t)
  shell <- is.na(d$inflation)
  if (shell) {
    # An example of the shape, marked as a shell
    t <- if (anyNA(d$t)) seq_len(K) / K else d$t
    d <- interim_design(list(interim = list(type = d$type, information = t[-K], spending = d$spending, gamma = -4,
                                            futility = if (anyNA(d$futility) || any(is.finite(d$futility))) 0),
                             sample_size = list(alpha = 0.05, sides = 2, power = 0.9)))
  }
  fut <- any(is.finite(d$lower[-K]))
  pal <- trial_palette()
  bounds <- data.frame(t = d$t, z = d$upper, kind = "Efficacy bound")
  if (fut) bounds <- rbind(bounds, data.frame(t = d$t[-K], z = d$lower[-K], kind = "Futility bound"))
  futility_line <- if (fut) data.frame(t = d$t, z = c(d$lower[-K], d$upper[K]))
  low <- min(c(-1, d$lower[is.finite(d$lower)])) - 0.9
  high <- max(d$upper) + 1.1
  labels <- if (shell) c(rep("XX%\nXX per arm", K - 1), "100%\nXX per arm") else
    paste0(short_pct(d$t), "\n", if (!is.na(n$per_arm)) paste(n$looks_per_arm, "per arm") else "XX per arm")
  ref <- stats::qnorm(1 - d$alpha)
  area <- data.frame(x = c(d$t[1], d$t[1], if (fut) d$t[1]),
                     y = c(d$upper[1] + 0.8, if (fut) (d$upper[1] + d$lower[1]) / 2 else ref - 0.8,
                           if (fut) d$lower[1] - 0.6),
                     label = c("Stop for efficacy", "Continue", if (fut) "Stop for futility"))
  values <- bounds
  values$text <- if (shell) xx(2) else fmt_num(values$z, 2)
  # Above an efficacy bound, below a futility bound
  values$vjust <- ifelse(values$kind == "Efficacy bound", -0.9, 1.9)
  p <- ggplot2::ggplot() +
    ggplot2::geom_hline(yintercept = ref, colour = look$rule, linewidth = look$thin, linetype = "42") +
    ggplot2::geom_hline(yintercept = 0, colour = look$grid, linewidth = look$thin) +
    ggplot2::geom_line(ggplot2::aes(.data$t, .data$z), data = bounds[bounds$kind == "Efficacy bound", ],
                       colour = pal$main, linewidth = look$data) +
    (if (fut) ggplot2::geom_line(ggplot2::aes(.data$t, .data$z), data = futility_line, colour = arm_hues[2],
                                 linewidth = look$data, linetype = "42")) +
    ggplot2::geom_point(ggplot2::aes(.data$t, .data$z, shape = .data$kind, fill = .data$kind), data = bounds,
                        colour = "white", size = 3, stroke = 0.6) +
    ggplot2::geom_text(ggplot2::aes(.data$t, .data$z, label = minus(.data$text), vjust = .data$vjust), data = values, hjust = 0.5,
                       colour = look$ink, size = look$small / ggplot2::.pt, family = figure_font()) +
    ggplot2::geom_text(ggplot2::aes(.data$x, .data$y, label = .data$label), data = area, hjust = 1, nudge_x = -0.03,
                       colour = look$soft, size = look$small / ggplot2::.pt, family = figure_font()) +
    ggplot2::annotate("text", x = 0.02, y = ref, label = paste0("Single analysis: ", fmt_num(ref, 2)), hjust = 0,
                      vjust = -0.8, colour = look$soft, size = look$small / ggplot2::.pt, family = figure_font()) +
    ggplot2::scale_shape_manual(values = c("Efficacy bound" = 21, "Futility bound" = 24)) +
    ggplot2::scale_fill_manual(values = c("Efficacy bound" = pal$main, "Futility bound" = arm_hues[2])) +
    ggplot2::scale_x_continuous(limits = c(0, 1.12), breaks = d$t, labels = labels, expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = c(low, high), labels = function(v) minus(format(v, trim = TRUE))) +
    ggplot2::labs(x = "Share of the information at the analysis", y = "z statistic") +
    theme_trial()
  if (!fut) p <- p + ggplot2::theme(legend.position = "none")
  note <- paste0("Dashed grey line: bound of a single analysis at the one-sided level of ", short_pct(d$alpha), ".",
                 if (fut) " The futility bound is non-binding.")
  finish(p, note, shell, 2.6, legend = if (fut) 1 else 0, labels = 2, numbers = "none")
}

#' @rdname tlf_boundaries
#' @export
fig_second_stage <- function(study = current_study()) {
  d <- design_of(study)
  if (d$type != "adaptive") stop2("fig_second_stage() is for type: adaptive under interim: in study.yml")
  n <- sample_size(study)
  unit <- interim_unit(n)
  shell <- is.na(d$inflation) || is.na(n$per_arm) || is.na(unit)
  if (shell) {
    d <- interim_design(list(interim = list(type = "adaptive", information = 0.5, spending = "obf", futility = 0,
                                            conditional_power = 0.9, promising = 0.3, max_increase = 2),
                             sample_size = list(alpha = 0.05, sides = 2, power = 0.9)))
    first <- 50; second <- 50; unit <- 1 / 2
  } else {
    first <- n$looks_per_arm[1]
    second <- n$per_arm - first
  }
  i1 <- first * unit
  i2 <- second * unit
  z1 <- seq(max(-1, if (is.finite(d$lower[1])) d$lower[1] - 0.6 else -1), d$upper[1] + 0.4, length.out = 401)
  go <- z1 >= d$lower[1] & z1 < d$upper[1]
  size <- ifelse(go, ceiling(interim_size(d, z1, i1, i2) / unit - 1e-9), 0)
  planned_cp <- ifelse(go, conditional_power(d, z1, z1 / sqrt(i1), i2), NA)
  new_cp <- ifelse(go, conditional_power(d, z1, z1 / sqrt(i1), size * unit), NA)
  panel <- c("Participants per arm in the second stage", "Conditional power at the observed effect")
  a <- rbind(data.frame(z = z1, y = ifelse(go, second, 0), what = "Planned size", panel = panel[1]),
             data.frame(z = z1, y = size, what = "New size", panel = panel[1]))
  b <- rbind(data.frame(z = z1, y = 100 * planned_cp, what = "Planned size", panel = panel[2]),
             data.frame(z = z1, y = 100 * new_cp, what = "New size", panel = panel[2]))
  b <- b[!is.na(b$y), ]
  lines <- rbind(a, b)
  lines$panel <- factor(lines$panel, panel)
  lines$what <- factor(lines$what, c("Planned size", "New size"))
  # Edges of the zone in which the second stage is enlarged: the conditional power with
  # the planned size reaches promising, and conditional_power
  edge <- function(level) {
    f <- function(z) conditional_power(d, z, z / sqrt(i1), i2) - level
    from <- if (is.finite(d$lower[1])) d$lower[1] else -6
    if (level <= 0 || f(from) >= 0) return(from)
    if (f(d$upper[1]) < 0) return(d$upper[1])
    stats::uniroot(f, c(from, d$upper[1]), tol = 1e-8)$root
  }
  zone <- c(edge(d$promising), edge(d$conditional_power))
  pal <- trial_palette()
  marks <- data.frame(z = unique(c(d$lower[is.finite(d$lower)][1], zone, d$upper[1])))
  marks <- marks[!is.na(marks$z), , drop = FALSE]
  p <- ggplot2::ggplot(lines, ggplot2::aes(.data$z, .data$y, colour = .data$what, linetype = .data$what)) +
    ggplot2::geom_vline(ggplot2::aes(xintercept = .data$z), data = marks, colour = look$rule, linewidth = look$thin,
                        linetype = "12") +
    ggplot2::geom_line(linewidth = look$data) +
    ggplot2::facet_wrap(~panel, ncol = 1, scales = "free_y") +
    ggplot2::scale_colour_manual(values = c("Planned size" = look$rule, "New size" = pal$main)) +
    ggplot2::scale_linetype_manual(values = c("Planned size" = "42", "New size" = "solid")) +
    ggplot2::scale_x_continuous(labels = function(v) minus(format(v, trim = TRUE))) +
    ggplot2::scale_y_continuous(labels = function(v) minus(format(v, trim = TRUE)), limits = c(0, NA)) +
    ggplot2::labs(x = "z statistic at the interim analysis", y = NULL) +
    theme_trial()
  stops <- if (is.finite(d$lower[1])) paste0("The trial stops for futility below z = ", minus(fmt_num(d$lower[1], 2)), " and for efficacy at ") else
    "The trial stops for efficacy at "
  note <- paste0(
    stops, fmt_num(d$upper[1], 2), " or above. ",
    if (zone[2] > zone[1]) paste0(
      "From z = ", minus(fmt_num(zone[1], 2)), " to ", minus(fmt_num(zone[2], 2)), " the conditional power with the planned size is ",
      if (d$promising > 0) paste0("at least ", short_pct(d$promising), " and "), "below ", short_pct(d$conditional_power),
      ", and the second stage is enlarged to reach ", short_pct(d$conditional_power), ", up to ",
      ceiling(d$max_increase * second - 1e-9), " participants per arm; elsewhere it has the planned ", second, ".") else
      paste0("The second stage keeps its planned ", second, " participants per arm."),
    " Dotted lines: the edges of these zones.")
  finish(p, note, shell, 4.2, legend = 1, strips = 2, labels = 1, numbers = "none")
}

#' Result of a trial with one interim analysis
#'
#' `interim_result()` turns the estimate of the treatment difference in each stage, with
#' its standard error, into the result of the trial: the z statistics, the combination
#' test, the decision and the estimate, interval and p-value adjusted for the interim
#' analysis ([interim_inference()]). `tlf_stages()` shows the stages and `tlf_adjusted()`
#' the adjusted and the unadjusted result. Without a result they give the shells of the
#' analysis plan.
#'
#' The estimates of the stages come each from the participants of that stage only, for
#' example from an analysis of covariance of the stage. The information of a stage is
#' taken as 1 / se^2.
#'
#' @param design Result of [interim_design()].
#' @param estimate Difference test product minus control in each stage: one value if the
#'   trial stopped at the interim analysis, two otherwise.
#' @param se Their standard errors.
#' @param n Participants of each stage in the analysis, for the table.
#' @param high_is_good Is a large difference good for the test product? If not, the z
#'   statistics change sign, so that a positive one favours the test product. The default
#'   comes from `better:` under `interim:` in `study.yml`.
#' @param level Confidence level.
#' @return `interim_result()`: a list of class `trial_interim_result`.
#' @export
#' @examples
#' study <- read_study(example_study())
#' study$interim <- list(type = "adaptive", information = 0.5, futility = 0,
#'                       conditional_power = 0.9, promising = 0.3, max_increase = 2)
#' d <- interim_design(study)
#' x <- interim_result(d, estimate = c(-3.1, -4.4), se = c(1.60, 1.25), n = c(76, 120), high_is_good = FALSE)
#' tlf_stages(x)
#' tlf_adjusted(x)
interim_result <- function(design, estimate, se, n = NULL, high_is_good = NULL, level = 0.95) {
  if (length(estimate) != length(se) || !length(estimate) %in% 1:2) stop2("give estimate and se for one or two stages")
  if (any(se <= 0)) stop2("se is above 0")
  if (anyNA(design$upper)) stop2("the design still has placeholders under interim: or sample_size: in study.yml")
  if (is.null(high_is_good)) high_is_good <- design$high_is_good
  if (length(high_is_good) != 1 || is.na(high_is_good)) {
    stop2("say which values of the primary endpoint are better: better: high or better: low under interim: in ",
          "study.yml, or high_is_good in interim_result()")
  }
  s <- if (high_is_good) 1 else -1
  z <- s * estimate / se
  x <- interim_inference(design, z, 1 / se^2, level)
  used <- seq_len(x$stage)
  half <- stats::qnorm(1 - (1 - level) / 2) / sqrt(sum(1 / se[used]^2))
  naive <- s * x$naive
  structure(list(
    stages = data.frame(stage = seq_along(z), n = if (is.null(n)) NA_real_ else n, estimate = estimate, se = se, z = z,
                        bound = design$upper[seq_along(z)]),
    stage = x$stage, combined = x$z, bound = x$bound, rejected = x$rejected, p = x$p,
    estimate = s * x$estimate, lower = min(s * c(x$lower, x$upper)), upper = max(s * c(x$lower, x$upper)),
    rci = sort(s * x$rci), naive = naive, naive_lower = naive - half, naive_upper = naive + half,
    naive_p = 1 - stats::pnorm(s * naive / (half / stats::qnorm(1 - (1 - level) / 2))),
    level = level, high_is_good = high_is_good, futility = design$lower[1]
  ), class = "trial_interim_result")
}

#' @rdname interim_result
#' @param x Result of `interim_result()`, or `NULL` for the shell.
#' @param digits Decimal places of the differences.
#' @export
tlf_stages <- function(x = NULL, digits = 2) {
  shell <- is.null(x)
  if (shell) {
    out <- data.frame(stage = c("Stage 1", "Stage 2", "Combination test"), n = c("XX", "XX", "XX"),
                      estimate = c(xx(digits), xx(digits), "-"), se = c(xx(digits), xx(digits), "-"),
                      z = c("XX.XX", "XX.XX", "XX.XX"), bound = c("XX.XX", "-", "XX.XX"),
                      decision = c("[Continue / stop for efficacy / stop for futility]", "-", "[Rejected / not rejected]"))
  } else {
    st <- x$stages
    k <- nrow(st)
    f <- function(v) fmt_num(v, digits)
    out <- data.frame(stage = paste("Stage", st$stage), n = ifelse(is.na(st$n), "-", as.character(st$n)),
                      estimate = f(st$estimate), se = f(st$se), z = fmt_num(st$z, 2), bound = c(fmt_num(st$bound[1], 2), "-")[seq_len(k)])
    first <- if (x$stage == 1 && x$rejected) "Stop for efficacy" else if (k > 1) "Continue" else
      if (st$z[1] < x$futility) "Stop for futility" else "Stopped"
    out$decision <- c(first, if (k > 1) "-")
    if (x$stage == 2) {
      out <- rbind(out, data.frame(stage = "Combination test", n = "-", estimate = "-", se = "-", z = fmt_num(x$combined, 2),
                                   bound = fmt_num(x$bound, 2), decision = if (x$rejected) "Rejected" else "Not rejected"))
    }
    out[] <- lapply(out, minus)
  }
  ft <- flextable::flextable(out)
  ft <- flextable::set_header_labels(ft, values = list(
    stage = "", n = "Participants", estimate = "Difference", se = "Standard error", z = "z statistic",
    bound = "Efficacy bound", decision = "Decision"))
  ft <- trial_ft(ft, "output", widths = c(1.3, 0.8, 0.8, 0.8, 0.7, 0.7, 1.2))
  ft <- flextable::align(ft, align = "center", part = "all")
  ft <- flextable::align(ft, j = 1, align = "left", part = "all")
  notes <- c("Difference: test product minus control, from the participants of the stage only. z statistic: positive if the test product is better.",
             "Combination test: z = \u221at z1 + \u221a(1 \u2212 t) z2, where t is the share of the information planned for stage 1 and z1, z2 are the z statistics of the stages.")
  add_notes(ft, c(notes, data_note_table(shell)))
}

#' @rdname interim_result
#' @export
tlf_adjusted <- function(x = NULL, digits = 2) {
  level <- if (is.null(x)) 0.95 else x$level
  shell <- is.null(x)
  ci <- function(a, b) if (shell) paste(xx(digits), "to", xx(digits)) else minus(paste(fmt_num(a, digits), "to", fmt_num(b, digits)))
  est <- function(v) if (shell) xx(digits) else minus(fmt_num(v, digits))
  out <- data.frame(
    analysis = c("Adjusted for the interim analysis", "Repeated confidence interval", "Not adjusted"),
    estimate = c(est(x$estimate), "-", est(x$naive)),
    interval = c(ci(x$lower, x$upper), ci(x$rci[1], x$rci[2]), ci(x$naive_lower, x$naive_upper)),
    p = c(if (shell) "X.XXX" else fmt_p(x$p), "-", if (shell) "X.XXX" else fmt_p(x$naive_p))
  )
  ft <- flextable::flextable(out)
  ft <- flextable::set_header_labels(ft, values = list(
    analysis = "Analysis", estimate = "Difference", interval = paste0(format(100 * level), "% confidence interval"),
    p = "One-sided p-value"))
  ft <- trial_ft(ft, "output", widths = c(2.4, 1.0, 1.8, 1.1))
  ft <- flextable::align(ft, align = "center", part = "all")
  ft <- flextable::align(ft, j = 1, align = "left", part = "all")
  notes <- c(paste0("Adjusted: stagewise ordering of the results; the difference is median-unbiased, and the p-value is the ",
                    "probability without a difference of a result at least as extreme, where an earlier stop for efficacy counts as more extreme."),
             "Repeated confidence interval: holds at the analysis with the bound of that analysis, whatever the rule for stopping.",
             paste0("Not adjusted: the mean of the stage estimates weighted by their information, as if there had been no interim ",
                    "analysis; it is biased away from zero when the trial stops early for efficacy."))
  add_notes(ft, c(notes, data_note_table(shell)))
}
