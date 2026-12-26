#' Operating characteristics of a design that selects a dose
#'
#' For the analysis plan and the protocol of a trial with `type: dose_selection` under
#' `interim:` in `study.yml`. `tlf_selection()` gives, for several sets of true advantages
#' of the doses over the control, the probability of selecting each dose, of stopping for
#' futility and of rejecting the null hypothesis of the selected dose, and the expected
#' number of participants. The numbers come from [selection_operating()] with the sample
#' size of [sample_size()]; while a setting is a placeholder the table shows XX.
#'
#' @inheritParams cover_page
#' @param effects True advantages of the doses over the control, on the scale of `delta`
#'   in `study.yml`: a matrix with one column for each dose, in the order of `arms`, and one
#'   row for each scenario; its row names label the rows. The default has no advantage, the
#'   assumed advantages, half of them, all doses as good as the best one, and only the best
#'   dose better than the control.
#' @return A flextable.
#' @seealso [selection_result()] for the tables of the report.
#' @export
#' @examples
#' study <- read_study(example_study())
#' study$arms <- list(list(label = "10 mg"), list(label = "20 mg"), list(label = "40 mg"),
#'                    list(label = "Placebo", control = TRUE))
#' study$interim <- list(type = "dose_selection", information = 0.5, futility = 0, better = "low")
#' study$sample_size$delta <- list(2, 3, 4)
#' tlf_selection(study)
tlf_selection <- function(study = current_study(), effects = NULL) {
  d <- design_of(study)
  if (!identical(d$type, "dose_selection")) stop2("tlf_selection() is for a trial with type: dose_selection under interim:")
  n <- sample_size(study)
  control <- control_arm(study)
  doses <- setdiff(arm_labels(study), control)
  K <- length(doses)
  assumed <- n$delta
  if (is.null(effects)) {
    effects <- if (anyNA(assumed)) matrix(NA_real_, 5, K) else {
      top <- max(assumed)
      rbind(rep(0, K), assumed, assumed / 2, rep(top, K), replace(rep(0, K), which.max(assumed), top))
    }
    rownames(effects) <- c("No dose better than the control", "As assumed", "Half the assumed advantages",
                           "All doses as good as the best", "Only the best dose better")
  }
  if (!is.matrix(effects)) effects <- matrix(effects, 1)
  if (ncol(effects) != K) stop2("give one column of effects for each of the ", K, " doses")
  labels <- rownames(effects) %||% paste("Scenario", seq_len(nrow(effects)))
  known <- length(n$per_arm) == 1 && !is.na(n$per_arm) && !anyNA(effects)
  fut <- is.na(d$lower[1]) || is.finite(d$lower[1])
  pct <- function(x) paste0(fmt_num(100 * x, 1), "%")
  select <- paste0("select_", seq_len(K))
  if (known) {
    op <- selection_operating(d, n$per_arm, effects / n$sd)
    out <- data.frame(scenario = labels,
                      advantage = minus(apply(effects, 1, function(v) paste(as.character(signif(v, 4)), collapse = ", "))),
                      success = pct(op$success))
    for (k in seq_len(K)) out[[select[k]]] <- pct(op[[select[k]]])
    out$futility <- pct(op$futility)
    out$expected <- fmt_num(op$expected, 0)
  } else {
    out <- data.frame(scenario = labels, advantage = "XX", success = "XX%")
    for (k in seq_len(K)) out[[select[k]]] <- "XX%"
    out$futility <- "XX%"
    out$expected <- "XX"
  }
  if (!fut) out$futility <- NULL
  unit <- if (is_blank(study$sample_size$unit)) "" else paste0(" ", study$sample_size$unit)
  header <- list(scenario = "Scenario", advantage = paste0("Advantages over ", in_text(control), if (nzchar(unit)) paste0(" (", trimws(unit), ")")),
                 success = "Success", futility = "Stop for futility", expected = "Expected participants")
  header[select] <- as.list(paste(doses, "selected"))
  ft <- flextable::flextable(out)
  ft <- flextable::set_header_labels(ft, values = header)
  pool <- 6.3 - 1.35 - 0.85 - 0.7 - 0.8 - if (fut) 0.7 else 0
  ft <- trial_ft(ft, "output", widths = c(1.35, 0.85, 0.7, rep(max(0.5, pool / K), K), if (fut) 0.7, 0.8))
  ft <- flextable::align(ft, align = "center", part = "all")
  ft <- flextable::align(ft, j = 1, align = "left", part = "all")
  sd <- if (is.na(n$sd)) "[SD]" else paste0(format(n$sd), unit)
  stages <- if (known) paste0(n$stage_per_arm[1], " evaluable participants per arm in the first stage and ", n$stage_per_arm[2],
                              " each in the selected dose and in ", in_text(control), " in the second") else
    "the planned numbers of evaluable participants in the two stages"
  notes <- c(
    paste0("Advantages over ", in_text(control), " in the order ", paste_and(doses), "; the standard deviation is ", sd,
           ". At the interim analysis the dose with the largest z statistic is selected."),
    paste0("Success: the null hypothesis of the selected dose is rejected by the closed test. With no dose better than ",
           in_text(control), " this is the familywise type I error, one-sided."),
    paste0("Numerical integration over the results of the first stage, with ", stages, ".", if (fut) " The futility bound counts as followed."),
    "Expected participants: with a value of the primary endpoint, all arms together.")
  add_notes(ft, notes)
}

#' Result of a trial that selects a dose
#'
#' `selection_result()` turns the estimates of the two stages into the result of a trial
#' with `type: dose_selection`: the closed test of the selected dose ([selection_test()])
#' and its estimate from the second stage alone and from both stages.
#' `tlf_selection_stages()` shows the stages, `tlf_closed_test()` the intersection
#' hypotheses and `tlf_selected()` the estimates of the selected dose. Without a result
#' they give the shells of the analysis plan.
#'
#' The estimates of a stage come from the participants of that stage only, for example
#' from an analysis of covariance of the stage. The estimate from both stages is the mean
#' of the two stage estimates of the selected dose weighted by their information
#' (1 / se^2). It is not adjusted for the selection: the dose was selected for its result in
#' the first stage, so the estimate favours it. The estimate from the second stage alone
#' is not affected by the selection.
#'
#' @param design Result of [interim_design()] for a trial with `type: dose_selection`.
#' @param estimate1 Differences of the doses from the control in the first stage, named by
#'   the doses.
#' @param se1 Their standard errors.
#' @param estimate2 Difference of the selected dose from the control in the second stage,
#'   or `NULL` if the trial stopped at the interim analysis.
#' @param se2 Its standard error.
#' @param selected The dose that went on into the second stage: its name or its position in
#'   `estimate1`. The default is the dose with the largest z statistic in the first stage.
#' @param n1 Participants of the first stage in the analysis, the control first and then
#'   each dose. They give the correlations of the Dunnett test (default: the same number in
#'   all arms) and the numbers in the tables.
#' @param n2 Participants of the second stage in the analysis: the control, then the
#'   selected dose.
#' @param high_is_good Is a large difference good for the dose? If not, the z statistics
#'   change sign, so that a positive one favours the dose. The default comes from
#'   `better:` under `interim:` in `study.yml`.
#' @param level Confidence level.
#' @return `selection_result()`: a list of class `trial_selection_result`.
#' @references
#' Bretz F and others (2006). Confirmatory seamless phase II/III clinical trials with
#' hypotheses selection at interim: general concepts. *Biometrical Journal* 48, 623-634.
#' \doi{10.1002/bimj.200510232}
#' @export
#' @examples
#' study <- read_study(example_study())
#' study$arms <- list(list(label = "10 mg"), list(label = "20 mg"), list(label = "40 mg"),
#'                    list(label = "Placebo", control = TRUE))
#' study$interim <- list(type = "dose_selection", information = 0.5, futility = 0, better = "low")
#' d <- interim_design(study)
#' x <- selection_result(d, estimate1 = c("10 mg" = -1.2, "20 mg" = -3.4, "40 mg" = -2.9),
#'                       se1 = c(1.5, 1.5, 1.5), estimate2 = -2.6, se2 = 1.55,
#'                       n1 = c(50, 50, 50, 50), n2 = c(47, 47))
#' tlf_selection_stages(x)
#' tlf_closed_test(x)
#' tlf_selected(x)
selection_result <- function(design, estimate1, se1, estimate2 = NULL, se2 = NULL, selected = NULL,
                             n1 = NULL, n2 = NULL, high_is_good = NULL, level = 0.95) {
  check_selection_design(design)
  K <- length(estimate1)
  if (K < 2 || length(se1) != K) stop2("give estimate1 and se1 for each of at least two doses")
  if (is.null(estimate2) != is.null(se2)) {
    stop2("give estimate2 and se2 together, or neither if the trial stopped at the interim analysis")
  }
  if (!is.null(estimate2) && (length(estimate2) != 1 || length(se2) != 1)) stop2("give one estimate2 and one se2, those of the selected dose")
  if (any(c(se1, se2) <= 0)) stop2("the standard errors are above 0")
  if (!is.null(n1) && length(n1) != K + 1) stop2("give n1 for the control and each dose: ", K + 1, " numbers")
  if (!is.null(n2) && length(n2) != 2) stop2("give n2 for the control and the selected dose: 2 numbers")
  if (!is.null(n1)) n1 <- as.vector(n1)
  if (!is.null(n2)) n2 <- as.vector(n2)
  doses <- names(estimate1) %||% paste("Dose", seq_len(K))
  if (is.null(high_is_good)) high_is_good <- design$high_is_good
  if (length(high_is_good) != 1 || is.na(high_is_good)) {
    stop2("say which values of the primary endpoint are better: better: high or better: low under interim: in ",
          "study.yml, or high_is_good in selection_result()")
  }
  s <- if (high_is_good) 1 else -1
  estimate1 <- unname(estimate1)
  z1 <- stats::setNames(s * estimate1 / se1, doses)
  if (is.null(selected)) selected <- which.max(z1)
  if (is.character(selected)) selected <- match(selected, doses)
  if (length(selected) != 1 || is.na(selected) || selected < 1 || selected > K) stop2("'selected' is not one of the doses")
  count <- function(n, i) if (is.null(n)) NA_real_ else as.vector(n)[i]     # also for counts from table()
  stage1 <- data.frame(dose = doses, n = count(n1, -1), n_control = count(n1, 1), estimate = estimate1, se = se1,
                       z = unname(z1), p = stats::pnorm(unname(z1), lower.tail = FALSE))
  out <- list(stage1 = stage1, selected = doses[selected], stopped = is.null(estimate2), futility = design$lower[1],
              level = level, high_is_good = high_is_good, alpha = design$alpha, t = design$t[1], test_name = design$test,
              bound = design$upper[2], stage2 = NULL, test = NULL, estimates = NULL, p = NA_real_, rejected = FALSE)
  if (out$stopped) return(structure(out, class = "trial_selection_result"))
  z2 <- s * estimate2 / se2
  test <- selection_test(design, z1, z2, selected = selected, n1 = n1)
  out$stage2 <- data.frame(dose = doses[selected], n = count(n2, 2), n_control = count(n2, 1), estimate = estimate2,
                           se = se2, z = z2, p = stats::pnorm(z2, lower.tail = FALSE))
  w <- 1 / c(se1[selected], se2)^2
  q <- stats::qnorm(1 - (1 - level) / 2)
  e <- data.frame(analysis = c("stage2", "both"), estimate = c(estimate2, sum(w * c(estimate1[selected], estimate2)) / sum(w)),
                  se = c(se2, 1 / sqrt(sum(w))))
  e$lower <- e$estimate - q * e$se
  e$upper <- e$estimate + q * e$se
  e$p <- stats::pnorm(s * e$estimate / e$se, lower.tail = FALSE)
  e$n <- c(out$stage2$n, stage1$n[selected] + out$stage2$n)
  e$n_control <- c(out$stage2$n_control, stage1$n_control[1] + out$stage2$n_control)
  out$estimates <- e
  out$test <- test$hypotheses
  out$p <- test$p
  out$rejected <- test$rejected
  structure(out, class = "trial_selection_result")
}

#' @export
print.trial_selection_result <- function(x, ...) {
  if (x$stopped) {
    cat("The trial stopped at the interim analysis; best dose", x$selected, "\n")
    return(invisible(x))
  }
  cat("Selected dose:", x$selected, "\n")
  cat("Adjusted one-sided p-value (closed test):", format(signif(x$p, 4)), if (x$rejected) "- rejected" else "- not rejected", "\n")
  print(x$test, row.names = FALSE)
  invisible(x)
}

#' @rdname selection_result
#' @param x Result of `selection_result()`, or `NULL` for the shell.
#' @param digits Decimal places of the differences.
#' @param doses Labels of the doses for the shell. The default takes them from `arms:` in
#'   `study.yml`.
#' @export
tlf_selection_stages <- function(x = NULL, digits = 2, doses = NULL) {
  shell <- is.null(x)
  if (shell) {
    doses <- doses %||% shell_doses()
    K <- length(doses)
    out <- data.frame(stage = c("Stage 1", rep("", K - 1), "Stage 2"), dose = c(doses, "[Selected dose]"),
                      n = "XX / XX", estimate = xx(digits), se = xx(digits), z = "XX.XX", p = "X.XXX",
                      decision = c(rep("[Selected / not selected / stop for futility]", K), "-"))
  } else {
    a <- x$stage1
    K <- nrow(a)
    best <- which.max(a$z)
    decision <- if (x$stopped) {
      replace(rep("-", K), best, if (is.finite(x$futility) && a$z[best] < x$futility) "Stop for futility" else "Stopped")
    } else ifelse(a$dose == x$selected, "Selected", "Not selected")
    rows <- function(b, stage, decision) {
      data.frame(stage = c(stage, rep("", nrow(b) - 1)), dose = b$dose,
                 n = ifelse(is.na(b$n), "-", paste(b$n, "/", b$n_control)), estimate = fmt_num(b$estimate, digits),
                 se = fmt_num(b$se, digits), z = fmt_num(b$z, 2), p = fmt_p(b$p), decision = decision)
    }
    out <- rows(a, "Stage 1", decision)
    if (!x$stopped) out <- rbind(out, rows(x$stage2, "Stage 2", "-"))
    out[] <- lapply(out, minus)
  }
  ft <- flextable::flextable(out)
  ft <- flextable::set_header_labels(ft, values = list(
    stage = "", dose = "Dose", n = "Participants (dose / control)", estimate = "Difference", se = "Standard error",
    z = "z statistic", p = "One-sided p-value", decision = "Interim decision"))
  ft <- trial_ft(ft, "output", widths = c(0.65, 1.0, 0.85, 0.75, 0.7, 0.6, 0.7, 1.05))
  ft <- flextable::align(ft, align = "center", part = "all")
  ft <- flextable::align(ft, j = 1:2, align = "left", part = "all")
  notes <- c("Difference: dose minus control, from the participants of the stage only. z statistic: positive if the dose is better than the control.",
             "p-value: one-sided, not adjusted for the number of doses or for the selection; the test of the trial is the closed test.")
  if (!shell && is.finite(x$futility)) {
    notes <- c(notes, paste0("The trial stops for futility if the z statistic of the best dose at the interim analysis is below ",
                             minus(format(x$futility)), "."))
  }
  add_notes(ft, c(notes, data_note_table(shell)))
}

#' @rdname selection_result
#' @export
tlf_closed_test <- function(x = NULL, digits = 3, doses = NULL) {
  shell <- is.null(x)
  if (!shell && x$stopped) stop2("the trial stopped at the interim analysis, so there is no closed test")
  if (shell) {
    K <- length(doses %||% shell_doses())
    others <- paste0("[other dose ", seq_len(K - 1), "]")
    keep <- subsets(K - 1)
    keep <- keep[order(-rowSums(keep)), , drop = FALSE]
    labels <- apply(keep, 1, function(r) paste(c("[Selected dose]", others[r]), collapse = ", "))
    out <- data.frame(doses = labels, p1 = "X.XXX", p2 = "X.XXX", z = "XX.XX", p = "X.XXX", rejected = "[Yes / no]")
  } else {
    h <- x$test
    p <- function(v) ifelse(v < 10^-digits, paste0("<", format(10^-digits, scientific = FALSE)), fmt_num(v, digits))
    out <- data.frame(doses = h$doses, p1 = p(h$p1), p2 = p(h$p2), z = minus(fmt_num(h$z, 2)), p = p(h$p),
                      rejected = ifelse(h$rejected, "Yes", "No"))
  }
  ft <- flextable::flextable(out)
  ft <- flextable::set_header_labels(ft, values = list(
    doses = "Doses of the intersection hypothesis", p1 = "Stage 1: p-value", p2 = "Stage 2: p-value",
    z = "Combined z statistic", p = "Combined p-value", rejected = "Rejected"))
  ft <- trial_ft(ft, "output", widths = c(2.2, 0.85, 0.85, 0.8, 0.8, 0.8))
  ft <- flextable::align(ft, align = "center", part = "all")
  ft <- flextable::align(ft, j = 1, align = "left", part = "all")
  test <- if (shell) "[Dunnett / Bonferroni]" else if (identical(x$test_name, "bonferroni")) "Bonferroni" else "Dunnett"
  t1 <- if (shell) "[share]" else format(signif(x$t, 4))
  bound <- if (shell) "XX.XX" else fmt_num(x$bound, 3)
  alpha <- if (shell) "[level]" else short_pct(x$alpha)
  notes <- c(
    paste0("Each row tests the hypothesis that none of its doses is better than the control. Stage 1: the p-value of the ", test,
           " test of these doses. Stage 2: the one-sided p-value of the selected dose."),
    paste0("Combined z statistic: \u221at z1 + \u221a(1 \u2212 t) z2, where z1 is the normal quantile of 1 \u2212 p1, z2 the z statistic ",
           "of stage 2 and t = ", t1, " the share of the participants per arm planned for stage 1. A row is rejected if the ",
           "statistic is at or above ", bound, ", the one-sided level of ", alpha, "."),
    paste0("The null hypothesis of the selected dose is rejected if every row is rejected (closed test); its adjusted p-value is ",
           "the largest combined p-value", if (shell) "." else paste0(", ", fmt_p(x$p), ".")))
  add_notes(ft, c(notes, data_note_table(shell)))
}

#' @rdname selection_result
#' @export
tlf_selected <- function(x = NULL, digits = 2) {
  shell <- is.null(x)
  if (!shell && x$stopped) stop2("the trial stopped at the interim analysis, so no dose was selected")
  level <- if (shell) 0.95 else x$level
  labels <- c("Closed test, adjusted for the selection", "Second stage only", "Both stages, not adjusted")
  if (shell) {
    ci <- paste(xx(digits), "to", xx(digits))
    out <- data.frame(analysis = labels, n = c("-", "XX / XX", "XX / XX"), estimate = c("-", xx(digits), xx(digits)),
                      interval = c("-", ci, ci), p = "X.XXX")
  } else {
    e <- x$estimates
    out <- data.frame(analysis = labels, n = c("-", ifelse(is.na(e$n), "-", paste(e$n, "/", e$n_control))),
                      estimate = c("-", fmt_num(e$estimate, digits)),
                      interval = c("-", paste(fmt_num(e$lower, digits), "to", fmt_num(e$upper, digits))),
                      p = c(fmt_p(x$p), fmt_p(e$p)))
    out[] <- lapply(out, minus)
  }
  ft <- flextable::flextable(out)
  ft <- flextable::set_header_labels(ft, values = list(
    analysis = "Analysis", n = "Participants (dose / control)", estimate = "Difference",
    interval = paste0(format(100 * level), "% confidence interval"), p = "One-sided p-value"))
  ft <- trial_ft(ft, "output", widths = c(2.2, 1.0, 0.9, 1.4, 0.8))
  ft <- flextable::align(ft, align = "center", part = "all")
  ft <- flextable::align(ft, j = 1, align = "left", part = "all")
  notes <- c(
    paste0(if (shell) "Selected dose: [dose]. " else paste0("Selected dose: ", x$selected, ". "), "Difference: dose minus control."),
    "Closed test: the adjusted p-value of the selected dose, the largest p-value of the intersection hypotheses that contain it; it takes the selection and the number of doses into account.",
    "Second stage only: the participants randomised after the interim analysis; the selection does not affect this estimate.",
    paste0("Both stages: the estimates of the stages weighted by their information. The dose was selected for its result in the ",
           "first stage, so this estimate favours it, and its interval and p-value are not adjusted."))
  add_notes(ft, c(notes, data_note_table(shell)))
}

# The doses of the current study, for a shell; three placeholders without one
shell_doses <- function() {
  study <- tryCatch(current_study(), error = function(e) NULL)
  doses <- if (!is.null(study)) setdiff(arm_labels(study), control_arm(study))
  if (length(doses) < 2) paste("Dose", 1:3) else doses
}
