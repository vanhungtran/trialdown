# Bioequivalence: a single dose of a test and of a reference product in a 2 x 2 cross-over
# (sequences TR and RT), compared by average bioequivalence of Cmax and AUC on the log scale.
# study.yml has design: crossover and a section
#
#   bioequivalence:
#     parameters: [Cmax, AUC0-t]     # primary pharmacokinetic parameters
#     supportive: [AUC0-inf]         # estimated in the same way, not part of the decision
#     limits: [80.00, 125.00]        # acceptance limits of the ratio, percent
#     level: 90                      # confidence level, percent
#
# and its sample_size: has type: bioequivalence with cv, ratio, alpha, power and dropout.

is_bioequivalence <- function(study) length(study$bioequivalence) > 0

# Acceptance limits as ratios, from percent in study.yml
be_limits <- function(study = current_study()) {
  v <- study$bioequivalence$limits
  if (is_blank(v) || any(vapply(v, is_placeholder, NA))) return(c(0.8, 1.25))
  v <- suppressWarnings(as.numeric(unlist(v)))
  if (length(v) != 2 || anyNA(v) || v[1] >= v[2]) stop2("bioequivalence: limits needs two numbers in percent, for example [80.00, 125.00]")
  if (v[2] > 10) v / 100 else v
}

be_level <- function(study = current_study()) {
  v <- study$bioequivalence$level
  if (is_blank(v) || is_placeholder(v)) return(0.9)
  v <- suppressWarnings(as.numeric(sub("%$", "", v)))
  if (is.na(v)) stop2("bioequivalence: level is a confidence level in percent, for example 90")
  if (v > 1) v / 100 else v
}

be_parameters <- function(study = current_study(), supportive = TRUE) {
  b <- study$bioequivalence
  main <- if (is_blank(b$parameters)) c("Cmax", "AUC0-t") else as.character(unlist(b$parameters))
  more <- if (is.null(b$supportive)) "AUC0-inf" else as.character(unlist(b$supportive))
  if (supportive) c(main, more) else main
}

# Limits in percent with two decimals, as the guidelines write them
be_percent <- function(x) formatC(100 * x, format = "f", digits = 2)

#' Power and sample size of a bioequivalence study
#'
#' `be_power()` gives the power of the two one-sided tests (TOST) of average
#' bioequivalence in a 2 x 2 cross-over: the probability that the confidence interval
#' of the ratio of the geometric means lies inside the acceptance limits. The power is
#' exact: it integrates over the distribution of the standard deviation (the method of
#' Owen). The analysis is the analysis of variance of the log values with sequence,
#' participant within sequence, period and formulation, as in [be_anova()].
#'
#' The number of participants of a study comes from [sample_size()] with `type:
#' bioequivalence` in `study.yml`: the smallest even number, at least 12, that reaches
#' the power, with both sequences of the same size.
#'
#' @param cv Intra-subject coefficient of variation, as a fraction (0.25 for 25%).
#' @param ratio Assumed ratio of the geometric means, test to reference.
#' @param n Number of evaluable participants in all, or a vector with the number in
#'   each of the two sequences.
#' @param alpha Level of each one-sided test; 0.05 gives a 90% confidence interval.
#' @param limits Acceptance limits of the ratio.
#' @return The power, a number between 0 and 1.
#' @references
#' Owen DB (1965). A special case of a bivariate non-central t-distribution.
#' *Biometrika* 52, 437-446.
#'
#' Schuirmann DJ (1987). A comparison of the two one-sided tests procedure and the power
#' approach for assessing the equivalence of average bioavailability. *Journal of
#' Pharmacokinetics and Biopharmaceutics* 15, 657-680.
#' @export
#' @examples
#' be_power(cv = 0.25, ratio = 0.95, n = 28)
#' # Power for a range of assumptions
#' sapply(c(0.20, 0.25, 0.30), be_power, ratio = 0.95, n = 28)
be_power <- function(cv, ratio = 0.95, n, alpha = 0.05, limits = c(0.8, 1.25)) {
  if (length(cv) != 1 || !is.finite(cv) || cv <= 0) stop2("cv is the intra-subject coefficient of variation, a number above 0")
  if (length(ratio) != 1 || !is.finite(ratio) || ratio <= 0) stop2("ratio is the assumed ratio test/reference, a number above 0")
  if (length(limits) != 2 || limits[1] >= limits[2] || limits[1] <= 0) stop2("limits are two ratios, for example c(0.8, 1.25)")
  if (alpha <= 0 || alpha >= 0.5) stop2("alpha is the level of each one-sided test, for example 0.05")
  n <- if (length(n) == 1) c(ceiling(n / 2), floor(n / 2)) else n
  if (length(n) != 2 || any(n < 1)) stop2("n is the number of participants in all, or one number per sequence")
  df <- sum(n) - 2
  if (df < 1) return(0)
  se <- sqrt(log(cv^2 + 1) / 2 * sum(1 / n))
  crit <- stats::qt(1 - alpha, df)
  lo <- (log(limits[1]) - log(ratio)) / se
  hi <- (log(limits[2]) - log(ratio)) / se
  # Both tests reject when Z lies between lo + crit S and hi - crit S, S^2 = chi^2_df / df
  top <- (hi - lo) / (2 * crit)
  if (top <= 0) return(0)
  f <- function(x) {
    s <- sqrt(x / df)
    pmax(0, stats::pnorm(hi - crit * s) - stats::pnorm(lo + crit * s)) * stats::dchisq(x, df)
  }
  stats::integrate(f, 0, df * top^2, rel.tol = 1e-10, abs.tol = 0, subdivisions = 500L)$value
}

# Sample size of a 2 x 2 cross-over for average bioequivalence
be_sample_size <- function(study, s, num, out, type, inferiority, cluster) {
  if (!identical(study$design, "crossover") || inferiority || cluster) {
    stop2("type: bioequivalence is covered for a 2 x 2 cross-over; use type: none")
  }
  if (length(study$arms) != 2) stop2("a bioequivalence study has two arms, the test and the reference product")
  a <- list(alpha = num("alpha", 0.05), power = num("power"), dropout = num("dropout", 0), cv = num("cv"), ratio = num("ratio", 0.95))
  limits <- be_limits(study)
  out <- c(out, a, list(sides = 2, limits = limits, level = be_level(study), inferiority = FALSE, bioequivalence = TRUE))
  if (anyNA(unlist(a))) return(out)
  if (a$cv <= 0 || a$cv > 1.5) stop2("cv is the intra-subject coefficient of variation as a fraction or in percent, for example 0.25 or 25%")
  if (a$ratio <= limits[1] || a$ratio >= limits[2]) stop2("ratio, the assumed ratio test/reference, has to lie inside the limits")
  if (a$power <= 0 || a$power >= 1) stop2("power is a probability, for example 0.9")
  if (a$alpha <= 0 || a$alpha >= 0.5) stop2("alpha is the level of each one-sided test, for example 0.05")
  if (a$dropout < 0 || a$dropout >= 1) stop2("dropout is a proportion, for example 0.1")
  # At least 12 evaluable participants (ICH M13A 2.1.3), the same number in both sequences
  n <- 12L
  power <- function(n) be_power(a$cv, a$ratio, n, a$alpha, limits)
  while (power(n) < a$power) {
    n <- n + 2L
    if (n > 5000) stop2("more than 5000 participants would be needed; check cv and ratio")
  }
  out$evaluable <- n
  out$per_sequence <- n %/% 2L
  out$power_reached <- power(n)
  out$randomised <- 2L * as.integer(ceiling(n / (1 - a$dropout) / 2 - 1e-9))
  out$per_arm <- out$randomised
  out$per_comparison <- n
  out
}

be_text <- function(study, n, show, past) {
  known <- !is.na(n$evaluable)
  count <- function(x) if (known) format(x) else "[number]"
  arms <- be_arms(study)
  level <- if (is.na(n$alpha)) "[level]" else short_pct(n$alpha)
  interval <- if (is.na(n$alpha)) "[level]" else short_pct(1 - 2 * n$alpha)
  power <- if (is.na(n$power)) "[power]" else short_pct(n$power)
  cv <- if (is.na(n$cv)) "[CV]" else short_pct(n$cv)
  ratio <- if (is.na(n$ratio)) "[ratio]" else format(n$ratio)
  lim <- paste0(be_percent(n$limits[1]), "% to ", be_percent(n$limits[2]), "%")
  text <- paste0(
    "The number of participants is calculated for the two one-sided tests of average bioequivalence, each at the level ",
    "of ", level, ", that is, for a ", interval, " confidence interval of the ratio of the geometric means, ",
    in_text(arms$test), " to ", in_text(arms$reference), ", inside ", lim, ". The power is calculated exactly for a 2 x 2 ",
    "cross-over and the analysis of variance of the log values. With an intra-subject coefficient of variation of ", cv,
    ", the larger of those expected for ", paste(be_parameters(study, FALSE), collapse = " and "), ", and an assumed ratio of ",
    ratio, ", ", count(n$evaluable), " evaluable participants, ", count(n$per_sequence), " in each sequence, give a power of ",
    if (known) short_pct(n$power_reached) else "[power]", " for a planned power of ", power, ".")
  if (is.na(n$dropout) || n$dropout > 0) {
    text <- paste0(text, " To allow for ", show("dropout", "10%"), " of participants who do not complete both periods, ",
                   count(n$randomised), " ", if (past) "were" else "are", " to be ", entry(study)$text,
                   if (past) ". Participants who left the study were not replaced." else
                     ". Participants who leave the study are not replaced.")
  }
  text
}

# The test and the reference product: the reference is the control arm
be_arms <- function(study = current_study()) {
  labels <- arm_labels(study)
  reference <- tryCatch(control_arm(study), error = function(e) NA_character_)
  if (length(labels) != 2 || is.na(reference) || !reference %in% labels) {
    return(list(test = "[test product]", reference = "[reference product]"))
  }
  list(test = setdiff(labels, reference), reference = reference)
}

#' Non-compartmental analysis of concentrations
#'
#' Calculates the pharmacokinetic parameters of each concentration-time profile after a
#' single dose: Cmax, Tmax, AUC0-t up to the last measurable concentration, the terminal
#' rate constant lambda z, t1/2, AUC0-inf and the share of AUC0-inf that AUC0-t covers.
#'
#' Values below the lower limit of quantification are given as 0. They count as 0 in
#' AUC0-t and are left out of lambda z, which comes from the log-linear regression of the last
#' points after Cmax: of the fits with at least `points` points, the one with the largest
#' adjusted R-squared, and of fits within 0.0001 of it the one with the most points.
#' Without a fit with a negative slope, lambda z, t1/2 and AUC0-inf are missing.
#'
#' @param data Concentrations, one row per sample.
#' @param time,conc Names of the columns with the actual time after the dose and the
#'   concentration.
#' @param by Names of the columns that identify a profile, for example participant and
#'   period; they are kept in the result.
#' @param method `"linear"` for the linear trapezoidal rule, `"linear-log"` for the linear
#'   rule while concentrations rise and the logarithmic rule while they fall.
#' @param points Least number of points for lambda z.
#' @param units Units of concentration and of time, for the names of the parameters.
#' @return A data frame with the columns of `by`, `PARAMCD`, `PARAM` and `AVAL`: one row
#'   per parameter and profile.
#' @export
#' @examples
#' d <- data.frame(id = 1, t = c(0, 0.5, 1, 2, 4, 6, 8, 12, 24),
#'                 c = c(0, 41, 70, 82, 64, 45, 31, 15, 2.1))
#' nca(d, time = "t", conc = "c", by = "id")
nca <- function(data, time = "ARRLT", conc = "AVAL", by = c("USUBJID", "APERIOD", "TRTA"),
                method = c("linear", "linear-log"), points = 3, units = c("ng/mL", "h")) {
  method <- match.arg(method)
  need(data, c(time, conc, by))
  if (points < 2) stop2("points is the least number of points for the terminal slope, at least 2")
  key <- interaction(data[by], drop = TRUE, lex.order = TRUE)
  out <- lapply(split(seq_len(nrow(data)), key), function(i) {
    z <- data[i, , drop = FALSE]
    z <- z[order(z[[time]]), , drop = FALSE]
    v <- nca_profile(z[[time]], z[[conc]], method, points)
    data.frame(z[1, by, drop = FALSE], PARAMCD = names(v), AVAL = unname(v), row.names = NULL)
  })
  out <- do.call(rbind, out)
  # ng/mL and h give ng h/mL
  amount <- if (grepl("/", units[1], fixed = TRUE)) sub("/", paste0(" ", units[2], "/"), units[1], fixed = TRUE) else
    paste(units[1], units[2])
  labels <- c(CMAX = paste0("Cmax (", units[1], ")"), TMAX = paste0("Tmax (", units[2], ")"),
              AUCLST = paste0("AUC0-t (", amount, ")"), AUCIFO = paste0("AUC0-inf (", amount, ")"),
              AUCPCT = "AUC0-t/AUC0-inf (%)", LAMZ = paste0("\u03bbz (1/", units[2], ")"),
              LAMZHL = paste0("t1/2 (", units[2], ")"), LAMZNPT = "Points for \u03bbz", R2ADJ = "Adjusted R\u00b2 of \u03bbz")
  out$PARAM <- factor(labels[out$PARAMCD], unname(labels))
  out <- out[c(by, "PARAMCD", "PARAM", "AVAL")]
  rownames(out) <- NULL
  out
}

nca_profile <- function(t, y, method = "linear", points = 3) {
  na <- c(CMAX = NA, TMAX = NA, AUCLST = NA, AUCIFO = NA, AUCPCT = NA, LAMZ = NA, LAMZHL = NA, LAMZNPT = NA, R2ADJ = NA)
  ok <- !is.na(t) & !is.na(y)
  t <- t[ok]
  y <- pmax(y[ok], 0)
  if (!length(y) || all(y == 0)) {
    na[c("CMAX", "AUCLST")] <- 0
    return(na)
  }
  top <- which.max(y)
  last <- max(which(y > 0))
  k <- seq_len(last)
  auc <- auc_rule(t[k], y[k], method)
  out <- na
  out[c("CMAX", "TMAX", "AUCLST")] <- c(y[top], t[top], auc)
  # Terminal phase: positive values after Cmax
  after <- which(seq_along(y) > top & y > 0)
  best <- NULL
  if (length(after) >= points) {
    fits <- lapply(seq(points, length(after)), function(m) {
      j <- utils::tail(after, m)
      tt <- t[j]
      ly <- log(y[j])
      fit <- stats::lm.fit(cbind(1, tt), ly)
      slope <- fit$coefficients[2]
      rss <- sum(fit$residuals^2)
      tss <- sum((ly - mean(ly))^2)
      r2 <- if (tss > 0) 1 - rss / tss else NA
      c(m = m, slope = unname(slope), adj = if (is.na(r2)) NA else 1 - (1 - r2) * (m - 1) / (m - 2))
    })
    fits <- do.call(rbind, fits)
    fits <- fits[!is.na(fits[, "adj"]) & fits[, "slope"] < 0, , drop = FALSE]
    if (nrow(fits)) {
      close <- fits[fits[, "adj"] >= max(fits[, "adj"]) - 1e-4, , drop = FALSE]
      best <- close[which.max(close[, "m"]), ]
    }
  }
  if (!is.null(best)) {
    lz <- -best[["slope"]]
    inf <- auc + y[last] / lz
    out[c("AUCIFO", "AUCPCT", "LAMZ", "LAMZHL", "LAMZNPT", "R2ADJ")] <-
      c(inf, 100 * auc / inf, lz, log(2) / lz, best[["m"]], best[["adj"]])
  }
  out
}

auc_rule <- function(t, y, method) {
  if (length(t) < 2) return(0)
  i <- seq_len(length(t) - 1)
  a <- y[i]
  b <- y[i + 1]
  if (method == "linear") return(sum(diff(t) * (a + b) / 2))
  fall <- b < a & b > 0
  sum(diff(t) * ifelse(fall, (a - b) / log(ifelse(fall, a / b, 2)), (a + b) / 2))
}

#' Average bioequivalence
#'
#' The analysis of a 2 x 2 cross-over of a test and a reference product: for each
#' pharmacokinetic parameter, an analysis of variance of the log values with sequence,
#' participant within sequence, period and formulation as fixed effects (ICH M13A
#' 2.2.3). The ratio of the geometric means, test to reference, and its confidence
#' interval are the back-transformed difference of the formulations and its interval.
#' Bioequivalence is shown for a parameter if the interval, in percent and rounded to two
#' decimals, lies inside the acceptance limits.
#'
#' Participants who do not have a value for both formulations do not contribute to the
#' comparison and are left out; they are listed in `excluded`. A value of 0 or below
#' cannot be log-transformed and counts as missing.
#'
#' @param data Pharmacokinetic parameters, one row per participant, period and parameter,
#'   for example from [nca()].
#' @param param,value,subject,sequence,period,formulation Names of the columns with the
#'   parameter, its value, the participant, the sequence, the period and the formulation
#'   received.
#' @param parameters Parameters to analyse, as they appear in `param`. By default the
#'   parameters of `bioequivalence:` in `study.yml`, matched to the start of the names in
#'   the data, for example `"Cmax"` to `"Cmax (ng/mL)"`.
#' @param reference The value of `formulation` that is the reference; by default the
#'   control arm of `study.yml`.
#' @param level Confidence level; by default `level` of `bioequivalence:`, otherwise 0.9.
#' @param limits Acceptance limits of the ratio.
#' @inheritParams cover_page
#' @return A list of class `trial_be` with `results` (one row per parameter: `parameter`,
#'   `n`, `gmean_test`, `gmean_reference`, `ratio`, `lower`, `upper`, `cv` (the
#'   intra-subject coefficient of variation), `df` and `inside`), `anova` (a table for
#'   each parameter), `excluded`, `level`, `limits`, `test` and `reference`.
#' @export
#' @examples
#' read_study(example_study("bioequivalence"))
#' d <- example_trial_data()
#' be <- be_anova(d$adpp)
#' be$results
be_anova <- function(data, param = "PARAM", value = "AVAL", subject = "USUBJID", sequence = "TRTSEQP",
                     period = "APERIOD", formulation = "TRTA", parameters = NULL, reference = NULL,
                     level = NULL, limits = NULL, study = current_study()) {
  need(data, c(param, value, subject, sequence, period, formulation))
  level <- level %||% be_level(study)
  limits <- limits %||% be_limits(study)
  reference <- reference %||% be_arms(study)$reference
  forms <- unique(as.character(data[[formulation]]))
  if (!reference %in% forms) stop2("The reference '", reference, "' is not in the column ", formulation, ".")
  if (length(forms) != 2) stop2("be_anova() compares two formulations; the column ", formulation, " holds ", length(forms), ".")
  test <- setdiff(forms, reference)
  names_in <- unique(as.character(data[[param]]))
  wanted <- parameters %||% be_parameters(study)
  picked <- vapply(wanted, function(w) {
    hit <- names_in[names_in == w | startsWith(names_in, paste0(w, " "))]
    if (length(hit) == 1) hit else NA_character_
  }, "")
  if (anyNA(picked)) {
    stop2("No single parameter in the column ", param, " for ", paste(wanted[is.na(picked)], collapse = ", "),
          ". Give the names with parameters =.")
  }
  results <- list()
  tables <- list()
  excluded <- list()
  for (p in unname(picked)) {
    d <- data[as.character(data[[param]]) == p, , drop = FALSE]
    y <- suppressWarnings(as.numeric(d[[value]]))
    d <- d[!is.na(y) & y > 0, , drop = FALSE]
    both <- tapply(as.character(d[[formulation]]), as.character(d[[subject]]), function(f) all(c(test, reference) %in% f))
    out <- names(both)[!both]
    if (length(out)) excluded[[p]] <- data.frame(parameter = p, subject = out, reason = "Value for one formulation only")
    d <- d[as.character(d[[subject]]) %in% names(both)[both], , drop = FALSE]
    n <- length(unique(d[[subject]]))
    if (n < 3) stop2("Fewer than 3 participants with both formulations for ", p, ".")
    m <- data.frame(y = log(as.numeric(d[[value]])), seq = factor(d[[sequence]]), subj = factor(d[[subject]]),
                    per = factor(d[[period]]), form = factor(d[[formulation]], c(reference, test)))
    fit <- stats::lm(y ~ seq + subj + per + form, data = m)
    co <- summary(fit)$coefficients
    row <- paste0("form", test)
    est <- co[row, "Estimate"]
    se <- co[row, "Std. Error"]
    df <- fit$df.residual
    q <- stats::qt(1 - (1 - level) / 2, df)
    a <- stats::anova(fit)
    ms <- a[["Mean Sq"]]
    names(ms) <- rownames(a)
    # The sequence is tested against participants within sequence, the rest against the residual
    f <- a[["F value"]]
    pv <- a[["Pr(>F)"]]
    f[1] <- ms["seq"] / ms["subj"]
    pv[1] <- stats::pf(f[1], a$Df[1], a$Df[2], lower.tail = FALSE)
    tables[[p]] <- data.frame(source = c("Sequence", "Participant within sequence", "Period", "Formulation", "Residual"),
                              df = a$Df, ss = a[["Sum Sq"]], ms = ms, f = f, p = pv, row.names = NULL)
    lower <- exp(est - q * se)
    upper <- exp(est + q * se)
    gm <- tapply(m$y, m$form, function(v) exp(mean(v)))
    inside <- as.numeric(be_percent(lower)) >= 100 * limits[1] - 1e-9 & as.numeric(be_percent(upper)) <= 100 * limits[2] + 1e-9
    results[[p]] <- data.frame(parameter = p, n = n, gmean_test = unname(gm[test]), gmean_reference = unname(gm[reference]),
                               ratio = exp(est), lower = lower, upper = upper, cv = sqrt(exp(ms[["Residuals"]]) - 1),
                               df = df, inside = inside, row.names = NULL)
  }
  structure(list(results = do.call(rbind, unname(results)), anova = tables,
                 excluded = if (length(excluded)) do.call(rbind, unname(excluded)) else
                   data.frame(parameter = character(), subject = character(), reason = character()),
                 level = level, limits = limits, test = test, reference = reference), class = "trial_be")
}

#' @export
print.trial_be <- function(x, ...) {
  r <- x$results
  cat("Average bioequivalence of ", x$test, " against ", x$reference, ", ", format(100 * x$level), "% confidence intervals\n", sep = "")
  show <- data.frame(parameter = r$parameter, n = r$n, ratio = be_percent(r$ratio),
                     interval = paste(be_percent(r$lower), "to", be_percent(r$upper)), cv = short_pct_vec(r$cv),
                     inside = ifelse(r$inside, "yes", "no"))
  names(show) <- c("Parameter", "n", "Ratio (%)", "Interval (%)", "CV", paste0("Inside ", be_percent(x$limits[1]), "-", be_percent(x$limits[2])))
  print(show, row.names = FALSE)
  invisible(x)
}

short_pct_vec <- function(x) vapply(x, short_pct, "")

#' Tables and figure of a bioequivalence study
#'
#' `tlf_be()` gives, for each pharmacokinetic parameter, the geometric means of the test
#' and the reference product, their ratio with its confidence interval in percent, and the
#' intra-subject coefficient of variation. `tlf_be_anova()` gives the analysis of
#' variance of each parameter. `fig_be()` shows the ratios in percent with their intervals
#' against the acceptance limits. Without data they give the shells of the analysis plan.
#'
#' @param x Result of [be_anova()], or `NULL` for the shell.
#' @param notes Footnotes.
#' @inheritParams cover_page
#' @return A flextable; `fig_be()` a ggplot.
#' @export
#' @examples
#' read_study(example_study("bioequivalence"))
#' tlf_be()
#' tlf_be_anova()
#' fig_be()
tlf_be <- function(x = NULL, notes = NULL, study = current_study()) {
  shell <- is.null(x)
  arms <- if (shell) be_arms(study) else list(test = x$test, reference = x$reference)
  level <- if (shell) be_level(study) else x$level
  limits <- if (shell) be_limits(study) else x$limits
  columns <- c("n", paste("Geometric mean,", arms$test), paste("Geometric mean,", arms$reference),
               "Ratio (%)", paste0(format(100 * level), "% confidence interval (%)"), "Intra-subject CV (%)")
  if (shell) {
    labels <- be_parameters(study)
    cells <- data.frame("XX", "XX.X", "XX.X", "XX.XX", "XX.XX to XX.XX", "XX.X")
    cells <- cells[rep(1, length(labels)), , drop = FALSE]
  } else {
    r <- x$results
    labels <- r$parameter
    g <- function(v) fmt_sig(v, 4)
    cells <- data.frame(as.character(r$n), g(r$gmean_test), g(r$gmean_reference), be_percent(r$ratio),
                        paste(be_percent(r$lower), "to", be_percent(r$upper)), formatC(100 * r$cv, format = "f", digits = 1))
  }
  names(cells) <- columns
  tab <- table_rows(labels, 0, cells)
  main <- be_parameters(study, supportive = FALSE)
  output_ft(tab, shell = shell, notes = c(notes,
    paste0("Analysis of variance of the log values with sequence, participant within sequence, period and formulation. ",
           "Ratio: ", arms$test, " / ", arms$reference, ", back-transformed."),
    paste0("Bioequivalence is shown if the confidence interval lies inside ", be_percent(limits[1]), "% to ",
           be_percent(limits[2]), "% for ", paste(main, collapse = " and "), ".")))
}

#' @rdname tlf_be
#' @export
tlf_be_anova <- function(x = NULL, notes = NULL, study = current_study()) {
  shell <- is.null(x)
  columns <- c("Degrees of freedom", "Sum of squares", "Mean square", "F", "p-value")
  sources <- c("Sequence", "Participant within sequence", "Period", "Formulation", "Residual")
  block <- function(p, t) {
    cells <- if (shell) {
      data.frame("XX", "X.XXXX", "X.XXXX", c(rep("X.XX", 4), ""), c(rep("0.XXX", 4), ""))
    } else {
      data.frame(as.character(t$df), formatC(t$ss, format = "f", digits = 4), formatC(t$ms, format = "f", digits = 4),
                 ifelse(is.na(t$f), "", formatC(t$f, format = "f", digits = 2)), ifelse(is.na(t$p), "", fmt_p(t$p)))
    }
    names(cells) <- columns
    rbind(heading_row(p, columns), table_rows(sources, 1, cells))
  }
  tab <- if (shell) do.call(rbind, lapply(be_parameters(study), block, t = NULL)) else
    do.call(rbind, Map(block, names(x$anova), x$anova))
  rownames(tab) <- NULL
  output_ft(tab, shell = shell, notes = c(notes,
    "Log values. The sequence is tested against participants within sequence, the other sources against the residual."))
}

#' @rdname tlf_be
#' @param xlab Axis title.
#' @param digits Decimal places of the printed ratios.
#' @export
fig_be <- function(x = NULL, xlab = NULL, digits = 2, study = current_study()) {
  shell <- is.null(x)
  arms <- if (shell) be_arms(study) else list(test = x$test, reference = x$reference)
  level <- if (shell) be_level(study) else x$level
  limits <- if (shell) be_limits(study) else x$limits
  xlab <- xlab %||% paste0("Ratio of the geometric means, ", arms$test, " / ", arms$reference, ", in % (",
                           format(100 * level), "% CI)")
  heads <- c("Parameter", paste0("Ratio in % (", format(100 * level), "% CI)"))
  if (shell) {
    return(fig_forest(ratio = TRUE, margin = limits, xlab = xlab, digits = digits, shell_labels = be_parameters(study),
                      heads = heads, percent = TRUE, study = study))
  }
  fig_forest(x$results, label = "parameter", estimate = "ratio", ratio = TRUE, margin = limits, xlab = xlab,
             digits = digits, heads = heads, percent = TRUE, study = study)
}
