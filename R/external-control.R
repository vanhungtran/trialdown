# A single-arm trial compared with an external control: people of a registry, an earlier
# trial or another data source who were not enrolled in the trial. study.yml has
# design: single_arm and a section external_control: (see template.R). The comparison is
# weighted by the propensity to be in the trial, estimated from baseline covariates that
# were chosen before any outcome of the external cohort was seen.

is_external_control <- function(study) is.list(study$external_control) && length(study$external_control) > 0

# The endpoints for which the templates have text
external_endpoints <- c("continuous", "binary", "time_to_event")

# The fields of external_control: that the documents print
external_fields <- c(source = "the data source of the external control",
                     time_zero = "the time zero of both cohorts",
                     eligibility = "how the eligibility criteria of the trial are applied to the external cohort",
                     covariates = "the baseline covariates of the propensity model")

# Validate the external-control section of a study.
external_problems <- function(study) {
  x <- study$external_control
  if (!is.list(x) || is.null(names(x))) {
    return("external_control: is a section with source, time_zero, eligibility and covariates")
  }
  out <- character()
  for (f in names(external_fields)) {
    if (is_blank(x[[f]])) out <- c(out, paste0("external_control: has no ", f, " (", external_fields[[f]], ")"))
  }
  if (!identical(study$design, "single_arm") || length(study$arms) != 1 || identical(study$product_type, "device") ||
      is_cluster(study) || !is.null(study$interim) || is_noninferiority(study) || is_equivalence(study) ||
      !primary_type(study) %in% external_endpoints) {
    out <- c(out, paste("an external control is written for one arm of a drug, a test of superiority and a continuous,",
                        "binary or time to event endpoint, without clusters or an interim analysis"))
  }
  if (!tolower(as.character(x$weighting %||% "att")) %in% c("att", "overlap")) {
    out <- c(out, "external_control: weighting is att (the default) or overlap")
  }
  for (f in c("balance_threshold", "trim")) {
    v <- x[[f]]
    if (is_blank(v) || is_placeholder(v)) next
    b <- suppressWarnings(as.numeric(v))
    top <- if (f == "trim") 0.5 else 1
    if (length(b) != 1 || is.na(b) || b <= 0 || b >= top) {
      out <- c(out, paste0("external_control: ", f, " is a number above 0 and below ", top))
    }
  }
  out
}

#' Read a numeric external-control setting
#'
#' Returns a numeric value from `external_control:` in a study, or `default` when
#' the setting is empty, open, or not numeric.
#'
#' @param study A study object returned by [read_study()].
#' @param field Name of the setting under `external_control:`.
#' @param default Numeric value used when the setting is not usable.
#' @return The setting as a numeric scalar, or `default`.
#' @export
#' @examples
#' study <- read_study(example_study("external_control"))
#' external_number(study, "trim", 0.05)
external_number <- function(study, field, default) {
  v <- study$external_control[[field]]
  if (is_blank(v) || is_placeholder(v)) return(default)
  b <- suppressWarnings(as.numeric(v))
  if (length(b) != 1 || is.na(b)) default else b
}

# Select the weighting method for an external-control comparison.
external_method <- function(study, method = NULL) {
  m <- tolower(as.character(method %||% study$external_control$weighting %||% "att"))
  if (m %in% c("overlap", "none")) m else "att"
}

external_covariate_entries <- function(study) {
  x <- study$external_control$covariates
  if (is.null(x) || !length(x)) return(list())
  if (is.list(x) && all(vapply(x, is.list, logical(1)))) return(x)
  ids <- as.character(unlist(x))
  labels <- as.character(unlist(study$external_control$covariate_labels %||% ids))
  if (length(labels) != length(ids)) labels <- ids
  lapply(seq_along(ids), function(i) list(id = ids[i], label = labels[i]))
}

#' Covariates and cohorts of a trial with an external control
#'
#' `external_covariates()` lists the baseline covariates of the propensity model, from
#' `covariates:` under `external_control:` in `study.yml`: either a list of entries with
#' `id` (the column of `adsl`) and `label`, or a list of ids with the labels in
#' `covariate_labels:`. `external_labels()` gives the names of the two cohorts: the label of
#' the arm, and `label:` under `external_control:` ("External control" if it is empty).
#'
#' @inheritParams cover_page
#' @return `external_covariates()`: a data frame with `id` and `label`.
#'   `external_labels()`: a named character vector with `Trial` and `External`.
#' @export
#' @examples
#' study <- read_study(example_study("external_control"))
#' external_covariates()
#' external_labels()
external_covariates <- function(study = current_study()) {
  entries <- external_covariate_entries(study)
  if (!length(entries)) {
    out <- data.frame(id = character(), label = character(), type = character(), levels = I(list()),
                      stringsAsFactors = FALSE)
    attr(out, "placeholders") <- character()
    return(out)
  }
  id <- vapply(entries, function(z) as.character(z$id %||% ""), "")
  label <- vapply(entries, function(z) as.character(z$label %||% z$id %||% ""), "")
  type <- vapply(entries, function(z) {
    value <- tolower(as.character(z$type %||% ""))
    if (!nzchar(value)) value <- if (z$id %in% c("SEX", "RACE", "REGION")) "category" else "numeric"
    if (value %in% c("factor", "categorical")) "category" else value
  }, "")
  levels <- lapply(entries, function(z) as.character(z$levels %||% character()))
  keep <- !vapply(seq_along(id), function(i) is_placeholder(id[i]) || is_placeholder(type[i]), NA)
  out <- data.frame(id = id[keep], label = label[keep], type = type[keep], levels = I(levels[keep]),
                    stringsAsFactors = FALSE)
  attr(out, "placeholders") <- id[!keep]
  out
}
#' Names of the cohorts in an external-control study
#'
#' Returns the label of the trial arm and the label of the external cohort used in
#' tables, figures and analyses.
#'
#' @param study A study object returned by [read_study()].
#' @return A named character vector with `Trial` and `External`.
#' @export
#' @examples
#' study <- read_study(example_study("external_control"))
#' external_labels(study)
external_labels <- function(study = current_study()) {
  x <- study$external_control
  trial <- if (length(study$arms)) arm_labels(study)[1] else "Trial cohort"
  c(Trial = as.character(trial), External = as.character(if (is_blank(x$label)) "External control" else x$label))
}

#' Propensity scores and weights of a trial cohort and its external control
#'
#' Fits a logistic regression of being in the trial on the baseline covariates of
#' [external_covariates()], in the participants of both cohorts who have all of them.
#' The default weights estimate the effect in the population of the trial cohort (the
#' average treatment effect in the treated): 1 for each trial participant and the odds of
#' the propensity score, ps / (1 - ps), for each external participant. Overlap weights
#' (`method = "overlap"`) are 1 - ps in the trial and ps in the external cohort; they
#' estimate the effect in the population in which the two cohorts overlap (Li, Morgan and
#' Zaslavsky 2018). The weights of each cohort are scaled to sum to its number of
#' participants. `effective_n()` gives the effective number of participants of a set of
#' weights, (sum w)^2 / sum(w^2) (Kish 1965).
#'
#' @param adsl Participant data with `USUBJID`, `SOURCE` (`"Trial"` or `"External"`) and the
#'   covariates.
#' @param method `"att"`, `"overlap"` or `"none"` (all weights 1). `NULL` takes `weighting:`
#'   under `external_control:`.
#' @param trim A number below 0.5: participants with a propensity score below it or above
#'   1 minus it are left out (`KEEP` is `"N"`, weight 0). `NULL` keeps all.
#' @param w Weights.
#' @inheritParams cover_page
#' @return `external_weights()`: a data frame with `USUBJID`, `SOURCE`, `PS`, `WEIGHT` and
#'   `KEEP`, one row for each participant with all covariates. `effective_n()`: a number.
#' @references Li F, Morgan KL, Zaslavsky AM (2018). Balancing covariates via propensity
#'   score weighting. *Journal of the American Statistical Association* 113, 390-400.
#'
#'   Kish L (1965). *Survey Sampling*. Wiley, New York.
#' @export
#' @examples
#' study <- read_study(example_study("external_control"))
#' d <- example_trial_data(study)
#' w <- external_weights(d$adsl[d$adsl$FASFL == "Y", ])
#' tapply(w$WEIGHT, w$SOURCE, effective_n)
external_weights <- function(adsl, study = current_study(), method = NULL, trim = NULL) {
  cov <- external_covariates(study)$id
  need(adsl, c("USUBJID", "SOURCE", cov))
  d <- adsl[adsl$SOURCE %in% c("Trial", "External") &
              stats::complete.cases(adsl[, cov, drop = FALSE]), , drop = FALSE]
  trial <- d$SOURCE == "Trial"
  if (!any(trial) || all(trial)) {
    stop2("external_weights() needs participants of the trial and of the external control")
  }
  method <- external_method(study, method)
  if (length(trim) && is.na(trim)) trim <- NULL
  if (method == "none") {
    ps <- rep(NA_real_, nrow(d))
    w <- rep(1, nrow(d))
  } else {
    d$IN_TRIAL <- as.integer(trial)
    for (v in cov) if (is.character(d[[v]])) d[[v]] <- factor(d[[v]])
    fit <- suppressWarnings(stats::glm(stats::reformulate(cov, "IN_TRIAL"),
                                       family = stats::binomial(), data = d))
    ps <- pmin(pmax(unname(stats::fitted(fit)), 1e-6), 1 - 1e-6)
    w <- if (method == "overlap") ifelse(trial, 1 - ps, ps) else ifelse(trial, 1, ps / (1 - ps))
  }
  keep <- rep(TRUE, nrow(d))
  if (!is.null(trim) && method != "none") keep <- ps >= trim & ps <= 1 - trim
  for (g in c(TRUE, FALSE)) {
    k <- trial == g & keep
    if (any(k)) w[k] <- w[k] * sum(k) / sum(w[k])
  }
  w[!keep] <- 0
  data.frame(USUBJID = as.character(d$USUBJID), SOURCE = d$SOURCE, PS = ps, WEIGHT = w,
             KEEP = ifelse(keep, "Y", "N"), stringsAsFactors = FALSE)
}
#' @rdname external_weights
#' @export
effective_n <- function(w) {
  w <- w[!is.na(w) & w > 0]
  if (!length(w)) return(0)
  sum(w)^2 / sum(w^2)
}

#' Balance of the baseline covariates of a trial cohort and its external control
#'
#' The standardised difference of each covariate, before and after weighting: the
#' difference of the means, or of the proportions of each category, divided by the
#' standard deviation pooled from the two unweighted cohorts, so that the change after
#' weighting comes from the means alone (Austin and Stuart 2015).
#'
#' @inheritParams external_weights
#' @param weights The result of [external_weights()]; `NULL` calculates it.
#' @return A data frame with one row for each continuous covariate and for each category
#'   of the others: `covariate`, `level`, the means or proportions `trial`, `external`,
#'   `trial_w` and `external_w` (weighted), and the standardised differences `smd` and
#'   `smd_w`.
#' @references Austin PC, Stuart EA (2015). Moving towards best practice when using inverse
#'   probability of treatment weighting (IPTW) using the propensity score to estimate causal
#'   treatment effects in observational studies. *Statistics in Medicine* 34, 3661-3679.
#' @export
#' @examples
#' study <- read_study(example_study("external_control"))
#' d <- example_trial_data(study)
#' external_balance(d$adsl[d$adsl$FASFL == "Y", ])
external_balance <- function(adsl, study = current_study(), weights = NULL) {
  weights <- weights %||% external_weights(adsl, study)
  cov <- external_covariates(study)
  d <- merge(adsl[, c("USUBJID", cov$id), drop = FALSE], weights, by = "USUBJID", sort = FALSE)
  d <- d[d$KEEP == "Y", , drop = FALSE]
  trial <- d$SOURCE == "Trial"
  weighted_mean <- function(x, keep) {
    if (!any(keep)) return(NA_real_)
    stats::weighted.mean(as.numeric(x[keep]), d$WEIGHT[keep])
  }
  weighted_sd <- function(x, keep) {
    if (sum(keep) < 2) return(NA_real_)
    z <- as.numeric(x[keep])
    w <- d$WEIGHT[keep]
    m <- stats::weighted.mean(z, w)
    sqrt(sum(w * (z - m)^2) / sum(w))
  }
  row <- function(label, level, x, denominator) {
    before <- c(mean(x[trial], na.rm = TRUE), mean(x[!trial], na.rm = TRUE))
    after <- c(weighted_mean(x, trial), weighted_mean(x, !trial))
    smd <- if (is.finite(denominator) && denominator > 0) (before[1] - before[2]) / denominator else 0
    smd_w <- if (is.finite(denominator) && denominator > 0) (after[1] - after[2]) / denominator else 0
    data.frame(covariate = label, level = level, trial = before[1], external = before[2],
               trial_w = after[1], external_w = after[2], smd = smd, smd_w = smd_w,
               trial_sd = sd(x[trial], na.rm = TRUE), external_sd = sd(x[!trial], na.rm = TRUE),
               trial_w_sd = weighted_sd(x, trial), external_w_sd = weighted_sd(x, !trial),
               stringsAsFactors = FALSE)
  }
  out <- list()
  for (i in seq_len(nrow(cov))) {
    x <- d[[cov$id[i]]]
    if (cov$type[i] == "numeric" || is.numeric(x)) {
      denominator <- sqrt((stats::var(x[trial], na.rm = TRUE) + stats::var(x[!trial], na.rm = TRUE)) / 2)
      out[[length(out) + 1L]] <- row(cov$label[i], "", as.numeric(x), denominator)
    } else {
      x <- as.character(x)
      levs <- cov$levels[[i]]
      if (!length(levs)) levs <- sort(unique(x[!is.na(x)]))
      for (level in levs) {
        y <- as.numeric(x == level)
        p <- c(mean(y[trial], na.rm = TRUE), mean(y[!trial], na.rm = TRUE))
        denominator <- sqrt((p[1] * (1 - p[1]) + p[2] * (1 - p[2])) / 2)
        out[[length(out) + 1L]] <- row(cov$label[i], level, y, denominator)
      }
    }
  }
  result <- do.call(rbind, out)
  attr(result, "n") <- c(Trial = sum(trial), External = sum(!trial))
  attr(result, "n_eff") <- c(Trial = effective_n(d$WEIGHT[trial]), External = effective_n(d$WEIGHT[!trial]))
  attr(result, "trial_weights_vary") <- length(unique(d$WEIGHT[trial])) > 1
  result
}
# Fit a weighted least-squares model with an HC0 sandwich covariance.
robust_wls <- function(formula, data, w) {
  mf <- stats::model.frame(formula, data)
  X <- stats::model.matrix(formula, mf)
  y <- stats::model.response(mf)
  bread <- solve(crossprod(X, X * w))
  beta <- drop(bread %*% crossprod(X, w * y))
  e <- drop(y - X %*% beta)
  list(coef = beta, vcov = bread %*% crossprod(X * (w * e)) %*% bread)
}

#' Weighted comparison of a trial cohort with its external control
#'
#' Compares the primary endpoint of the trial cohort with that of the external control,
#' weighted by [external_weights()]. A binary endpoint gives the proportion of each cohort,
#' their difference and their ratio; a continuous endpoint the mean change of each cohort
#' and their difference, adjusted for the baseline value if `BASE` is there; the time to an
#' event the weighted Kaplan-Meier median of each cohort and the hazard ratio of a Cox model
#' with the weights. The variances are robust (sandwich) variances, which leave out the
#' uncertainty of the estimated propensity scores.
#'
#' @param data The primary endpoint: `adeff` with one row per participant (`AVAL` for a
#'   binary endpoint, `CHG` for a continuous one), or `adtte` with `AVAL` and `CNSR`.
#' @inheritParams external_weights
#' @param level Confidence level.
#' @return A list with `type`, `method`, `cohorts` (a data frame: `cohort`, `n`, `n_eff`,
#'   `estimate`, `lower`, `upper`, and for the time to an event `events`) and `contrast` (a
#'   data frame: `measure`, `estimate`, `lower`, `upper`, `p`; for a binary endpoint the
#'   difference in percentage points and the ratio). For the time to an event `fit` holds the
#'   weighted Kaplan-Meier curves.
#' @export
#' @examples
#' study <- read_study(example_study("external_control"))
#' d <- example_trial_data(study)
#' fas <- d$adsl[d$adsl$FASFL == "Y", ]
#' # one row per participant: the primary endpoint, at the last visit
#' week <- max(d$adeff$AVISITN)
#' last <- d$adeff[d$adeff$AVISITN == week & d$adeff$USUBJID %in% fas$USUBJID, ]
#' external_effect(last, fas)$contrast
external_effect <- function(data, adsl, study = current_study(), method = NULL, trim = NULL, level = 0.95) {
  type <- primary_type(study)
  value <- if (type == "time_to_event") "AVAL" else if (type == "binary") "AVAL" else "CHG"
  need(data, c("USUBJID", value))
  keep <- !is.na(data[[value]])
  if (type == "time_to_event") need(data, "CNSR")
  ids <- unique(as.character(data$USUBJID[keep]))
  if (anyDuplicated(as.character(data$USUBJID[keep]))) {
    stop2("external_effect() requires at most one outcome row per participant after filtering")
  }
  a <- adsl[as.character(adsl$USUBJID) %in% ids, , drop = FALSE]
  w <- external_weights(a, study, method, trim)
  d <- merge(data[keep, setdiff(names(data), c("SOURCE", "WEIGHT", "KEEP", "PS")), drop = FALSE],
             w, by = "USUBJID", sort = FALSE)
  d <- d[d$KEEP == "Y", , drop = FALSE]
  if (!nrow(d)) stop2("No participants remain for the external comparison")
  z <- stats::qnorm(1 - (1 - level) / 2)
  trial <- d$SOURCE == "Trial"
  labels <- external_labels(study)
  n <- c(sum(trial), sum(!trial))
  n_eff <- c(effective_n(d$WEIGHT[trial]), effective_n(d$WEIGHT[!trial]))
  if (type == "time_to_event") {
    d$EVENT <- 1 - d$CNSR
    d$COHORT <- factor(ifelse(trial, "Trial", "External"), c("External", "Trial"))
    fit <- survival::coxph(survival::Surv(AVAL, EVENT) ~ COHORT, data = d,
                           weights = d$WEIGHT, robust = TRUE)
    b <- unname(stats::coef(fit)[1])
    se <- sqrt(fit$var[1, 1])
    km <- survival::survfit(survival::Surv(AVAL, EVENT) ~ COHORT, data = d, weights = d$WEIGHT)
    med <- summary(km)$table
    med <- med[c("COHORT=Trial", "COHORT=External"), , drop = FALSE]
    lower <- grep("LCL$", colnames(med), value = TRUE)[1]
    upper <- grep("UCL$", colnames(med), value = TRUE)[1]
    cohorts <- data.frame(cohort = unname(labels), n = n, n_eff = n_eff,
                          events = c(sum(d$EVENT[trial]), sum(d$EVENT[!trial])),
                          estimate = unname(med[, "median"]), lower = unname(med[, lower]),
                          upper = unname(med[, upper]), stringsAsFactors = FALSE)
    contrast <- data.frame(measure = "Hazard ratio", estimate = exp(b), lower = exp(b - z * se),
                           upper = exp(b + z * se), p = 2 * stats::pnorm(-abs(b / se)),
                           stringsAsFactors = FALSE)
    return(list(type = type, method = external_method(study, method), cohorts = cohorts,
                contrast = contrast, fit = km))
  }
  d$IN_TRIAL <- as.numeric(trial)
  means <- lapply(c(TRUE, FALSE), function(g) {
    k <- trial == g
    fit <- robust_wls(stats::reformulate("1", value), d[k, , drop = FALSE], d$WEIGHT[k])
    c(fit$coef[[1]], sqrt(fit$vcov[1, 1]))
  })
  adjust <- type == "continuous" && "BASE" %in% names(d) && !anyNA(d$BASE)
  fit <- robust_wls(stats::reformulate(c("IN_TRIAL", if (adjust) "BASE"), value), d, d$WEIGHT)
  estimate <- unname(fit$coef[["IN_TRIAL"]])
  se <- sqrt(fit$vcov["IN_TRIAL", "IN_TRIAL"])
  scale <- if (type == "binary") 100 else 1
  pooled_sd <- if (type == "continuous") sqrt((stats::var(d[[value]][trial]) +
                                                   stats::var(d[[value]][!trial])) / 2) else NA_real_
  cohorts <- data.frame(cohort = unname(labels), n = n, n_eff = n_eff,
                        estimate = scale * c(means[[1]][1], means[[2]][1]),
                        lower = scale * c(means[[1]][1] - z * means[[1]][2],
                                          means[[2]][1] - z * means[[2]][2]),
                        upper = scale * c(means[[1]][1] + z * means[[1]][2],
                                          means[[2]][1] + z * means[[2]][2]),
                        stringsAsFactors = FALSE)
  contrast <- data.frame(measure = if (type == "binary") "Difference (percentage points)" else "Difference",
                         estimate = scale * estimate, lower = scale * (estimate - z * se),
                         upper = scale * (estimate + z * se), p = 2 * stats::pnorm(-abs(estimate / se)),
                         stringsAsFactors = FALSE)
  if (type == "binary") {
    p1 <- means[[1]][1]
    p0 <- means[[2]][1]
    s <- sqrt((means[[1]][2] / p1)^2 + (means[[2]][2] / p0)^2)
    ratio <- p1 / p0
    contrast <- rbind(contrast, data.frame(measure = "Ratio", estimate = ratio,
      lower = ratio * exp(-z * s), upper = ratio * exp(z * s),
      p = 2 * stats::pnorm(-abs(log(ratio) / s)), stringsAsFactors = FALSE))
  }
  list(type = type, method = external_method(study, method), cohorts = cohorts, contrast = contrast,
       sd = pooled_sd)
}
#' E-value of an estimate from an external comparison
#'
#' The E-value is the smallest strength of association, on the risk ratio scale, that an
#' unmeasured confounder would need with both the cohort and the outcome to explain away
#' the estimate; the E-value of the confidence interval does the same for its limit nearer
#' to 1, and is 1 if the interval includes 1 (VanderWeele and Ding 2017). A hazard ratio is
#' first converted to a risk ratio, (1 - 0.5^sqrt(HR)) / (1 - 0.5^sqrt(1/HR)), unless the
#' outcome is rare (VanderWeele 2020); a standardised mean difference d to exp(0.91 d).
#'
#' @param estimate The estimate: a risk ratio, a hazard ratio or a standardised mean
#'   difference.
#' @param lower,upper Its confidence limits.
#' @param type `"rr"`, `"hr"` or `"smd"`.
#' @param rare For a hazard ratio: is the outcome rare (under about 15% at the end of
#'   follow-up)? Then the hazard ratio is used as a risk ratio.
#' @return A named vector: `estimate` and `limit`.
#' @references VanderWeele TJ, Ding P (2017). Sensitivity analysis in observational research:
#'   introducing the E-value. *Annals of Internal Medicine* 167, 268-274.
#'
#'   VanderWeele TJ (2020). Optimal approximate conversions of odds ratios and hazard ratios
#'   to risk ratios. *Biometrics* 76, 746-752.
#' @export
#' @examples
#' external_evalue(1.8, 1.2, 2.7)
#' external_evalue(0.6, 0.4, 0.9, type = "hr")
external_evalue <- function(estimate, lower = NA_real_, upper = NA_real_,
                            type = c("rr", "hr", "smd"), rare = FALSE) {
  type <- match.arg(type)
  to_rr <- function(x) {
    if (is.na(x)) return(NA_real_)
    if (type == "rr") return(x)
    if (type == "smd") return(exp(0.91 * abs(x)))
    if (rare) x else (1 - 0.5^sqrt(x)) / (1 - 0.5^sqrt(1 / x))
  }
  e_value <- function(x) {
    if (is.na(x)) return(NA_real_)
    x <- max(x, 1 / x)
    x + sqrt(x * (x - 1))
  }
  if (type == "smd") {
    limit <- if (is.na(lower) || is.na(upper) || lower <= 0 && upper >= 0) 1 else
      exp(0.91 * abs(if (estimate >= 0) lower else upper))
    return(c(estimate = exp(0.91 * abs(estimate)), limit = limit))
  }
  rr <- to_rr(estimate)
  lo <- to_rr(lower)
  hi <- to_rr(upper)
  limit <- if (is.na(lo) || is.na(hi) || lo <= 1 && hi >= 1) 1 else if (rr >= 1) lo else hi
  c(estimate = e_value(rr), limit = e_value(limit))
}
# The size of the trial cohort for a comparison with an external cohort of fixed size m.
# The weights leave the external cohort the information of m / design_effect participants.
# Continuous: var = sd^2 (1/n + deff/m); binary: p1(1-p1)/n + deff p0(1-p0)/m; time to an
# event: var(log HR) = 1/d1 + deff/d0, with d0 = m e0 events in the external cohort and
# d1 = n e1, e1 = 1 - (1 - e0)^HR, under proportional hazards and the same follow-up.
external_sample_size <- function(study, s, num, empty, type) {
  if (!type %in% c(external_endpoints, "none")) {
    stop2("type ", type, " is not available for a trial with an external control")
  }
  a <- list(alpha = num("alpha", 0.05), sides = num("sides", 2), power = num("power"),
            dropout = num("dropout", 0), external_n = num("external_n"),
            design_effect = num("design_effect", 1),
            delta = num("delta"), sd = num("sd"), p_test = num("p_test"), p_external = num("p_external"),
            hazard_ratio = num("hazard_ratio"), event_external = num("event_external"))
  out <- c(empty, a, list(external = TRUE, events = NA_integer_, event_test = NA_real_, external_eff = NA_real_))
  if (type == "none") return(out)
  needed <- c("alpha", "power", "external_n", "design_effect", switch(type, continuous = c("delta", "sd"),
              binary = c("p_test", "p_external"), time_to_event = c("hazard_ratio", "event_external")))
  if (anyNA(unlist(a[needed]))) return(out)
  if (a$external_n <= 0 || a$design_effect < 1) stop2("external_n is above 0 and design_effect at least 1")
  if (a$alpha <= 0 || a$alpha >= 1 || a$power <= 0 || a$power >= 1) {
    stop2("alpha and power are probabilities between 0 and 1")
  }
  if (a$dropout < 0 || a$dropout >= 1) {
    stop2("dropout is a proportion below 1")
  }
  if (!a$sides %in% 1:2) stop2("sides is 1 or 2")
  z <- stats::qnorm(1 - a$alpha / a$sides) + stats::qnorm(a$power)
  m <- a$external_n / a$design_effect
  out$external_eff <- m
  small <- function() stop2("external_n is too small: with the external cohort alone the power cannot be reached; ",
                            "a larger external cohort, a larger effect or a lower power is needed")
  if (type == "continuous") {
    if (a$sd <= 0) stop2("sd is above 0")
    den <- a$delta^2 / (z^2 * a$sd^2) - 1 / m
    if (den <= 0) small()
    n <- 1 / den
  } else if (type == "binary") {
    p <- c(a$p_test, a$p_external)
    if (any(p <= 0 | p >= 1)) stop2("p_test and p_external are proportions between 0 and 1")
    den <- (p[1] - p[2])^2 / z^2 - p[2] * (1 - p[2]) / m
    if (den <= 0) small()
    n <- p[1] * (1 - p[1]) / den
  } else {
    if (a$hazard_ratio <= 0 || a$event_external <= 0 || a$event_external >= 1) {
      stop2("hazard_ratio is above 0 and event_external is a proportion between 0 and 1")
    }
    e1 <- 1 - (1 - a$event_external)^a$hazard_ratio
    den <- (log(a$hazard_ratio) / z)^2 - 1 / (m * a$event_external)
    if (den <= 0) small()
    n <- 1 / (e1 * den)
    out$event_test <- e1
    out$events <- as.integer(ceiling(n * e1 - 1e-9))
  }
  out$per_arm <- as.integer(ceiling(n - 1e-9))
  out$evaluable <- out$per_arm
  out$randomised <- as.integer(ceiling(out$per_arm / (1 - a$dropout) - 1e-9))
  out
}

# The text on the sample size of a trial with an external control
external_sample_size_text <- function(study, n, show, past) {
  count <- function(x) if (is.null(x) || is.na(x)) "[number]" else format(x, big.mark = ",")
  test <- if (n$sides %in% 1) "one-sided" else "two-sided"
  what <- switch(n$type,
    continuous = paste0("a difference of ", show("delta", "difference"),
                        if (!is_blank(study$sample_size$unit)) paste0(" ", study$sample_size$unit),
                        " in the mean change, with a standard deviation of ", show("sd", "standard deviation")),
    binary = paste0("a proportion of ", show("p_test", "proportion"), " in the trial cohort against ",
                    show("p_external", "proportion"), " in the weighted external control"),
    time_to_event = paste0("a hazard ratio of ", show("hazard_ratio", "hazard ratio"), ", if ",
                           show("event_external", "proportion"), " of the external control have an event during",
                           " follow-up"))
  eff <- if (is.na(n$external_eff)) "[number]" else
    format(floor(n$external_eff), big.mark = ",")
  text <- paste0("The external control ", if (past) "was" else "is", " expected to hold ", count(n$external_n),
                 " eligible people. The weights ", if (past) "were" else "are",
                 " assumed to leave them the information of ",
                 eff, " (design effect ", if (is.na(n$design_effect)) "[design effect]" else fmt_num(n$design_effect, 2), "). With ", count(n$per_arm),
                 " evaluable participants in the trial cohort, a ", test, " test at the ", show("alpha", "level"),
                 " level has ", show("power", "power"), " power to detect ", what, ".")
  if (n$type == "time_to_event" && !is.na(n$events)) {
    text <- paste0(text, " About ", n$events, " events are expected in the trial cohort.")
  }
  if (!is.na(n$dropout) && n$dropout > 0) {
    text <- paste0(text, " To allow for ", show("dropout", "proportion"), " of participants without a value of the ",
                   "primary endpoint, ", count(n$randomised), if (past) " were" else " are", " to be enrolled.")
  }
  text
}

# Pick values for the simulated external cohort.
sim_pick_external <- function(x, n, prob = NULL) {
  sample(x, n, replace = TRUE, prob = prob)
}

# Linear prognostic score used to make the simulated endpoint depend on the covariates.
external_lp <- function(data, covariates) {
  lp <- numeric(nrow(data))
  for (i in seq_len(nrow(covariates))) {
    x <- data[[covariates$id[i]]]
    if (is.numeric(x) || covariates$type[i] == "numeric") {
      x <- as.numeric(x)
      lp <- lp + 0.35 * (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)
    } else {
      levels <- sort(unique(as.character(x[!is.na(x)])))
      if (length(levels) > 1L) {
        coefficient <- if (covariates$id[i] == "SEX") 0.1 else 0.3
        lp <- lp + coefficient * (as.character(x) != levels[1])
      }
    }
  }
  lp
}

sim_external_value <- function(x, default) {
  if (is.null(x) || !length(x) || anyNA(x) || any(vapply(x, is_placeholder, NA))) return(default)
  value <- suppressWarnings(as.numeric(x))
  if (length(value) != 1 || is.na(value)) default else value
}

# Simulate the external cohort and replace the primary endpoint with both cohorts.
sim_external <- function(out, study) {
  # Read the declared sample-size settings and identify the trial records.
  size <- tryCatch(sample_size(study), error = function(e) list())
  trial <- out$adsl
  if (!"ENRLFL" %in% names(trial) && "RANDFL" %in% names(trial)) {
    names(trial)[names(trial) == "RANDFL"] <- "ENRLFL"
  }
  trial$SOURCE <- "Trial"
  trial$EXCLREAS <- NA_character_
  trial_n <- sum(trial$FASFL == "Y", na.rm = TRUE)
  external_n <- sim_external_value(size$external_n, 3L * trial_n)
  excluded_n <- as.integer(round(0.4 * external_n))
  total_n <- as.integer(external_n + excluded_n)
  if (!trial_n) stop2("sim_external() needs trial participants in the full analysis set")

  # Add each declared covariate to the trial records when the generic simulator did not.
  covariates <- external_covariates(study)
  for (i in seq_len(nrow(covariates))) {
    id <- covariates$id[i]
    type <- covariates$type[i]
    levels <- covariates$levels[[i]]
    if (id %in% names(trial)) next
    if (type == "yes_no") {
      trial[[id]] <- sim_pick_external(c("Yes", "No"), nrow(trial), c(0.45, 0.55))
    } else if (type == "category") {
      if (!length(levels)) levels <- c("Level 1", "Level 2")
      trial[[id]] <- sim_pick_external(levels, nrow(trial), seq_along(levels) / sum(seq_along(levels)))
    } else {
      trial[[id]] <- stats::rnorm(nrow(trial), 50, 10)
    }
  }

  # Copy the trial record structure into the external cohort and assign new identifiers.
  external <- trial[rep(seq_len(nrow(trial)), length.out = total_n), , drop = FALSE]
  external$USUBJID <- sprintf("%s-E%04d", gsub("[^A-Za-z0-9-]", "", study$id %||% "S"),
                              seq_len(total_n))
  external$SITEID <- sim_pick_external(sprintf("R%02d", 1:14), total_n)
  external$SOURCE <- "External"
  external$EXCLREAS <- NA_character_
  external$TRT01P <- unname(external_labels(study)["External"])
  external$TRT01A <- external$TRT01P
  external$ENRLFL <- "N"
  external$SAFFL <- "N"
  external$FASFL <- "N"
  external$PPROTFL <- "N"
  external$EOSSTT <- "COMPLETED"
  external$DCSREAS <- NA_character_

  # Shift every declared numeric covariate and change every declared yes/no distribution outside.
  for (i in seq_len(nrow(covariates))) {
    id <- covariates$id[i]
    type <- covariates$type[i]
    levels <- covariates$levels[[i]]
    if (type == "numeric" || is.numeric(trial[[id]])) {
      values <- suppressWarnings(as.numeric(trial[[id]][trial$FASFL == "Y"]))
      spread <- stats::sd(values, na.rm = TRUE)
      if (!is.finite(spread) || spread <= 0) spread <- 1
      digits <- if (id %in% c("AGE", "AREAULC", "DURULC")) 1 else 2
      external[[id]] <- round(sample(values, total_n, replace = TRUE) + 0.4 * spread, digits)
    } else if (type == "yes_no") {
      external[[id]] <- sim_pick_external(c("Yes", "No"), total_n, c(0.30, 0.70))
    } else if (type == "category") {
      if (!length(levels)) levels <- sort(unique(as.character(trial[[id]])))
      external[[id]] <- sim_pick_external(levels, total_n, seq_along(levels) / sum(seq_along(levels)))
    }
  }

  # Mark external records that fail the harmonised trial criteria and retain eligible records.
  reasons <- c("Did not meet an inclusion criterion of the trial",
               "Met an exclusion criterion of the trial",
               "A covariate of the model not recorded at time zero",
               "No follow-up after time zero")
  if (excluded_n) {
    external$EXCLREAS[seq_len(excluded_n)] <- sim_pick_external(reasons, excluded_n, c(5, 3, 2, 1))
    missing <- which(external$EXCLREAS == reasons[3])
    if (length(missing) && nrow(covariates)) external[[covariates$id[1]]][missing] <- NA
    external$FASFL[is.na(external$EXCLREAS)] <- "Y"
    external$EOSSTT[!is.na(external$EXCLREAS)] <- "DISCONTINUED"
  }
  adsl <- rbind(trial, external)
  fas <- adsl[adsl$FASFL == "Y", , drop = FALSE]
  trial_fas <- fas$SOURCE == "Trial"

  # Build the prognostic score from the six declared covariates only.
  lp <- external_lp(fas, covariates)
  endpoint <- primary_type(study)

  # Draw one rescue visit per participant, with higher probability for a worse prognostic score.
  rescue_visit <- rep(Inf, nrow(fas))
  rescue_probability <- function(score, target) {
    intercept <- stats::uniroot(function(x) mean(stats::plogis(x + 0.45 * score)) - target,
                                c(-10, 10))$root
    stats::plogis(intercept + 0.45 * score)
  }
  for (cohort in c(TRUE, FALSE)) {
    who <- which(trial_fas == cohort)
    if (!length(who)) next
    target <- if (cohort) 0.10 else 0.15
    has_rescue <- stats::runif(length(who)) < rescue_probability(lp[who], target)
    rescue_visit[who[has_rescue]] <- sample(c(4, 8), sum(has_rescue), replace = TRUE)
  }
  trial_leaver <- trial_fas & !is.na(fas$DCSREAS)
  rescue_visit[trial_leaver] <- Inf

  # RESCFL in adeff, and RESCFL with CNSR in adtte, carries rescue from its visit onward.

  if (endpoint == "binary") {
    # Generate the primary binary outcome at source weeks 4, 8 and 12 with a shared participant effect.
    p_test <- sim_external_value(size$p_test, 0.6)
    p_external <- sim_external_value(size$p_external, 0.4)
    visits <- c(4, 8, 12)
    profile <- c(0.45, 0.80, 1)
    target <- p_test * profile
    target_external <- p_external * profile
    quantile_for <- function(probability) {
      stats::uniroot(function(q) mean(stats::pnorm(q - lp[trial_fas])) - probability,
                     c(-10, 10))$root
    }
    subject_effect <- stats::rnorm(nrow(fas), 0, 0.8)
    make_rows <- function(who, probabilities) {
      rows <- fas[who, , drop = FALSE]
      score <- lp[who]
      effect <- subject_effect[who]
      do.call(rbind, lapply(seq_along(visits), function(j) {
        visit <- visits[j]
        q <- quantile_for(probabilities[j])
        y <- as.numeric(score + effect + stats::rnorm(length(who), 0, 0.6) < q)
        missing_value <- !is.na(rows$DCSREAS) |
          stats::runif(length(who)) < stats::plogis(-2 + 0.5 * score)
        y[missing_value] <- NA_real_
        rescue <- rescue_visit[who] <= visit
        data.frame(USUBJID = rows$USUBJID, SITEID = rows$SITEID,
                   TRTP = rows$TRT01P, PARAMCD = "PRIM", PARAM = "Response",
                   AVISITN = visit, AVISIT = paste("Week", visit), BASE = NA_real_, AVAL = y,
                   AVALC = ifelse(is.na(y), NA, ifelse(y == 1, "Y", "N")),
                   RESCFL = ifelse(rescue, "Y", "N"), stringsAsFactors = FALSE)
      }))
    }
    trial_effect <- make_rows(which(trial_fas), target)
    external_effect <- make_rows(which(!trial_fas), target_external)
    out$adeff <- rbind(trial_effect, external_effect)
    out$adeff$AVISIT <- factor(out$adeff$AVISIT, paste("Week", visits))
  } else if (endpoint == "continuous") {
    # Generate one baseline and one primary-visit row for every participant.
    delta <- sim_external_value(size$delta, 4)
    sd_value <- sim_external_value(size$sd, 7.5)
    base <- round(stats::rnorm(nrow(fas), 14, 3.5), 1)
    subject_effect <- stats::rnorm(nrow(fas), 0, 0.55 * sd_value)
    error <- stats::rnorm(nrow(fas), 0, 0.55 * sd_value)
    change <- -0.25 * base - delta * trial_fas + 0.35 * sd_value * lp + subject_effect + error
    make_rows <- function(who) {
      rows <- fas[who, , drop = FALSE]
      b <- base[who]
      chg <- change[who]
      rescue <- rescue_visit[who] <= 12
      leaver <- trial_fas[who] & !is.na(rows$DCSREAS)
      week_aval <- b + chg
      week_chg <- chg
      week_aval[leaver] <- NA_real_
      week_chg[leaver] <- NA_real_
      baseline <- data.frame(USUBJID = rows$USUBJID, SITEID = rows$SITEID,
                             TRTP = rows$TRT01P, PARAMCD = "PRIM", PARAM = "Change",
                             AVISITN = 0, AVISIT = "Baseline", BASE = b,
                             AVAL = b, CHG = NA_real_, RESCFL = "N",
                             stringsAsFactors = FALSE)
      week <- data.frame(USUBJID = rows$USUBJID, SITEID = rows$SITEID,
                         TRTP = rows$TRT01P, PARAMCD = "PRIM", PARAM = "Change",
                         AVISITN = 12, AVISIT = "Week 12", BASE = b,
                         AVAL = week_aval, CHG = week_chg,
                         RESCFL = ifelse(rescue, "Y", "N"),
                         stringsAsFactors = FALSE)
      rbind(baseline, week)
    }
    out$adeff <- rbind(make_rows(which(trial_fas)), make_rows(which(!trial_fas)))
    out$adeff$AVISIT <- factor(out$adeff$AVISIT, c("Baseline", "Week 12"))
  } else {
    # Generate the time-to-event outcome with rescue and trial-leaver censoring.
    hazard_ratio <- sim_external_value(size$hazard_ratio, 0.65)
    event_external <- sim_external_value(size$event_external, 0.5)
    h0 <- stats::uniroot(function(h) {
      mean(1 - exp(-h * exp(0.4 * lp[trial_fas]) * 18)) - event_external
    }, c(1e-6, 10))$root
    follow <- pmin(24, stats::runif(nrow(fas), 12, 27))
    leaver <- ifelse(trial_fas & !is.na(fas$DCSREAS),
                     stats::runif(nrow(fas), 0.5, 0.9 * follow), Inf)
    event_time <- stats::rexp(nrow(fas), h0 * exp(0.4 * lp) * ifelse(trial_fas, hazard_ratio, 1))
    rescue_time <- ifelse(is.finite(rescue_visit), rescue_visit / 4.345, Inf)
    time <- pmin(event_time, rescue_time, leaver, follow)
    rescued <- is.finite(rescue_time) & rescue_time < pmin(event_time, leaver, follow)
    observed_event <- event_time < pmin(rescue_time, leaver, follow)
    discontinued <- is.finite(leaver) & leaver < pmin(event_time, rescue_time, follow)
    censored <- !(rescued | observed_event)
    description <- ifelse(rescued, "Rescue treatment",
                          ifelse(observed_event, "Event",
                                 ifelse(discontinued, "Discontinued", "End of follow-up")))
    out$adtte <- data.frame(USUBJID = fas$USUBJID, SITEID = fas$SITEID, TRTP = fas$TRT01P,
                            PARAMCD = "PRIM", PARAM = "Time to event (months)", AVAL = round(time, 2),
                            CNSR = as.integer(censored), EVNTDESC = description,
                            RESCFL = ifelse(is.finite(rescue_time) & rescue_time <= time, "Y", "N"),
                            stringsAsFactors = FALSE)
  }
  out$adsl <- adsl
  key <- if (endpoint == "time_to_event") "adtte" else "adeff"
  attr(out[[key]], "adsl") <- out$adsl
  out
}
# Convert participant data to a balance result when a figure or table accepts either form.
# Normalise an external-effect result for table and figure output.
external_result <- function(x, study) {
  if (is.data.frame(x) && "SOURCE" %in% names(x)) external_balance(x, study) else x
}

# Put a package note before user-supplied notes.
# Prepend a table note when notes were supplied.
external_notes <- function(notes, text) c(text, notes)

#' Selection of the trial and external-control cohorts
#'
#' Counts the trial records assessed for eligibility, not enrolled, enrolled and in the
#' full analysis set, and the external records in the source period, excluded, eligible and
#' in the full analysis set.
#'
#' @param adsl Participant data, or `NULL` for a shell.
#' @param notes Table notes.
#' @param study A study object returned by [read_study()].
#' @return A flextable.
#' @export
#' @examples
#' study <- read_study(example_study("external_control"))
#' tlf_external_sources(study = study)
tlf_external_sources <- function(adsl = NULL, notes = NULL, study = current_study()) {
  shell <- is.null(adsl)
  columns <- c("Trial", "External")
  row <- function(label, level = 1, trial = "XX", external = "XX") {
    table_rows(label, level, list(Trial = trial, External = external))
  }
  reason_rows <- function(rows, column, column_number) {
    if (shell) return(row("Reason 1", 2, if (column_number == 1) "XX" else "", if (column_number == 2) "XX" else ""))
    values <- as.character(adsl[[column]][rows])
    values[is.na(values) | !nzchar(values)] <- "Not stated"
    counts <- sort(table(values), decreasing = TRUE)
    if (!length(counts)) return(NULL)
    do.call(rbind, lapply(names(counts), function(value) {
      row(value, 2, if (column_number == 1) as.character(counts[[value]]) else "",
          if (column_number == 2) as.character(counts[[value]]) else "")
    }))
  }
  if (shell) {
    x <- rbind(heading_row("Trial cohort", columns), row("Assessed for eligibility"),
               row("Not enrolled, by reason"), row("Enrolled"), row("Full analysis set"),
               heading_row("External control", columns), row("Records in the data source in the period"),
               row("Excluded, by reason"), row("Met the criteria"), row("Full analysis set"))
  } else {
    source <- as.character(adsl$SOURCE)
    trial <- source == "Trial"
    external <- source == "External"
    x <- rbind(heading_row("Trial cohort", columns),
               row("Assessed for eligibility", trial = sum(trial)),
               reason_rows(trial & adsl$ENRLFL != "Y", "SFREAS", 1),
               row("Enrolled", trial = sum(trial & adsl$ENRLFL == "Y")),
               row("Full analysis set", trial = sum(trial & adsl$FASFL == "Y")),
               heading_row("External control", columns),
               row("Records in the data source in the period", external = sum(external)),
               reason_rows(external & !is.na(adsl$EXCLREAS), "EXCLREAS", 2),
               row("Met the criteria", external = sum(external & is.na(adsl$EXCLREAS))),
               row("Full analysis set", external = sum(external & adsl$FASFL == "Y")))
  }
  output_ft(x, notes = external_notes(notes,
    "Counts are participants in each cohort. Reasons are shown under the cohort to which they apply."),
    shell = shell, unit = "N", counts = FALSE)
}

#' Baseline covariate balance
#'
#' Reports means and standard deviations for numeric covariates, percentages for categories,
#' and standardised differences before and after weighting.
#'
#' @param x A balance result, participant data or `NULL` for a shell.
#' @param threshold The prespecified balance threshold.
#' @param notes Table notes.
#' @param study A study object returned by [read_study()].
#' @return A flextable.
#' @export
#' @examples
#' study <- read_study(example_study("external_control"))
#' tlf_external_balance(study = study)
tlf_external_balance <- function(x = NULL, threshold = NULL, notes = NULL, study = current_study()) {
  shell <- is.null(x)
  x <- external_result(x, study)
  threshold <- threshold %||% external_number(study, "balance_threshold", 0.1)
  covariates <- external_covariates(study)
  if (shell) {
    x <- do.call(rbind, lapply(seq_len(nrow(covariates)), function(i) {
      data.frame(covariate = covariates$label[i], level = if (covariates$type[i] == "numeric") "" else "Level 1",
                 trial = NA_real_, external = NA_real_, trial_w = NA_real_, external_w = NA_real_,
                 smd = NA_real_, smd_w = NA_real_, trial_sd = NA_real_, external_sd = NA_real_,
                 trial_w_sd = NA_real_, external_w_sd = NA_real_)
    }))
    attr(x, "n") <- c(Trial = NA, External = NA)
    attr(x, "n_eff") <- c(Trial = NA, External = NA)
  }
  varying <- isTRUE(attr(x, "trial_weights_vary"))
  columns <- c("Trial", "External", "External weighted", if (varying) "Trial weighted",
               "Before weighting", "After weighting")
  value_row <- function(i) {
    numeric_row <- is.finite(suppressWarnings(as.numeric(x$trial_sd[i])))
    if (shell) {
      values <- rep(xx(1), length(columns))
    } else if (numeric_row) {
      value <- function(mean, sd) paste0(fmt_num(mean, 1), " (", fmt_num(sd, 1), ")")
      values <- c(value(x$trial[i], x$trial_sd[i]), value(x$external[i], x$external_sd[i]),
                  value(x$external_w[i], x$external_w_sd[i]))
      if (varying) values <- c(values, value(x$trial_w[i], x$trial_w_sd[i]))
      values <- c(values, fmt_num(abs(x$smd[i]), 2), fmt_num(abs(x$smd_w[i]), 2))
    } else {
      values <- c(fmt_num(100 * x$trial[i], 1), fmt_num(100 * x$external[i], 1),
                  fmt_num(100 * x$external_w[i], 1))
      if (varying) values <- c(values, fmt_num(100 * x$trial_w[i], 1))
      values <- c(values, fmt_num(abs(x$smd[i]), 2), fmt_num(abs(x$smd_w[i]), 2))
    }
    label <- if (x$level[i] == "") "Mean (SD)" else x$level[i]
    table_rows(label, 1, setNames(as.list(values), columns))
  }
  rows <- list()
  for (i in seq_len(nrow(x))) {
    if (i == 1L || x$covariate[i] != x$covariate[i - 1L]) {
      rows[[length(rows) + 1L]] <- heading_row(x$covariate[i], columns)
    }
    rows[[length(rows) + 1L]] <- value_row(i)
  }
  n <- attr(x, "n")
  n_eff <- attr(x, "n_eff")
  header_n <- if (shell) NULL else c(Trial = paste0("N = ", n[1]), External = paste0("N = ", n[2]),
                                     `External weighted` = paste0("N effective = ", fmt_num(n_eff[2], 1)))
  output_ft(do.call(rbind, rows), n = header_n,
            notes = external_notes(notes, paste0("Numeric values are mean (SD); categories are percentages. ",
              "Absolute standardised differences use the pooled unweighted SD. The threshold is ",
              fmt_num(threshold, 2), ".")), shell = shell, counts = FALSE)
}

#' Weighted endpoint comparisons
#'
#' Gives cohort estimates and weighted contrasts for the primary endpoint.
#'
#' @param x A named list of [external_effect()] results, or `NULL` for a shell.
#' @param digits Number of decimal places for estimates.
#' @param notes Table notes.
#' @param study A study object returned by [read_study()].
#' @return A flextable.
#' @export
#' @examples
#' study <- read_study(example_study("external_control"))
#' tlf_external_effect(study = study)
tlf_external_effect <- function(x = NULL, digits = NULL, notes = NULL, study = current_study()) {
  shell <- is.null(x)
  if (shell) x <- setNames(list(NULL), "Primary analysis")
  digits <- digits %||% 1
  rows <- list()
  for (name in names(x)) {
    result <- x[[name]]
    if (is.null(result)) {
      type <- primary_type(study)
      cohorts <- data.frame(cohort = unname(external_labels(study)), n = NA, n_eff = NA,
                            estimate = NA, lower = NA, upper = NA)
      contrast <- data.frame(measure = if (type == "binary") c("Difference (percentage points)", "Ratio") else
                               if (type == "time_to_event") "Hazard ratio" else "Difference",
                             estimate = NA, lower = NA, upper = NA, p = NA)
      result <- list(type = type, cohorts = cohorts, contrast = contrast)
    }
    columns <- c("N", "Effective N", "Estimate", "95% CI", "P")
    rows[[length(rows) + 1L]] <- heading_row(name, columns)
    for (i in seq_len(nrow(result$cohorts))) {
      rows[[length(rows) + 1L]] <- table_rows(result$cohorts$cohort[i], 1,
        list(N = as.character(result$cohorts$n[i]), `Effective N` = fmt_num(result$cohorts$n_eff[i], 1),
             Estimate = fmt_num(result$cohorts$estimate[i], digits),
             `95% CI` = limits_text(result$cohorts$lower[i], result$cohorts$upper[i], digits), P = ""))
    }
    for (i in seq_len(nrow(result$contrast))) {
      ratio <- result$contrast$measure[i] == "Ratio" || result$contrast$measure[i] == "Hazard ratio"
      rows[[length(rows) + 1L]] <- table_rows(result$contrast$measure[i], 1,
        list(N = "", `Effective N` = "", Estimate = fmt_num(result$contrast$estimate[i], if (ratio) 2 else digits),
             `95% CI` = limits_text(result$contrast$lower[i], result$contrast$upper[i], if (ratio) 2 else digits),
             P = fmt_p(result$contrast$p[i])))
    }
  }
  output_ft(do.call(rbind, rows), notes = external_notes(notes,
    "The comparison uses robust HC0 variances and does not include propensity-score estimation uncertainty."),
    shell = shell, counts = FALSE)
}

#' E-values for endpoint comparisons
#'
#' Reports the E-value of each estimate and of the confidence limit nearer the null.
#'
#' @param x A named list of [external_effect()] results, or `NULL` for a shell.
#' @param notes Table notes.
#' @param study A study object returned by [read_study()].
#' @return A flextable.
#' @export
#' @examples
#' study <- read_study(example_study("external_control"))
#' tlf_external_evalue(study = study)
tlf_external_evalue <- function(x = NULL, notes = NULL, study = current_study()) {
  shell <- is.null(x)
  if (shell) x <- setNames(list(NULL), "Primary analysis")
  rows <- lapply(names(x), function(name) {
    result <- x[[name]]
    if (is.null(result)) {
      return(table_rows(name, 0, list(`Estimate (95% CI)` = "XX.X (XX.X to XX.X)",
                                      `E-value` = "XX.X", `E-value of limit` = "XX.X")))
    }
    type <- if (result$type == "binary") "rr" else if (result$type == "time_to_event") "hr" else "smd"
    i <- if (result$type == "binary") which(result$contrast$measure == "Ratio")[1] else 1
    contrast <- result$contrast[i, ]
    rare <- result$type == "time_to_event" && all(result$cohorts$events / result$cohorts$n < 0.15)
    values <- if (result$type == "continuous") as.numeric(contrast[c("estimate", "lower", "upper")]) / result$sd else
      as.numeric(contrast[c("estimate", "lower", "upper")])
    ev <- external_evalue(values[1], values[2], values[3], type, rare)
    table_rows(name, 0, list(`Estimate (95% CI)` = limits_text(contrast$estimate, contrast$lower,
                                                               contrast$upper, 2),
                             `E-value` = fmt_num(ev[1], 2), `E-value of limit` = fmt_num(ev[2], 2)))
  })
  output_ft(do.call(rbind, rows), notes = external_notes(notes,
    "The E-value is 1 when the confidence interval includes the null."), shell = shell, counts = FALSE)
}

#' Love plot of baseline balance
#'
#' Plots absolute standardised differences before and after weighting.
#'
#' @param x A balance result, participant data or `NULL` for a shell.
#' @param threshold The prespecified balance threshold.
#' @param study A study object returned by [read_study()].
#' @return A ggplot.
#' @export
#' @examples
#' study <- read_study(example_study("external_control"))
#' fig_external_balance(study = study)
fig_external_balance <- function(x = NULL, threshold = NULL, study = current_study()) {
  shell <- is.null(x)
  x <- external_result(x, study)
  threshold <- threshold %||% external_number(study, "balance_threshold", 0.1)
  if (shell) {
    covariates <- external_covariates(study)
    x <- do.call(rbind, lapply(seq_len(nrow(covariates)), function(i) {
      data.frame(covariate = covariates$label[i], level = "", smd = 0.2, smd_w = 0.05)
    }))
  }
  x$label <- ifelse(x$level == "", x$covariate, paste0(x$covariate, ": ", x$level))
  x$row <- factor(x$label, rev(x$label))
  p <- ggplot2::ggplot(x, ggplot2::aes(y = .data$row)) +
    ggplot2::geom_vline(xintercept = threshold, linetype = "42", colour = look$rule) +
    ggplot2::geom_point(ggplot2::aes(x = abs(.data$smd), shape = "Before weighting"),
                        colour = "#777777", size = 2.5, fill = "white") +
    ggplot2::geom_point(ggplot2::aes(x = abs(.data$smd_w), shape = "After weighting"),
                        colour = arm_hues[1], size = 2.5) +
    ggplot2::scale_shape_manual(values = c("Before weighting" = 1, "After weighting" = 16),
                                breaks = c("Before weighting", "After weighting")) +
    ggplot2::scale_x_continuous(labels = axis_numbers(shell), limits = c(0, NA),
                                expand = ggplot2::expansion(mult = c(0, 0.05))) +
    ggplot2::labs(x = "Absolute standardised difference", y = NULL, shape = NULL) +
    theme_trial() + ggplot2::theme(legend.position = "top")
  finish(p, paste0("Open circles show balance before weighting; filled circles show balance after weighting. ",
                   "The dashed line is the threshold of ", fmt_num(threshold, 2), "."), shell,
         1.8 + 0.25 * nrow(x), legend = 1, labels = 0, xlab = 1)
}

#' Mirrored propensity-score overlap plot
#'
#' Plots the propensity-score distributions of the trial and external cohorts.
#'
#' @param x An [external_weights()] result, participant data or `NULL` for a shell.
#' @param study A study object returned by [read_study()].
#' @return A ggplot.
#' @export
#' @examples
#' study <- read_study(example_study("external_control"))
#' fig_external_overlap(study = study)
fig_external_overlap <- function(x = NULL, study = current_study()) {
  shell <- is.null(x)
  if (shell) {
    data <- data.frame(PS = rep(seq(0.025, 0.975, length.out = 40), 2),
                       SOURCE = rep(c("Trial", "External"), each = 40))
  } else {
    if (is.data.frame(x) && "SOURCE" %in% names(x) && !"PS" %in% names(x)) {
      x <- external_weights(x, study)
    }
    data <- data.frame(PS = x$PS, SOURCE = x$SOURCE)
  }
  data <- data[is.finite(data$PS), , drop = FALSE]
  breaks <- seq(0, 1, length.out = 17)
  data$bin <- cut(data$PS, breaks, include.lowest = TRUE, labels = FALSE)
  counts <- aggregate(PS ~ SOURCE + bin, data, length)
  counts$x <- (breaks[counts$bin] + breaks[counts$bin + 1]) / 2
  counts$height <- ifelse(counts$SOURCE == "Trial", counts$PS, -counts$PS)
  outside <- sum(data$PS < 0.05 | data$PS > 0.95)
  labels <- external_labels(study)
  p <- ggplot2::ggplot(counts, ggplot2::aes(x = .data$x, y = .data$height, fill = .data$SOURCE)) +
    ggplot2::geom_col(width = 1 / 16, alpha = 0.85) +
    ggplot2::geom_hline(yintercept = 0, colour = look$rule) +
    ggplot2::scale_fill_manual(values = c(Trial = arm_hues[1], External = arm_hues[2]),
                               breaks = c("Trial", "External"), labels = unname(labels[c("Trial", "External")])) +
    ggplot2::scale_x_continuous(limits = c(0, 1), labels = axis_numbers(shell)) +
    ggplot2::scale_y_continuous(labels = abs) +
    ggplot2::labs(x = "Propensity score", y = "Participants", fill = NULL) +
    theme_trial() + ggplot2::theme(legend.position = "top")
  finish(p, paste0(outside, " participants have scores outside 0.05 to 0.95."), shell, 2.4,
         legend = 1, xlab = 1)
}

#' Forest plot of endpoint contrasts
#'
#' Plots the contrast from each external-control analysis.
#'
#' @param x A named list of [external_effect()] results, or `NULL` for a shell.
#' @param study A study object returned by [read_study()].
#' @return A ggplot.
#' @export
#' @examples
#' study <- read_study(example_study("external_control"))
#' fig_external_effect(study = study)
fig_external_effect <- function(x = NULL, study = current_study()) {
  type <- primary_type(study)
  ratio <- type == "time_to_event"
  xlab <- if (type == "binary") "Difference in percentage points (95% CI)" else
    if (ratio) "Ratio (95% CI)" else "Difference (95% CI)"
  if (is.null(x)) {
    return(fig_forest(ratio = ratio, digits = if (type == "binary") 1 else 2,
                      shell_labels = "Primary analysis", study = study, xlab = xlab))
  }
  values <- lapply(names(x), function(name) {
    result <- x[[name]]
    i <- if (result$type == "binary") which(result$contrast$measure == "Difference (percentage points)")[1] else 1
    data.frame(label = name, estimate = result$contrast$estimate[i], lower = result$contrast$lower[i],
               upper = result$contrast$upper[i])
  })
  digits <- if (type == "binary") 1 else 2
  p <- fig_forest(do.call(rbind, values), ratio = ratio, digits = digits, study = study, xlab = xlab)
  shell <- fig_forest(ratio = ratio, digits = digits, shell_labels = names(x), study = study, xlab = xlab)
  attr(p, "fig_height") <- max(fig_height(p), fig_height(shell))
  p
}
