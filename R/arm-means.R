#' Model means and comparisons with the control
#'
#' What the primary analysis of a trial reports, from the fitted model: a value for each
#' arm, and the comparison of each arm with the control. Confidence intervals and
#' p-values are not adjusted for the number of comparisons.
#'
#' @section Means:
#' For a linear model ([stats::lm()], for example an analysis of covariance) or a
#' linear mixed model fitted with [nlme::lme()] (for example for a cross-over
#' trial or a trial with randomised clusters) the results are least-squares means and
#' their differences. Covariates are set to their mean and factors get equal weight, as in
#' the package emmeans; the tests of this package compare the results with it. For a mixed
#' model the degrees of freedom are the smallest of those that [nlme::lme()] assigns to the
#' coefficients involved.
#'
#' Compute transformed covariates as columns of the data before the model is
#' fitted; terms such as `log(BASE)` in the formula are not supported.
#'
#' @section Proportions:
#' For a logistic regression (`glm(..., family = binomial)` with an outcome of 0 and 1)
#' the results are the proportions that the model predicts if all participants were in
#' one arm, and the differences between these proportions (standardisation, also called
#' g-computation). The standard errors come from the influence values of the
#' participants: they do not need the logistic model to be right, and they count the
#' covariates as sampled (Ye and others 2023). The intervals use the normal distribution;
#' those of single arms are calculated on the logit scale. CONSORT 2025 (item 26) asks for
#' the absolute and the relative effect of a binary endpoint; `ratio = TRUE` gives the
#' ratios of the proportions.
#'
#' @section Hazard ratios:
#' For a Cox model ([survival::coxph()]) there are no means. The contrasts are hazard
#' ratios to the control with the interval and the p-value of Wald.
#'
#' @section Mean time without an event:
#' For Kaplan-Meier curves of the arms (`survfit(Surv(time, event) ~ TRTP)`, see
#' [survival::survfit()]) the results are the restricted mean survival times up to `tau`,
#' which are the areas under the curves, and their differences. They need no assumption on
#' the hazards.
#'
#' @param fit A fitted model of class `lm`, `lme`, `glm` or `coxph`, or curves of class
#'   `survfit`.
#' @param arm Name of the treatment factor in the model.
#' @param control Label of the control arm.
#' @param level Confidence level.
#' @param robust For a model from [stats::lm()]: standard errors that allow for unequal
#'   variances (sandwich estimator with the factor n / (n - p), also known as HC1)? For
#'   example for the means of clusters with weights in proportion to their size, whose
#'   variances do not fall in proportion to it.
#' @param tau For Kaplan-Meier curves: the end of the time in which the mean is calculated.
#' @param ratio Compare by ratios to the control instead of differences, for example of
#'   proportions? The intervals are calculated on the logarithmic scale. Not needed for a
#'   Cox model, whose contrasts are ratios anyway.
#' @return A list with the data frames `means` (`arm`, `n`, `mean`, `se`, `df`,
#'   `lower`, `upper`; `NULL` for a Cox model) and `contrasts` (`arm`, `estimate`, `se`,
#'   `df`, `lower`, `upper`, `p`); `n` counts the values used. The standard error of a
#'   ratio is that of its logarithm. [tlf_effect()] prints them.
#' @references
#' Ye T, Bannick M, Yi Y, Shao J (2023). Robust variance estimation for covariate-adjusted
#' unconditional treatment effect in randomized clinical trials with binary outcomes.
#' *Statistical Theory and Related Fields* 7, 159-163. \doi{10.1080/24754269.2023.2205802}
#' @export
#' @examples
#' study <- read_study(example_study())
#' d <- example_trial_data(study)$adeff
#' d <- d[d$AVISIT == "Week 12", ]
#' d$TRTP <- factor(d$TRTP, c("Vehicle", "Product X"))
#' fit <- lm(CHG ~ TRTP + BASE, data = d)
#' est <- arm_means(fit, "TRTP", control = "Vehicle")
#' tlf_effect(est$means, est$contrasts)
#'
#' # Proportions of participants who improved by at least half
#' d$HALF <- as.numeric(d$AVAL <= d$BASE / 2)
#' fit <- glm(HALF ~ TRTP + BASE, family = binomial, data = d)
#' arm_means(fit, control = "Vehicle")$contrasts
#' arm_means(fit, control = "Vehicle", ratio = TRUE)$contrasts
arm_means <- function(fit, arm = "TRTP", control = control_arm(), level = 0.95, robust = FALSE, tau = NULL, ratio = FALSE) {
  if (robust && !identical(class(fit), "lm")) stop2("robust = TRUE is for models from lm().")
  if (inherits(fit, "survfit")) return(arm_areas(fit, arm, control, level, tau, ratio))
  if (inherits(fit, "coxph")) return(arm_hazards(fit, arm, control, level))
  if (inherits(fit, "glm")) return(arm_proportions(fit, arm, control, level, ratio))
  if (!inherits(fit, c("lm", "lme"))) {
    stop2("arm_means() handles models from lm(), nlme::lme(), glm() with family = binomial, and survival::coxph(), ",
          "and curves from survival::survfit().")
  }
  mixed <- inherits(fit, "lme")
  tt <- stats::delete.response(stats::terms(fit))
  vars <- all.vars(tt)
  if (mixed) {
    used <- rownames(fit$fitted)
    data <- as.data.frame(fit$data)[used, , drop = FALSE]
    beta <- fit$coefficients$fixed
    V <- fit$varFix
    contrasts <- fit$contrasts
  } else {
    data <- stats::model.frame(fit)
    beta <- stats::coef(fit)
    V <- if (robust) sandwich_vcov(fit) else stats::vcov(fit)
    contrasts <- fit$contrasts
  }
  if (!all(vars %in% names(data))) {
    stop2("The model holds a transformed covariate; compute it as a column of the data first.")
  }
  if (!arm %in% vars) stop2("'", arm, "' is not in the model.")
  if (anyNA(beta)) stop2("The model has coefficients that cannot be estimated: ",
                         paste(names(beta)[is.na(beta)], collapse = ", "))

  levels_of <- function(v) {
    x <- data[[v]]
    if (is.numeric(x)) mean(x) else if (is.factor(x)) levels(droplevels(x)) else sort(unique(as.character(x)))
  }
  xlev <- Filter(is.character, setNames(lapply(vars, levels_of), vars))
  arms <- xlev[[arm]]
  if (is.null(arms)) stop2("'", arm, "' is numeric; make it a factor before fitting the model.")
  if (!control %in% arms) stop2("Control '", control, "' is not an arm of the model: ", paste(arms, collapse = ", "))
  grid <- expand.grid(setNames(lapply(vars, levels_of), vars), stringsAsFactors = FALSE)
  for (v in names(xlev)) grid[[v]] <- factor(grid[[v]], xlev[[v]])
  X <- model.matrix(tt, grid, contrasts.arg = if (length(contrasts)) contrasts)
  L <- t(vapply(arms, function(a) colMeans(X[grid[[arm]] == a, , drop = FALSE]), numeric(ncol(X))))
  if (!identical(colnames(L), names(beta))) stop2("The model matrix could not be rebuilt from the model.")

  # If clusters were randomised, the mean of the first level involves no coefficient of
  # the treatment, but it is no better known than the others
  of_arm <- colSums(abs(L - rep(L[1, ], each = nrow(L)))) > 1e-8
  df_of <- function(l) {
    if (!mixed) return(fit$df.residual)
    min(fit$fixDF$X[abs(l) > 1e-8 | of_arm])
  }
  estimate <- function(L) {
    est <- drop(L %*% beta)
    se <- sqrt(rowSums((L %*% V) * L))
    df <- apply(L, 1, df_of)
    half <- qt(1 - (1 - level) / 2, df) * se
    data.frame(estimate = est, se = se, df = df, lower = est - half, upper = est + half,
               p = 2 * stats::pt(-abs(est / se), df))
  }
  m <- estimate(L)
  n <- table(factor(as.character(data[[arm]]), arms))
  means <- data.frame(arm = arms, n = as.integer(n), mean = m$estimate, m[c("se", "df", "lower", "upper")],
                      row.names = NULL)
  others <- setdiff(arms, control)
  D <- L[others, , drop = FALSE] - L[rep(control, length(others)), , drop = FALSE]
  x <- estimate(D)
  if (ratio) x <- ratios(m$estimate, L %*% V %*% t(L), match(others, arms), match(control, arms), x$df, level)
  list(means = means, contrasts = data.frame(arm = others, x, row.names = NULL))
}

# Ratios of means to that of the control (number k), from the means and their covariance
# matrix, with intervals on the logarithmic scale
ratios <- function(m, V, others, k, df, level) {
  if (any(m <= 0)) stop2("ratio = TRUE needs means above 0 in all arms.")
  est <- m[others] / m[k]
  se <- sqrt(diag(V)[others] / m[others]^2 + V[k, k] / m[k]^2 - 2 * V[others, k] / (m[others] * m[k]))
  half <- qt(1 - (1 - level) / 2, df) * se
  data.frame(estimate = est, se = se, df = df, lower = est * exp(-half), upper = est * exp(half),
             p = 2 * stats::pt(-abs(log(est)) / se, df))
}

# Variance of the coefficients without the assumption of equal variances
sandwich_vcov <- function(fit) {
  X <- stats::model.matrix(fit)
  w <- stats::weights(fit) %||% rep(1, nrow(X))
  bread <- solve(crossprod(X * sqrt(w)))
  score <- X * w * as.numeric(fit$residuals)
  nrow(X) / fit$df.residual * bread %*% crossprod(score) %*% bread
}

# Areas under the Kaplan-Meier curves up to tau
arm_areas <- function(fit, arm, control, level, tau, ratio = FALSE) {
  if (is.null(tau)) stop2("Give tau, the end of the time in which the mean is calculated, for example tau = 12.")
  prefix <- paste0(arm, "=")
  curves <- names(fit$strata)
  if (is.null(curves) || !all(startsWith(curves, prefix)) || any(grepl(", [^,=]+=", curves))) {
    stop2("The curves have to be those of the arms: survfit(Surv(time, event) ~ ", arm, ").")
  }
  arms <- trimws(substring(curves, nchar(prefix) + 1))
  if (!control %in% arms) stop2("Control '", control, "' is not an arm of the curves: ", paste(arms, collapse = ", "))
  # A curve that ends above 0 before tau says nothing about the time after its end
  row <- rep(seq_along(arms), fit$strata)
  open <- vapply(seq_along(arms), function(j) max(fit$time[row == j]) < tau && min(fit$surv[row == j]) > 0, NA)
  if (any(open)) stop2("The follow-up ends before tau = ", tau, " in ", paste(arms[open], collapse = ", "), ". Choose a smaller tau.")
  x <- summary(fit, rmean = tau)$table
  area <- unname(x[, grep("rmean", colnames(x), fixed = TRUE), drop = FALSE])
  z <- stats::qnorm(1 - (1 - level) / 2)
  means <- data.frame(arm = arms, n = as.integer(x[, "records"]), mean = area[, 1], se = area[, 2], df = Inf,
                      lower = area[, 1] - z * area[, 2], upper = area[, 1] + z * area[, 2], row.names = NULL)
  k <- match(control, arms)
  others <- setdiff(seq_along(arms), k)
  if (ratio) {
    x <- ratios(means$mean, diag(means$se^2), others, k, Inf, level)
    return(list(means = means, contrasts = data.frame(arm = arms[others], x)))
  }
  est <- means$mean[others] - means$mean[k]
  se <- sqrt(means$se[others]^2 + means$se[k]^2)
  list(means = means, contrasts = data.frame(arm = arms[others], estimate = est, se = se, df = Inf, lower = est - z * se,
                                             upper = est + z * se, p = 2 * stats::pnorm(-abs(est / se))))
}

# Proportions standardised to all participants, from a logistic regression
arm_proportions <- function(fit, arm, control, level, ratio = FALSE) {
  if (fit$family$family != "binomial" || fit$family$link != "logit") {
    stop2("Of the models from glm(), arm_means() handles logistic regression: family = binomial.")
  }
  y <- fit$y
  if (!all(y %in% 0:1) || any(fit$prior.weights != 1)) {
    stop2("The logistic regression needs one row per participant with an outcome of 0 or 1.")
  }
  beta <- stats::coef(fit)
  if (anyNA(beta)) stop2("The model has coefficients that cannot be estimated: ", paste(names(beta)[is.na(beta)], collapse = ", "))
  frame <- stats::model.frame(fit)
  arms <- arms_in(frame, arm, control, fit$xlevels)
  tt <- stats::delete.response(stats::terms(fit))
  n <- length(y)
  X <- stats::model.matrix(fit)
  at <- lapply(arms, function(a) {
    z <- frame
    z[[arm]] <- factor(rep(a, n), fit$xlevels[[arm]])
    stats::model.matrix(tt, z, contrasts.arg = fit$contrasts, xlev = fit$xlevels)
  })
  P <- vapply(at, function(x) stats::plogis(drop(x %*% beta)), numeric(n))
  prop <- colMeans(P)
  slope <- vapply(seq_along(arms), function(j) colMeans(P[, j] * (1 - P[, j]) * at[[j]]), numeric(length(beta)))
  influence <- sweep(P, 2, prop) + n * (X * (y - stats::fitted(fit))) %*% stats::vcov(fit) %*% matrix(slope, ncol = length(arms))
  V <- crossprod(influence) / n^2
  z <- stats::qnorm(1 - (1 - level) / 2)
  se <- sqrt(diag(V))
  wide <- z * se / (prop * (1 - prop))
  used <- table(factor(as.character(frame[[arm]]), arms))
  means <- data.frame(arm = arms, n = as.integer(used), mean = prop, se = se, df = Inf,
                      lower = stats::plogis(stats::qlogis(prop) - wide), upper = stats::plogis(stats::qlogis(prop) + wide))
  k <- match(control, arms)
  others <- setdiff(seq_along(arms), k)
  if (ratio) return(list(means = means, contrasts = data.frame(arm = arms[others], ratios(prop, V, others, k, Inf, level))))
  est <- prop[others] - prop[k]
  se <- sqrt(diag(V)[others] + V[k, k] - 2 * V[others, k])
  list(means = means, contrasts = data.frame(arm = arms[others], estimate = est, se = se, df = Inf, lower = est - z * se,
                                             upper = est + z * se, p = 2 * stats::pnorm(-abs(est / se))))
}

# Hazard ratios to the control from a Cox model
arm_hazards <- function(fit, arm, control, level) {
  if (any(grepl(paste0("(^|:)", arm, "(:|$)"), grep(":", attr(stats::terms(fit), "term.labels"), value = TRUE)))) {
    stop2("The model holds an interaction with the treatment, so there is no single hazard ratio.")
  }
  arms <- arms_in(NULL, arm, control, fit$xlevels)
  beta <- stats::coef(fit)
  # The first level has no coefficient
  place <- match(paste0(arm, arms), names(beta))
  if (sum(is.na(place)) != 1 || anyNA(beta[place[!is.na(place)]])) stop2("The model has no coefficient for each arm.")
  L <- matrix(0, length(arms), length(beta))
  L[cbind(which(!is.na(place)), place[!is.na(place)])] <- 1
  k <- match(control, arms)
  others <- setdiff(seq_along(arms), k)
  D <- L[others, , drop = FALSE] - L[rep(k, length(others)), , drop = FALSE]
  est <- drop(D %*% beta)
  se <- sqrt(rowSums((D %*% stats::vcov(fit)) * D))
  z <- stats::qnorm(1 - (1 - level) / 2)
  list(means = NULL, contrasts = data.frame(arm = arms[others], estimate = exp(est), se = se, df = Inf, lower = exp(est - z * se),
                                            upper = exp(est + z * se), p = 2 * stats::pnorm(-abs(est / se))))
}

arms_in <- function(frame, arm, control, xlevels) {
  arms <- xlevels[[arm]]
  if (is.null(arms)) stop2("'", arm, "' is not a factor of the model.")
  if (!is.null(frame)) arms <- arms[arms %in% as.character(frame[[arm]])]
  if (!control %in% arms) stop2("Control '", control, "' is not an arm of the model: ", paste(arms, collapse = ", "))
  arms
}
