#' Model means and comparisons with the control
#'
#' Least-squares means of the arms and their differences from the control, from a
#' linear model ([stats::lm()], for example an analysis of covariance) or a
#' linear mixed model fitted with [nlme::lme()] (for example for a cross-over
#' trial). Covariates are set to their mean and factors get equal weight, as in
#' the package emmeans; the tests of this package compare the results with it.
#' Confidence intervals and p-values are not adjusted for the number of
#' comparisons.
#'
#' For a mixed model the degrees of freedom are the smallest of those that
#' [nlme::lme()] assigns to the coefficients involved.
#'
#' Compute transformed covariates as columns of the data before the model is
#' fitted; terms such as `log(BASE)` in the formula are not supported.
#'
#' @param fit A fitted model of class `lm` or `lme`.
#' @param arm Name of the treatment factor in the model.
#' @param control Label of the control arm.
#' @param level Confidence level.
#' @return A list with the data frames `means` (`arm`, `n`, `mean`, `se`, `df`,
#'   `lower`, `upper`) and `contrasts` (`arm`, `estimate`, `se`, `df`, `lower`,
#'   `upper`, `p`); `n` counts the values used. [tlf_effect()] prints them.
#' @export
#' @examples
#' study <- read_study(example_study())
#' d <- example_trial_data(study)$adeff
#' d <- d[d$AVISIT == "Week 12", ]
#' d$TRTP <- factor(d$TRTP, c("Vehicle", "Product X"))
#' fit <- lm(CHG ~ TRTP + BASE, data = d)
#' est <- arm_means(fit, "TRTP", control = "Vehicle")
#' tlf_effect(est$means, est$contrasts)
arm_means <- function(fit, arm = "TRTP", control = control_arm(), level = 0.95) {
  if (inherits(fit, "glm") || !inherits(fit, c("lm", "lme"))) {
    stop2("arm_means() handles models from lm() and nlme::lme().")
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
    V <- stats::vcov(fit)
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

  df_of <- function(l) {
    if (!mixed) return(fit$df.residual)
    min(fit$fixDF$X[abs(l) > 1e-8])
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
  list(means = means, contrasts = data.frame(arm = others, estimate(D), row.names = NULL))
}
