# Statistical functions for the report of DEMO-06: base R and the package nlme.
# The report calls them, and simulate-data.R the functions of the stages at the end.

# Multiple imputation of all visits together, under missing at random.
# The values of a participant are normal, with a covariance matrix without a
# pattern, and the mean of each visit depends on the columns of x (treatment,
# centre, baseline). Missing values and parameters are drawn in turn (data
# augmentation, Schafer 1997). Returns an array participant x visit x imputation.
#   y      changes from baseline: one row per participant, one column per visit
#   x      model matrix with one row per participant
#   x_as   the model matrix that the imputed values follow. Copy reference: the
#          rows of the participants concerned have the control as treatment
impute_visits <- function(y, x, x_as = x, imputations = 100, burnin = 200, thin = 10, seed = 1) {
  set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  n <- nrow(y)
  k <- ncol(y)
  XtX <- chol2inv(chol(crossprod(x)))
  half <- t(chol(XtX))
  # Participants with the same visits missing are drawn together
  gaps <- split(seq_len(n), apply(is.na(y), 1, function(v) paste(which(v), collapse = " ")))
  gaps <- gaps[names(gaps) != ""]
  draw <- function(z, mu, sigma) {
    for (g in names(gaps)) {
      i <- gaps[[g]]
      m <- as.integer(strsplit(g, " ")[[1]])
      o <- setdiff(seq_len(k), m)
      slope <- if (length(o)) solve(sigma[o, o], sigma[o, m, drop = FALSE]) else matrix(0, 0, length(m))
      rest <- sigma[m, m] - crossprod(sigma[o, m, drop = FALSE], slope)
      z[i, m] <- mu[i, m] + (y[i, o, drop = FALSE] - mu[i, o, drop = FALSE]) %*% slope +
        matrix(rnorm(length(i) * length(m)), length(i)) %*% chol(rest)
    }
    z
  }
  z <- apply(y, 2, function(v) replace(v, is.na(v), mean(v, na.rm = TRUE)))
  out <- array(NA_real_, c(n, k, imputations), list(rownames(y), colnames(y), NULL))
  for (step in seq_len(burnin + imputations * thin)) {
    b <- XtX %*% crossprod(x, z)
    sigma <- solve(rWishart(1, n - ncol(x), solve(crossprod(z - x %*% b)))[, , 1])
    b <- b + half %*% matrix(rnorm(length(b)), nrow(b)) %*% chol(sigma)
    z <- draw(z, x %*% b, sigma)
    save <- (step - burnin) / thin
    if (save >= 1 && save == round(save)) out[, , save] <- draw(z, x_as %*% b, sigma)
  }
  out
}

# Rubin's rules with the degrees of freedom of Barnard and Rubin (1999).
# est, se: one value per imputation; df: degrees of freedom without missing values
pool_rubin <- function(est, se, df = Inf, level = 0.95) {
  m <- length(est)
  between <- (1 + 1 / m) * var(est)
  total <- mean(se^2) + between
  lambda <- between / total
  seen <- if (is.finite(df)) (df + 1) / (df + 3) * df * (1 - lambda) else Inf
  nu <- 1 / (lambda^2 / (m - 1) + 1 / seen)
  half <- qt(1 - (1 - level) / 2, nu) * sqrt(total)
  data.frame(estimate = mean(est), se = sqrt(total), df = nu, lower = mean(est) - half, upper = mean(est) + half,
             p = 2 * pt(-abs(mean(est)) / sqrt(total), nu))
}

# Analysis of covariance of each imputed data set, combined by Rubin's rules.
#   values   matrix participant x imputation of the change at the primary visit
#   data     one row per participant, in the order of values
#   shift    added to the imputed values of the test product (tipping point)
#   rows     participants of the analysis (a subgroup or the per-protocol set)
mi_ancova <- function(values, data, formula, shift = 0, rows = rep(TRUE, nrow(data)), arm = "TRTP") {
  worse <- shift * (data$IMPUTED & data[[arm]] != control_arm())
  fits <- lapply(seq_len(ncol(values)), function(i) {
    data$CHG <- values[, i] + worse
    arm_means(lm(formula, data = data[rows, ]), arm)
  })
  combine <- function(what, est) {
    parts <- lapply(fits, `[[`, what)
    do.call(rbind, lapply(seq_along(parts[[1]]$arm), function(a) {
      get <- function(col) vapply(parts, function(p) p[[col]][a], 0)
      data.frame(arm = parts[[1]]$arm[a], pool_rubin(get(est), get("se"), get("df")[1]))
    }))
  }
  means <- combine("means", "mean")
  names(means)[names(means) == "estimate"] <- "mean"
  means$n <- fits[[1]]$means$n
  list(means = means, contrasts = combine("contrasts", "estimate"))
}

# Mixed model for repeated measures: difference from the control at one visit.
# The covariance matrix has no pattern; if the model does not converge, the
# correlation is autoregressive. nlme has no Kenward-Roger method. With complete
# data its degrees of freedom are those of the analysis of covariance at that visit;
# the function takes these, counted from the participants with a value at the visit.
mmrm_difference <- function(data, at, level = 0.95) {
  data$TRTP <- relevel(factor(data$TRTP), control_arm())
  data$VISIT <- relevel(factor(data$AVISIT), at)        # the coefficient of treatment is the difference at this visit
  data$TIME <- as.integer(factor(data$AVISITN))
  model <- function(correlation) {
    nlme::gls(CHG ~ TRTP * VISIT + SITEID + BASE * VISIT, data = data, na.action = na.omit, method = "REML",
              correlation = correlation, weights = nlme::varIdent(form = ~ 1 | VISIT))
  }
  fit <- tryCatch(model(nlme::corSymm(form = ~ TIME | USUBJID)),
                  error = function(e) model(nlme::corAR1(form = ~ TIME | USUBJID)))
  i <- grep("^TRTP[^:]*$", names(coef(fit)))
  est <- coef(fit)[i]
  se <- sqrt(diag(vcov(fit))[i])
  seen <- data[data$AVISIT == at & !is.na(data$CHG), ]
  df <- lm(CHG ~ TRTP + SITEID + BASE, data = seen)$df.residual
  half <- qt(1 - (1 - level) / 2, df) * se
  list(fit = fit, contrasts = data.frame(arm = sub("^TRTP", "", names(est)), estimate = est, se = se, df = df,
                                         lower = est - half, upper = est + half, p = 2 * pt(-abs(est / se), df),
                                         row.names = NULL))
}

# Difference between two proportions, standardised to all participants (FDA 2023).
# Logistic regression, then the mean predicted probability of all participants
# under each treatment. The variance is that of the influence values: it holds
# also if the model does not fit exactly, and it counts the covariates as sampled.
risk_difference <- function(formula, data, arm = "TRTP", control = control_arm(), level = 0.95) {
  data[[arm]] <- relevel(factor(data[[arm]]), control)
  test <- setdiff(levels(data[[arm]]), control)
  fit <- glm(formula, family = binomial, data = data)
  x1 <- x0 <- model.matrix(fit)
  x1[, paste0(arm, test)] <- 1                         # everybody on the test product
  x0[, paste0(arm, test)] <- 0                         # everybody on the control
  p1 <- plogis(drop(x1 %*% coef(fit)))
  p0 <- plogis(drop(x0 %*% coef(fit)))
  est <- mean(p1) - mean(p0)
  slope <- colMeans(p1 * (1 - p1) * x1) - colMeans(p0 * (1 - p0) * x0)
  n <- nrow(x1)
  influence <- p1 - p0 - est + n * drop(model.matrix(fit) %*% vcov(fit) %*% slope) * (fit$y - fitted(fit))
  se <- sqrt(sum(influence^2)) / n
  z <- qnorm(1 - (1 - level) / 2)
  odds <- summary(fit)$coefficients[paste0(arm, test), 1:2]
  list(proportions = setNames(c(mean(p1), mean(p0)), c(test, control)),
       difference = data.frame(arm = test, estimate = est, se = se, lower = est - z * se, upper = est + z * se,
                               p = 2 * pnorm(-abs(est / se))),
       odds_ratio = exp(odds[[1]] + c(estimate = 0, lower = -z, upper = z) * odds[[2]]))
}

# ---- The two stages of the trial ----

# One row per participant of the full analysis set, with arm, centre, baseline EASI and
# stage, and the changes from baseline with one column per visit. In `changes` the values
# after rescue medication are missing (hypothetical strategy of the primary estimand);
# `recorded` keeps them. `by_visit()` puts another parameter into the same shape.
primary_data <- function(adeff, adsl, arms, visits = c("Week 4", "Week 8", "Week 12")) {
  people <- subset(adeff, AVISIT == "Baseline", c(USUBJID, TRTP, SITEID, BASE))
  people$TRTP <- factor(people$TRTP, arms)
  people$STAGE <- adsl$STAGE[match(people$USUBJID, adsl$USUBJID)]
  by_visit <- function(data, value = "CHG") {
    sapply(visits, function(v) {
      at <- data[data$AVISIT == v, ]
      at[[value]][match(people$USUBJID, at$USUBJID)]
    })
  }
  eff <- adeff
  after <- eff$RESCFL %in% "Y"
  eff[after, c("AVAL", "CHG")] <- NA
  changes <- by_visit(eff)
  people$RESCUED <- people$USUBJID %in% eff$USUBJID[after]
  people$IMPUTED <- is.na(changes[, "Week 12"])
  list(people = people, changes = changes, recorded = by_visit(adeff), eff = eff, by_visit = by_visit)
}

# The primary analysis in the participants of one stage alone: imputation within the stage,
# analysis of covariance of each imputed data set, Rubin's rules. Returns the difference
# test product minus control with its standard error, and the number of participants.
#   rows   participants of the stage, in the order of people
stage_ancova <- function(changes, people, rows, imputations, seed, formula = CHG ~ TRTP + SITEID + BASE) {
  part <- droplevels(people[rows, ])
  x <- model.matrix(reformulate(attr(terms(formula), "term.labels")), part)
  imputed <- impute_visits(changes[rows, , drop = FALSE], x, imputations = imputations, seed = seed)
  cbind(mi_ancova(imputed[, "Week 12", ], part, formula)$contrasts, n = nrow(part))
}

# The rule of the interim analysis in the plan. Stop for efficacy if z is at or above the
# efficacy bound, and for futility if it is below the futility bound; otherwise go on with
# the second stage. If the conditional power at the observed effect is at least `promising`
# and below `conditional_power`, the second stage grows until it reaches `conditional_power`,
# up to `max_increase` times its planned size. The information of the second stage is taken
# to grow with its number of participants. `randomised` is the number of participants to be
# randomised in both stages: the planned number, or more if the second stage grows.
#   design    interim_design(); first   stage_ancova() of stage 1
#   size      sample_size(); dropout   share of participants without a value at week 12
interim_decision <- function(design, first, size, dropout) {
  z <- (if (isFALSE(design$high_is_good)) -1 else 1) * first$estimate / first$se   # positive: Product X better
  n1 <- size$looks_per_arm[1]
  planned <- size$per_arm - n1                         # evaluable participants per arm of stage 2
  info1 <- 1 / first$se^2
  info2 <- info1 * planned / n1
  action <- if (z >= design$upper[1]) "stop for efficacy" else if (!is.na(design$lower[1]) && z < design$lower[1]) {
    "stop for futility"
  } else "continue"
  per_arm <- if (action == "continue") ceiling(planned * interim_size(design, z, info1, info2) / info2 - 1e-9) else 0
  list(z = z, conditional_power = conditional_power(design, z, z / sqrt(info1), info2), action = action,
       planned = planned, per_arm = per_arm,
       randomised = max(size$planned, size$arms * ceiling((n1 + per_arm) / (1 - dropout) - 1e-9)))
}
