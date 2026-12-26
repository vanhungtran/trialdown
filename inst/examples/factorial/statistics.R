# Statistical functions for the report of DEMO-08: base R and the package nlme.
# The report calls them; the models themselves stand in report.Rmd.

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

# Analysis of covariance of each imputed data set at the margins of the 2 x 2 table, with
# factorial_effects(), combined by Rubin's rules. The result has the parts of that of
# factorial_effects(): the margins, the interaction, the comparisons inside the table and
# the means of the arms, so that tlf_factorial(), tlf_cells() and fig_factorial() show it.
#   values   matrix participant x imputation of the change at the primary visit
#   data     one row per participant, in the order of values, with the columns of factorial_data()
#   worse    id of a treatment, for the tipping point: its imputed values get `shift` added
#   rows     participants of the analysis (a subgroup or the per-protocol set)
mi_factorial <- function(values, data, formula, worse = NULL, shift = 0, rows = rep(TRUE, nrow(data))) {
  # The control is the first level of the column of a treatment
  added <- if (is.null(worse)) 0 else shift * (data$IMPUTED & data[[worse]] != levels(data[[worse]])[1])
  fits <- lapply(seq_len(ncol(values)), function(i) {
    data$CHG <- values[, i] + added
    factorial_effects(lm(formula, data = data[rows, ]))
  })
  pool <- function(part, est) {
    parts <- lapply(fits, `[[`, part)
    first <- parts[[1]]
    pooled <- do.call(rbind, lapply(seq_len(nrow(first)), function(r) {
      get <- function(col) vapply(parts, function(x) x[[col]][r], 0)
      pool_rubin(get(est), get("se"), get("df")[1])
    }))
    names(pooled)[names(pooled) == "estimate"] <- est
    cbind(first[setdiff(names(first), names(pooled))], pooled)
  }
  out <- fits[[1]]
  out$effects <- pool("effects", "estimate")
  out$margins <- pool("margins", "mean")
  out$cells <- pool("cells", "mean")
  out
}

# Mixed model for repeated measures with both treatments and without their interaction:
# the difference between each treatment and its control at one visit. The covariance
# matrix has no pattern; if the model does not converge, the correlation is autoregressive.
# nlme has no Kenward-Roger method. With complete data its degrees of freedom are those of
# the analysis of covariance at that visit; the function takes these, counted from the
# participants with a value at the visit. data needs the columns of factorial_data().
mmrm_factorial <- function(data, at, level = 0.95) {
  data$VISIT <- relevel(factor(data$AVISIT), at)        # the coefficients of the treatments are the differences at this visit
  data$TIME <- as.integer(factor(data$AVISITN))
  model <- function(correlation) {
    nlme::gls(CHG ~ (CREAM + TABLET) * VISIT + SITEID + BASE * VISIT, data = data, na.action = na.omit,
              method = "REML", correlation = correlation, weights = nlme::varIdent(form = ~ 1 | VISIT))
  }
  fit <- tryCatch(model(nlme::corSymm(form = ~ TIME | USUBJID)),
                  error = function(e) model(nlme::corAR1(form = ~ TIME | USUBJID)))
  treatments <- c(levels(data$CREAM)[2], levels(data$TABLET)[2])
  i <- paste0(c("CREAM", "TABLET"), treatments)
  est <- coef(fit)[i]
  se <- sqrt(diag(vcov(fit))[i])
  seen <- data[data$AVISIT == at & !is.na(data$CHG), ]
  df <- lm(CHG ~ CREAM + TABLET + SITEID + BASE, data = seen)$df.residual
  half <- qt(1 - (1 - level) / 2, df) * se
  list(fit = fit, contrasts = data.frame(arm = treatments, estimate = est, se = se, df = df,
                                         lower = est - half, upper = est + half, p = 2 * pt(-abs(est / se), df),
                                         row.names = NULL))
}
