# Statistical functions for the report of DEMO-02: base R only.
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

# Difference between the treatments from both periods of every participant.
# With complete data this is the result of the primary mixed model: treatment, period
# and the baseline of the period act within participants, so the difference between the
# two periods of a participant holds everything about them.
#   change, base   matrix with one row per participant and one column per period
#   sequence       factor; its second level is the sequence with the test product first
crossover_difference <- function(change, base, sequence) {
  fit <- lm(change[, 1] - change[, 2] ~ sequence + I(base[, 1] - base[, 2]))
  half <- summary(fit)$coefficients[2, 1:2] / 2        # the sequences differ by twice the treatment difference
  c(estimate = half[[1]], se = half[[2]], df = fit$df.residual)
}

# Tipping point: the imputed changes under the test product are made worse step by step.
#   imputed    array participant x value x imputation from impute_visits(), with the
#              columns BASE1, CHG1, BASE2 and CHG2
#   missing    matrix participant x period, TRUE where the change under the test product was imputed
#   shifts     what is added to these changes
tipping_steps <- function(imputed, missing, sequence, shifts) {
  do.call(rbind, lapply(shifts, function(s) {
    each <- apply(imputed, 3, function(z) {
      crossover_difference(z[, c("CHG1", "CHG2")] + s * missing, z[, c("BASE1", "BASE2")], sequence)
    })
    data.frame(shift = s, pool_rubin(each["estimate", ], each["se", ], each["df", 1]))
  }))
}
