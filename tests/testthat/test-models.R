week12 <- function() {
  x <- example_of("parallel")
  d <- x$adeff[x$adeff$AVISIT == "Week 12", ]
  d$TRTP <- factor(d$TRTP, x$arms)
  d$SITEID <- factor(d$SITEID)
  d
}

test_that("the difference of an analysis of covariance is its coefficient", {
  d <- week12()
  d$TRTP <- relevel(d$TRTP, "Vehicle")
  fit <- lm(CHG ~ TRTP + SITEID + BASE, d)
  est <- arm_means(fit, "TRTP", "Vehicle")
  b <- summary(fit)$coefficients["TRTPProduct X", ]
  expect_equal(unlist(est$contrasts[c("estimate", "se", "p")]), b[c(1, 2, 4)], ignore_attr = TRUE)
  expect_equal(unlist(est$contrasts[c("lower", "upper")]), confint(fit)["TRTPProduct X", ], ignore_attr = TRUE)
  # Means: every centre has the same weight, baseline is at its mean
  used <- d[!is.na(d$CHG), ]
  grid <- expand.grid(TRTP = levels(d$TRTP), SITEID = levels(d$SITEID), BASE = mean(used$BASE))
  by_hand <- tapply(predict(fit, grid), grid$TRTP, mean)
  expect_equal(est$means$mean, unname(by_hand[est$means$arm]), ignore_attr = TRUE)
  expect_equal(est$means$n, as.vector(table(used$TRTP)[est$means$arm]))
})

test_that("models agree with emmeans", {
  skip_if_not_installed("emmeans")
  compare <- function(fit, control, ...) {
    est <- arm_means(fit, "TRTP", control)
    em <- emmeans::emmeans(fit, "TRTP", ...)
    m <- as.data.frame(em)
    m <- m[match(est$means$arm, m$TRTP), ]
    expect_equal(est$means[c("mean", "se", "df", "lower", "upper")],
                 m[c("emmean", "SE", "df", "lower.CL", "upper.CL")], ignore_attr = TRUE, tolerance = 1e-10)
    k <- as.data.frame(summary(emmeans::contrast(em, "trt.vs.ctrl", ref = control, adjust = "none"), infer = TRUE))
    expect_equal(est$contrasts[c("estimate", "se", "df", "lower", "upper", "p")],
                 k[c("estimate", "SE", "df", "lower.CL", "upper.CL", "p.value")], ignore_attr = TRUE, tolerance = 1e-10)
  }
  d <- week12()
  compare(lm(CHG ~ TRTP + SITEID + BASE, d), "Vehicle")
  compare(lm(CHG ~ TRTP + SITEID + BASE, d, contrasts = list(SITEID = "contr.sum")), "Vehicle")
  skip_if_not_installed("nlme")
  x <- example_of("crossover")
  z <- x$adeff[x$adeff$ATPT == "2 h", ]
  z <- transform(z, TRTP = factor(TRTP, x$arms), PERIOD = factor(APERIOD), SEQUENCE = factor(TRTSEQP))
  fit <- nlme::lme(CHG ~ TRTP + PERIOD + SEQUENCE + BASE, random = ~ 1 | USUBJID, data = z, na.action = na.omit)
  compare(fit, "Placebo", mode = "containment")
  z$BASEM <- ave(z$BASE, z$USUBJID)
  fit <- nlme::lme(CHG ~ TRTP + PERIOD + SEQUENCE + BASE + BASEM, random = ~ 1 | USUBJID, data = z, na.action = na.omit)
  compare(fit, "Placebo", mode = "containment")
})

# With the period baseline alone the two estimates differ (Kenward and Roger 2010)
test_that("with both baselines the cross-over model is the comparison within participants", {
  skip_if_not_installed("nlme")
  x <- example_of("crossover")
  z <- x$adeff[x$adeff$ATPT == "2 h" & !is.na(x$adeff$CHG), ]
  z <- z[z$USUBJID %in% names(which(table(z$USUBJID) == 2)), ]
  z <- transform(z, TRTP = factor(TRTP, x$arms), PERIOD = factor(APERIOD), SEQUENCE = factor(TRTSEQP),
                 BASEM = ave(BASE, USUBJID))
  fit <- nlme::lme(CHG ~ TRTP + PERIOD + SEQUENCE + BASE + BASEM, random = ~ 1 | USUBJID, data = z)
  est <- arm_means(fit, "TRTP", "Placebo")$contrasts
  a <- z[z$TRTP == "Product Y", ]
  b <- z[z$TRTP == "Placebo", ]
  b <- b[match(a$USUBJID, b$USUBJID), ]
  d <- data.frame(y = a$CHG - b$CHG, base = a$BASE - b$BASE, period = (a$APERIOD - b$APERIOD) / 2)
  within <- summary(lm(y ~ period + base, d))$coefficients[1, ]
  expect_equal(unlist(est[c("estimate", "se", "p")]), within[c(1, 2, 4)], ignore_attr = TRUE, tolerance = 1e-6)
  expect_equal(est$df, nrow(d) - 3)
  alone <- nlme::lme(CHG ~ TRTP + PERIOD + SEQUENCE + BASE, random = ~ 1 | USUBJID, data = z)
  alone <- arm_means(alone, "TRTP", "Placebo")$contrasts
  expect_gt(abs(alone$estimate - within[[1]]), 1e-4)
})

test_that("three arms are each compared with the control", {
  withr::local_seed(4)
  d <- data.frame(TRTP = factor(rep(c("High", "Low", "Placebo"), c(20, 25, 30))), b = rnorm(75))
  d$y <- d$b + c(High = 3, Low = 1, Placebo = 0)[as.character(d$TRTP)] + rnorm(75)
  est <- arm_means(lm(y ~ TRTP + b, d), "TRTP", "Placebo")$contrasts
  expect_equal(est$arm, c("High", "Low"))
  fit <- lm(y ~ relevel(TRTP, "Placebo") + b, d)
  expect_equal(est$estimate, coef(fit)[2:3], ignore_attr = TRUE)
  expect_equal(est$p, summary(fit)$coefficients[2:3, 4], ignore_attr = TRUE)
})

test_that("models that are not covered stop with the reason", {
  d <- week12()
  expect_error(arm_means(loess(CHG ~ BASE, d), "TRTP", "Vehicle"), "lm(), nlme::lme(), glm()", fixed = TRUE)
  expect_error(arm_means(glm(round(AVAL) ~ TRTP, poisson, d), "TRTP", "Vehicle"), "logistic regression")
  expect_error(arm_means(lm(CHG ~ TRTP + log(BASE), d), "TRTP", "Vehicle"), "transformed covariate")
  expect_error(arm_means(lm(CHG ~ BASE, d), "TRTP", "Vehicle"), "'TRTP' is not in the model")
  expect_error(arm_means(lm(CHG ~ TRTP, d), "TRTP", "Placebo"), "Control 'Placebo' is not an arm")
  d$COPY <- d$TRTP
  expect_error(arm_means(lm(CHG ~ TRTP + COPY, d), "TRTP", "Vehicle"), "cannot be estimated")
})

test_that("without a shift, imputation repeats the analysis of the observed values", {
  d <- week12()
  f <- CHG ~ TRTP + BASE
  seen <- arm_means(lm(f, d), "TRTP", "Vehicle")$contrasts
  x <- tipping_point(d, f, control = "Vehicle", shifts = 0, imputations = 400)
  # Under missing at random only the simulation error is left
  expect_equal(x$estimate, seen$estimate, tolerance = 0.02)
  expect_equal(x$se, seen$se, tolerance = 0.02)
  expect_equal(attr(x, "missing"), tapply(is.na(d$CHG), d$TRTP, sum))
})

test_that("the pooled results agree with a second program", {
  d <- week12()
  m <- 400
  second <- function(shift) {
    fit <- lm(CHG ~ TRTP + BASE, d)
    lost <- is.na(d$CHG)
    X <- model.matrix(~ TRTP + BASE, d)
    R <- chol(summary(fit)$cov.unscaled)
    each <- vapply(seq_len(m), function(i) {
      s <- sqrt(sum(residuals(fit)^2) / rchisq(1, fit$df.residual))
      b <- coef(fit) + s * drop(rnorm(3) %*% R)
      y <- d$CHG
      y[lost] <- X[lost, ] %*% b + rnorm(sum(lost), 0, s) + shift * (d$TRTP[lost] == "Product X")
      k <- summary(lm(y ~ TRTP + BASE, d))$coefficients["TRTPVehicle", ]
      c(-k[[1]], k[[2]]^2)
    }, c(0, 0))
    c(mean(each[1, ]), sqrt(mean(each[2, ]) + (1 + 1 / m) * var(each[1, ])))
  }
  withr::local_seed(8)
  x <- tipping_point(d, CHG ~ TRTP + BASE, control = "Vehicle", shifts = c(0, 6), imputations = m)
  for (i in 1:2) {
    s <- second(x$shift[i])
    expect_equal(x$estimate[i], s[1], tolerance = 0.03)
    expect_equal(x$se[i], s[2], tolerance = 0.03)
  }
})

test_that("the estimate moves with the shift and the conclusion tips once", {
  d <- week12()
  x <- tipping_point(d, CHG ~ TRTP + BASE, control = "Vehicle", shifts = seq(0, 60, 10), imputations = 10)
  expect_equal(diff(x$estimate), rep(diff(x$estimate)[1], 6))
  expect_gt(diff(x$estimate)[1], 0)
  open <- x$lower <= 0 & x$upper >= 0
  expect_false(open[1])
  t <- tlf_tipping(x)
  expect_match(t$footer$dataset[[1]], paste("first includes zero at a shift of", x$shift[which(open)[1]]), all = FALSE)
  expect_match(t$footer$dataset[[1]], paste0("Product X ", sum(is.na(d$CHG[d$TRTP == "Product X"]))), all = FALSE)
})

test_that("shifts that make the test product better give a warning", {
  d <- week12()
  tip <- function(data, shifts) tipping_point(data, CHG ~ TRTP + BASE, control = "Vehicle", shifts = shifts, imputations = 10)
  expect_no_warning(tip(d, 0:8))
  expect_warning(tip(d, -(0:8)), "their sign means worse")
  expect_warning(tip(d, -8:0), "their sign means worse")
  # A high value is good
  d$CHG <- -d$CHG
  expect_no_warning(tip(d, -(0:8)))
  expect_warning(tip(d, 0:8), "their sign means worse")
})

test_that("simulation leaves the random numbers of the session alone", {
  withr::local_seed(1)
  before <- .Random.seed
  d <- week12()
  invisible(tipping_point(d, CHG ~ TRTP, control = "Vehicle", imputations = 2))
  expect_identical(.Random.seed, before)
  expect_identical(example_trial_data(current_study()), example_trial_data(current_study()))
})
