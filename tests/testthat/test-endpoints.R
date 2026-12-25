# Primary endpoints other than a mean, non-inferiority, clusters, and one arm against a goal

size_of <- function(..., design = "parallel", study = list()) {
  sample_size(do.call(study_with, c(study, list(sample_size = list(...), design = design))))
}

test_that("the events of a log-rank test follow the formula of Schoenfeld", {
  n <- size_of(type = "time_to_event", hazard_ratio = 0.65, event_control = 0.5, power = 0.9, dropout = 0.1)
  z <- qnorm(0.975) + qnorm(0.9)
  expect_equal(n$events, ceiling(4 * z^2 / log(0.65)^2))
  expect_equal(n$events, 227)
  expect_equal(n$event_test, 1 - 0.5^0.65)
  expect_gte(n$per_arm * (0.5 + n$event_test), n$events)
  expect_lt((n$per_arm - 1) * (0.5 + n$event_test), n$events)
  expect_equal(n$randomised, 2 * ceiling(n$per_arm / 0.9))
})

test_that("a non-inferiority trial is sized from the distance to the margin", {
  ni <- list(comparison = "noninferiority")
  n <- size_of(type = "continuous", margin = -2, sd = 8, power = 0.9, study = ni)
  expect_equal(n$per_arm, ceiling(power.t.test(delta = 2, sd = 8, sig.level = 0.025, power = 0.9, alternative = "one.sided")$n))
  # The assumed difference counts: 0.5 towards the margin leaves 1.5
  n <- size_of(type = "continuous", margin = -2, delta = -0.5, sd = 8, power = 0.9, study = ni)
  expect_equal(n$per_arm, ceiling(power.t.test(delta = 1.5, sd = 8, sig.level = 0.025, power = 0.9, alternative = "one.sided")$n))
  z <- qnorm(0.975) + qnorm(0.9)
  n <- size_of(type = "binary", margin = "-10%", p_control = 0.8, p_test = 0.8, power = 0.9, study = ni)
  expect_equal(n$per_arm, ceiling(z^2 * 2 * 0.8 * 0.2 / 0.1^2))
  n <- size_of(type = "time_to_event", margin = 1.3, event_control = 0.4, power = 0.9, study = ni)
  expect_equal(n$events, ceiling(4 * z^2 / log(1.3)^2))
  expect_equal(n$event_test, 0.4)
})

test_that("the number of clusters is that of a t-test of their means", {
  cluster <- list(cluster = "practices")
  n <- size_of(type = "continuous", delta = 4, sd = 8, cluster_size = 20, icc = 0.05, power = 0.9, dropout = 0.1, study = cluster)
  expect_equal(n$design_effect, 1 + (18 - 1) * 0.05)
  expect_equal(n$clusters, ceiling(power.t.test(delta = 4, sd = 8 * sqrt(1.85 / 18), power = 0.9)$n))
  expect_equal(n$randomised, 2 * n$clusters * 20)
  # Clusters of different size (Eldridge and others 2006)
  n <- size_of(type = "binary", p_control = 0.4, p_test = 0.55, cluster_size = 25, icc = 0.03, cluster_cv = 0.4, power = 0.8, study = cluster)
  expect_equal(n$design_effect, 1 + ((1 + 0.4^2) * 25 - 1) * 0.03)
  # Without a correlation the clusters do not matter, apart from the degrees of freedom
  n <- size_of(type = "continuous", delta = 4, sd = 8, cluster_size = 1, icc = 0, power = 0.9, study = cluster)
  expect_equal(n$clusters, size_of(type = "continuous", delta = 4, sd = 8, power = 0.9)$per_arm)
})

test_that("a performance goal has the smallest number with the power of an exact test", {
  goal <- function(...) size_of(type = "performance_goal", ..., design = "single_arm", study = list(primary_endpoint = "binary"))
  n <- goal(p0 = 0.8, p1 = 0.9, power = 0.9, dropout = 0.1)
  p <- function(x, n) binom.test(x, n, 0.8, "greater")$p.value
  expect_lte(p(n$successes, n$per_arm), 0.025)
  expect_gt(p(n$successes - 1, n$per_arm), 0.025)
  power <- function(n) {
    x <- 0:n
    sum(dbinom(x, n, 0.9)[vapply(x, p, 0, n = n) <= 0.025])
  }
  expect_equal(n$reached, power(n$per_arm))
  expect_gte(power(n$per_arm), 0.9)
  expect_lt(max(vapply((n$per_arm - 12):(n$per_arm - 1), power, 0)), 0.9)
  expect_equal(n$randomised, ceiling(n$per_arm / 0.9))
  expect_error(goal(p0 = 0.9, p1 = 0.8, power = 0.9), "above the goal")
})

test_that("the texts hold the numbers of the calculation and nothing twice", {
  text <- function(...) {
    s <- study_with(...)
    x <- sample_size_text(s, "sap")
    expect_no_match(x, "NA|NULL|\\[|  ")
    # A report looks back, and nothing else changes
    past <- sample_size_text(s, "report")
    expect_identical(sub(" were to be ", " are to be ", sub("The trial was planned", "The trial is planned", past)), x)
    x
  }
  x <- text(sample_size = list(type = "time_to_event", hazard_ratio = 0.65, event_control = 0.5, power = 0.9, dropout = 0.1))
  expect_match(x, "With 227 events, a two-sided log-rank test at the 5% level has 90% power to detect a hazard ratio of 0.65", fixed = TRUE)
  expect_match(x, "294 per arm (588 in total) are to be randomised", fixed = TRUE)
  x <- text(comparison = "noninferiority", primary_endpoint = "binary",
            sample_size = list(type = "binary", margin = -0.1, p_control = 0.8, p_test = 0.8, power = 0.9))
  expect_match(x, "one-sided comparison of two proportions at the 2.5% level", fixed = TRUE)
  expect_match(x, "margin of \u221210 percentage points", fixed = TRUE)
  x <- text(cluster = "practices", sample_size = list(type = "continuous", delta = 4, sd = 8, cluster_size = 20, icc = 0.05, power = 0.9))
  expect_match(x, "design effect of 1.95. The trial needs 20 clusters with 400 participants", fixed = TRUE)
  x <- text(design = "single_arm", primary_endpoint = "binary", sample_size = list(type = "performance_goal", p0 = 0.8, p1 = 0.9, power = 0.9))
  expect_match(x, "The goal is met if 119 or more of 137 participants have a success.", fixed = TRUE)
})

test_that("an open assumption leaves placeholders in the texts of all kinds", {
  open <- list(list(type = "time_to_event", hazard_ratio = "[hazard ratio]", event_control = "[proportion]"),
               list(type = "binary", p_control = "[proportion]", p_test = "[proportion]"),
               list(type = "continuous", delta = "[difference]", sd = "[SD]", unit = "[unit]"))
  for (o in open) for (ni in c(FALSE, TRUE)) for (cl in c(FALSE, o$type != "time_to_event")) {
    s <- study_with(primary_endpoint = o$type, comparison = if (ni) "noninferiority" else "superiority",
                    cluster = if (cl) "practices",
                    sample_size = c(o, list(power = "[power]", dropout = "[dropout]"), if (ni) list(margin = "[margin]"),
                                    if (cl) list(cluster_size = "[size]", icc = "[ICC]")))
    expect_true(is.na(sample_size(s)$randomised))
    x <- sample_size_text(s)
    expect_match(x, "[power]", fixed = TRUE)
    expect_no_match(x, "NA|NULL|\\[\\[|\\]\\]")
    if (ni) {
      expect_match(x, "margin of [margin]", fixed = TRUE)
      expect_match(noninferiority_text(s), "margin of [margin]", fixed = TRUE)
    }
  }
})

test_that("the sign of the margin decides which limit of the interval counts", {
  rule <- function(margin, type = "continuous") {
    noninferiority_text(study_with(comparison = "noninferiority", primary_endpoint = type, sample_size = list(type = type, margin = margin)))
  }
  expect_match(rule(-2), "\\leq \\Delta", fixed = TRUE)
  expect_match(rule(-2), "if the lower limit of the two-sided 95% confidence interval .* is above the margin")
  expect_match(rule(2), "\\geq \\Delta", fixed = TRUE)
  expect_match(rule(2), "if the upper limit .* is below the margin")
  expect_match(rule(-0.1, "binary"), "\\pi_T - \\pi_C \\leq \\Delta", fixed = TRUE)
  expect_match(rule(1.3, "time_to_event"), "if the upper limit .* of the hazard ratio is below the margin")
  expect_match(rule(0.8, "time_to_event"), "if the lower limit .* of the hazard ratio is above the margin")
})

test_that("assumptions that contradict each other stop", {
  ni <- list(comparison = "noninferiority")
  expect_error(size_of(type = "continuous", sd = 8, power = 0.9, study = ni), "needs a margin")
  expect_error(size_of(type = "continuous", margin = -2, delta = -3, sd = 8, power = 0.9, study = ni), "not better than the margin")
  expect_error(size_of(type = "continuous", margin = 0, sd = 8, power = 0.9, study = ni), "superiority")
  expect_error(size_of(type = "continuous", margin = -2, sd = 8, sides = 2, power = 0.9, study = ni), "one side")
  expect_error(size_of(type = "time_to_event", hazard_ratio = 1, event_control = 0.5, power = 0.9), "nothing to detect")
  expect_error(size_of(type = "time_to_event", hazard_ratio = 0.7, event_control = 0.5, power = 0.9, study = list(cluster = "practices")), "type: none")
  expect_error(size_of(type = "performance_goal", p0 = 0.8, p1 = 0.9, power = 0.9), "single_arm")
  expect_error(size_of(type = "binary", p_control = 0.8, p_test = 0.9, power = 0.9, design = "single_arm"), "needs a control")
})

test_that("check_study() compares the endpoint, the comparison and the sample size", {
  said <- function(...) {
    p <- check_study(study_with(...))
    paste(p$where, p$message)
  }
  size <- list(type = "continuous", delta = 4, sd = 8, power = 0.9)
  expect_match(said(primary_endpoint = "count"), "primary_endpoint is 'count'", all = FALSE)
  expect_match(said(primary_endpoint = "time_to_event", design = "crossover"), "for this design use continuous", all = FALSE)
  expect_match(said(comparison = "equivalence"), "comparison is 'equivalence'", all = FALSE)
  expect_match(said(primary_endpoint = "binary", sample_size = size), "the primary endpoint is binary", all = FALSE)
  expect_match(said(sample_size = c(size, margin = -2)), "a margin is given", all = FALSE)
})

endpoint_data <- function(type, ..., n = 2000) {
  s <- study_with(primary_endpoint = type, sample_size = list(type = type, power = 0.9, planned = n, ...))
  list(study = s, data = example_trial_data(s))
}

test_that("standardised proportions agree with a jackknife and with the plain difference", {
  x <- endpoint_data("binary", p_control = 0.3, p_test = 0.5, n = 240)
  d <- x$data$adeff
  d <- d[d$AVISIT == "Week 12" & !is.na(d$AVAL), ]
  d$TRTP <- factor(d$TRTP, arm_labels(x$study))
  plain <- arm_means(glm(AVAL ~ TRTP, binomial, d, epsilon = 1e-14), control = "Vehicle")
  p <- tapply(d$AVAL, d$TRTP, mean)
  n <- table(d$TRTP)
  expect_equal(plain$means$mean, as.vector(p))
  expect_equal(plain$contrasts$estimate, p[["Product X"]] - p[["Vehicle"]])
  expect_equal(plain$contrasts$se, sqrt(sum(p * (1 - p) / n)))
  test <- prop.test(tapply(d$AVAL, d$TRTP, sum), n, correct = FALSE)
  expect_equal(unlist(plain$contrasts[c("lower", "upper")]), test$conf.int, ignore_attr = TRUE)
  # The ratio of two proportions with the interval on the logarithmic scale (Katz 1978)
  ratio <- arm_means(glm(AVAL ~ TRTP, binomial, d, epsilon = 1e-14), control = "Vehicle", ratio = TRUE)
  expect_identical(ratio$means, plain$means)
  expect_equal(ratio$contrasts$estimate, p[["Product X"]] / p[["Vehicle"]])
  limits <- p[["Product X"]] / p[["Vehicle"]] * exp(c(-1, 1) * qnorm(0.975) * sqrt(sum((1 - p) / (n * p))))
  expect_equal(unlist(ratio$contrasts[c("lower", "upper")]), limits, ignore_attr = TRUE)

  estimate <- function(d) {
    f <- glm(AVAL ~ TRTP + BASE, binomial, d)
    at <- function(a) mean(predict(f, transform(d, TRTP = factor(a, levels(d$TRTP))), type = "response"))
    c(at("Product X") - at("Vehicle"), log(at("Product X") / at("Vehicle")))
  }
  fit <- glm(AVAL ~ TRTP + BASE, binomial, d)
  est <- arm_means(fit, control = "Vehicle")$contrasts
  est_ratio <- arm_means(fit, control = "Vehicle", ratio = TRUE)$contrasts
  expect_equal(c(est$estimate, log(est_ratio$estimate)), estimate(d))
  out <- vapply(seq_len(nrow(d)), function(i) estimate(d[-i, ]), c(0, 0))
  jackknife <- sqrt((nrow(d) - 1) / nrow(d) * rowSums((out - rowMeans(out))^2))
  expect_equal(c(est$se, est_ratio$se), jackknife, tolerance = 0.03)
})

test_that("ratios of means and of areas under the curves have their own interval", {
  x <- example_of("parallel")
  d <- x$adeff[x$adeff$AVISIT == "Week 12", ]
  d$TRTP <- factor(d$TRTP, x$arms)
  # Two means with a common variance, by the formula written out
  fit <- lm(AVAL ~ TRTP, d)
  y <- split(fit$model$AVAL, fit$model$TRTP)
  m <- vapply(y, mean, 0)
  r <- arm_means(fit, control = "Vehicle", ratio = TRUE)$contrasts
  expect_equal(r$estimate, m[["Product X"]] / m[["Vehicle"]])
  expect_equal(r$df, sum(lengths(y)) - 2)
  se <- summary(fit)$sigma * sqrt(sum(1 / (lengths(y) * m^2)))
  expect_equal(c(r$lower, r$upper), r$estimate * exp(c(-1, 1) * qt(0.975, r$df) * se))
  # The interval excludes 1 exactly if the p-value is below 0.05
  expect_equal(r$p < 0.05, r$lower > 1 || r$upper < 1)
  # A mean below 0 has no ratio
  expect_error(arm_means(lm(CHG ~ TRTP, d), control = "Vehicle", ratio = TRUE), "means above 0")

  z <- endpoint_data("time_to_event", hazard_ratio = 0.65, event_control = 0.5, n = 300)
  curves <- survival::survfit(survival::Surv(AVAL, CNSR == 0) ~ TRTP, z$data$adtte)
  a <- arm_means(curves, control = "Vehicle", tau = 12)$means
  a <- a[match(c("Product X", "Vehicle"), a$arm), ]
  r <- arm_means(curves, control = "Vehicle", tau = 12, ratio = TRUE)$contrasts
  expect_equal(r$estimate, a$mean[1] / a$mean[2])
  expect_equal(log(r$upper / r$lower), 2 * qnorm(0.975) * sqrt(sum((a$se / a$mean)^2)))
})

test_that("hazard ratios are those of the Cox model with the control as reference", {
  x <- endpoint_data("time_to_event", hazard_ratio = 0.65, event_control = 0.5, n = 400)
  d <- x$data$adtte
  d$TRTP <- factor(d$TRTP, arm_labels(x$study))
  fit <- function(d) survival::coxph(survival::Surv(AVAL, CNSR == 0) ~ TRTP + strata(STRAT1R), d)
  strata <- survival::strata
  est <- arm_means(fit(d), control = "Vehicle")
  other <- summary(fit(transform(d, TRTP = relevel(TRTP, "Vehicle"))))
  expect_null(est$means)
  expect_equal(unlist(est$contrasts[c("estimate", "lower", "upper")]), other$conf.int[1, c(1, 3, 4)], ignore_attr = TRUE)
  expect_equal(est$contrasts$p, other$coefficients[1, "Pr(>|z|)"])
  expect_error(arm_means(survival::coxph(survival::Surv(AVAL, CNSR == 0) ~ TRTP * STRAT1R, d), control = "Vehicle"), "interaction")
})

test_that("the mean time without an event is the area under the curve", {
  x <- endpoint_data("time_to_event", hazard_ratio = 0.65, event_control = 0.5, n = 300)
  d <- x$data$adtte
  d$TRTP <- factor(d$TRTP, arm_labels(x$study))
  tau <- 9
  est <- arm_means(survival::survfit(survival::Surv(AVAL, CNSR == 0) ~ TRTP, d), control = "Vehicle", tau = tau)
  # Area and its variance step by step
  area <- function(z) {
    at <- sort(unique(z$AVAL[z$CNSR == 0 & z$AVAL <= tau]))
    risk <- vapply(at, function(k) sum(z$AVAL >= k), 0)
    events <- vapply(at, function(k) sum(z$AVAL == k & z$CNSR == 0), 0)
    s <- cumprod(1 - events / risk)
    piece <- diff(c(0, at, tau)) * c(1, s)
    rest <- rev(cumsum(rev(piece)))[-1]
    c(sum(piece), sum(rest^2 * events / (risk * (risk - events))))
  }
  a <- sapply(split(d, d$TRTP), area)
  expect_equal(est$means$arm, colnames(a))
  expect_equal(est$means$mean, unname(a[1, ]))
  expect_equal(est$means$se, unname(sqrt(a[2, ])))
  k <- est$contrasts
  expect_equal(k$arm, "Product X")
  expect_equal(k$estimate, a[1, "Product X"] - a[1, "Vehicle"], ignore_attr = TRUE)
  expect_equal(k$upper - k$lower, 2 * qnorm(0.975) * sqrt(sum(a[2, ])))
  expect_no_error(tlf_effect(est$means, est$contrasts, digits = 1, study = x$study))
  curves <- survival::survfit(survival::Surv(AVAL, CNSR == 0) ~ TRTP, d)
  expect_error(arm_means(curves, control = "Vehicle"), "Give tau")
  expect_error(arm_means(curves, control = "Vehicle", tau = 500), "follow-up ends before")
  strata <- survival::strata
  expect_error(arm_means(survival::survfit(survival::Surv(AVAL, CNSR == 0) ~ TRTP + strata(STRAT1R), d), control = "Vehicle", tau = 9),
               "those of the arms")
})

test_that("robust standard errors do not need equal variances", {
  set.seed(1)
  d <- data.frame(TRTP = factor(rep(c("Product X", "Vehicle"), c(9, 14))), size = 5 + 1:23, y = rnorm(23))
  est <- arm_means(lm(y ~ TRTP, d, weights = size), control = "Vehicle", robust = TRUE)
  by_arm <- sapply(split(d, d$TRTP), function(z) {
    m <- weighted.mean(z$y, z$size)
    c(m, 23 / 21 * sum(z$size^2 * (z$y - m)^2) / sum(z$size)^2)
  })
  expect_equal(est$means$mean, unname(by_arm[1, ]))
  expect_equal(est$means$se, unname(sqrt(by_arm[2, ])))
  expect_equal(est$contrasts$se, sqrt(sum(by_arm[2, ])))
  expect_equal(est$contrasts$df, 21)
  expect_error(arm_means(glm(y > 0 ~ TRTP, binomial, d), control = "Vehicle", robust = TRUE), "lm\\(\\)")
})

test_that("in a trial with clusters means and differences have the degrees of freedom of the clusters", {
  skip_if_not_installed("nlme")
  s <- study_with(cluster = "practices", sample_size = list(type = "continuous", delta = 4, sd = 7.5, cluster_size = 25, icc = 0.1, power = 0.9))
  d <- example_trial_data(s)$adeff
  d <- d[d$AVISIT == "Week 12", ]
  d$TRTP <- factor(d$TRTP, arm_labels(s))
  fit <- nlme::lme(CHG ~ TRTP + BASE, random = ~ 1 | CLUSTID, data = d, na.action = na.omit)
  est <- arm_means(fit, control = "Vehicle")
  k <- length(unique(d$CLUSTID))
  expect_equal(k, 2 * sample_size(s)$clusters)
  expect_equal(est$contrasts$df, k - 2)
  expect_equal(est$means$df, rep(k - 2, 2))
  # Every participant of a cluster has the same treatment
  expect_true(all(tapply(d$TRTP, d$CLUSTID, function(a) length(unique(a))) == 1))
})

test_that("the simulated data follow the assumptions of the study file", {
  expect_silent(check_trial_data(endpoint_data("binary", p_control = 0.3, p_test = 0.5, n = 200)$data,
                                 study_with(primary_endpoint = "binary")))
  d <- endpoint_data("binary", p_control = 0.3, p_test = 0.5)$data$adeff
  d <- d[d$AVISIT == "Week 12", ]
  expect_equal(as.vector(tapply(d$AVAL, d$TRTP, mean, na.rm = TRUE)[c("Product X", "Vehicle")]), c(0.5, 0.3), tolerance = 0.1)
  expect_equal(d$AVALC, ifelse(d$AVAL == 1, "Y", "N"))
  x <- endpoint_data("time_to_event", hazard_ratio = 0.65, event_control = 0.5)
  expect_null(x$data$adeff)
  expect_length(check_trial_data(x$data, x$study), 0)
  d <- x$data$adtte
  d$TRTP <- factor(d$TRTP, arm_labels(x$study))
  strata <- survival::strata
  hr <- arm_means(survival::coxph(survival::Surv(AVAL, CNSR == 0) ~ TRTP + strata(STRAT1R), d), control = "Vehicle")$contrasts
  expect_true(hr$lower < 0.65 && hr$upper > 0.65)
  # One arm against a goal: no control, no stages, and people are enrolled
  s <- study_with(design = "single_arm", primary_endpoint = "binary",
                  sample_size = list(type = "performance_goal", p0 = 0.8, p1 = 0.9, power = 0.9, planned = 600))
  x <- example_trial_data(s)
  expect_length(check_trial_data(x, s), 0)
  expect_true(all(c("ENRLFL", "PPROTFL") %in% names(x$adsl)))
  expect_false(any(c("RANDFL", "STAGE") %in% names(x$adsl)))
  d <- x$adeff[x$adeff$AVISIT == "Week 12", ]
  expect_equal(mean(d$AVAL, na.rm = TRUE), 0.9, tolerance = 0.05)
})

test_that("the tables print percentages, the margin and the test against the goal", {
  read_study(example_study())
  x <- data.frame(arm = "Product X", estimate = -0.0134, lower = -0.071, upper = 0.045)
  m <- data.frame(arm = c("Product X", "Vehicle"), n = c(337, 337), mean = c(0.781, 0.795), se = c(0.0225, 0.022),
                  lower = c(0.737, 0.751), upper = c(0.825, 0.838))
  cells <- rows_of(tlf_effect(m, x, percent = TRUE, margin = -0.1))
  expect_equal(unname(cells["Proportion, % (standard error)", ]), c("78.1 (2.3)", "79.5 (2.2)"))
  low <- block(tlf_effect(m, x, percent = TRUE, margin = -0.1), "Difference from Vehicle (percentage points)")
  expect_equal(rownames(low), c("Estimate", "95% confidence interval", "Non-inferiority margin"))
  expect_equal(unname(low[, 1]), c("-1.3", "-7.1 to 4.5", "-10.0"))
  open <- rows_of(tlf_effect(percent = TRUE, margin = NA))
  expect_equal(unname(open["Proportion, % (standard error)", 1]), "XX.X (XX.X)")
  expect_equal(unname(open["Non-inferiority margin", 1]), "XX.X")
  # The test is printed for superiority, and for a hazard ratio there are no means
  hr <- rows_of(tlf_effect(NULL, data.frame(arm = "Product X", estimate = 0.65, lower = 0.5, upper = 0.84, p = 0.001), ratio = TRUE))
  expect_equal(unname(hr["p-value", 1]), "0.001")

  s <- study_with(design = "single_arm", primary_endpoint = "binary")
  arm <- arm_labels(s)
  d <- data.frame(USUBJID = 1:137, TRT01A = arm, OK = rep(c("Y", "N"), c(119, 18)))
  cells <- rows_of(tlf_rates(d, c("Primary analysis" = "OK"), goal = 0.8, label = "With a success", study = s))
  expect_equal(unname(cells["With a success, n (%)", 1]), "119 (86.9)")
  expect_equal(unname(cells["p-value, rate above 80%", 1]), fmt_p(binom.test(119, 137, 0.8, "greater")$p.value))
  expect_error(tlf_rates(d, c(All = "OK"), goal = 80, study = s), "between 0 and 1")
  open <- rows_of(tlf_rates(NULL, c("Primary analysis" = "OK"), goal = NA, study = s))
  expect_true("p-value, rate above [performance goal]" %in% rownames(open))
})

test_that("the table of shifts speaks of the margin", {
  x <- data.frame(arm = "Product X", shift = 0:3, estimate = -(4:1), lower = -(6:3), upper = -(2:-1), p = 0.01)
  note <- function(...) paste(flextable::information_data_chunk(tlf_tipping(x, ...))$txt, collapse = " ")
  expect_match(note(), "first includes zero at a shift of 2", fixed = TRUE)
  expect_match(note(margin = 1), "first includes the margin of 1 at a shift of 3", fixed = TRUE)
  expect_match(note(margin = 2), "excludes the margin of 2 for all shifts shown", fixed = TRUE)
  expect_match(note(margin = NA), "[Shift at which", fixed = TRUE)
})

test_that("rates of a trial with clusters are printed without an interval", {
  s <- study_with(cluster = "practices", primary_endpoint = "binary")
  d <- data.frame(USUBJID = 1:40, TRT01A = rep(arm_labels(s), each = 20), OK = rep(c("Y", "N", "Y", "N"), c(12, 8, 6, 14)))
  text <- function(ft) paste(flextable::information_data_chunk(ft)$txt, collapse = " ")
  for (x in list(d, NULL)) {
    ft <- tlf_rates(x, c("Week 12" = "OK"), level = NULL, study = s)
    expect_equal(rownames(rows_of(ft)), c("Week 12", "Participants", "With a response, n (%)"))
    expect_no_match(text(ft), "Clopper|interval")
    expect_match(text(tlf_rates(x, c("Week 12" = "OK"), study = s)), "Clopper and Pearson")
  }
  expect_equal(unname(rows_of(tlf_rates(d, c("Week 12" = "OK"), level = NULL, study = s))[3, ]), c("12 (60.0)", "6 (30.0)"))
})

test_that("a hazard ratio has a shell without means", {
  read_study(example_study())
  cells <- rows_of(tlf_effect(ratio = TRUE, label = NULL))
  expect_equal(dim(cells), c(4L, 1L))
  expect_equal(rownames(cells), c("Ratio to Vehicle", "Estimate", "95% confidence interval", "p-value"))
})

test_that("the kinds of events are printed if there is more than one", {
  x <- endpoint_data("time_to_event", hazard_ratio = 0.65, event_control = 0.5, n = 200)
  d <- x$data$adtte
  rows <- function(d) rownames(block(tlf_survival(d, arm = "TRTP"), "Participants, n (%)"))
  expect_equal(rows(d)[1:2], c("With an event", "Censored"))
  d$EVNTDESC[d$CNSR == 0] <- rep_len(c("Relapse", "Relapse", "Death"), sum(d$CNSR == 0))
  expect_equal(rows(d)[1:4], c("With an event", "Relapse", "Death", "Censored"))
})

test_that("one arm has no column for the total and no control", {
  s <- study_with(design = "single_arm", primary_endpoint = "binary",
                  sample_size = list(type = "performance_goal", p0 = 0.8, p1 = 0.9, power = 0.9))
  d <- example_trial_data(s)$adsl
  arm <- arm_labels(s)
  expect_length(arm, 1)
  for (x in list(d, NULL)) for (table in list(tlf_disposition, tlf_sets, tlf_baseline)) {
    expect_match(headers(table(x, study = s))[-1], arm, fixed = TRUE)
  }
  # Nobody is randomised
  expect_true("Not enrolled" %in% rownames(rows_of(tlf_disposition(d, study = s))))
  expect_equal(unname(rows_of(tlf_sets(d, study = s))["Enrolled", 1]), as.character(sum(d$ENRLFL == "Y")))
  expect_error(tlf_effect(study = s), "no control")
  # The arms of a trial with a goal are arms, those of a trial on tumour response cohorts
  expect_equal(headers(arms_table(s))[1], "Arm")
  expect_equal(headers(arms_table(study_with(design = "single_arm")))[1], "Cohort")
})
