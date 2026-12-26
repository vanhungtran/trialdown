be_study <- function() read_study(example_study("bioequivalence"))

# A study of two arms with a sample size of type bioequivalence
be_size <- function(cv, ratio, power, dropout = 0, design = "crossover") {
  s <- list(id = "X", design = design, arms = list(list(label = "T"), list(label = "R", control = TRUE)),
            sample_size = list(type = "bioequivalence", cv = cv, ratio = ratio, power = power, alpha = 0.05,
                               dropout = dropout),
            bioequivalence = list(limits = c(80, 125)))
  sample_size(s)
}

labels_in <- function(p) {
  unlist(lapply(ggplot2::ggplot_build(p)$data, function(d) if ("label" %in% names(d)) as.character(d$label)))
}

test_that("a bioequivalence study is a cross-over with pharmacokinetic parameters as endpoints", {
  study <- be_study()
  expect_identical(study$design, "crossover")
  expect_identical(design_name(study), "bioequivalence")
  expect_identical(primary_type(study), "none")
  expect_identical(nrow(check_study(study)), 0L)
  o <- template_options(design = "crossover", bioequivalence = TRUE)
  expect_identical(o$endpoint, "none")
  expect_false(o$comparative)
  expect_true(o$bioequivalence)
  expect_identical(example_name(o), "bioequivalence")
  expect_false(template_options(design = "crossover")$bioequivalence)
  expect_error(template_options(design = "crossover", endpoint = "binary", bioequivalence = TRUE), "leave endpoint out")
  for (args in list(list(comparison = "noninferiority"), list(product = "device"), list(design = "parallel"),
                    list(cluster = TRUE, multicentre = FALSE))) {
    expect_error(do.call(template_options, modifyList(list(design = "crossover", bioequivalence = TRUE), args)),
                 "written for a single dose of a drug in a 2 x 2 cross-over")
  }
})

test_that("be_power() is the exact power of the two one-sided tests", {
  # PowerTOST 1.5.7: power.TOST(CV, theta0, n, design = "2x2", method = "exact")
  ref <- data.frame(cv = c(0.22, 0.10, 0.30, 0.45, 0.22), ratio = c(0.95, 1.05, 1.00, 0.90, 0.95),
                    n = c(30, 12, 24, 80, 22), power = c(0.9091912, 0.9899605, 0.6350661, 0.5289962, 0.8040068))
  expect_equal(mapply(be_power, ref$cv, ref$ratio, ref$n), ref$power, tolerance = 1e-6)
  # Sequences of different size
  expect_equal(be_power(0.25, 0.95, c(13, 11)), 0.7359756, tolerance = 1e-6)
  # Wider limits give more power, a ratio further from 1 less
  expect_gt(be_power(0.3, 0.95, 24, limits = c(0.75, 1 / 0.75)), be_power(0.3, 0.95, 24))
  expect_lt(be_power(0.3, 0.9, 24), be_power(0.3, 0.95, 24))
})

test_that("the sample size is the smallest even number of at least 12 that reaches the power", {
  # PowerTOST 1.5.7: sampleN.TOST(CV, theta0, targetpower, design = "2x2")
  expect_equal(be_size(0.25, 0.95, 0.8)$evaluable, 28)
  expect_equal(be_size(0.25, 0.95, 0.9)$evaluable, 38)
  expect_equal(be_size(0.12, 0.90, 0.8)$evaluable, 16)
  expect_equal(be_size(0.40, 1.05, 0.9)$evaluable, 86)
  expect_equal(be_size(0.25, 0.95, 0.9)$power_reached, 0.9088902, tolerance = 1e-6)
  expect_equal(be_size(0.05, 1, 0.8)$evaluable, 12)
  # Drop-outs: the number randomised is even as well
  expect_equal(be_size(0.25, 0.95, 0.8, dropout = 0.15)$randomised, 34)
  n <- sample_size(be_study())
  expect_equal(c(n$evaluable, n$per_sequence, n$randomised), c(30, 15, 34))
  expect_equal(n$power_reached, 0.9091912, tolerance = 1e-6)
  text <- paste(sample_size_text(be_study()), collapse = " ")
  expect_match(text, "30 evaluable participants, 15 in each sequence, give a power of 90.9%")
  expect_match(text, "34 are to be randomised")
  expect_match(text, "inside 80.00% to 125.00%")
  expect_error(be_size(0.25, 0.75, 0.8), "has to lie inside the limits")
  expect_error(be_size(25, 0.95, 0.8), "coefficient of variation")
  expect_error(be_size(0.25, 0.95, 0.8, design = "parallel"), "covered for a 2 x 2 cross-over")
})

test_that("nca() gives the parameters of a known profile", {
  t <- c(0, 0.5, 1, 2, 4, 8, 12, 24)
  y <- c(0, 100 * exp(-0.1 * t[-1]))
  d <- data.frame(USUBJID = "1", APERIOD = 1, TRTA = "Test", ARRLT = t, AVAL = y)
  x <- nca(d)
  v <- setNames(x$AVAL, x$PARAMCD)
  expect_equal(v[["CMAX"]], 100 * exp(-0.05))
  expect_equal(v[["TMAX"]], 0.5)
  # The whole falling part fits a line on the log scale, so all six points count
  expect_equal(v[["LAMZ"]], 0.1)
  expect_equal(v[["LAMZHL"]], log(2) / 0.1)
  expect_equal(v[["LAMZNPT"]], 6)
  expect_equal(v[["R2ADJ"]], 1)
  linear <- sum(diff(t) * (head(y, -1) + tail(y, -1)) / 2)
  expect_equal(v[["AUCLST"]], linear)
  expect_equal(v[["AUCIFO"]], linear + y[8] / 0.1)
  expect_equal(v[["AUCPCT"]], 100 * linear / (linear + y[8] / 0.1))
  # Linear up, log down: the log rule is exact for a falling exponential
  w <- nca(d, method = "linear-log")
  w <- setNames(w$AVAL, w$PARAMCD)
  expect_equal(w[["AUCLST"]], y[2] / 2 * 0.5 + (y[2] - y[8]) / 0.1)
  expect_true(all(c("Cmax (ng/mL)", "AUC0-t (ng h/mL)", "AUC0-inf (ng h/mL)") %in% levels(x$PARAM)))
  # Too few points after Cmax: no terminal phase
  short <- nca(d[1:4, ])
  short <- setNames(short$AVAL, short$PARAMCD)
  expect_true(is.na(short[["LAMZ"]]) && is.na(short[["AUCIFO"]]))
  expect_equal(short[["AUCLST"]], sum(diff(t[1:4]) * (head(y[1:4], -1) + tail(y[1:4], -1)) / 2))
})

test_that("be_anova() is the analysis of variance of the log values", {
  study <- be_study()
  d <- example_trial_data(study)$adpp
  be <- be_anova(d, study = study)
  r <- be$results
  expect_s3_class(be, "trial_be")
  expect_identical(nrow(r), 3L)
  expect_identical(c(be$test, be$reference), c("Test", "Reference"))
  # Participants with one formulation only are left out, and listed
  x <- d[d$PARAMCD == "CMAX" & d$AVAL > 0, ]
  both <- names(which(tapply(x$TRTA, x$USUBJID, function(v) length(unique(v)) == 2)))
  expect_setequal(be$excluded$subject[be$excluded$parameter == r$parameter[1]], setdiff(unique(x$USUBJID), both))
  expect_identical(r$n[1], length(both))
  # The same estimate as lm() with sequence, participant, period and formulation
  x <- x[x$USUBJID %in% both, ]
  x$form <- factor(x$TRTA, c("Reference", "Test"))
  fit <- lm(log(AVAL) ~ TRTSEQP + USUBJID + factor(APERIOD) + form, data = x)
  expect_equal(r$ratio[1], exp(coef(fit)[["formTest"]]))
  expect_equal(c(r$lower[1], r$upper[1]), exp(unname(confint(fit, "formTest", level = 0.9)[1, ])))
  expect_equal(r$cv[1], sqrt(exp(sigma(fit)^2) - 1))
  expect_equal(r$df[1], fit$df.residual)
  # The sequence is tested against participants within sequence
  a <- be$anova[[1]]
  expect_equal(a$f[a$source == "Sequence"], a$ms[a$source == "Sequence"] / a$ms[a$source == "Participant within sequence"])
  expect_output(print(be), "Cmax")
  # The interval counts as inside when it is inside after rounding to two decimals in percent
  lower_at <- function(target) {
    y <- d
    t <- y$PARAMCD == "CMAX" & y$TRTA == "Test"
    y$AVAL[t] <- y$AVAL[t] * target / r$lower[1]
    be_anova(y, parameters = "Cmax", study = study)$results
  }
  expect_equal(lower_at(0.79996)$lower, 0.79996)
  expect_true(lower_at(0.79996)$inside)
  expect_false(lower_at(0.79994)$inside)
  expect_error(be_anova(d, parameters = "Cmin", study = study), "No single parameter")
})

test_that("the tables and the figure show the ratios in percent", {
  study <- be_study()
  m <- rows_of(tlf_be())
  expect_identical(rownames(m), c("Cmax", "AUC0-t", "AUC0-inf"))
  expect_identical(unname(m[1, ]), c("XX", "XX.X", "XX.X", "XX.XX", "XX.XX to XX.XX", "XX.X"))
  expect_true(all(c("Geometric mean, Test", "Geometric mean, Reference", "Ratio (%)", "90% confidence interval (%)")
                  %in% headers(tlf_be())))
  be <- be_anova(example_trial_data(study)$adpp, study = study)
  r <- be$results
  m <- rows_of(tlf_be(be))
  pct <- function(v) sprintf("%.2f", 100 * v)
  expect_identical(unname(m[1, 4:5]), c(pct(r$ratio[1]), paste(pct(r$lower[1]), "to", pct(r$upper[1]))))
  a <- rows_of(tlf_be_anova(be))
  expect_identical(sum(rownames(a) == "Residual"), 3L)
  expect_identical(sum(rownames(rows_of(tlf_be_anova())) == "Formulation"), 3L)
  p <- fig_be(be)
  expect_true(paste0(pct(r$ratio[1]), " (", pct(r$lower[1]), " to ", pct(r$upper[1]), ")") %in% labels_in(p))
  expect_match(p$labels$caption, "Dashed lines: 80.00 and 125.00.", fixed = TRUE)
  ticks <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$x$get_labels()
  expect_true(all(c("80", "100", "125") %in% ticks))
  expect_gt(fig_height(p), 1)
  shell <- fig_be()
  expect_true("XX.XX (XX.XX to XX.XX)" %in% labels_in(shell))
  expect_match(shell$labels$caption, "Dashed lines: 80.00 and 125.00.", fixed = TRUE)
  expect_error(fig_forest(percent = TRUE), "percent is for ratios")
})

test_that("the simulated study has concentrations and parameters for both periods", {
  study <- be_study()
  x <- example_trial_data(study)
  expect_true(all(c("adpc", "adpp") %in% names(x)))
  expect_null(x$adeff)
  expect_setequal(unique(x$adpc$TRTA), c("Test", "Reference"))
  expect_setequal(unique(x$adpc$APERIOD), 1:2)
  expect_true(all(x$adpc$AVAL[x$adpc$BLQFL == "Y"] == 0))
  expect_true(all(c("CMAX", "AUCLST", "AUCIFO", "LAMZHL") %in% x$adpp$PARAMCD))
})
