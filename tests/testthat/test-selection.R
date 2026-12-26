# A trial with three doses and placebo that selects one dose at the interim analysis
selection_study <- function(test = "dunnett", futility = 0) {
  study <- read_study(example_study())
  study$arms <- list(list(label = "10 mg"), list(label = "20 mg"), list(label = "40 mg"),
                     list(label = "Placebo", control = TRUE))
  study$sample_size <- list(type = "continuous", delta = list(2, 3, 4), sd = 7.5, alpha = 0.05, sides = 2,
                            power = 0.9, dropout = 0.1, unit = "EASI points")
  study$interim <- list(type = "dose_selection", information = 0.5, test = test, futility = futility, better = "low")
  study
}

test_that("the Dunnett test agrees with the multivariate normal distribution", {
  # One-sided critical values at 2.5% with the same number in each arm; Dunnett (1955) gives
  # 2.21, 2.35 and 2.44 for an infinite number of degrees of freedom
  crit <- vapply(2:4, function(K) stats::uniroot(function(z) max_tail(z, rep(sqrt(0.5), K)) - 0.025, c(1, 4), tol = 1e-10)$root, 0)
  expect_equal(round(crit, 2), c(2.21, 2.35, 2.44))
  # Unequal numbers per arm, the control first: mvtnorm::pmvnorm() with an error below 1e-8
  tail_for <- function(n, z) max_tail(z, dunnett_lambda(n, length(n) - 1))
  expect_lt(abs(tail_for(c(55, 52, 47, 50), 2.1) - 0.0464259627), 1e-7)
  expect_lt(abs(tail_for(c(40, 60, 35), 1.5) - 0.1140663412), 1e-7)
  expect_lt(abs(tail_for(c(100, 80, 90, 70, 60), 2.6) - 0.0169403255), 1e-7)
})

test_that("the closed test agrees with rpact", {
  # Doses A, B and C against a control in the first stage, B against the control in the
  # second; standard deviation 1. rpact 5.0.0, getClosedCombinationTestResults() with
  # normalApproximation = TRUE and an inverse normal design without early stop for efficacy
  n <- c(control = 55, A = 52, B = 47, C = 50)
  z1 <- c(A = 0.29 / sqrt(1 / 52 + 1 / 55), B = 0.50 / sqrt(1 / 47 + 1 / 55), C = 0.42 / sqrt(1 / 50 + 1 / 55))
  z2 <- 0.42 / sqrt(1 / 44 + 1 / 49)
  rpact <- list(
    dunnett = data.frame(doses = c("A, B, C", "A, B", "B, C", "B"), p1 = c(0.016198039, 0.011275351, 0.011286974, 0.005916289),
                         z = c(2.942785, 3.042822, 3.042544, 3.209795)),
    bonferroni = data.frame(doses = c("A, B, C", "A, B", "B, C", "B"), p1 = c(0.017748867, 0.011832578, 0.011832578, 0.005916289),
                            z = c(2.916725, 3.029783, 3.029783, 3.209795)))
  for (test in names(rpact)) {
    d <- interim_design(selection_study(test))
    x <- selection_test(d, z1, z2, selected = "B", n1 = n)
    h <- x$hypotheses[match(rpact[[test]]$doses, x$hypotheses$doses), ]
    expect_lt(max(abs(h$p1 - rpact[[test]]$p1)), 1e-6)
    expect_lt(max(abs(h$z - rpact[[test]]$z)), 5e-6)
    expect_true(x$rejected)
    expect_identical(x$selected, "B")
    expect_equal(x$p, max(h$p))
    expect_equal(h$p2, rep(stats::pnorm(z2, lower.tail = FALSE), 4))
  }
  # The intersection of all doses decides when the best dose goes on
  d <- interim_design(selection_study())
  # Global p of 2.4 about 0.022, so z = 0.707 (2.02 + 0.5) = 1.78 is below 1.96
  x <- selection_test(d, c(1.2, 2.4, 0.3), z2 = 0.5)
  expect_identical(x$selected, "Dose 2")
  expect_identical(x$hypotheses$doses[which.max(x$hypotheses$p)], "Dose 1, Dose 2, Dose 3")
  expect_false(x$rejected)
  expect_error(selection_test(d, c(1, 2), z2 = 1, selected = "Dose 5"), "not one of the doses")
  expect_error(selection_test(d, c(1, 2), z2 = c(1, 2)), "one z statistic")
  expect_error(selection_test(d, c(1, 2), z2 = 1, n1 = c(50, 50)), "the control and each dose: 3 numbers")
})

test_that("the operating characteristics agree with simulations and with rpact", {
  effects <- rbind(c(0.2, 0.35, 0.4), c(0.1, 0.3, 0.3))
  # No effect and no futility bound: the type I error is the level
  d <- interim_design(selection_study(futility = NULL))
  expect_lt(abs(selection_operating(d, 100, c(0, 0, 0))$success - 0.025), 1e-6)
  # rpact 5.0.0, getSimulationMultiArmMeans(), 20000 runs (seed 11), best dose selected,
  # 50 per arm in the first stage and 100 at the end: probability of rejecting
  rpact <- list(dunnett = c(0.74590, 0.54715), bonferroni = c(0.71595, 0.50640))
  for (test in names(rpact)) {
    d <- interim_design(selection_study(test, futility = NULL))
    a <- selection_operating(d, 100, effects)
    expect_true(all(abs(a$success - rpact[[test]]) < 4 * sqrt(a$success * (1 - a$success) / 2e4)), info = test)
    expect_equal(rowSums(a[paste0("select_", 1:3)]), c(1, 1), tolerance = 1e-8)
  }
  # Simulation in this package, with the futility bound
  d <- interim_design(selection_study())
  a <- selection_operating(d, 100, effects[1, ])
  s <- selection_simulate(d, 100, effects[1, ], nsim = 2e5, seed = 3)
  se <- function(p) 4 * sqrt(p * (1 - p) / 2e5)
  expect_lt(abs(a$success - s$success), se(a$success))
  expect_lt(abs(a$futility - s$futility), se(a$futility))
  expect_true(all(abs(unlist(a[paste0("select_", 1:3)]) - s$select) < se(s$select)))
  expect_true(all(abs(unlist(a[paste0("success_", 1:3)]) - s$success_k) < se(s$success_k)))
  expect_equal(a$expected, 4 * 50 + 2 * 50 * (1 - a$futility))
  expect_error(selection_operating(d, 100, c(0.2, 0.3)), "3 doses, the effects 2")
  expect_error(selection_operating(d, 1, effects[1, ]), "one of the stages has no participant")
})

test_that("sample_size() finds the smallest number that reaches the power", {
  study <- selection_study()
  n <- sample_size(study)
  expect_identical(n$per_arm, 93L)
  expect_identical(n$stage_per_arm, c(47L, 46L))
  expect_identical(n$evaluable, 280L)
  expect_identical(n$randomised_per_arm, c(53L, 52L))
  expect_identical(n$randomised, 316L)
  expect_identical(n$fixed_per_arm, 74L)
  d <- n$interim
  expect_gte(selection_operating(d, 93, c(2, 3, 4) / 7.5)$success, 0.9)
  expect_lt(selection_operating(d, 92, c(2, 3, 4) / 7.5)$success, 0.9)
  text <- sample_size_text(study)
  expect_match(text, "probability of selecting a dose and rejecting its null hypothesis is 90.3% if the differences from placebo are 2, 3 and 4 EASI points for 10 mg, 20 mg and 40 mg")
  expect_match(text, "53 per arm in the first stage and 52 per arm in the second (316 in total)", fixed = TRUE)
  expect_no_match(text, "\\[")
  # No note on multiplicity: the closed test handles it
  expect_identical(nrow(check_study(study)), 0L)
  # Open values keep their brackets
  open <- study
  open$sample_size$delta <- "[differences]"
  expect_true(is.na(sample_size(open)$per_arm))
  expect_match(sample_size_text(open), "[difference], [difference] and [difference] EASI points", fixed = TRUE)
  bad <- study
  bad$sample_size$delta <- list(2, 3)
  expect_error(sample_size(bad), "give delta for each of the 3 doses")
  bad <- study
  bad$arms <- bad$arms[3:4]
  expect_error(sample_size(bad), "at least two doses and a control")
  expect_true(any(grepl("two or more doses", check_study(bad)$message)))
  bad <- study
  bad$interim$test <- "simes"
  expect_error(interim_design(bad), "use dunnett or bonferroni")
  bad <- study
  bad$interim$information <- 1
  expect_error(interim_design(bad), "between 0 and 1")
})

test_that("the table of the plan gives the operating characteristics of several scenarios", {
  ft <- tlf_selection(selection_study())$body$dataset
  expect_identical(ft$scenario, c("No dose better than the control", "As assumed", "Half the assumed advantages",
                                  "All doses as good as the best", "Only the best dose better"))
  expect_identical(ft$advantage, c("0, 0, 0", "2, 3, 4", "1, 1.5, 2", "4, 4, 4", "0, 0, 4"))
  # Without an advantage: the familywise type I error, and each dose is the best with
  # probability 1/4, as is a stop for futility (all three z statistics below 0)
  expect_identical(ft$success[1], "2.5%")
  expect_identical(unlist(ft[1, c("select_1", "select_2", "select_3", "futility")], use.names = FALSE), rep("25.0%", 4))
  expect_identical(ft$success[2], "90.3%")
  # Expected participants: 4 x 47 in the first stage, 2 x 46 in the second if it goes on
  expect_identical(ft$expected[1:2], c("257", "280"))
  expect_false("futility" %in% names(tlf_selection(selection_study(futility = NULL))$body$dataset))
  open <- selection_study()
  open$sample_size$sd <- "[standard deviation]"
  sh <- tlf_selection(open)$body$dataset
  expect_true(all(sh$success == "XX%") && all(sh$expected == "XX"))
  expect_error(tlf_selection(selection_study(), effects = c(1, 2)), "one column of effects for each of the 3 doses")
})

test_that("selection_result() gives the closed test and the estimates of the selected dose", {
  d <- interim_design(selection_study())
  est1 <- c("10 mg" = -1.2, "20 mg" = -3.4, "40 mg" = -2.9)
  x <- selection_result(d, estimate1 = est1, se1 = c(1.5, 1.5, 1.5), estimate2 = -2.6, se2 = 1.55,
                        n1 = c(50, 50, 50, 50), n2 = c(47, 47))
  # Low values are better, so the z statistics change sign; 20 mg has the largest
  expect_equal(x$stage1$z, c(0.8, 3.4 / 1.5, 2.9 / 1.5))
  expect_identical(x$selected, "20 mg")
  ref <- selection_test(d, z1 = stats::setNames(-est1 / 1.5, names(est1)), z2 = 2.6 / 1.55, n1 = c(50, 50, 50, 50))
  expect_equal(x$p, ref$p)
  expect_identical(x$rejected, ref$rejected)
  # Both stages: the estimates weighted by their information
  w <- c(1 / 1.5^2, 1 / 1.55^2)
  expect_equal(x$estimates$estimate, c(-2.6, sum(w * c(-3.4, -2.6)) / sum(w)))
  expect_equal(x$estimates$se[2], 1 / sqrt(sum(w)))
  expect_equal(x$estimates$lower[1], -2.6 - stats::qnorm(0.975) * 1.55)
  expect_equal(x$estimates$n, c(47, 97))
  st <- tlf_selection_stages(x)$body$dataset
  expect_identical(st$decision, c("Not selected", "Selected", "Not selected", "-"))
  expect_identical(st$n, c("50 / 50", "50 / 50", "50 / 50", "47 / 47"))
  expect_identical(st$estimate[4], "\u22122.60")
  # Counts may come from table(), as in a report
  arm <- factor(rep(c("Placebo", "10 mg", "20 mg", "40 mg"), each = 50), c("Placebo", "10 mg", "20 mg", "40 mg"))
  counted <- selection_result(d, est1, c(1.5, 1.5, 1.5), -2.6, 1.55, n1 = table(arm), n2 = table(arm)[1:2] - 3)
  expect_identical(tlf_selection_stages(counted)$body$dataset$n, st$n)
  expect_equal(counted$estimates$n, x$estimates$n)
  ct <- tlf_closed_test(x)$body$dataset
  expect_identical(ct$doses, c("10 mg, 20 mg, 40 mg", "10 mg, 20 mg", "20 mg, 40 mg", "20 mg"))
  expect_identical(ct$rejected, rep("Yes", 4))
  se <- tlf_selected(x)$body$dataset
  expect_identical(se$p[1], fmt_p(x$p))
  expect_identical(se$interval[3], "\u22125.13 to \u22120.90")
  # Another dose than the best may go on
  y <- selection_result(d, est1, c(1.5, 1.5, 1.5), -2.6, 1.55, selected = "40 mg")
  expect_identical(y$selected, "40 mg")
  expect_identical(nrow(y$test), 4L)
  # A stop for futility leaves the first stage only
  z <- selection_result(d, estimate1 = c("10 mg" = 0.5, "20 mg" = 0.2, "40 mg" = 0.1), se1 = c(1.5, 1.5, 1.5))
  expect_true(z$stopped)
  expect_identical(tlf_selection_stages(z)$body$dataset$decision, c("-", "-", "Stop for futility"))
  expect_error(tlf_closed_test(z), "stopped at the interim analysis")
  expect_error(tlf_selected(z), "stopped at the interim analysis")
  expect_error(selection_result(d, est1, c(1.5, 1.5, 1.5), estimate2 = -2.6), "together")
  expect_error(selection_result(d, est1, c(1.5, 1.5, 1.5), -2.6, 1.55, n1 = c(50, 50, 50)), "n1 for the control and each dose")
})

test_that("the shells of the plan list the doses", {
  st <- tlf_selection_stages(doses = c("A", "B", "C"))$body$dataset
  expect_identical(st$dose, c("A", "B", "C", "[Selected dose]"))
  ct <- tlf_closed_test(doses = c("A", "B", "C"))$body$dataset
  expect_identical(ct$doses, c("[Selected dose], [other dose 1], [other dose 2]", "[Selected dose], [other dose 1]",
                               "[Selected dose], [other dose 2]", "[Selected dose]"))
  expect_identical(nrow(tlf_closed_test(doses = paste("Dose", 1:4))$body$dataset), 8L)
  expect_identical(tlf_selected()$body$dataset$estimate, c("-", "XX.XX", "XX.XX"))
})

test_that("the timing and the simulated data follow the design", {
  study <- selection_study()
  expect_identical(interim_timing_text(study, "sap"), paste(
    "The interim analysis is done when 47 participants in each of the 4 arms, 50% of the 93 planned per arm",
    "for the selected dose and the control, have a value of the primary endpoint."))
  set.seed(1)
  d <- example_trial_data(study)
  r <- d$adsl[d$adsl$RANDFL == "Y", ]
  # All arms in stage 1, 53 randomised in each; in stage 2 the dose with the largest assumed
  # advantage and placebo
  expect_identical(nrow(r), 316L)
  expect_identical(sum(r$STAGE == 1), 4L * 53L)
  expect_setequal(unique(r$TRT01P[r$STAGE == 1]), c("10 mg", "20 mg", "40 mg", "Placebo"))
  expect_setequal(unique(r$TRT01P[r$STAGE == 2]), c("40 mg", "Placebo"))
})
