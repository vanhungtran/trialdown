factorial_study <- function() read_study(example_study("factorial"))

# A balanced trial: the same number of participants in each arm and centre
balanced_data <- function(study, per_cell = 40, seed = 3) {
  set.seed(seed)
  arms <- arm_labels(study)
  d <- data.frame(TRTP = rep(arms, each = per_cell), SITEID = rep(c("01", "02"), length.out = 4 * per_cell),
                  BASE = round(rnorm(4 * per_cell, 14, 3), 1))
  d <- factorial_data(d, study = study)
  shift <- c(0, -4, -3, -6)[match(d$TRTP, arms)]
  d$CHG <- shift - 0.2 * (d$BASE - 14) + rnorm(nrow(d), 0, 7.5)
  d
}

test_that("a factorial trial is a parallel trial with two factors", {
  study <- factorial_study()
  expect_identical(study$design, "parallel")
  expect_identical(design_name(study), "factorial")
  expect_identical(nrow(check_study(study)), 0L)
  expect_true(template_options(factorial = TRUE)$factorial)
  expect_false(template_options()$factorial)
  expect_identical(example_name(template_options(factorial = TRUE)), "factorial")
  for (args in list(list(endpoint = "binary"), list(comparison = "noninferiority"), list(interim = "adaptive"),
                    list(cluster = TRUE, multicentre = FALSE), list(product = "device"))) {
    expect_error(do.call(template_options, c(args, factorial = TRUE)), "written for a drug in parallel groups")
  }
  expect_output(print(study), "parallel, 2 x 2 factorial")
})

test_that("check_study() finds factors and arms that do not fit", {
  study <- factorial_study()
  bad <- study
  bad$arms[[4]]$receives <- list("CREAM")
  expect_true(any(check_study(bad)$where == "factors" & grepl("each combination once", check_study(bad)$message)))
  bad <- study
  bad$arms[[2]]$receives <- list("CREME")
  expect_true(any(grepl("receives CREME, which is not an id", check_study(bad)$message)))
  bad <- study
  bad$arms[[1]]$control <- NULL
  bad$arms[[4]]$control <- TRUE
  expect_true(any(grepl("receives neither treatment is the control", check_study(bad)$message)))
  bad <- study
  bad$arms <- bad$arms[1:3]
  expect_true(any(grepl("four arms", check_study(bad)$message)))
  bad <- study
  bad$factors[[2]]$id <- "CREAM"
  expect_true(any(grepl("different ids", check_study(bad)$message)))
  bad <- study
  bad$factors[[1]]$id <- "the cream"
  expect_error(study_factors(bad), "name of a column")
  bad <- study
  bad$comparison <- "noninferiority"
  bad$sample_size$margin <- 2
  expect_true(any(grepl("a factorial trial is written for parallel groups", check_study(bad)$message)))
  # Two primary objectives and three comparisons with the control give no note
  expect_false(any(check_study(study)$where %in% c("arms", "objectives")))
})

test_that("the sample size is that of the larger of the two comparisons at the margins", {
  study <- factorial_study()
  n <- sample_size(study)
  each <- vapply(c(4, 3), function(d) power.t.test(delta = d, sd = 7.5, power = 0.9)$n, 0)
  expect_identical(n$per_group_needed, as.integer(ceiling(each)))
  expect_identical(n$per_arm, as.integer(ceiling(ceiling(max(each)) / 2)))
  expect_identical(n$evaluable, 4L * n$per_arm)
  expect_identical(n$randomised, 4L * as.integer(ceiling(n$per_arm / 0.9)))
  expect_identical(n$randomised, 300L)
  expect_equal(n$power_each, vapply(c(4, 3), function(d) power.t.test(n = 2 * n$per_arm, delta = d, sd = 7.5)$power, 0))
  # The interaction has twice the standard error of a margin: a power of about 1/3 for 3 points
  z <- 3 / (2 * 7.5 / sqrt(n$per_arm))
  expect_equal(n$interaction_power, pnorm(z - qnorm(0.975)), tolerance = 0.01)
  text <- sample_size_text(study)
  expect_match(text, "75 and 133 evaluable participants per level")
  expect_match(text, "With 67 evaluable participants in each of the 4 arms \\(268 in all\\)")
  expect_match(text, "75 per arm \\(300 in total\\) are to be randomised")
  bad <- study
  bad$sample_size$delta <- list(4)
  expect_error(sample_size(bad), "give delta for each of the 2 treatments")
  bad$sample_size$delta <- list("[advantage]", "[advantage]")
  expect_true(is.na(sample_size(bad)$evaluable))
  expect_match(sample_size_text(bad), "[number] evaluable participants in each of the 4 arms", fixed = TRUE)
})

test_that("factorial_effects() gives the margins, the interaction and the cells of the models", {
  study <- factorial_study()
  d <- balanced_data(study)
  fit <- lm(CHG ~ CREAM + TABLET + SITEID + BASE, data = d)
  x <- factorial_effects(fit, study = study)
  e <- x$effects
  expect_identical(e$type, c("margin", "within", "within", "margin", "within", "within", "interaction"))
  b <- coef(fit)
  expect_equal(e$estimate[e$type == "margin"], unname(b[c("CREAMProduct Z cream", "TABLETProduct V tablets")]))
  expect_equal(e$se[1], unname(sqrt(diag(vcov(fit)))["CREAMProduct Z cream"]))
  both <- lm(CHG ~ CREAM * TABLET + SITEID + BASE, data = d)
  b2 <- coef(both)
  ab <- "CREAMProduct Z cream:TABLETProduct V tablets"
  expect_equal(e$estimate[7], unname(b2[ab]))
  expect_equal(e$se[7], unname(sqrt(diag(vcov(both)))[ab]))
  expect_equal(e$estimate[2], unname(b2["CREAMProduct Z cream"]))
  expect_equal(e$estimate[3], unname(b2["CREAMProduct Z cream"] + b2[ab]))
  expect_equal(e$estimate[5], unname(b2["TABLETProduct V tablets"]))
  expect_equal(e$estimate[6], unname(b2["TABLETProduct V tablets"] + b2[ab]))
  # In a balanced trial the interaction has twice the standard error of a margin
  expect_equal(e$se[7] / x$effects$se[1], 2, tolerance = 0.03)
  expect_identical(e$n, c(160L, 80L, 80L, 160L, 80L, 80L, 160L))
  # The cells are the arms of the model with four arms
  d$TRTP <- factor(d$TRTP, arm_labels(study))
  four <- arm_means(lm(CHG ~ TRTP + SITEID + BASE, data = d), "TRTP", control = control_arm(study))
  expect_equal(x$cells$mean, four$means$mean[match(x$cells$arm, four$means$arm)])
  expect_equal(x$cells$se, four$means$se[match(x$cells$arm, four$means$arm)])
  expect_identical(x$cells$arm, arm_labels(study))
  expect_equal(x$margins$mean[2] - x$margins$mean[1], e$estimate[1])
  # Wrong models
  expect_error(factorial_effects(lm(CHG ~ CREAM + SITEID, data = d), study = study), "both treatments as terms")
  expect_error(factorial_effects(both, study = study), "without the interaction")
  d$CREAM <- as.character(d$CREAM)
  expect_error(factorial_effects(lm(CHG ~ CREAM + TABLET, data = d), study = study), "make it with factorial_data")
  expect_error(factorial_data(data.frame(TRTP = "Cream alone"), study = study), "not in study.yml: Cream alone")
})

test_that("the tables and the figure have shells and results", {
  study <- factorial_study()
  x <- factorial_effects(lm(CHG ~ CREAM + TABLET + BASE, data = balanced_data(study)), study = study)
  ft <- tlf_factorial(x, study = study)
  shell <- tlf_factorial(study = study)
  expect_identical(ft$body$dataset$label, shell$body$dataset$label)
  expect_identical(ft$body$dataset$label[c(1, 5, 9)],
                   c("Product Z cream minus vehicle cream", "Product V tablets minus placebo tablets", "Interaction"))
  expect_true(all(grepl("XX.XX", shell$body$dataset$v2[c(2:4, 6:8, 10)], fixed = TRUE)))
  cells <- tlf_cells(x, study = study)
  expect_identical(cells$body$dataset$label[c(1, 5, 9)], c("Placebo tablets", "Product V tablets", "Both levels"))
  expect_identical(nrow(tlf_cells(study = study)$body$dataset), 12L)
  expect_s3_class(fig_factorial(x, study = study), "ggplot")
  expect_s3_class(fig_factorial(study = study), "ggplot")
})

test_that("the simulated arms differ by the sum of the advantages of their treatments", {
  study <- factorial_study()
  set.seed(11)
  d <- example_trial_data(study)$adeff
  d <- factorial_data(d[d$AVISIT == "Week 12" & d$RESCFL != "Y", ], study = study)
  fit <- lm(CHG ~ CREAM * TABLET + BASE, data = d)
  # Advantages of 4 and 3 points and no interaction, within the noise of 300 participants
  expect_lt(abs(coef(fit)[["CREAMProduct Z cream"]] + 4 * 0.9), 2.5)
  expect_lt(abs(coef(fit)[["TABLETProduct V tablets"]] + 3 * 0.9), 2.5)
  expect_lt(abs(coef(fit)[["CREAMProduct Z cream:TABLETProduct V tablets"]]), 3)
})
