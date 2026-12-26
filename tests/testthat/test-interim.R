# The reference values come from rpact 5.0.0: getDesignGroupSequential() with
# getDesignCharacteristics(), getDesignInverseNormal() with getAnalysisResults() and
# getFinalConfidenceInterval() (normal approximation), and getSimulationMeans(). One-sided
# alpha 0.025 and power 0.9 throughout.

study_with <- function(type = "group_sequential", information = 0.5, spending = "obf", futility = NULL, ...) {
  study <- read_study(example_study())
  study$interim <- c(list(type = type, information = information, spending = spending, futility = futility), list(...))
  # The planned number of the example is that of a single analysis
  study$sample_size$planned <- NULL
  study
}

test_that("the bounds, the inflation factor and the expected numbers are those of rpact", {
  ref <- list(
    list(t = 0.5, spending = "obf", upper = c(2.96259, 1.96860), inflation = 1.00342, asn1 = 0.87673, asn0 = 1.00265),
    list(t = c(1, 2) / 3, spending = "obf", upper = c(3.71030, 2.51143, 1.99305), inflation = 1.01185, asn1 = 0.81147, asn0 = 1.00978),
    list(t = c(1, 2) / 3, spending = "pocock", upper = c(2.27943, 2.29491, 2.29594), inflation = 1.15422, asn1 = 0.72116, asn0 = 1.14252),
    list(t = c(0.3, 0.6), spending = "hsd", upper = c(3.06670, 2.65498, 1.99212), inflation = 1.01310, asn1 = 0.79770, asn0 = 1.01088),
    list(t = c(0.25, 0.5, 0.75), spending = "obf", upper = c(4.33263, 2.96313, 2.35904, 2.01409), inflation = 1.01828,
         asn1 = 0.77730, asn0 = 1.01543))
  for (r in ref) {
    d <- interim_design(study_with(information = r$t, spending = r$spending, gamma = -4))
    where <- paste(r$spending, paste(round(r$t, 2), collapse = ", "))
    expect_equal(d$upper, r$upper, tolerance = 1e-5, info = where)
    expect_equal(d$inflation, r$inflation, tolerance = 1e-5, info = where)
    expect_equal(d$h1$expected * d$inflation, r$asn1, tolerance = 1e-5, info = where)
    expect_equal(d$h0$expected * d$inflation, r$asn0, tolerance = 1e-5, info = where)
    expect_equal(d$h0$reject, 0.025, tolerance = 1e-8, info = where)
    expect_equal(d$h1$reject, 0.9, tolerance = 1e-8, info = where)
    expect_equal(d$t, c(r$t, 1))
  }
})

test_that("a futility bound is non-binding: the efficacy bounds stay, the power counts on it", {
  d <- interim_design(study_with(futility = 0))
  expect_equal(d$upper, c(2.96259, 1.96860), tolerance = 1e-5)
  expect_equal(d$lower, c(0, -Inf))
  expect_equal(d$inflation, 1.01160, tolerance = 1e-5)
  expect_equal(d$h1$futility[1], 0.01057, tolerance = 1e-3)
  expect_equal(d$h1$expected * d$inflation, 0.87701, tolerance = 1e-5)
  expect_equal(d$h0$expected * d$inflation, 0.75793, tolerance = 1e-5)
  # Without the stop for futility the level is exactly alpha; with it, less
  expect_lt(d$h0$reject, 0.025)
})

test_that("the final analysis gives the p-value, estimate and intervals of rpact", {
  d <- interim_design(study_with("adaptive", futility = NULL, conditional_power = 0.9, promising = 0, max_increase = 3))
  # Stage 1: 50 per group with SD 1, so information 25; stage 2: 50 or 80 per group
  cases <- list(
    list(means = c(0.30, 0.25), n2 = 50, p = 0.02640, est = 0.27444, ci = c(-0.00332, 0.55182), rci = c(-0.00340, 0.55340), rejected = FALSE),
    list(means = c(0.30, 0.25), n2 = 80, p = 0.01534, est = 0.27161, ci = c(0.02546, 0.51668), rci = c(0.02624, 0.51791), rejected = TRUE),
    list(means = c(0.15, 0.40), n2 = 80, p = 0.01098, est = 0.28896, ci = c(0.04223, 0.53416), rci = c(0.04378, 0.53546), rejected = TRUE))
  for (cs in cases) {
    i2 <- cs$n2 / 2
    x <- interim_inference(d, z = cs$means * sqrt(c(25, i2)), info = c(25, i2))
    where <- paste(cs$means, collapse = "/")
    expect_identical(x$stage, 2L)
    expect_identical(x$rejected, cs$rejected)
    expect_equal(x$p, cs$p, tolerance = 1e-3, info = where)
    expect_equal(x$estimate, cs$est, tolerance = 1e-4, info = where)
    expect_equal(c(x$lower, x$upper), cs$ci, tolerance = 1e-4, info = where)
    expect_equal(x$rci, cs$rci, tolerance = 1e-4, info = where)
    # The estimate from all data, without adjustment
    expect_equal(x$naive, sum(cs$means * c(25, i2)) / (25 + i2))
  }
  # A stop for efficacy at the interim analysis
  x <- interim_inference(d, z = 0.62 * 5, info = 25)
  expect_identical(x$stage, 1L)
  expect_true(x$rejected)
  expect_equal(x$p, 1 - pnorm(3.1))
  expect_equal(x$estimate, 0.62, tolerance = 1e-8)
  expect_equal(c(x$lower, x$upper), c(0.22801, 1.01199), tolerance = 1e-4)
  expect_equal(x$rci, c(0.02748, 1.21252), tolerance = 1e-4)
})

test_that("conditional power and the new size of the second stage follow the rule", {
  d <- interim_design(study_with("adaptive", conditional_power = 0.9, promising = 0.3, max_increase = 2))
  expect_equal(conditional_power(d, 0.2 * 5, theta = 0.3, info2 = 25), 0.38820, tolerance = 1e-4)
  # Below the promising zone, in it, above it, and stopped
  cp <- function(z1) conditional_power(d, z1, z1 / 5, 25)
  z1 <- c(0.5, 1.4, 1.75, 2.5, 3.1)
  size <- interim_size(d, z1, info1 = 25, info2 = 25)
  expect_lt(cp(0.5), 0.3)
  expect_equal(size[1], 25)
  expect_true(cp(1.75) > 0.3 && cp(1.75) < 0.9)
  # In the zone the new size reaches the target unless it is capped at twice the plan
  expect_equal(conditional_power(d, 1.75, 1.75 / 5, size[3]), 0.9, tolerance = 1e-8)
  expect_equal(size[2], 50)
  expect_gt(cp(2.5), 0.9)
  expect_equal(size[4:5], c(25, 25))
  # A group sequential design keeps the plan
  g <- interim_design(study_with())
  expect_equal(interim_size(g, z1, 25, 25), rep(25, 5))
})

test_that("the simulation agrees with that of rpact within its error", {
  d <- interim_design(study_with("adaptive", conditional_power = 0.9, promising = 0, max_increase = 3))
  # 100 per arm planned, stage 2 between its plan and 3 times the plan; rpact with 20 000 runs
  x <- interim_simulation(d, n = 100, unit = 1 / 2, effects = c(0, 0.25, 0.4), nsim = 20000, seed = 3)
  expect_equal(x$effect, c(0, 0.25, 0.4))
  expect_true(all(abs(x$reject - c(0.0249, 0.6252, 0.9452)) < c(0.006, 0.02, 0.01)))
  expect_true(all(abs(x$expected_n - c(195.1, 165.2, 130.4)) < 2))
  # Stage 1 has 50 per arm, stage 2 at most 3 times 50
  expect_true(all(x$largest_n <= 200))
  expect_equal(x$largest_n[1], 200)
  # With no change of the size it is the group sequential design
  g <- interim_design(study_with())
  y <- interim_simulation(g, n = 100, unit = 1 / 2, effects = 0.25, nsim = 20000, seed = 3)
  exact <- gs_probabilities(g, 0.25 * sqrt(50))$reject
  expect_lt(abs(y$reject - exact), 4 * sqrt(exact * (1 - exact) / 20000))
  expect_equal(y$larger, 0)
})

test_that("the sample size is the number of a single analysis times the inflation factor", {
  study <- study_with("adaptive", spending = "pocock", futility = 0, conditional_power = 0.9, promising = 0.3, max_increase = 2)
  d <- interim_design(study)
  n <- sample_size(study)
  fixed <- stats::power.t.test(delta = 4, sd = 7.5, power = 0.9)$n
  expect_identical(n$fixed_per_arm, as.integer(ceiling(fixed)))
  expect_identical(n$per_arm, as.integer(ceiling(fixed * d$inflation - 1e-6)))
  expect_identical(n$looks_per_arm, as.integer(ceiling(c(0.5, 1) * n$per_arm - 1e-6)))
  expect_identical(n$largest_per_arm, n$looks_per_arm[1] + as.integer(ceiling(2 * (n$per_arm - n$looks_per_arm[1]) - 1e-6)))
  expect_identical(n$randomised, as.integer(ceiling(n$per_arm / 0.9 - 1e-9) * 2))
  expect_equal(unname(n$expected_per_arm), c(d$h0$expected, d$h1$expected) * n$per_arm)
  text <- sample_size_text(study, "sap")
  for (s in c(paste("would need", n$fixed_per_arm, "evaluable participants per arm"), "Pocock type",
              paste0(fmt_num(d$inflation, 3), " times"), paste(n$per_arm, "evaluable participants per arm"),
              "below 0. This bound is non-binding", "at least 30% but below 90%", "up to 2 times its planned size",
              paste("at most", n$largest_per_arm, "evaluable participants per arm"), "inverse normal method",
              paste0(n$largest_randomised / 2, " per arm (", n$largest_randomised, " in total)"))) {
    expect_match(text, s, fixed = TRUE)
  }
  expect_no_match(text, "[", fixed = TRUE)
  # A group sequential trial with two interim analyses
  g <- study_with(information = c(0.4, 0.7))
  text <- sample_size_text(g, "sap")
  expect_match(text, "2 interim analyses, when 40% and 70% of the participants", fixed = TRUE)
  expect_no_match(text, "futility|enlarged")
})

test_that("open settings leave placeholders, and wrong ones stop with a message", {
  open <- study_with(information = "[share, for example 0.5]", futility = "[z value, for example 0]")
  d <- interim_design(open)
  expect_true(is.na(d$inflation))
  n <- sample_size(open)
  expect_true(is.na(n$per_arm))
  expect_match(sample_size_text(open, "sap"), "[share]", fixed = TRUE)
  expect_null(interim_design(read_study(example_study())))
  expect_error(interim_design(study_with(type = "sequential")), "use group_sequential, adaptive or none")
  expect_error(interim_design(study_with(spending = "linear")), "use obf, pocock or hsd")
  expect_error(interim_design(study_with(information = 1.2)), "must rise between 0 and 1")
  expect_error(interim_design(study_with(information = c(0.6, 0.3))), "must rise between 0 and 1")
  expect_error(interim_design(study_with("adaptive", information = c(0.3, 0.6))), "one interim analysis")
  expect_error(interim_design(study_with(futility = c(0, 0.5))), "one futility bound")
  x <- check_study(study_with("adaptive", conditional_power = 0.9, promising = 0.95, max_increase = 0.5))
  expect_true(any(grepl("promising is at least 0 and below conditional_power", x$message)))
  expect_true(any(grepl("max_increase is 1 or more", x$message)))
  x <- check_study(study_with(spending = "linear"))
  expect_true(any(x$where == "interim" & grepl("use obf, pocock or hsd", x$message)))
  bad <- study_with()
  bad$comparison <- "noninferiority"
  bad$sample_size$margin <- -2
  bad$sample_size$alpha <- 0.025
  bad$sample_size$sides <- 1
  x <- check_study(bad)
  expect_true(any(x$where == "interim" & grepl("a test of superiority", x$message)))
  expect_error(sample_size(bad), "an interim analysis is covered for two arms")
  expect_equal(nrow(check_study(study_with("adaptive", futility = 0, conditional_power = 0.9, promising = 0.3, max_increase = 2))), 0)
})

test_that("design = \"adaptive\" or \"group_sequential\" makes a parallel trial with an interim section", {
  dir <- withr::local_tempdir()
  for (design in c("group_sequential", "adaptive")) {
    path <- file.path(dir, design)
    suppressMessages(create_trial(path, design = design, documents = "sap"))
    study <- read_study(file.path(path, "study.yml"))
    expect_identical(study$design, "parallel")
    expect_identical(study$interim$type, design)
    expect_identical(design_name(study), design)
    expect_identical(is.null(study$interim$max_increase), design == "group_sequential")
    expect_false(any(check_study(study)$level == "error"), info = design)
    # The next document comes from the folder, with the same design
    suppressMessages(use_report(path))
    expect_error(use_protocol(path, design = "parallel"), paste("has design =", design))
  }
  expect_error(template_options(endpoint = "time_to_event", interim = "adaptive"), "interim analyses is written for two arms")
  expect_error(template_options(comparison = "noninferiority", interim = "group_sequential"), "a test of superiority")
  expect_error(create_trial(file.path(dir, "y"), design = "group_sequential", example = TRUE), "design = \"adaptive\"")
  expect_false(dir.exists(file.path(dir, "y")))
})
