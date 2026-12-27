equivalence_study <- function(margin = 15, type = "continuous", ...) {
  study <- read_study(example_study())
  study$comparison <- "equivalence"
  study$primary_endpoint <- type
  study$sample_size <- utils::modifyList(list(type = type, margin = margin, alpha = 0.025, power = 0.9, sd = 40, delta = 0,
                                              dropout = 0.1, unit = "points"), list(...))
  study
}

test_that("the equivalence range comes from one margin or from two", {
  expect_identical(equivalence_limits(equivalence_study(15)), c(-15, 15))
  expect_identical(equivalence_limits(equivalence_study(-15)), c(-15, 15))
  expect_identical(equivalence_limits(equivalence_study(list(2, -2.5))), c(-2.5, 2))
  expect_equal(equivalence_limits(equivalence_study("10%", "binary")), c(-0.1, 0.1))
  expect_equal(equivalence_limits(equivalence_study(0.1, "binary")), c(-0.1, 0.1))
  expect_identical(equivalence_limits(equivalence_study("[margin]")), c(NA_real_, NA_real_))
  expect_error(equivalence_limits(equivalence_study(list(1, 2))), "has to contain 0")
  expect_identical(equivalence_label(equivalence_study(list(-2.5, 2))), "\u22122.5 to 2 points")
  expect_identical(equivalence_label(equivalence_study("10%", "binary")), "\u221210 to 10 percentage points")
})

test_that("the power of the two one-sided tests is exact for means", {
  # PowerTOST 1.5.7: power.TOST(alpha, logscale = FALSE, theta1, theta2, theta0, CV = sd, n = total,
  #                             design = "parallel", method = "exact")
  p <- function(n, sd, delta, lim, alpha) equivalence_power(n, "continuous", list(sd = sd, delta = delta, alpha = alpha), lim)
  expect_equal(p(150, 40, 0, c(-15, 15), 0.025), 0.7984498, tolerance = 1e-6)
  expect_equal(p(200, 40, 3, c(-15, 15), 0.025), 0.8434318, tolerance = 1e-6)
  expect_equal(p(200, 5.95, 0, c(-2.5, 2), 0.05), 0.9510470, tolerance = 1e-6)
  expect_equal(p(60, 1, 0.1, c(-0.5, 0.5), 0.05), 0.6507957, tolerance = 1e-6)
})

test_that("sample_size() finds the smallest number per arm", {
  # PowerTOST 1.5.7: sampleN.TOST(alpha = 0.025, targetpower = 0.9, logscale = FALSE, theta1 = -15,
  #                               theta2 = 15, CV = 40, design = "parallel") gives 372 in all, power 0.9004425
  n <- sample_size(equivalence_study())
  expect_identical(n$per_arm, 186L)
  expect_equal(n$reached, 0.9004425, tolerance = 1e-6)
  expect_identical(n$randomised, 414L)
  expect_true(n$equivalence)
  # Two proportions of 0.7 and a range of 15 percentage points: (1.96 + 1.645)^2 * 0.42 / 0.15^2 = 242.6
  b <- sample_size(equivalence_study("15%", "binary", sd = NULL, delta = NULL, p_control = 0.7, p_test = 0.7))
  expect_identical(b$per_arm, 243L)
  expect_error(sample_size(equivalence_study(delta = 20)), "outside the equivalence range")
  study <- equivalence_study()
  study$design <- "crossover"
  expect_error(sample_size(study), "parallel groups")
})

test_that("the texts state the range, the tests and the interval", {
  study <- equivalence_study()
  text <- sample_size_text(study)
  expect_match(text, "With 186 evaluable participants per arm, two one-sided tests, each at the 2.5% level", fixed = TRUE)
  expect_match(text, "two-sided 95% confidence interval of the difference lies inside the equivalence range of \u221215 to 15 points",
               fixed = TRUE)
  expect_match(text, "207 per arm (414 in total)", fixed = TRUE)
  expect_match(equivalence_text(study), "two-sided 95% confidence interval", fixed = TRUE)
  expect_match(equivalence_text(equivalence_study(alpha = 0.05)), "90% confidence interval .* level of 5%")
  open <- equivalence_study("[margin]")
  expect_match(sample_size_text(open), "[equivalence range]", fixed = TRUE)
})

test_that("equivalence is offered for two arms in parallel groups only", {
  expect_true(template_options("parallel", comparison = "equivalence")$equivalence)
  expect_error(template_options("crossover", comparison = "equivalence"), "parallel groups")
  expect_error(template_options("parallel", endpoint = "time_to_event", comparison = "equivalence"), "parallel groups")
  expect_error(template_options("parallel", endpoint = "binary", comparison = "equivalence"), "continuous")
  expect_error(template_options("parallel", comparison = "equivalence", cluster = TRUE, multicentre = FALSE), "without clusters")
  expect_identical(check_study(equivalence_study())$message[check_study(equivalence_study())$field == "sample_size"], character())
})

test_that("tlf_effect() prints the equivalence range", {
  read_study(example_study())
  x <- data.frame(arm = "Product X", estimate = 1.2, lower = -6.1, upper = 8.5)
  text <- unlist(tlf_effect(contrasts = x, margin = c(-15, 15))$body$dataset)
  expect_true("Equivalence range" %in% text)
  expect_match(text, "^[-\u2212]15.00 to 15.00$", all = FALSE)
  shell <- unlist(tlf_effect(margin = c(NA, NA))$body$dataset)
  expect_true("Equivalence range" %in% shell)
  expect_false("Non-inferiority margin" %in% shell)
})

test_that("the tipping point of an equivalence trial looks in both directions", {
  read_study(example_study())
  x <- data.frame(arm = "Product X", shift = seq(-6, 6, 2), estimate = c(-9, -6, -3, 0, 3, 6, 9),
                  se = 1, df = 100, lower = c(-15, -12, -9, -6, -3, 0, 3), upper = c(-3, 0, 3, 6, 9, 12, 15),
                  p = 0.5)
  note <- function(...) paste(flextable::information_data_chunk(tlf_tipping(x, ...))$txt, collapse = " ")
  expect_match(note(margin = c(-10, 10)), "With positive shifts, the confidence interval first reaches a limit of the equivalence range at a shift of 4", fixed = TRUE)
  expect_match(note(margin = c(-10, 10)), "with negative shifts, the confidence interval first reaches a limit of the equivalence range at a shift of \u22124", fixed = TRUE)
  expect_match(note(margin = c(-20, 20)), "stays inside the equivalence range for all shifts shown", fixed = TRUE)
  expect_match(note(margin = c(NA, NA)), "[Shifts at which the confidence interval first reaches a limit of the equivalence range]", fixed = TRUE)
  up <- x[x$shift >= 0, ]
  expect_match(note(margin = c(-10, 10)), "With positive", fixed = TRUE)
  expect_match(paste(flextable::information_data_chunk(tlf_tipping(up, margin = c(-10, 10)))$txt, collapse = " "),
               "The confidence interval first reaches a limit of the equivalence range at a shift of 4", fixed = TRUE)
})

test_that("shifts of both signs give no warning about their sign", {
  set.seed(5)
  d <- data.frame(TRTP = factor(rep(c("Vehicle", "Product X"), each = 40), c("Vehicle", "Product X")), BASE = rnorm(80, 20, 4))
  d$CHG <- -0.5 * d$BASE + rnorm(80, 0, 3)
  d$CHG[c(3, 45, 60)] <- NA
  expect_no_warning(x <- tipping_point(d, CHG ~ TRTP + BASE, control = "Vehicle", shifts = seq(-4, 4, 2), imputations = 5))
  expect_identical(sort(unique(x$shift)), seq(-4, 4, 2))
})

test_that("fig_forest() draws no limits for an equivalence range not yet known", {
  read_study(example_study())
  x <- data.frame(label = c("Primary analysis", "Per-protocol set"), estimate = c(1, 2), lower = c(-3, -2), upper = c(5, 6))
  expect_no_error(fig_forest(x, margin = c(NA, NA)))
  expect_no_error(fig_forest(x, margin = c(-15, 15)))
})

test_that("the study file of the equivalence example is found by its name", {
  study <- read_study(example_study("equivalence"))
  expect_identical(study$id, "DEMO-10")
  expect_true(is_equivalence(study))
})
