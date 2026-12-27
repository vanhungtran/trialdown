within_study <- function(...) {
  study <- read_study(example_study("crossover"))
  study$design <- "within_person"
  study$sequences <- study$washout <- NULL
  study$sample_size <- utils::modifyList(list(type = "continuous", delta = 1.5, sd = 2.5, correlation = 0.6, unit = "points",
                                              alpha = 0.05, power = 0.90, dropout = 0.10), list(...))
  study
}

test_that("a within-person trial has two treatments and a continuous endpoint", {
  o <- template_options(design = "within_person")
  expect_true(o$comparative)
  expect_identical(o$endpoint, "continuous")
  expect_identical(template_options(design = "within_person", comparison = "noninferiority")$comparison, "noninferiority")
  expect_error(template_options(design = "within_person", endpoint = "binary"), "continuous")
  expect_error(template_options(design = "within_person", comparison = "equivalence"), "parallel groups")
  expect_error(template_options(design = "within_person", cluster = TRUE, multicentre = FALSE), "clusters")
  expect_error(template_options(design = "within_person", interim = "adaptive"), "interim")

  study <- within_study()
  expect_true(is_within_person(study))
  expect_identical(check_study(study)$message, character())
  three <- study
  three$arms <- c(three$arms, three$arms[1])
  expect_match(check_study(three)$message, "two treatments", all = FALSE)
  wrong <- within_study(correlation = 1.2)
  expect_match(check_study(wrong)$message, "between -1 and 1", all = FALSE)
})

test_that("its sample size is that of a paired t-test with the correlation between the two sites", {
  s <- sample_size(within_study())
  sd_d <- 2.5 * sqrt(2 * (1 - 0.6))
  n <- ceiling(stats::power.t.test(delta = 1.5, sd = sd_d, power = 0.9, type = "paired")$n - 1e-6)
  expect_equal(s$sd, sd_d)
  expect_identical(s$evaluable, as.integer(ceiling(n / 2) * 2))
  expect_identical(s$randomised, as.integer(ceiling(n / 0.9 / 2 - 1e-9) * 2))
  text <- sample_size_text(within_study())
  expect_match(text, "paired t-test", fixed = TRUE)
  expect_match(text, "standard deviation at one site is 2.5 points and the correlation between the two sites of a participant 0.6",
               fixed = TRUE)
  expect_match(text, paste0("within-participant differences is ", format(signif(sd_d, 3)), " points"), fixed = TRUE)

  # Without a correlation, sd is that of the differences
  study <- within_study()
  study$sample_size$correlation <- NULL
  expect_equal(sample_size(study)$sd, 2.5)
  expect_match(sample_size_text(study), "standard deviation of the within-participant differences is 2.5 points", fixed = TRUE)
  expect_error(sample_size(within_study(correlation = -1)), "between -1 and 1")
})
