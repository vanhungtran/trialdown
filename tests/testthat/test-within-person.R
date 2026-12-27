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
  # As read_study() gives it: text
  expect_identical(check_study(within_study(correlation = "0.6"))$message, character())
  expect_match(check_study(within_study(correlation = "1"))$message, "between -1 and 1", all = FALSE)
  file <- withr::local_tempfile(fileext = ".yml")
  yaml::write_yaml(unclass(within_study()), file)
  expect_identical(check_study(read_study(file))$message, character())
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

test_that("its simulated data have both sites of each participant, correlated", {
  study <- within_study()
  d <- example_trial_data(study, seed = 11)
  alloc <- within_allocations(study)
  expect_identical(alloc$sites, c("Left", "Right"))
  expect_setequal(unique(stats::na.omit(d$adsl$TRTSEQP)), alloc$label)
  # One treatment record per site, both arms in every participant
  expect_true(all(table(d$adtrt$USUBJID) == 2))
  expect_true(all(tapply(d$adtrt$TRTP, d$adtrt$USUBJID, function(x) length(unique(x))) == 2))
  last <- subset(d$adeff, AVISIT == "Week 4")
  wide <- reshape(last[c("USUBJID", "TRTP", "CHG")], idvar = "USUBJID", timevar = "TRTP", direction = "wide")
  wide <- stats::na.omit(wide)
  expect_gt(nrow(wide), 20)
  expect_gt(stats::cor(wide[[2]], wide[[3]]), 0.2)
  # The adverse events: reactions at a site carry the site and its treatment
  expect_true(all(c("TRTSEQP", "AELOC") %in% names(d$adae)))
  at <- startsWith(d$adae$AEDECOD, "Application site")
  expect_true(all(d$adae$AELOC[at] %in% alloc$sites))
  expect_true(all(is.na(d$adae$TRTA[!at])))
  expect_true(all(d$adae$TRTA[at] %in% arm_labels(study)))
  # Both sites are treated on the same days
  expect_true(all(tapply(d$adex$TRTDURD, d$adex$USUBJID, function(x) length(unique(x))) == 1))
  expect_no_warning(said <- check_trial_data(d, study))
  expect_identical(said, character())
})

test_that("its schema shows the two allocations and the two sites", {
  study <- within_study()
  p <- fig_schema(study)
  expect_s3_class(p, "ggplot")
  words <- unlist(lapply(p$layers, function(l) as.character(l$data$label %||% character())))
  expect_true(all(c("Left", "Right") %in% words))
  expect_true(any(grepl("both sites|two sites", unlist(p$labels), ignore.case = TRUE)) ||
              any(grepl("two sites", words)))
  d <- example_trial_data(study, seed = 11)
  expect_s3_class(fig_flow(d$adsl, arm = "TRTSEQP", study = study), "ggplot")
  expect_s3_class(fig_flow(study = study), "ggplot")
})

test_that("the finished example DEMO-11 is a within-person trial that check_study() passes", {
  study <- read_study(example_study("within_person"))
  expect_identical(study$id, "DEMO-11")
  expect_true(is_within_person(study))
  expect_identical(check_study(study)$message, character())
  expect_identical(sample_size(study)$randomised, 30L)
  expect_identical(within_allocations(study)$label, c("Product Z left, vehicle right", "Vehicle left, Product Z right"))
})
