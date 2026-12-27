# A randomised withdrawal from the parallel example: time to relapse, open run-in
rw_study <- function(...) {
  s <- read_study(example_study("parallel"))
  s$primary_endpoint <- "time_to_event"
  s$run_in <- list(treatment = "Product W 100 mg once daily, open label", duration = "12 weeks",
                   criterion = "A response at weeks 8 and 12")
  s$sample_size <- list(type = "time_to_event", hazard_ratio = 0.244, event_control = 0.8, alpha = 0.05,
                        power = 0.9, dropout = 0.1, share_randomised = 0.6)
  given <- list(...)
  for (k in names(given)) s[[k]] <- given[[k]]
  s
}

test_that("design = \"withdrawal\" is a parallel trial with a run-in and the time to relapse", {
  o <- template_options("parallel", withdrawal = TRUE)
  expect_true(o$withdrawal)
  expect_identical(o$endpoint, "time_to_event")
  expect_identical(template_options("parallel", withdrawal = TRUE, endpoint = "binary")$endpoint, "binary")
  expect_false(template_options("parallel")$withdrawal)
  expect_error(template_options("parallel", withdrawal = TRUE, endpoint = "continuous"), "randomised withdrawal")
  expect_error(template_options("parallel", product = "device", withdrawal = TRUE), "randomised withdrawal")
  expect_error(template_options("parallel", withdrawal = TRUE, cluster = TRUE, multicentre = FALSE), "randomised withdrawal")
  expect_error(template_options("parallel", withdrawal = TRUE, comparison = "noninferiority"), "randomised withdrawal")
  expect_identical(example_name(o), "withdrawal")
})

test_that("create_trial() writes the run-in, the arms and the estimand of a randomised withdrawal", {
  dir <- file.path(withr::local_tempdir(), "rw")
  suppressMessages(create_trial(dir, "withdrawal"))
  y <- readLines(file.path(dir, "study.yml"))
  expect_false(any(grepl("^\\s*#\\s*(if:|end)", y)))
  s <- read_study(file.path(dir, "study.yml"))
  expect_identical(s$design, "parallel")
  expect_identical(s$primary_endpoint, "time_to_event")
  expect_identical(sort(names(s$run_in)), c("criterion", "duration", "treatment"))
  expect_identical(design_name(s), "withdrawal")
  expect_length(s$arms, 2)
  expect_identical(control_arm(s), "Placebo")
  sets <- vapply(s$analysis_sets, function(a) a$name, "")
  expect_true("Run-in set" %in% sets)
  primary <- Filter(function(o) identical(o$type, "primary"), s$objectives)
  expect_length(primary, 1)
  expect_match(primary[[1]]$estimand$population, "run-in")
  expect_match(paste(capture.output(print(s)), collapse = " "), "randomised withdrawal")
  # The binary endpoint: relapse by a fixed time
  dir2 <- file.path(withr::local_tempdir(), "rw2")
  suppressMessages(create_trial(dir2, "withdrawal", endpoint = "binary", documents = "sap"))
  s2 <- read_study(file.path(dir2, "study.yml"))
  expect_identical(s2$primary_endpoint, "binary")
  expect_match(Filter(function(o) identical(o$type, "primary"), s2$objectives)[[1]]$endpoint, "Relapse by week")
})

test_that("the sample size of a randomised withdrawal counts events, randomised and run-in", {
  n <- sample_size(rw_study())
  # Schoenfeld: 4 (1.96 + 1.2816)^2 / log(0.244)^2 = 21.1, so 22 events (as in RHAPSODY)
  expect_identical(n$events, 22L)
  # 22 / (0.8 + 1 - 0.2^0.244) = 19.6, so 20 per arm; 20 / 0.9 = 22.2, so 23 per arm
  expect_identical(n$per_arm, 20L)
  expect_identical(n$randomised, 46L)
  # 46 / 0.6 = 76.7
  expect_identical(n$enrolled, 77L)
  text <- sample_size_text(rw_study())
  expect_match(text, "If 60% of the participants who start the open run-in meet the criterion for randomisation, 77 are to start the run-in.", fixed = TRUE)
  open <- rw_study(sample_size = modifyList(rw_study()$sample_size, list(share_randomised = "[proportion]")))
  expect_true(is.na(sample_size(open)$enrolled))
  expect_match(sample_size_text(open), "[proportion] of the participants who start the open run-in", fixed = TRUE)
  expect_match(sample_size_text(open), "criterion for randomisation, [number] are to start", fixed = TRUE)
  expect_error(sample_size(rw_study(sample_size = modifyList(rw_study()$sample_size, list(share_randomised = 1.2)))),
               "share_randomised")
  # Without run_in: there is no number for the run-in
  expect_null(sample_size(rw_study(run_in = NULL))$enrolled)
})

test_that("check_study() knows the run-in of a randomised withdrawal", {
  said <- function(s) paste(check_study(s)$message[check_study(s)$where == "run_in"], collapse = " | ")
  expect_identical(said(rw_study()), "")
  expect_match(said(rw_study(run_in = list(treatment = "Product W", duration = "12 weeks"))), "run_in: has no criterion")
  expect_match(said(rw_study(primary_endpoint = "continuous")), "time to event or binary endpoint")
  expect_match(said(rw_study(product_type = "device")), "written for a drug")
})
