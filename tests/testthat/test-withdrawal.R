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
  # The binary endpoint: maintained response, no relapse up to a fixed time
  dir2 <- file.path(withr::local_tempdir(), "rw2")
  suppressMessages(create_trial(dir2, "withdrawal", endpoint = "binary", documents = "sap"))
  s2 <- read_study(file.path(dir2, "study.yml"))
  expect_identical(s2$primary_endpoint, "binary")
  expect_match(Filter(function(o) identical(o$type, "primary"), s2$objectives)[[1]]$endpoint, "Maintained response: no relapse")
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

test_that("the simulated data of a randomised withdrawal have the run-in", {
  s <- rw_study()
  d <- example_trial_data(s, seed = 1)
  a <- d$adsl
  # 46 randomised; 46 / 0.6 = 77 start the run-in; 14% of 77 fail screening
  expect_identical(nrow(a), 88L)
  expect_identical(sum(a$ENRLFL == "Y"), 77L)
  expect_identical(sum(a$RANDFL == "Y"), 46L)
  expect_true(all(a$ENRLFL[a$RANDFL == "Y"] == "Y"))
  expect_identical(!is.na(a$RUNREAS), a$ENRLFL == "Y" & a$RANDFL == "N")
  expect_identical(!is.na(a$SFREAS), a$ENRLFL == "N")
  expect_true(all(c("ENRLFL", "RUNREAS") %in% needed_columns(s)$adsl))
  expect_true("APHASE" %in% needed_columns(s)$adae)
  expect_false("APHASE" %in% needed_columns(read_study(example_study("parallel")))$adae)
  # Time from randomisation to relapse in weeks, in a randomised period of 36 weeks
  t <- d$adtte
  expect_identical(sort(t$USUBJID), sort(a$USUBJID[a$FASFL == "Y"]))
  expect_identical(unique(t$PARAM), "Time to relapse (weeks)")
  expect_true(all(t$AVAL >= 0 & t$AVAL <= 36))
  expect_identical(t$CNSR == 0, t$EVNTDESC == "Relapse")
  # Adverse events of both phases; those of the run-in lie in its 12 weeks
  e <- d$adae
  expect_setequal(unique(e$APHASE), c("Run-in", "Randomised period"))
  expect_identical(e$TRTA == "Run-in", e$APHASE == "Run-in")
  expect_true(all(e$USUBJID[e$APHASE == "Run-in"] %in% a$USUBJID[a$ENRLFL == "Y"]))
  expect_true(all(e$ASTDY[e$APHASE == "Run-in" & e$ASTDY > 0] <= 84))
  # Only those who left the run-in because of an adverse event have one that stopped the drug
  stop_run <- unique(e$USUBJID[e$APHASE == "Run-in" & e$AEACN == "DRUG WITHDRAWN"])
  expect_setequal(stop_run, a$USUBJID[a$RUNREAS %in% "Adverse event"])
  # The binary endpoint: maintained response, from the proportions of sample_size: at week 36
  b <- rw_study(primary_endpoint = "binary", sample_size = list(type = "binary", p_control = 0.4, p_test = 0.75,
                                                                alpha = 0.05, power = 0.9, dropout = 0, share_randomised = 0.5))
  db <- example_trial_data(b, seed = 1)
  expect_null(db$adtte)
  expect_true(all(c("ENRLFL", "RUNREAS") %in% names(db$adsl)))
  expect_identical(sum(db$adsl$ENRLFL == "Y"), as.integer(round(sum(db$adsl$RANDFL == "Y") / 0.5)))
  e <- db$adeff
  expect_identical(sort(unique(e$AVISITN)), c(4, 12, 24, 36))
  expect_true(all(e$PARAM == "Maintained response"))
  expect_setequal(unique(e$USUBJID), db$adsl$USUBJID[db$adsl$FASFL == "Y"])
  # A response that is lost does not come back
  kept <- tapply(e$AVAL, e$USUBJID, function(v) { v <- v[!is.na(v)]; all(diff(v) <= 0) })
  expect_true(all(kept))
  # More responses kept under the test product than under placebo at week 36
  last <- e[e$AVISITN == 36, ]
  rate <- tapply(last$AVAL, last$TRTP == control_arm(b), mean, na.rm = TRUE)
  expect_gt(rate[["FALSE"]], rate[["TRUE"]])
})

test_that("exposure, event days and the last laboratory visit follow the time in the randomised period", {
  s <- rw_study()
  d <- example_trial_data(s, seed = 1)
  t <- d$adtte
  days <- stats::setNames(pmax(1, round(7 * t$AVAL)), t$USUBJID)
  x <- d$adex
  expect_identical(x$TRTDURD, unname(days[x$USUBJID]))
  expect_lte(max(x$TRTDURD), 252)
  expect_gt(max(x$TRTDURD), 84)
  e <- d$adae[d$adae$APHASE == "Randomised period", ]
  expect_true(all(e$ASTDY >= 1 & e$ASTDY <= days[e$USUBJID] + 28))
  stopped <- e$AEACN == "DRUG WITHDRAWN"
  expect_identical(e$ASTDY[stopped], unname(days[e$USUBJID[stopped]]))
  expect_true(all(d$addv$DVSTDY <= days[d$addv$USUBJID]))
  expect_identical(levels(d$adlb$AVISIT), c("Baseline", "Week 4", "End of treatment"))
  expect_true(all(days[d$adlb$USUBJID[d$adlb$AVISIT == "Week 4"]] >= 28))
  # With a binary endpoint the time comes from the visits
  b <- rw_study(primary_endpoint = "binary", sample_size = list(type = "binary", p_control = 0.4, p_test = 0.75,
                                                                alpha = 0.05, power = 0.9, dropout = 0, share_randomised = 0.5))
  expect_true(all(example_trial_data(b, seed = 1)$adex$TRTDURD %in% c(1, 28, 84, 168, 252)))
})

test_that("sensitivity analysis 1 of the report counts only those who left a withdrawal early", {
  s <- rw_study()
  eff <- subset(example_trial_data(s, seed = 1)$adtte, PARAMCD == "PRIM")
  x <- read_lines(pkg_file("templates", "report.Rmd"))
  i <- grep("^left_early <-", x)
  expect_length(i, 1)
  env <- list2env(list(eff = eff, control = control_arm(s)))
  eval(parse(text = paste(x[i:(i + 1)], collapse = "\n")), env)
  expect_true(any(eff$EVNTDESC == "End of the randomised period" & eff$TRTP != control_arm(s)))
  expect_identical(env$left_early,
                   eff$CNSR == 1 & eff$EVNTDESC != "End of the randomised period" & eff$TRTP != control_arm(s))
})

test_that("the disposition and the flow count the run-in", {
  s <- rw_study()
  d <- example_trial_data(s, seed = 1)
  m <- rows_of(tlf_disposition(d$adsl, study = s))
  total <- m[, ncol(m)]
  expect_identical(unname(total[c("Screened", "Did not start the run-in", "Started the open run-in", "Not randomised")]),
                   c("88", "11", "77", "31"))
  # The reasons of those not randomised stand between that row and the randomised participants
  i <- which(rownames(m) == "Not randomised")
  j <- which(rownames(m) == "Randomised")
  expect_identical(sum(as.integer(total[(i + 1):(j - 1)])), 31L)
  expect_setequal(rownames(m)[(i + 1):(j - 1)], unique(d$adsl$RUNREAS[!is.na(d$adsl$RUNREAS)]))
  shell <- rownames(rows_of(tlf_disposition(study = s)))
  expect_true(all(c("Did not start the run-in", "Started the open run-in", "Not randomised", "Randomised") %in% shell))
  expect_false("Started the open run-in" %in% rownames(rows_of(tlf_disposition(study = read_study(example_study("parallel"))))))
  words <- function(p) gsub("\u00a0", " ", unlist(lapply(p$layers, function(l) if (is.data.frame(l$data)) c(l$data$label, l$data$head))))
  w <- words(fig_flow(d$adsl, study = s))
  expect_true(any(grepl("Did not start the run-in (n = 11)", w, fixed = TRUE)))
  expect_true(any(grepl("Started the open run-in (n = 77)", w, fixed = TRUE)))
  expect_true(any(grepl("Not randomised (n = 31)", w, fixed = TRUE)))
  expect_true(any(grepl("Randomised (n = 46)", w, fixed = TRUE)))
  w <- words(fig_schema(s))
  expect_true(any(grepl("Open run-in", w, fixed = TRUE)))
  expect_true(any(grepl("12 weeks", w, fixed = TRUE)))
})

test_that("render_trial restores the document state", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available("2.19"), "pandoc 2.19 or later")
  old_document <- the$document
  old_simulated <- the$simulated
  withr::defer({ the$document <- old_document; the$simulated <- old_simulated })
  dir <- withr::local_tempdir()
  suppressMessages(create_trial(dir, design = "withdrawal", example = TRUE, documents = "report"))
  suppressMessages(render_trial(dir, "report"))
  expect_match(sample_size_text(rw_study()), "are to start the run-in", fixed = TRUE)
})

test_that("render_trial restores state when rendering is mocked", {
  skip_if_not(rmarkdown::pandoc_available("2.19"), "pandoc 2.19 or later")
  old_document <- the$document
  old_simulated <- the$simulated
  withr::defer({ the$document <- old_document; the$simulated <- old_simulated })
  dir <- withr::local_tempdir()
  suppressMessages(create_trial(dir, design = "withdrawal", example = TRUE, documents = "report"))
  testthat::local_mocked_bindings(
    render_rmd = function(input, output_options, ...) {
      trial_setup(output_options$study, output_options$document)
      "mock.docx"
    },
    .package = "trialdown"
  )
  suppressMessages(render_trial(dir, "report"))
  expect_identical(the$document, old_document)
  expect_identical(the$simulated, old_simulated)
})
