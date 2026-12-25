single <- function(...) {
  s <- read_study(example_study("single_arm"))
  change <- list(...)
  for (f in names(change)) s$sample_size[f] <- list(change[[f]])
  s
}
# One cohort of the example
one_cohort <- function(...) {
  s <- single(...)
  s$arms <- s$arms[1]
  s
}
printed <- function(p) {
  labels <- unlist(lapply(ggplot2::ggplot_build(p)$data, function(d) if ("label" %in% names(d)) as.character(d$label)))
  gsub("\u00a0", " ", c(labels, p$labels$caption))
}

test_that("a single-arm trial has cohorts and no control", {
  s <- single()
  expect_identical(control_arm(s), "")
  expect_identical(entry(s)$flag, "ENRLFL")
  x <- check_study(s)
  expect_identical(paste(x$level, x$message), "note 3 cohorts: state how multiplicity is handled")
  s$arms[[1]]$control <- TRUE
  expect_match(check_study(s)$message, "a single-arm trial has no control", all = FALSE)
  expect_equal(nrow(check_study(one_cohort())), 0)
  expect_error(tlf_effect(study = s), "no control to compare with")
})

test_that("the sample size is that of the two-stage design", {
  s <- single()
  n <- sample_size(s)
  expect_equal(unlist(n$stages[c("n1", "r1", "n", "r")]), c(n1 = 18, r1 = 2, n = 29, r = 6))
  expect_equal(c(n$per_arm, n$evaluable, n$randomised, n$planned), c(29, 87, 87, 87))
  text <- sample_size_text(s)
  for (k in c("minimax design", "first stage 18 participants", "2 or fewer of them respond", "Otherwise 11 more", "7 or more of the 29",
              "2.1%", "at most 2.5%", "73.4%", "80.1%", "between 54 and 87 participants")) expect_match(text, k, fixed = TRUE)
  # A design that is typed in is checked against the error rates
  expect_equal(sample_size(single(stages = "1/10 7/38"))$stages$n, 38)
  found <- check_study(single(stages = "1/10 5/29"))
  expect_match(found$message, "type I error of 4.7%, more than alpha", all = FALSE)
  expect_no_match(found$message, "participants are planned")
  expect_match(check_study(single(stages = "2/18 7/29"))$message, "power of [0-9.]+%, less than stated", all = FALSE)
  expect_match(check_study(single(planned = "60"))$message, "60 participants are planned but the assumptions need 87", all = FALSE)
  expect_match(check_study(single(stages = "2 of 18"))$message, "written as r1/n1 r/n", all = FALSE)
  expect_match(check_study(single(criterion = "best"))$message, "optimal or minimax", all = FALSE)
  # The type belongs to the design
  expect_match(check_study(single(type = "continuous"))$message, "needs a control; for design: single_arm use two_stage", all = FALSE)
  p <- read_study(example_study())
  p$sample_size$type <- "two_stage"
  expect_match(check_study(p)$message, "belongs to design: single_arm", all = FALSE)
})

test_that("the numbers in the text follow from the design", {
  s <- single()
  k <- stage_numbers(s)
  expect_identical(unlist(k[c("p0", "p1", "alpha", "cohorts", "n1", "more", "n", "r1", "few", "go", "r", "met")], use.names = FALSE),
                   c("10%", "30%", "2.5%", "3", "18", "11", "29", "2", "2 or fewer", "3", "6", "7"))
  x <- expand.grid(x1 = 0:18, x2 = 0:11)
  p <- function(rate) dbinom(x$x1, 18, rate) * dbinom(x$x2, 11, rate)
  ends <- x$x1 <= 2
  met <- sum(p(0.1)[!ends & x$x1 + x$x2 >= 7])
  expect_identical(k$any, paste0(sprintf("%.1f", 100 * (1 - (1 - met)^3)), "%"))
  observed <- ifelse(ends, x$x1 / 18, (x$x1 + x$x2) / 29)
  bias <- vapply(seq(0.01, 0.99, 0.01), function(rate) rate - sum(p(rate) * observed), 0)
  expect_equal(as.numeric(k$bias), 100 * max(bias), tolerance = 0.05 / 1.3)
  # Responses needed with every other number of participants
  part <- regmatches(k$other, gregexpr("[0-9]+ or more (responses )?with [0-9]+( to [0-9]+)?", k$other))[[1]]
  said <- integer()
  for (z in part) {
    v <- as.integer(regmatches(z, gregexpr("[0-9]+", z))[[1]])
    said[as.character(v[2]:v[length(v)])] <- v[1]
  }
  expect_identical(names(said), as.character(19:33))
  for (n in 19:33) {
    y <- expand.grid(x1 = 3:18, x2 = 0:(n - 18))
    w <- dbinom(y$x1, 18, 0.1) * dbinom(y$x2, n - 18, 0.1)
    enough <- Find(function(m) sum(w[y$x1 + y$x2 >= m]) <= 0.025, 3:n)
    expect_equal(said[[as.character(n)]], enough, info = n)
  }
})

test_that("the text fits a first stage without responses and a single cohort", {
  k <- stage_numbers(single(p0 = "5%", p1 = "25%", alpha = "0.05", criterion = "optimal"))
  expect_identical(c(k$p0, k$r1, k$few, k$go), c("5%", "0", "none", "1"))
  s <- one_cohort(p0 = "5%", p1 = "25%", alpha = "0.05", criterion = "optimal")
  text <- sample_size_text(s)
  expect_match(text, "The trial has two stages (optimal design of Simon)", fixed = TRUE)
  expect_match(text, "If none of them responds, the trial ends", fixed = TRUE)
  expect_no_match(text, "ohort")
  t <- stages_table(study = s)$body$dataset
  expect_identical(t$Responses, c("0", "1 or more", "1 to 2", "3 or more"))
  expect_no_match(unlist(t), "ohort")
  expect_match(headers(stages_table("properties", study = s))[2], "that the trial ends")
  expect_match(printed(fig_schema(s)), "^Without a response recruitment ends after stage 1", all = FALSE)
  # Any response in the second stage is enough: no row for a criterion not met
  t <- stages_table(study = one_cohort(stages = "2/18 2/20"))$body$dataset
  expect_identical(t$Responses, c("0 to 2", "3 or more", "3 or more"))
})

test_that("an open assumption leaves placeholders and never a number", {
  s <- single(p0 = "[Rate of the present treatment]", power = NULL)
  k <- stage_numbers(s)
  expect_identical(k$p0, "[Rate of the present treatment]")
  expect_identical(k$p1, "30%")
  for (f in c("n1", "more", "n", "r1", "go", "r", "met", "any", "bias", "other", "few")) expect_match(k[[f]], "^\\[")
  for (what in c("decisions", "properties", "results")) {
    cells <- unlist(stages_table(what, study = s)$body$dataset)
    # The number of the stage and the lowest number of responses are no assumptions
    expect_identical(cells[grepl("[0-9]", cells) & !cells %in% c("1", "2", "0 to [number]")], character(), ignore_attr = TRUE, info = what)
  }
  expect_match(printed(fig_schema(s)), "n = [number]", fixed = TRUE, all = FALSE)
  expect_error(stage_numbers(read_study(example_study())), "without type: two_stage")
})

test_that("the tables of the plan print the properties and the results", {
  s <- single()
  x <- expand.grid(x1 = 0:18, x2 = 0:11)
  t <- stages_table("properties", rates = c(0.1, 0.2, 0.3), study = s)$body$dataset
  for (i in 1:3) {
    rate <- c(0.1, 0.2, 0.3)[i]
    p <- dbinom(x$x1, 18, rate) * dbinom(x$x2, 11, rate)
    ends <- x$x1 <= 2
    want <- c(100 * sum(p[ends]), 100 * sum(p[!ends & x$x1 + x$x2 >= 7]), sum(p * ifelse(ends, 18, 29)))
    expect_lte(max(abs(vapply(t[i, 2:4], numbers, 0) - want)), 0.05 + 1e-8)
  }
  t <- stages_table("results", responses = 6:7, study = s)$body$dataset
  expect_identical(unname(unlist(t[2, ])), c("7 of 29", "24.1", "24.9", "10.4 to 43.7", "0.021", "Met"))
  expect_identical(unname(unlist(t[1, ])), c("6 of 29", "20.7", "22.2", "8.2 to 40.3", "0.058", "Not met"))
  # They are part of the plan, also in a report on simulated data
  example_trial_data(s)
  for (what in c("properties", "results")) {
    expect_no_match(paste(unlist(stages_table(what)$footer$dataset), collapse = " "), "Simulated")
  }
  expect_match(paste(unlist(tlf_response(example_trial_data(s)$adrs)$footer$dataset), collapse = " "), "Simulated data")
})

test_that("the simulated trial follows its own design", {
  s <- single()
  d <- example_trial_data(s)
  two <- sample_size(s)$stages
  expect_identical(anyDuplicated(d$adsl$USUBJID), 0L)
  for (k in arm_labels(s)) {
    r <- d$adrs[d$adrs$TRT01A == k, ]
    first <- sum(r$AVALC[r$STAGE == 1] %in% c("CR", "PR"))
    expect_equal(sum(r$STAGE == 1), two$n1)
    expect_equal(nrow(r), if (first > two$r1) two$n else two$n1)
  }
  # At least one cohort ends early, and someone cannot be assessed
  expect_true(any(table(d$adrs$TRT01A) == two$n1))
  ne <- d$adsl[d$adsl$USUBJID %in% d$adrs$USUBJID[d$adrs$AVALC == "NE"], ]
  expect_setequal(ne$RESPFL, c("Y", "N"))
  expect_identical(ne$RESPFL == "Y", ne$DTHFL == "Y")
  # Times to events agree with each other
  t <- function(code) d$adtte[d$adtte$PARAMCD == code, ][match(d$adrs$USUBJID, d$adtte$USUBJID[d$adtte$PARAMCD == code]), ]
  expect_true(all(t("PFS")$AVAL <= t("OS")$AVAL + 0.005))
  expect_identical(t("OS")$CNSR == 0, d$adsl$DTHFL[match(d$adrs$USUBJID, d$adsl$USUBJID)] == "Y")
  expect_setequal(d$adtte$USUBJID[d$adtte$PARAMCD == "DOR"], d$adrs$USUBJID[d$adrs$AVALC %in% c("CR", "PR")])
  expect_true(all(t("PFS")$AVAL[d$adrs$AVALC == "PD"] < 2))
})

test_that("the schema and the flow show cohorts and stages", {
  s <- single()
  text <- printed(fig_schema(s))
  expect_identical(sum(grepl("n = 18", text)), 3L)
  expect_identical(sum(grepl("^n = 11", text)), 3L)
  expect_match(text, "3 or more\nresponses", fixed = TRUE, all = FALSE)
  expect_match(text, "With 2 or fewer responses recruitment into the cohort ends after stage 1", all = FALSE)
  expect_no_match(text, "andomis")
  # Without stages: one box for each cohort
  text <- printed(fig_schema(single(type = "none")))
  expect_no_match(paste(text, collapse = " "), "Stage")
  d <- example_trial_data(s)$adsl
  text <- printed(fig_flow(d, sets = c("Full analysis set" = "FASFL")))
  expect_match(text, paste0("Enrolled (n = ", sum(d$ENRLFL == "Y"), ")"), fixed = TRUE, all = FALSE)
  expect_match(text, paste0("Not enrolled (n = ", sum(d$ENRLFL == "N"), ")"), fixed = TRUE, all = FALSE)
  for (k in arm_labels(s)) {
    z <- d[d$TRT01P %in% k, ]
    own <- grep(paste0("^", substr(k, 1, 8)), text, value = TRUE)
    expect_match(gsub("\n", " ", own), paste0("(n = ", nrow(z), ") Received treatment (n = ", sum(z$SAFFL == "Y"), ")"), fixed = TRUE)
  }
  expect_no_match(printed(fig_flow()), "andomis")
})
