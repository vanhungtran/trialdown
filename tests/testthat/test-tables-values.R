test_that("values and changes by visit are those of the data", {
  x <- example_of("parallel")
  t <- tlf_visits(x$adeff)
  for (v in levels(x$adeff$AVISIT)) {
    b <- block(t, v)
    for (j in 1:2) {
      z <- x$adeff[x$adeff$AVISIT == v & x$adeff$TRTP == x$arms[j], ]
      expect_summary(b[, 2 * j - 1], z$AVAL, 1)
      if (v == "Baseline") expect_true(all(b[, 2 * j] == "")) else expect_summary(b[, 2 * j], z$CHG, 1)
    }
  }
})

test_that("a cross-over trial has the times after the dose as visits", {
  x <- example_of("crossover")
  t <- tlf_visits(x$adeff, visit = "ATPT")
  z <- x$adeff[x$adeff$ATPT == "2 h" & x$adeff$TRTP == x$arms[2], ]
  expect_summary(block(t, "2 h")[, 3], z$AVAL, 2)
  expect_summary(block(t, "2 h")[, 4], z$CHG, 2)
})

test_that("with more than three arms the change follows below", {
  x <- example_of("dose_escalation")
  d <- x$advs[x$advs$PARAMCD == "SYSBP", ]
  t <- tlf_visits(d, arm = "TRTA")
  expect_gt(length(x$arms), 3)
  expect_length(t$col_keys, length(x$arms) + 1)
  j <- 3
  z <- d[d$TRTA == x$arms[j] & d$AVISIT == "End of treatment", ]
  expect_summary(block(t, "End of treatment, value")[, j], z$AVAL, 0)
  expect_summary(block(t, "End of treatment, change from baseline")[, j], z$CHG, 0)
  expect_false("Baseline, change from baseline" %in% rownames(rows_of(t)))
})

test_that("a shift table holds every participant once", {
  x <- example_of("parallel")
  lb <- x$adlb[x$adlb$PARAMCD == "ALT" & x$adlb$AVISIT == "Week 12", ]
  t <- tlf_shift(lb)
  levels <- c("Low", "Normal", "High")
  for (k in x$arms) {
    z <- lb[lb$TRTA == k, ]
    b <- block(t, paste0(k, " (N = ", nrow(z), ")"))
    for (i in 1:3) {
      for (j in 1:3) expect_count(b[i, j], sum(z$BNRIND == levels[i] & z$ANRIND == levels[j]), nrow(z))
      expect_count(b[i, 4], sum(z$BNRIND == levels[i]), nrow(z))
    }
  }
  lb$ANRIND[1:3] <- NA
  expect_match(tlf_shift(lb)$footer$dataset[[1]], "^3 participant\\(s\\) without one of the two values", all = FALSE)
  expect_error(tlf_shift(transform(lb, ANRIND = "Very high")), "Not in categories: Very high")
})

test_that("baseline, later value and change describe the same participants", {
  x <- example_of("parallel")
  d <- x$advs
  d$AVAL[5] <- NA
  d$CHG[5] <- NA
  t <- tlf_change(d)
  for (p in unique(d$PARAM)) {
    b <- block(t, p)
    for (j in 1:2) {
      z <- d[d$PARAM == p & d$TRTA == x$arms[j] & d$AVISIT == "End of treatment" & !is.na(d$CHG), ]
      expect_identical(unname(b["n", j]), as.character(nrow(z)))
      base <- z$AVAL - z$CHG
      expect_near(numbers(b["Baseline, mean (SD)", j]), c(mean(base), sd(base)), 1)
      expect_near(numbers(b["End of treatment, mean (SD)", j]), c(mean(z$AVAL), sd(z$AVAL)), 1)
      expect_near(numbers(b["Change, mean (SD)", j]), c(mean(z$CHG), sd(z$CHG)), 1)
    }
  }
  expect_error(tlf_change(x$advs, at = "Week 99"), "No visit 'Week 99'")
})

test_that("pharmacokinetic statistics are right to three digits", {
  x <- example_of("dose_escalation")
  t <- tlf_pk(x$adpp)
  doses <- setdiff(x$arms, control_arm(x$study))
  expect_length(t$col_keys, length(doses) + 1)
  close <- function(printed, exact) expect_lte(max(abs(printed / exact - 1)), 0.0051)
  for (p in c("Cmax (ng/mL)", "AUC0-inf (ng h/mL)", "t1/2 (h)")) {
    b <- block(t, p)
    for (j in seq_along(doses)) {
      v <- x$adpp$AVAL[x$adpp$PARAM == p & x$adpp$TRTA == doses[j]]
      expect_identical(unname(b["n", j]), as.character(length(v)))
      close(numbers(b["Mean (SD)", j]), c(mean(v), sd(v)))
      expect_near(numbers(b["CV (%)", j]), 100 * sd(v) / mean(v), 1)
      close(numbers(b["Geometric mean", j]), prod(v)^(1 / length(v)))
      expect_near(numbers(b["Geometric CV (%)", j]), 100 * sqrt(exp(var(log(v))) - 1), 1)
      close(numbers(b["Median", j]), median(v))
      close(numbers(sub(",", " ", b["Minimum, maximum", j])), range(v))
    }
  }
  # Times have no mean
  expect_equal(rownames(block(t, "Tmax (h)")), c("n", "Median", "Minimum, maximum"))
})

test_that("significant digits are kept and halves go up", {
  study <- read_study(example_study("dose_escalation"))
  arm <- arm_labels(study)[2]
  d <- data.frame(TRTA = arm, PARAM = "Cmax", AVAL = c(1.005, 1.005, 1.005))
  b <- block(tlf_pk(d), "Cmax")
  expect_equal(b["Mean (SD)", 1], "1.01 (0)", ignore_attr = TRUE)
  d$AVAL <- c(12345, 12345, 12345)
  expect_equal(block(tlf_pk(d), "Cmax")["Median", 1], "12300", ignore_attr = TRUE)
  d$AVAL <- c(0, 2, 4)
  b <- block(tlf_pk(d), "Cmax")
  expect_equal(b["Geometric mean", 1], "-", ignore_attr = TRUE)
  expect_equal(b["Mean (SD)", 1], "2.00 (2.00)", ignore_attr = TRUE)
})

test_that("a comparison stands in the column of its arm", {
  study <- read_study(example_study())
  arms <- arm_labels(study)
  # In another order than study.yml
  means <- data.frame(arm = rev(arms), n = c(80, 82), mean = c(-3, -7.125), se = c(0.4, 0.41),
                      lower = c(-3.8, -7.9), upper = c(-2.2, -6.3))
  contrasts <- data.frame(arm = arms[1], estimate = -4.125, lower = -5.2, upper = -3.05, p = 0.00002)
  m <- rows_of(tlf_effect(means, contrasts))
  expect_equal(m["n", ], c("82", "80"), ignore_attr = TRUE)
  expect_equal(m["Model mean (standard error)", ], c("-7.13 (0.41)", "-3.00 (0.40)"), ignore_attr = TRUE)
  expect_equal(m["Estimate", ], c("-4.13", ""), ignore_attr = TRUE)
  expect_equal(m["p-value", ], c("<0.001", ""), ignore_attr = TRUE)
  expect_false("p-value" %in% rownames(rows_of(tlf_effect(means, contrasts[-5], test = FALSE))))
  expect_true("XX.XXX to XX.XXX" %in% rows_of(tlf_effect(digits = 3)))
  expect_match(rownames(rows_of(tlf_effect(means, contrasts, ratio = TRUE))), "Ratio to Vehicle", all = FALSE)
})

test_that("comparisons without means are printed and are not a shell", {
  study <- read_study(example_study())
  contrasts <- data.frame(arm = "Product X", estimate = 21.4, lower = 7, upper = 35.8, p = 0.004)
  ft <- tlf_effect(contrasts = contrasts, digits = 1)
  m <- rows_of(ft)
  expect_identical(rownames(m), c("Difference from Vehicle", "Estimate", "95% confidence interval", "p-value"))
  expect_equal(m[-1, ], c("21.4", "7.0 to 35.8", "0.004"), ignore_attr = TRUE)
  expect_identical(headers(ft)[2], "Product X")
  expect_false(any(grepl("Shell", ft$footer$dataset)))
  expect_error(tlf_effect(contrasts = contrasts[-5]), "Column not found: p")
})

test_that("a listing prints the records in order", {
  study <- read_study(example_study())
  d <- data.frame(id = c("b", "a", "a"), day = c(1, 9, 2), start = as.Date(c("2026-03-01", NA, "2026-01-15")))
  t <- tlf_listing(d, c(Participant = "id", Day = "day", Start = "start"), sort_by = c("id", "day"))
  expect_equal(unname(as.matrix(t$body$dataset)),
               rbind(c("a", "2", "15 Jan 2026"), c("a", "9", ""), c("b", "1", "1 Mar 2026")))
  expect_equal(tlf_listing(d[0, ], c(Participant = "id", Day = "day"))$body$dataset[1, 1], "No record.")
  expect_error(tlf_listing(d, "nothere"), "Column not found: nothere")
})

test_that("means are hidden where most concentrations are below the limit", {
  x <- example_of("dose_escalation")
  d <- transform(x$adpc, HOURS = paste(ATPTN, "h"))
  doses <- setdiff(x$arms, control_arm(x$study))
  shown <- tlf_pk(d, param = "HOURS")
  hidden <- tlf_pk(d, param = "HOURS", blq = "BLQFL")
  means <- c("Mean (SD)", "CV (%)", "Geometric mean", "Geometric CV (%)")
  found <- c(low = 0, other = 0)
  for (h in unique(d$HOURS)) for (j in seq_along(doses)) {
    low <- mean(d$BLQFL[d$HOURS == h & d$TRTA == doses[j]] == "Y") > 0.5
    found[if (low) "low" else "other"] <- found[if (low) "low" else "other"] + 1
    a <- block(shown, h)[, j]
    b <- block(hidden, h)[, j]
    if (low) a[means] <- "-"
    expect_equal(b, a, info = paste(h, doses[j]))
  }
  expect_true(all(found > 0))
  note <- function(t) any(grepl("Means are not shown", unlist(t$footer$dataset)))
  expect_true(note(hidden))
  expect_false(note(shown))
  # Set to missing they still count as values below the limit
  d$AVAL[d$BLQFL == "Y"] <- NA
  again <- tlf_pk(d, param = "HOURS", blq = "BLQFL")
  for (h in unique(d$HOURS)) {
    expect_equal(block(again, h)["Mean (SD)", ] == "-", block(hidden, h)["Mean (SD)", ] == "-", info = h)
  }
})

test_that("without data every table is a shell with XX", {
  for (design in designs) {
    study <- read_study(example_study(design))
    shells <- list(tlf_baseline(), tlf_disposition(), tlf_sets(), tlf_terms(), tlf_ae_terms(severity = "AESEV"),
                   tlf_ae_overview(), tlf_visits(), tlf_effect(), tlf_shift(), tlf_pk(), tlf_change())
    for (t in shells) {
      m <- gsub("X+(\\.X+)?|0\\.XXX", "", rows_of(t))
      expect_false(any(grepl("[0-9]", m)))
      expect_match(t$footer$dataset[[1]], "^Shell: XX stands for a number", all = FALSE)
      # Brackets are for the writer, and a shell is complete without one
      printed <- flextable::information_data_chunk(t)$txt
      expect_no_match(printed[!is.na(printed)], "[", fixed = TRUE)
    }
  }
})

test_that("shell and table of one call have the same rows", {
  x <- example_of("parallel")
  same <- function(shell, table) expect_equal(rownames(rows_of(shell)), rownames(rows_of(table)))
  same(tlf_baseline(), tlf_baseline(x$adsl))
  same(tlf_sets(), tlf_sets(x$adsl))
  same(tlf_ae_overview(), tlf_ae_overview(x$adae, arm_n(x$adsl[x$adsl$SAFFL == "Y", ])))
  p <- arm_means(lm(CHG ~ TRTP + BASE, transform(x$adeff, TRTP = factor(TRTP))[x$adeff$AVISIT == "Week 12", ]), "TRTP")
  same(tlf_effect(), tlf_effect(p$means, p$contrasts))
})

test_that("simulated data are marked under every table, real data are not", {
  old_document <- the$document
  old_simulated <- the$simulated
  withr::defer({ the$document <- old_document; the$simulated <- old_simulated })
  x <- example_of("parallel")
  note <- function(t) any(grepl("Simulated data", unlist(t$footer$dataset)))
  expect_true(note(tlf_baseline(x$adsl)))
  expect_true(note(tlf_listing(x$adae, c(Event = "AEDECOD"))))
  expect_true(note(tlf_table(data.frame(a = 1))))
  trial_setup(example_study(), "report")
  expect_false(note(tlf_baseline(x$adsl)))
})
