# The fields given by the caller win: a named list such as sample_size is merged, anything
# else replaces the default, also an unnamed list such as index_tests (which modifyList()
# leaves alone) and a field that a helper sets itself
merge_fields <- function(s, given) {
  for (k in names(given)) {
    s[[k]] <- if (is.list(s[[k]]) && is.list(given[[k]]) && !is.null(names(given[[k]]))) {
      utils::modifyList(s[[k]], given[[k]])
    } else {
      given[[k]]
    }
  }
  s
}
dx_study <- function(...) {
  s <- list(design = "diagnostic", primary_endpoint = "accuracy", arms = list(list(id = "ALL", label = "All participants")),
            sample_size = list(type = "accuracy", sensitivity = 0.85, specificity = 0.95, prevalence = 0.3, width = 0.2,
                               width_specificity = 0.1, alpha = 0.05, dropout = 0.1))
  merge_fields(s, list(...))
}

# 58 + 2 participants with the condition, 2 of them with an indeterminate result; 140 without
dx_results <- function() {
  list(reference = rep(c("Positive", "Negative"), c(60, 140)),
       test = c(rep(c("Positive", "Negative", "Indeterminate"), c(52, 6, 2)), rep(c("Positive", "Negative"), c(9, 131))))
}

test_that("accuracy() gives the proportions of the 2 x 2 table with score intervals", {
  x <- dx_results()
  a <- accuracy(x$test, x$reference)
  expect_identical(a$measure[1:4], c("Sensitivity", "Specificity", "Positive predictive value", "Negative predictive value"))
  expect_identical(a$n[1:4], c(52L, 131L, 52L, 131L))
  expect_identical(a$N[1:4], c(58L, 140L, 61L, 137L))
  expect_equal(a$estimate[1:4], c(52 / 58, 131 / 140, 52 / 61, 131 / 137))
  # Score intervals are those of prop.test() without continuity correction
  for (i in 1:4) {
    expect_equal(c(a$lower[i], a$upper[i]), suppressWarnings(stats::prop.test(a$n[i], a$N[i], correct = FALSE)$conf.int[1:2]))
  }
  expect_equal(a$estimate[5:6], c((52 / 58) / (9 / 140), (6 / 58) / (131 / 140)))
  se <- sqrt(1 / 52 - 1 / 58 + 1 / 9 - 1 / 140)
  expect_equal(c(a$lower[5], a$upper[5]), a$estimate[5] * exp(c(-1, 1) * stats::qnorm(0.975) * se))
  expect_identical(attr(a, "counts")[["indeterminate_with"]], 2L)
  expect_identical(attr(a, "counts")[["tp"]] + attr(a, "counts")[["fn"]], 58L)
})

test_that("indeterminate results count as wrong with indeterminate = 'worst'", {
  x <- dx_results()
  a <- accuracy(x$test, x$reference, indeterminate = "worst")
  expect_identical(a$N[1], 60L)
  expect_equal(a$estimate[1], 52 / 60)
  # The counts stay those of the results as read
  expect_identical(attr(a, "counts")[["fn"]], 6L)
})

test_that("results are read from words, logical values and 0 and 1", {
  expect_identical(dx_code(c("Positive", "NEGATIVE", " negative ", "Indeterminate", "", NA)),
                   c("pos", "neg", "neg", "ind", NA, NA))
  expect_identical(dx_code(c(TRUE, FALSE, NA)), c("pos", "neg", NA))
  expect_identical(dx_code(c(1, 0, 2, NA)), c("pos", "neg", "ind", NA))
  a <- accuracy(c(TRUE, TRUE, FALSE, FALSE, NA), c(1, 0, 1, 0, 1))
  expect_identical(a$n[1:2], c(1L, 1L))
  expect_identical(attr(a, "counts")[["missing_test"]], 1L)
  expect_error(accuracy(c("Positive", "Negative"), "Positive"), "one result for each participant")
})

test_that("a count of 0 gives no interval of a likelihood ratio", {
  a <- accuracy(rep(c("Positive", "Negative"), c(10, 20)), rep(c("Positive", "Negative"), c(10, 20)))
  expect_equal(a$estimate[1:2], c(1, 1))
  expect_equal(c(a$lower[1], a$upper[1]), suppressWarnings(stats::prop.test(10, 10, correct = FALSE)$conf.int[1:2]))
  expect_identical(a$estimate[5], Inf)
  expect_true(is.na(a$lower[5]) && is.na(a$upper[6]))
})

test_that("paired_accuracy() compares two tests in the same participants with the discordant pairs", {
  x <- dx_results()
  other <- c(rep(c("Positive", "Negative"), c(47, 13)), rep(c("Positive", "Negative"), c(5, 135)))
  p <- paired_accuracy(x$test, other, x$reference)
  # The two participants with an indeterminate result are left out
  expect_identical(attr(p, "excluded"), 2L)
  tab <- attr(p, "tables")$Sensitivity
  expect_identical(sum(tab), 58L)
  expect_identical(p$N, c(58L, 140L))
  expect_equal(p$estimate1, c(52 / 58, 131 / 140))
  expect_equal(p$estimate2[1], sum(other[1:58] == "Positive") / 58)
  expect_equal(p$difference, p$estimate1 - p$estimate2)
  only1 <- tab["right", "wrong"]
  only2 <- tab["wrong", "right"]
  expect_equal(p$p[1], stats::binom.test(only1, only1 + only2)$p.value)
  expect_true(all(p$lower <= p$difference & p$difference <= p$upper))
})

test_that("the paired interval is the score interval of Tango", {
  # Values of PropCIs 0.3-0, scoreci.mp(), whose difference is second minus first, with the
  # sign reversed; they agreed within 3e-7 over 466 tables
  expect_equal(tango_ci(2, 8, 60), c(-0.2156809, 0.003913846), tolerance = 1e-6)
  expect_equal(tango_ci(30, 0, 30), c(0.7729732, 1), tolerance = 1e-6)
  # Without discordant pairs the interval is +-z^2 / (n + z^2)
  z2 <- stats::qnorm(0.975)^2
  expect_equal(tango_ci(0, 0, 30), c(-1, 1) * z2 / (30 + z2), tolerance = 1e-8)
  expect_equal(tango_ci(3, 5, 40), -rev(tango_ci(5, 3, 40)), tolerance = 1e-8)
})

test_that("the sample size of a diagnostic accuracy study follows from the width of the intervals", {
  n <- sample_size(dx_study())
  z2 <- stats::qnorm(0.975)^2
  expect_identical(n$with_condition, as.integer(ceiling(z2 * 0.85 * 0.15 / 0.1^2)))
  expect_identical(n$without_condition, as.integer(ceiling(z2 * 0.95 * 0.05 / 0.05^2)))
  expect_identical(c(n$with_condition, n$without_condition), c(49L, 73L))
  expect_identical(n$evaluable, 164L)
  expect_identical(n$randomised, 183L)
  expect_gte(n$evaluable * 0.3, n$with_condition)
  expect_gte(n$evaluable * 0.7, n$without_condition)
  text <- sample_size_text(dx_study(), document = "protocol")
  expect_match(text, "With 164 evaluable participants and a prevalence of the target condition of 30%", fixed = TRUE)
  expect_match(text, "about 49 participants with the condition and 115 without it are expected", fixed = TRUE)
  expect_match(text, "reaches about 10 percentage points on either side of an expected sensitivity of 85%", fixed = TRUE)
  expect_match(text, "about 5 percentage points on either side of an expected specificity of 95%", fixed = TRUE)
  expect_match(text, "183 participants are to be enrolled.", fixed = TRUE)
})

test_that("open values keep their brackets, and the type has to fit the design", {
  s <- dx_study()
  s$sample_size$sensitivity <- "[sensitivity]"
  expect_true(is.na(sample_size(s)$evaluable))
  expect_match(sample_size_text(s, document = "protocol"), "With [number] evaluable participants", fixed = TRUE)
  expect_error(sample_size(dx_study(sample_size = list(type = "continuous", delta = 1, sd = 2, power = 0.9))),
               "type accuracy belongs to design: diagnostic")
  expect_error(sample_size(list(design = "parallel", arms = list(list(id = "A"), list(id = "B")),
                                sample_size = list(type = "accuracy"))), "type accuracy belongs to design: diagnostic")
  expect_error(sample_size(dx_study(sample_size = list(width = 1.2))), "full width")
  expect_identical(entry(dx_study())$flag, "ENRLFL")
  expect_identical(control_arm(dx_study()), "")
})

dx_full <- function(...) {
  merge_fields(dx_study(id = "DX-1", index_tests = list(list(id = "A", label = "Test A"), list(id = "B", label = "Test B")),
                        target_condition = "the condition", reference_standard = "the reference"), list(...))
}

test_that("check_study() knows the diagnostic design and its fields", {
  said <- function(s) paste(check_study(s)$message, collapse = " | ")
  ok <- said(dx_full())
  expect_no_match(ok, "index test|one group|is '?diagnostic|reference_standard|target_condition")
  three <- dx_full()
  three$index_tests[[3]] <- list(id = "C", label = "Test C")
  expect_match(said(three), "one or two index tests")
  same <- dx_full()
  same$index_tests[[2]]$id <- "A"
  expect_match(said(same), "its own id")
  open <- dx_full()
  open$reference_standard <- NULL
  expect_match(said(open), "is empty")
  two <- dx_full()
  two$arms <- list(list(id = "A", label = "A"), list(id = "B", label = "B", control = TRUE))
  expect_match(said(two), "one group of participants and no control")
  expect_match(said(dx_full(comparison = "noninferiority")), "without clusters, an interim analysis")
})

test_that("the simulated data of a diagnostic study have the assumed accuracy and pass the check", {
  study <- dx_full()
  d <- example_trial_data(study)
  expect_named(d, c("adsl", "adeff", "adae", "admh", "addv"))
  expect_no_warning(said <- check_trial_data(d, study))
  expect_identical(said, character())
  tested <- d$adsl$USUBJID[d$adsl$SAFFL == "Y"]
  expect_identical(nrow(d$adeff), 2L * length(tested))
  expect_identical(sum(d$adsl$ENRLFL == "Y"), sample_size(study)$randomised)
  # The analysis set holds the participants with a result of the reference standard
  ref <- unique(d$adeff[c("USUBJID", "REFC")])
  expect_setequal(ref$USUBJID[!is.na(ref$REFC)], d$adsl$USUBJID[d$adsl$FASFL == "Y"])
  # Many participants: the accuracy of the simulated tests is the assumed one
  big <- dx_full(sample_size = list(width = 0.04, width_specificity = 0.02))
  x <- example_trial_data(big)$adeff
  a <- accuracy(x$AVALC[x$PARAMCD == "A"], x$REFC[x$PARAMCD == "A"])
  b <- accuracy(x$AVALC[x$PARAMCD == "B"], x$REFC[x$PARAMCD == "B"])
  expect_equal(a$estimate[1:2], c(0.85, 0.95), tolerance = 0.03)
  expect_equal(b$estimate[1:2], c(0.73, 0.97), tolerance = 0.03)
  # The two tests err together more often than by chance in those with the condition
  with <- x[x$REFC %in% "Positive", ]
  wrong_a <- with$AVALC[with$PARAMCD == "A"] %in% "Negative"
  wrong_b <- with$AVALC[with$PARAMCD == "B"] %in% "Negative"
  expect_gt(mean(wrong_a & wrong_b), mean(wrong_a) * mean(wrong_b))
})

test_that("tlf_accuracy() prints the counts and score intervals of each index test", {
  study <- dx_full()
  d <- example_trial_data(study)
  ft <- tlf_accuracy(d$adeff, study = study)
  expect_match(headers(ft)[2], "Test A")
  expect_match(headers(ft)[3], "Test B")
  for (measure in c("Sensitivity", "Specificity")) {
    m <- block(ft, measure)
    for (col in 1:2) {
      z <- d$adeff[d$adeff$PARAMCD == c("A", "B")[col], ]
      a <- accuracy(z$AVALC, z$REFC)
      i <- match(measure, a$measure)
      expect_identical(unname(m["n/N (%)", col]), frac_pct(a$n[i], a$N[i]))
      expect_identical(unname(m["95% CI (%)", col]), limits_text(100 * a$lower[i], 100 * a$upper[i]))
    }
  }
  x <- block(ft, "Not in the 2 x 2 table, n")
  k <- attr(accuracy(d$adeff$AVALC[d$adeff$PARAMCD == "A"], d$adeff$REFC[d$adeff$PARAMCD == "A"]), "counts")
  expect_identical(unname(x[, 1]), as.character(k[c("indeterminate_with", "indeterminate_without", "missing_test")]))
  shell <- rows_of(tlf_accuracy(study = study))
  expect_identical(unname(shell["n/N (%)", ][1]), "XX/XX (XX.X)")
})

test_that("tlf_cross() cross-tabulates each index test against the reference standard", {
  study <- dx_full()
  d <- example_trial_data(study)
  m <- block(tlf_cross(d$adeff, study = study), "Test B")
  z <- d$adeff[d$adeff$PARAMCD == "B" & d$adeff$REFC %in% c("Positive", "Negative"), ]
  expect_identical(unname(m["Positive", 1:2]), as.character(c(sum(z$AVALC %in% "Positive" & z$REFC == "Positive"),
                                                             sum(z$AVALC %in% "Positive" & z$REFC == "Negative"))))
  expect_identical(unname(m["No result", 3]), as.character(sum(is.na(z$AVALC))))
  expect_identical(unname(m["Total", 3]), as.character(nrow(z)))
})

test_that("tlf_paired() gives the discordant pairs, the difference and the McNemar test", {
  study <- dx_full()
  d <- example_trial_data(study)
  m <- rows_of(tlf_paired(d$adeff, study = study))
  a <- d$adeff[d$adeff$PARAMCD == "A", ]
  b <- d$adeff[d$adeff$PARAMCD == "B", ]
  p <- paired_accuracy(a$AVALC, b$AVALC[match(a$USUBJID, b$USUBJID)], a$REFC)
  expect_identical(unname(m["Participants, n", ]), as.character(p$N))
  expect_identical(unname(m["p-value, exact McNemar test", ]), fmt_p(p$p))
  expect_identical(unname(m["Difference, percentage points (95% CI)", 1]),
                   paste0(fmt_num(100 * p$difference[1]), " (", limits_text(100 * p$lower[1], 100 * p$upper[1]), ")"))
  expect_error(tlf_paired(d$adeff, tests = "A", study = study), "compares two index tests")
})

test_that("the schema and the flow of a diagnostic study show the index tests", {
  study <- dx_full()
  study$reference_standard <- "Culture"
  words <- function(p) unlist(lapply(p$layers, function(l) if (is.data.frame(l$data)) c(l$data$label, l$data$head)))
  w <- words(fig_schema(study))
  expect_true(all(c("Test A", "Test B", "Reference standard", "Culture") %in% gsub("\n", " ", w)))
  d <- example_trial_data(study)
  w <- gsub("\u00a0", " ", words(fig_flow(d$adsl, results = d$adeff, study = study)))
  z <- d$adeff[d$adeff$PARAMCD == "A", ]
  n <- sum(z$REFC %in% c("Positive", "Negative") & z$AVALC %in% c("Positive", "Negative"))
  expect_true(any(grepl(paste0("In the 2 x 2 table (n = ", n, ")"), w, fixed = TRUE)))
  expect_true(any(grepl("Enrolled (n = 183)", w, fixed = TRUE)))
  expect_true(any(grepl("Not done (n = 2)", w, fixed = TRUE)))
  expect_s3_class(fig_flow(study = study), "ggplot")
  expect_error(fig_flow(d$adsl, study = study), "needs its results")
})

test_that("a diagnostic study has masters of its own, a device and no pharmacokinetics", {
  o <- template_options("diagnostic", product = "device")
  expect_true(o$diagnostic)
  expect_false(o$comparative)
  expect_identical(o$endpoint, "accuracy")
  expect_identical(master_file("sap", o), "sap-diagnostic.Rmd")
  expect_identical(master_file("sap", template_options()), "sap.Rmd")
  expect_false(template_options()$diagnostic)
  expect_error(template_options("diagnostic"), "devices")
  expect_error(template_options("diagnostic", product = "device", pk = TRUE), "pk = FALSE")
  expect_error(template_options("diagnostic", product = "device", endpoint = "binary"), "\"accuracy\"")
  expect_error(template_options("diagnostic", product = "device", comparison = "noninferiority"), "without a comparison")
  dir <- file.path(withr::local_tempdir(), "dx")
  suppressMessages(create_trial(dir, "diagnostic"))
  s <- read_study(file.path(dir, "study.yml"))
  expect_identical(s$product_type, "device")
  expect_identical(s$design, "diagnostic")
  expect_length(s$index_tests, 2)
  expect_false(any(check_study(s)$level == "error"))
  text <- unlist(lapply(c("protocol", "sap", "report"), function(f) read_lines(file.path(dir, paste0(f, ".Rmd")))))
  expect_false(any(grepl("estimand_table|tlf_rates|arms_table|adex|adlb", text)))
  expect_true(any(grepl("tlf_accuracy(res)", text, fixed = TRUE)))
})

test_that("synopsis, disposition and adverse events of a diagnostic study speak of tests", {
  study <- dx_full(indication = "the use", index_tests = list(list(id = "A", label = "Test A", description = "A strip"),
                                                             list(id = "B", label = "Test B")))
  syn <- synopsis_table(study)$body$dataset
  rows <- setNames(as.character(syn[[2]]), syn[[1]])
  expect_false(any(c("Treatments", "Treatment", "Indication") %in% names(rows)))
  expect_identical(unname(rows["Intended use"]), "the use")
  expect_match(rows["Index tests"], "Test A: a strip")
  expect_identical(unname(rows["Reference standard"]), "the reference")
  expect_identical(unname(rows["Target condition"]), "The condition")
  disp <- rownames(rows_of(tlf_disposition(study = study)))
  expect_true(all(c("Enrolled", "Tested", "Completed the study") %in% disp))
  expect_false(any(c("Treated", "Completed the trial") %in% disp))
  kinds <- names(ae_kinds(TRUE, diagnostic = TRUE))
  expect_false(any(grepl("discontinuation", kinds)))
  expect_identical(rownames(rows_of(tlf_ae_overview(study = study))), kinds)
})
