external_study <- function() read_study(example_study("external_control"))

make_external <- function() {
  s <- external_study()
  s$external_control$covariates <- list(
    list(id = "X", label = "Numeric X", type = "numeric"),
    list(id = "C", label = "Category C", type = "category", levels = c("A", "B", "C")))
  s
}

external_adsl <- function() {
  data.frame(USUBJID = sprintf("P%02d", 1:12), SOURCE = rep(c("Trial", "External"), each = 6),
             X = c(1:6, 4:9), C = rep(c("A", "B", "C"), 4), stringsAsFactors = FALSE)
}

test_that("external-control options use the main masters", {
  o <- template_options("external_control")
  expect_true(o$external_control)
  expect_false(o$goal)
  expect_identical(o$design, "single_arm")
  expect_identical(master_file("protocol", o), "protocol.Rmd")
  expect_error(template_options("external_control", product = "device"), "external-control")
})

test_that("external labels and covariate metadata are explicit", {
  s <- external_study()
  expect_true(is_external_control(s))
  expect_identical(control_arm(s), "")
  expect_identical(unname(external_labels(s)["External"]), "Example PG Cohort external control")
  cv <- external_covariates(s)
  expect_identical(cv$type, c("numeric", "category", "numeric", "numeric", "yes_no", "yes_no"))
  expect_true(all(c("id", "label", "type") %in% names(cv)))
})

test_that("ATT, overlap and trimming weights follow the definitions", {
  s <- make_external()
  d <- external_adsl()
  a <- external_weights(d, s, method = "att", trim = NULL)
  expect_equal(sum(a$WEIGHT[a$SOURCE == "Trial"]), 6)
  expect_equal(sum(a$WEIGHT[a$SOURCE == "External"]), 6)
  expect_true(all(a$WEIGHT[a$SOURCE == "Trial"] == 1))
  expect_true(all(a$WEIGHT[a$SOURCE == "External"] > 0))
  o <- external_weights(d, s, method = "overlap", trim = NULL)
  expect_equal(sum(o$WEIGHT[o$SOURCE == "Trial"]), 6)
  expect_equal(sum(o$WEIGHT[o$SOURCE == "External"]), 6)
  expect_true(length(unique(o$WEIGHT[o$SOURCE == "Trial"])) > 1)
  z <- external_weights(d, s, method = "att", trim = 0.2)
  expect_true(any(z$KEEP == "N"))
  expect_true(all(z$WEIGHT[z$KEEP == "N"] == 0))
})

test_that("effective sample size and pooled balance use the prescribed formula", {
  expect_equal(effective_n(rep(1, 8)), 8)
  w <- c(1, 2, 3)
  expect_equal(effective_n(w), sum(w)^2 / sum(w^2))
  s <- make_external()
  b <- external_balance(external_adsl(), s, external_weights(external_adsl(), s, method = "none"))
  expect_equal(sum(b$covariate == "Category C"), 3)
  row <- b[b$covariate == "Numeric X", ]
  den <- sqrt((var(1:6) + var(4:9)) / 2)
  expect_equal(row$smd, (mean(1:6) - mean(4:9)) / den)
  expect_true(all(c("trial_sd", "external_sd", "trial_w_sd", "external_w_sd") %in% names(b)))
  expect_equal(attr(b, "n"), c(Trial = 6, External = 6))
})

test_that("robust weighted least squares matches the HC0 sandwich", {
  d <- data.frame(y = c(1, 2, 5, 7), x = c(0, 0, 1, 1))
  w <- c(1, 2, 1, 3)
  fit <- robust_wls(y ~ x, d, w)
  X <- model.matrix(y ~ x, d)
  beta <- solve(crossprod(X, X * w), crossprod(X, w * d$y))
  e <- d$y - drop(X %*% beta)
  hand <- solve(crossprod(X, X * w)) %*% crossprod(X * (w * e)) %*% solve(crossprod(X, X * w))
  expect_equal(as.vector(fit$coef), as.vector(beta))
  expect_equal(fit$vcov, hand)
})

test_that("E-values handle estimates, null intervals and protective ratios", {
  e <- external_evalue(3.9, 1.8, 8.7)
  expect_equal(unname(e[1]), 7.26, tolerance = 0.01)
  expect_equal(unname(e[2]), 3.00, tolerance = 0.01)
  expect_equal(unname(external_evalue(1.5, 0.8, 1.9)[2]), 1)
  expect_equal(external_evalue(1 / 3.9, 1 / 8.7, 1 / 1.8)[1], e[1], tolerance = 0.01)
  hr <- external_evalue(2, type = "hr", rare = TRUE)
  expect_equal(unname(hr[1]), 2 + sqrt(2), tolerance = 0.001)
  expect_equal(unname(external_evalue(1, type = "smd")[1]), exp(0.91))
})

test_that("external sample-size formulas use the fixed cohort information", {
  s <- external_study()
  s$sample_size <- list(type = "continuous", external_n = 10000, design_effect = 2, delta = 4, sd = 8,
                        alpha = 0.05, sides = 2, power = 0.8, dropout = 0.1)
  n <- sample_size(s)
  z <- qnorm(0.975) + qnorm(0.8)
  hand <- ceiling(1 / (4^2 / (z^2 * 8^2) - 1 / 5000) - 1e-9)
  expect_equal(n$per_arm, hand)
  s$sample_size$type <- "binary"
  s$sample_size$p_test <- 0.6
  s$sample_size$p_external <- 0.4
  n <- sample_size(s)
  hand <- ceiling(0.6 * 0.4 / ((0.2^2 / z^2) - 0.4 * 0.6 / 5000) - 1e-9)
  expect_equal(n$per_arm, hand)
  s$sample_size$type <- "time_to_event"
  s$sample_size$hazard_ratio <- 0.65
  s$sample_size$event_external <- 0.5
  n <- sample_size(s)
  e1 <- 1 - (1 - 0.5)^0.65
  hand <- ceiling(1 / (e1 * ((log(0.65) / z)^2 - 1 / (5000 * 0.5))) - 1e-9)
  expect_equal(n$per_arm, hand)
  s$sample_size$external_n <- 1
  expect_error(sample_size(s), "external cohort")
})

test_that("the external study checks its required fields", {
  s <- external_study()
  s$external_control$source <- NULL
  expect_true(any(grepl("has no source", external_problems(s), fixed = TRUE)))
  s$external_control$weighting <- "bad"
  expect_true(any(grepl("weighting", external_problems(s), fixed = TRUE)))
})

test_that("shell tables and figures build", {
  s <- external_study()
  expect_s3_class(tlf_external_sources(study = s), "flextable")
  expect_s3_class(tlf_external_balance(study = s), "flextable")
  expect_s3_class(tlf_external_effect(study = s), "flextable")
  expect_s3_class(tlf_external_evalue(study = s), "flextable")
  expect_s3_class(fig_external_balance(study = s), "ggplot")
  expect_s3_class(fig_external_overlap(study = s), "ggplot")
  expect_s3_class(fig_external_effect(study = s), "ggplot")
  expect_s3_class(fig_schema(s), "ggplot")
  expect_s3_class(fig_flow(study = s), "ggplot")
  expect_s3_class(fig_survival(study = s, weights = NULL), "ggplot")
})

test_that("simulated external data contain the selected and excluded records", {
  s <- external_study()
  d <- example_trial_data(s, seed = 2032)
  expect_true(all(c("SOURCE", "EXCLREAS") %in% names(d$adsl)))
  expect_true(all(c("Trial", "External") %in% unique(d$adsl$SOURCE)))
  expect_equal(sum(d$adsl$SOURCE == "External"), sample_size(s)$external_n + round(0.4 * sample_size(s)$external_n))
  expect_true(all(d$adsl$TRT01P[d$adsl$SOURCE == "External"] == external_labels(s)["External"]))
  expect_equal(sum(d$adsl$SOURCE == "External" & d$adsl$FASFL == "Y"), sample_size(s)$external_n)
  expect_true(all(d$adsl$SAFFL[d$adsl$SOURCE == "External"] == "N"))
})

test_that("placeholder external covariates are left out of simulation and weights", {
  dir <- withr::local_tempdir()
  create_trial(dir, design = "external_control", endpoint = "binary", documents = "report")
  study <- read_study(file.path(dir, "study.yml"))
  covariates <- external_covariates(study)
  expect_false(any(covariates$id == "[ID]"))
  expect_false(any(grepl("numeric, yes_no or category", covariates$type, fixed = TRUE)))
  checked <- check_study(study)
  expect_true(any(checked$level == "note" & grepl("left out of simulated data and weights", checked$message, fixed = TRUE)))
  data <- example_trial_data(study)
  expect_false("[ID]" %in% names(data$adsl))
  weights <- external_weights(data$adsl[data$adsl$FASFL == "Y", ], study)
  expect_gt(nrow(weights), 0)
})

test_that("external_effect rejects duplicate outcome rows after filtering", {
  s <- external_study()
  a <- data.frame(USUBJID = c("P01", "P01", "P02", "P03"),
                  SOURCE = c("Trial", "Trial", "External", "External"),
                  X = c(1, 1, 2, 3), C = c("A", "A", "B", "C"))
  data <- data.frame(USUBJID = c("P01", "P01", "P02", "P03"),
                     AVAL = c(1, 0, 1, 0))
  expect_error(external_effect(data, a, s), "at most one outcome row per participant")
})

test_that("the main external tables and figures accept simulated data", {
  s <- external_study()
  d <- example_trial_data(s, seed = 2032)
  b <- external_balance(d$adsl[d$adsl$FASFL == "Y", ], s)
  e <- external_effect(d$adeff[d$adeff$AVISITN == max(d$adeff$AVISITN), ], d$adsl, s)
  expect_s3_class(tlf_external_sources(d$adsl, study = s), "flextable")
  expect_s3_class(tlf_external_balance(b, study = s), "flextable")
  expect_s3_class(tlf_external_effect(list(Primary = e), study = s), "flextable")
  expect_s3_class(tlf_external_evalue(list(Primary = e), study = s), "flextable")
  expect_s3_class(fig_external_balance(b, study = s), "ggplot")
  expect_s3_class(fig_external_overlap(external_weights(d$adsl[d$adsl$FASFL == "Y", ], s), s), "ggplot")
  expect_s3_class(fig_external_effect(list(Primary = e), s), "ggplot")
})
test_that("survival weights stay with rows that share a time", {
  s <- external_study()
  d <- data.frame(USUBJID = paste0("P", 1:4), AVAL = c(1, 1, 2, 2), CNSR = c(1, 0, 1, 0),
                  TRT01P = "Product Q injection", W = c(1, 9, 1, 1))
  p1 <- fig_survival(d, time = "AVAL", censor = "CNSR", arm = "TRT01P", weights = "W", study = s)
  d$W[1:2] <- rev(d$W[1:2])
  p2 <- fig_survival(d, time = "AVAL", censor = "CNSR", arm = "TRT01P", weights = "W", study = s)
  b1 <- ggplot2::ggplot_build(p1)$data
  b2 <- ggplot2::ggplot_build(p2)$data
  expect_false(isTRUE(all.equal(b1, b2)))
})
test_that("external survival figure uses both cohorts and weighted curves", {
  dir <- withr::local_tempdir()
  suppressMessages(create_trial(dir, design = "external_control", documents = "report"))
  s <- read_study(file.path(dir, "study.yml"))
  s$primary_endpoint <- "time_to_event"
  s$external_control$covariates <- list(list(id = "AGE", label = "Age (years)", type = "numeric"),
                                        list(id = "SEX", label = "Sex", type = "category"))
  s$sample_size$type <- "time_to_event"
  s$sample_size$external_n <- 120
  s$sample_size$event_external <- 0.5
  s$sample_size$hazard_ratio <- 0.65
  d <- example_trial_data(s, seed = 2034)
  shell <- fig_survival(study = s)
  data_plot <- fig_survival(d$adtte, arm = "TRTP", study = s)
  shell_data <- ggplot2::ggplot_build(shell)$data
  curve_data <- ggplot2::ggplot_build(data_plot)$data
  shell_curves <- Filter(function(z) all(c("x", "y", "colour") %in% names(z)), shell_data)
  data_curves <- Filter(function(z) all(c("x", "y", "colour") %in% names(z)), curve_data)
  shell_colours <- vapply(shell_curves, function(z) length(unique(z$colour[!is.na(z$colour)])), 0L)
  data_colours <- vapply(data_curves, function(z) length(unique(z$colour[!is.na(z$colour)])), 0L)
  expect_equal(max(shell_colours), 1)
  expect_equal(max(data_colours), 2)
  expect_setequal(levels(as_arm(d$adtte$TRTP, s)), unname(external_labels(s)))
})


large_external <- function(type) {
  s <- external_study()
  s$primary_endpoint <- type
  s$sample_size$type <- type
  s$sample_size$external_n <- 20000
  s$sample_size$design_effect <- 1
  s$sample_size$power <- 0.99
  if (type == "binary") {
    s$sample_size$p_test <- 0.50
    s$sample_size$p_external <- 0.45
  } else if (type == "continuous") {
    s$sample_size$delta <- 1
    s$sample_size$sd <- 7.5
  } else {
    s$sample_size$hazard_ratio <- 0.8
    s$sample_size$event_external <- 0.5
  }
  s
}

test_that("large binary simulation has the planned effect and time profile", {
  s <- large_external("binary")
  d <- example_trial_data(s, seed = 11)
  fas <- d$adsl[d$adsl$FASFL == "Y", c("USUBJID", "SOURCE")]
  x <- merge(d$adeff, fas, by = "USUBJID")
  x <- x[!is.na(x$AVAL), ]
  last <- x[x$AVISITN == max(x$AVISITN), ]
  weighted <- external_effect(last, d$adsl, s)$contrast$estimate[1]
  unweighted <- external_effect(last, d$adsl, s, method = "none")$contrast$estimate[1]
  expect_lte(abs(weighted - 5), 3)
  expect_gt(abs(unweighted - 5) - abs(weighted - 5), 2)
  rates <- tapply(x$AVAL, list(x$SOURCE, x$AVISITN), mean)
  expect_true(all(diff(rates["Trial", ]) > 0))
  expect_true(all(diff(rates["External", ]) > 0))
  expect_lte(abs(rates["Trial", as.character(max(x$AVISITN))] - 0.50), 0.03)
})

test_that("large continuous simulation has the planned weighted difference", {
  s <- large_external("continuous")
  d <- example_trial_data(s, seed = 11)
  x <- d$adeff[d$adeff$AVISITN == 12, ]
  weighted <- external_effect(x, d$adsl, s)$contrast$estimate[1]
  unweighted <- external_effect(x, d$adsl, s, method = "none")$contrast$estimate[1]
  expect_lte(abs(weighted + 1), 0.6)
  expect_lt(abs(weighted + 1), abs(unweighted + 1))
})

test_that("large time-to-event simulation has the planned weighted hazard ratio", {
  s <- large_external("time_to_event")
  d <- example_trial_data(s, seed = 11)
  x <- d$adtte[d$adtte$RESCFL != "Y", ]
  weighted <- log(external_effect(x, d$adsl, s)$contrast$estimate[1])
  unweighted <- log(external_effect(x, d$adsl, s, method = "none")$contrast$estimate[1])
  target <- log(0.8)
  expect_lte(abs(weighted - target), 0.15)
  expect_lt(abs(weighted - target), abs(unweighted - target))
})

test_that("continuous simulation has one baseline and one primary row per participant", {
  s <- external_study()
  s$primary_endpoint <- "continuous"
  s$sample_size$type <- "continuous"
  d <- example_trial_data(s, seed = 2032)
  fas <- d$adsl[d$adsl$FASFL == "Y", c("USUBJID", "SOURCE", "DCSREAS")]
  x <- merge(d$adeff, fas, by = "USUBJID")
  counts <- table(x$SOURCE, x$AVISITN)
  expect_true(all(dim(counts) == c(2, 2)))
  expect_true(all(counts > 0))
  by_id <- table(x$USUBJID, x$AVISITN)
  expect_true(all(by_id == 1))
  expect_true(all(is.na(x$CHG[x$AVISITN == 0])))
  expect_true(all(!is.na(x$CHG[x$AVISITN == 12 & is.na(x$DCSREAS)])))
})


test_that("binary and continuous trial leavers have no rescue rows", {
  s <- external_study()
  for (type in c("binary", "continuous")) {
    s$primary_endpoint <- type
    s$sample_size$type <- type
    d <- example_trial_data(s, seed = 2032)
    leavers <- d$adsl$USUBJID[d$adsl$SOURCE == "Trial" & d$adsl$FASFL == "Y" &
                                 !is.na(d$adsl$DCSREAS)]
    x <- d$adeff[d$adeff$USUBJID %in% leavers, ]
    expect_false(any(x$RESCFL == "Y"))
  }
})

test_that("continuous trial leavers have missing Week 12 values but a baseline value", {
  s <- external_study()
  s$primary_endpoint <- "continuous"
  s$sample_size$type <- "continuous"
  d <- example_trial_data(s, seed = 2032)
  leavers <- d$adsl$USUBJID[d$adsl$SOURCE == "Trial" & d$adsl$FASFL == "Y" &
                               !is.na(d$adsl$DCSREAS)]
  x <- d$adeff[d$adeff$USUBJID %in% leavers, ]
  expect_true(all(is.na(x$AVAL[x$AVISITN == 12])))
  expect_true(all(is.na(x$CHG[x$AVISITN == 12])))
  expect_true(all(!is.na(x$AVAL[x$AVISITN == 0])))
})

test_that("time-to-event statuses match censoring and discontinuation rules", {
  s <- external_study()
  s$primary_endpoint <- "time_to_event"
  s$sample_size$type <- "time_to_event"
  d <- example_trial_data(s, seed = 2032)
  fas <- d$adsl[d$adsl$FASFL == "Y", c("USUBJID", "SOURCE", "DCSREAS")]
  x <- merge(d$adtte, fas, by = "USUBJID")
  expect_identical(x$EVNTDESC %in% c("Event", "Rescue treatment"), x$CNSR == 0)
  discontinued <- x$EVNTDESC == "Discontinued"
  expect_true(all(!discontinued | (x$SOURCE == "Trial" & !is.na(x$DCSREAS))))
  leavers <- x$SOURCE == "Trial" & !is.na(x$DCSREAS)
  expect_true(all(x$EVNTDESC[leavers] %in% c("Event", "Rescue treatment", "Discontinued")))
})


test_that("large time-to-event leavers leave before their follow-up ends", {
  s <- large_external("time_to_event")
  d <- example_trial_data(s, seed = 11)
  a <- d$adsl[d$adsl$FASFL == "Y", ]
  leavers <- a$USUBJID[a$SOURCE == "Trial" & !is.na(a$DCSREAS)]
  x <- d$adtte[d$adtte$USUBJID %in% leavers, ]
  expect_true(any(x$AVAL < 6))
  expect_lte(max(x$AVAL), 24)
})

test_that("external effect rejects duplicate post-baseline continuous rows", {
  s <- make_external()
  s$primary_endpoint <- "continuous"
  s$sample_size$type <- "continuous"
  a <- external_adsl()
  data <- data.frame(USUBJID = c("P01", "P01", "P02", "P03"),
                     CHG = c(1, 2, 3, 4), BASE = 10)
  expect_error(external_effect(data, a, s), "at most one outcome row per participant")
})

test_that("external sample-size text prints the design effect as a ratio", {
  expect_match(sample_size_text(external_study()), "design effect 1.50", fixed = TRUE)
})
