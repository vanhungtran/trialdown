# The simulated data as files, read back in the way a user brings in real data

as_files <- function(d, type) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  for (k in names(d)) {
    x <- d[[k]]
    # A SAS file knows text and numbers only
    x[] <- lapply(x, function(v) if (is.factor(v)) as.character(v) else v)
    f <- file.path(dir, paste0(k, ".", type))
    if (type == "xpt") haven::write_xpt(x, f, version = 5, name = k) else saveRDS(x, f)
  }
  dir
}

same_data <- function(got, d) {
  expect_named(got, sort(names(d)))
  for (k in names(d)) {
    x <- d[[k]]
    y <- got[[k]]
    expect_named(y, names(x))
    expect_s3_class(y, "data.frame", exact = TRUE)
    for (v in names(x)) {
      # The simulation has "" in adtrt for participants who were not treated
      expect_identical(as.character(y[[v]]), replace(as.character(x[[v]]), x[[v]] %in% "", NA), info = paste(k, v))
      if (v %in% c("AVISIT", "ATPT")) expect_identical(levels(y[[v]]), levels(x[[v]]), info = paste(k, v))
    }
  }
}

test_that("data from SAS transport files are those that were written", {
  skip_if_not_installed("haven")
  for (design in c("parallel", "crossover", "dose_escalation", "single_arm")) {
    study <- read_study(example_study(design))
    d <- example_trial_data(study)
    expect_no_warning(got <- read_trial_data(as_files(d, "xpt")))
    same_data(got, d)
  }
})

test_that("RDS files and a list give the same", {
  study <- read_study(example_study())
  d <- example_trial_data(study)
  expect_no_warning(got <- read_trial_data(as_files(d, "rds")))
  same_data(got, d)
  names(d) <- toupper(names(d))
  expect_no_warning(got <- read_trial_data(d[order(names(d))]))
  names(d) <- tolower(names(d))
  same_data(got, d)
})

test_that("visits have the order of their numbers, not of the first participant", {
  read_study(example_study("dose_escalation"))
  x <- data.frame(USUBJID = c("1", "1", "2", "2", "2"), AVISITN = c(0, 12, 0, 4, 12),
                  AVISIT = c("Baseline", "Week 12", "Baseline", "Week 4", "Week 12"))
  expect_no_warning(got <- read_trial_data(list(advs = x)))
  expect_identical(levels(got$advs$AVISIT), c("Baseline", "Week 4", "Week 12"))
  x$AVISITN <- NULL
  expect_warning(got <- read_trial_data(list(advs = x)), "advs has no column AVISITN")
  expect_identical(levels(got$advs$AVISIT), c("Baseline", "Week 12", "Week 4"))
})

test_that("blank text is a missing value", {
  read_study(example_study("dose_escalation"))
  x <- data.frame(aerel = c("RELATED", "", "  "), astdy = c(1, NA, 3))
  got <- read_trial_data(list(ADAE = x))
  expect_identical(got$adae, data.frame(AEREL = c("RELATED", NA, NA), ASTDY = c(1, NA, 3)))
})

test_that("adtrt is made from adsl, but not in a cross-over trial", {
  adsl <- data.frame(USUBJID = c("1", "2", "3"), TRT01A = c("Product X", "Vehicle", ""), SAFFL = c("Y", "Y", "N"))
  read_study(example_study())
  got <- read_trial_data(list(adsl = adsl))
  expect_identical(got$adtrt, data.frame(USUBJID = c("1", "2"), TRTA = c("Product X", "Vehicle")))
  read_study(example_study("crossover"))
  expect_null(read_trial_data(list(adsl = adsl))$adtrt)
})

test_that("the check says nothing on the simulated data", {
  for (design in c("parallel", "crossover", "within_person", "dose_escalation", "single_arm", "adaptive", "dose_selection",
                   "factorial", "bioequivalence", "equivalence")) {
    study <- read_study(example_study(design))
    d <- example_trial_data(study)
    expect_no_warning(said <- check_trial_data(d))
    expect_identical(said, character())
    need <- needed_columns(study)
    expect_identical(setdiff(names(need), names(d)), character())
    for (k in names(need)) expect_identical(setdiff(need[[k]], names(d[[k]])), character(), info = paste(design, k))
  }
})

test_that("the check names what is missing", {
  study <- read_study(example_study())
  d <- example_trial_data(study)
  expect_warning(check_trial_data(d[setdiff(names(d), c("adcm", "adeff"))]), "There is no data set adeff, adcm")
  d$adae$AEREL <- d$adae$AESER <- NULL
  expect_warning(check_trial_data(d), "adae has no column AEREL, AESER")
})

test_that("the check finds two endpoints and repeated records", {
  study <- read_study(example_study())
  d <- example_trial_data(study)
  two <- transform(d$adeff, PARAMCD = "SECOND")
  expect_warning(check_trial_data(within(d, adeff <- rbind(adeff, two))), "adeff has several records.*one PARAMCD")
  expect_warning(check_trial_data(within(d, adlb <- rbind(adlb, adlb[5, ]))), "adlb has several records.*visit or parameter")
  expect_warning(check_trial_data(within(d, adsl <- rbind(adsl, adsl[5, ]))), "adsl has several records for one participant, for")
  # Each period of a cross-over trial has its own values
  study <- read_study(example_study("crossover"))
  d <- example_trial_data(study)
  expect_no_warning(check_trial_data(d))
  d$adeff$APERIOD <- d$adeff$TRTP <- NULL
  expect_length(grep("several records", suppressWarnings(check_trial_data(d))), 1)
})

test_that("the check names codes that are not counted, and recode answers it", {
  study <- read_study(example_study())
  plain <- d <- example_trial_data(study)
  d$adsl$SEX <- ifelse(d$adsl$SEX == "Female", "F", "M")
  d$adlb$ANRIND <- toupper(d$adlb$ANRIND)
  d$adlb$BNRIND <- toupper(d$adlb$BNRIND)
  d$adae$AEREL <- ifelse(d$adae$AEREL == "RELATED", "Y", "N")
  d$adae$TRTEMFL[1] <- "1"
  said <- suppressWarnings(check_trial_data(read_trial_data(d)))
  expect_length(said, 5)
  expect_match(said, "adsl: SEX has (F, M|M, F), but the report counts Female, Male", all = FALSE)
  expect_match(said, "adae: AEREL has ", all = FALSE)
  expect_match(said, "adae: TRTEMFL has 1, but the report counts Y, N", all = FALSE)
  range <- c(LOW = "Low", NORMAL = "Normal", HIGH = "High")
  got <- read_trial_data(d, recode = list(
    SEX = c(F = "Female", M = "Male"), ANRIND = range, BNRIND = range,
    AEREL = c(Y = "RELATED", N = "NOT RELATED"), TRTEMFL = c("1" = "Y")
  ))
  expect_no_warning(check_trial_data(got))
  expect_identical(got$adsl$SEX, plain$adsl$SEX)
  expect_identical(got$adae$AEREL, plain$adae$AEREL)
  expect_identical(got$adlb$ANRIND, plain$adlb$ANRIND)
})

test_that("the report runs with the listed columns only", {
  skip_if_not_installed("nlme")
  # The example of each design, and the arguments of create_trial() that give its template
  cases <- list(parallel = list(design = "parallel"), crossover = list(design = "crossover"),
                within_person = list(design = "within_person"), dose_escalation = list(design = "dose_escalation"),
                single_arm = list(design = "single_arm"), adaptive = list(design = "adaptive"),
                dose_selection = list(design = "dose_selection"), factorial = list(design = "factorial"),
                bioequivalence = list(design = "bioequivalence"),
                equivalence = list(design = "parallel", comparison = "equivalence"),
                binary = list(design = "parallel", endpoint = "binary"),
                time_to_event = list(design = "parallel", endpoint = "time_to_event"))
  # Endpoints without a finished example keep the study file of the template, with numbers for the sample size
  sizes <- list(binary = list(p_test = 0.5, p_control = 0.3, power = 0.9),
                time_to_event = list(hazard_ratio = 0.65, event_control = 0.5, power = 0.9, dropout = 0.1))
  for (design in names(cases)) {
    dir <- file.path(withr::local_tempdir(), "t")
    pk <- design %in% c("parallel", "crossover", "dose_escalation", "single_arm")
    suppressMessages(do.call(create_trial, c(list(dir, documents = "report", pk = pk), cases[[design]])))
    if (design %in% names(sizes)) {
      file <- file.path(dir, "study.yml")
      s <- yaml::read_yaml(file)
      s$sample_size[names(sizes[[design]])] <- sizes[[design]]
      yaml::write_yaml(s, file)
    } else {
      fill_study(dir, design)
    }
    study <- read_study(file.path(dir, "study.yml"))
    study$analysis_sets <- c(study$analysis_sets, list(list(name = "Pharmacokinetic set")))
    d <- example_trial_data(study)
    need <- needed_columns(study)
    d <- Map(function(x, k) x[need[[k]]], d[names(need)], names(need))
    lines <- read_lines(file.path(dir, "report.Rmd"))
    # The models of a factorial trial name the treatments by their ids under factors:,
    # FIRST and SECOND in the template; the user writes in the ids of the trial
    if (design == "factorial") {
      ids <- vapply(study$factors, function(f) f$id, "")
      lines <- gsub("\\bSECOND\\b", ids[2], gsub("\\bFIRST\\b", ids[1], lines, perl = TRUE), perl = TRUE)
    }
    fence <- grepl("^```", lines)
    code <- parse(text = lines[cumsum(fence) %% 2 == 1 & !fence], encoding = "UTF-8")
    env <- new.env(parent = globalenv())
    withr::with_dir(dir, for (e in code) {
      if (identical(e, quote(d <- example_trial_data(study)))) env$d <- d else utils::capture.output(eval(e, env))
    })
    # The listing of the adverse events is the last one
    expect_identical(env$d, d)
    expect_s3_class(eval(e, env), "flextable")
  }
})

test_that("a folder that cannot be read says why", {
  read_study(example_study())
  dir <- withr::local_tempdir()
  expect_error(read_trial_data(file.path(dir, "data")), "There is no folder")
  expect_error(read_trial_data(dir), "No file with the ending")
  saveRDS(data.frame(A = 1), file.path(dir, "adsl.rds"))
  saveRDS(data.frame(A = 1), file.path(dir, "ADSL2.rds"))
  file.copy(file.path(dir, "adsl.rds"), file.path(dir, "adsl.xpt"))
  expect_error(read_trial_data(dir), "More than one file for adsl")
})

test_that("tables of values stop if the visit or the parameter has no rows", {
  study <- read_study(example_study())
  d <- example_trial_data(study)
  expect_error(tlf_shift(d$adlb[0, ]), "no row")
  x <- d$advs[d$advs$AVISIT == "Baseline", ]
  expect_error(tlf_change(x), "no value and change at 'Baseline'")
})

test_that("CSV files are read with their dates, numbers and identifiers", {
  study <- read_study(example_study())
  d <- example_trial_data(study)
  dir <- withr::local_tempdir()
  d$adsl$TRTSDT <- as.Date("2027-03-01") + seq_len(nrow(d$adsl))
  for (k in names(d)) utils::write.csv(d[[k]], file.path(dir, paste0(toupper(k), ".csv")), row.names = FALSE, na = "")
  got <- read_trial_data(dir)
  expect_no_warning(check_trial_data(got))
  expect_setequal(names(got), names(d))
  expect_identical(got$adsl$SITEID, d$adsl$SITEID)
  expect_s3_class(got$adsl$TRTSDT, "Date")
  expect_equal(got$adsl$TRTSDT, d$adsl$TRTSDT)
  expect_equal(got$adeff$CHG, d$adeff$CHG)
  expect_identical(levels(got$adeff$AVISIT), levels(d$adeff$AVISIT))
  expect_equal(rows_of(tlf_ae_overview(got$adae, arm_n(got$adtrt, "TRTA"))), rows_of(tlf_ae_overview(d$adae, arm_n(d$adtrt, "TRTA"))))
})
