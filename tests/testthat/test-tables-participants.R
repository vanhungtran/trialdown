for (design in designs) {
  test_that(paste("characteristics are those of the data:", design), {
    x <- example_of(design)
    arm <- if (design == "crossover") "TRTSEQP" else "TRT01P"
    d <- x$adsl[x$adsl$FASFL == "Y", ]
    groups <- c(if (design == "crossover") unlist(x$study$sequences) else x$arms, "Total")
    t <- tlf_baseline(d, arm = arm)
    expect_length(t$col_keys, length(groups) + 1)
    of <- function(k) if (k == "Total") d else d[d[[arm]] == k, ]
    for (j in seq_along(groups)) {
      z <- of(groups[j])
      expect_equal(headers(t)[j + 1], paste0(groups[j], " (N = ", nrow(z), ")"))
      for (l in c("Female", "Male")) expect_count(block(t, "Sex")[l, j], sum(z$SEX == l), nrow(z))
      for (l in c("White", "Black", "Asian", "Other")) expect_count(block(t, "Race")[l, j], sum(z$RACE == l), nrow(z))
      expect_summary(block(t, "Age (years)")[, j], z$AGE, 0)
      expect_summary(block(t, "Weight (kg)")[, j], z$WEIGHTBL, 1)
    }
  })

  test_that(paste("disposition and analysis sets are those of the data:", design), {
    x <- example_of(design)
    arm <- if (design == "crossover") "TRTSEQP" else "TRT01P"
    groups <- c(if (design == "crossover") unlist(x$study$sequences) else x$arms, "Total")
    d <- x$adsl
    r <- d[d$RANDFL == "Y", ]
    m <- rows_of(tlf_disposition(d, arm = arm))
    last <- length(groups)
    expect_equal(m["Screened", last], as.character(nrow(d)), ignore_attr = TRUE)
    expect_equal(m["Not randomised", last], as.character(sum(d$RANDFL == "N")), ignore_attr = TRUE)
    s <- rows_of(tlf_sets(d, arm = arm))
    for (j in seq_along(groups)) {
      z <- if (groups[j] == "Total") r else r[r[[arm]] == groups[j], ]
      expect_equal(m["Randomised", j], as.character(nrow(z)), ignore_attr = TRUE)
      expect_count(m["Treated", j], sum(z$SAFFL == "Y"), nrow(z))
      expect_count(m["Discontinued the trial", j], sum(!is.na(z$DCSREAS)), nrow(z))
      expect_count(m["Completed the trial", j], sum(is.na(z$DCSREAS)), nrow(z))
      # The reasons follow the row of the discontinued
      for (reason in unique(r$DCSREAS[!is.na(r$DCSREAS)])) {
        i <- tail(which(rownames(m) == reason), 1)
        expect_count(m[i, j], sum(z$DCSREAS %in% reason), nrow(z))
      }
      expect_count(s["Full analysis set", j], sum(z$FASFL == "Y"), nrow(z))
      expect_count(s["Per-protocol set", j], sum(z$PPROTFL == "Y"), nrow(z))
      expect_count(s["Safety set", j], sum(z$SAFFL == "Y"), nrow(z))
    }
  })
}

test_that("missing values have their own row and do not count in percentages", {
  study <- read_study(example_study())
  d <- data.frame(TRT01P = rep(arm_labels(study), c(4, 2)), SEX = c("Male", "Male", "Female", NA, "Male", "Male"))
  m <- block(tlf_baseline(d, c(Sex = "SEX")), "Sex")
  expect_equal(m[, 1], c("1 (33.3)", "2 (66.7)", "1"), ignore_attr = TRUE)
  expect_equal(m[, 3], c("1 (20.0)", "4 (80.0)", "1"), ignore_attr = TRUE)
  expect_equal(rownames(m), c("Female", "Male", "Missing"))
})

test_that("a category that is not in the list is added, not dropped", {
  study <- read_study(example_study())
  d <- data.frame(TRT01P = arm_labels(study), SEX = c("Male", "Intersex"))
  expect_equal(rownames(block(tlf_baseline(d, c(Sex = "SEX")), "Sex")), c("Female", "Male", "Intersex"))
})

test_that("participants without an arm are left out or reported", {
  study <- read_study(example_study())
  d <- data.frame(USUBJID = 1:3, TRT01P = c(arm_labels(study), NA), AGE = 30:32, RANDFL = "Y",
                  SAFFL = "Y", FASFL = "Y", PPROTFL = "Y", DCSREAS = NA)
  expect_equal(block(tlf_baseline(d, c(Age = "AGE")), "Age")["n", 3], "2", ignore_attr = TRUE)
  expect_error(tlf_disposition(d), "1 randomised participant(s) have no arm", fixed = TRUE)
  expect_error(tlf_sets(d), "1 randomised participant(s) have no arm", fixed = TRUE)
})

test_that("an unknown arm and a missing column stop with their names", {
  study <- read_study(example_study())
  expect_error(tlf_baseline(data.frame(TRT01P = "Other", AGE = 1), c(Age = "AGE")), "does not list: Other")
  expect_error(tlf_baseline(data.frame(TRT01P = "Vehicle"), c(Age = "AGE")), "Column not found: AGE")
})

test_that("a footnote of your own replaces the default", {
  study <- read_study(example_study())
  notes <- function(...) unlist(tlf_baseline(vars = c("Endpoint" = "STATUS"), levels = list(STATUS = c("Used", "No value")),
                                             study = study, ...)$footer$dataset)
  expect_true(any(grepl("participants with a value", notes(), fixed = TRUE)))
  own <- notes(notes = "Number of participants (% of N).")
  expect_true(any(own == "Number of participants (% of N)."))
  expect_false(any(grepl("participants with a value", own, fixed = TRUE)))
})
