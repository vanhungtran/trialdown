# The event tables of a single-arm trial have a column for all participants, who
# receive the same treatment
test_that("the tables of a single-arm trial count each cohort and all participants", {
  x <- example_of("single_arm")
  d <- x$adsl
  r <- d[d$ENRLFL == "Y", ]
  groups <- c(x$arms, "Total")
  of <- function(z, j, arm) if (j == 4) z else z[z[[arm]] %in% groups[j], ]
  m <- rows_of(tlf_disposition(d))
  s <- rows_of(tlf_sets(d, sets = c("Full analysis set" = "FASFL", "Response-evaluable set" = "RESPFL")))
  expect_identical(unname(m["Screened", ]), c("", "", "", as.character(nrow(d))))
  expect_identical(unname(m["Not enrolled", 4]), as.character(sum(d$ENRLFL == "N")))
  ended <- which(rownames(m) == "Treatment ended")
  left <- which(rownames(m) == "Discontinued the trial")
  for (j in 1:4) {
    z <- of(r, j, "TRT01P")
    expect_identical(unname(m["Enrolled", j]), as.character(nrow(z)))
    expect_count(m["Treated", j], sum(z$SAFFL == "Y"), nrow(z))
    expect_count(m[ended, j], sum(!is.na(z$DCTREAS)), nrow(z))
    expect_count(m["Treatment ongoing", j], sum(z$SAFFL == "Y" & is.na(z$DCTREAS)), nrow(z))
    expect_count(m[left, j], sum(!is.na(z$DCSREAS)), nrow(z))
    for (why in unique(na.omit(r$DCTREAS))) {
      row <- ended + which(rownames(m)[-seq_len(ended)] == why)[1]
      expect_count(m[row, j], sum(z$DCTREAS %in% why), nrow(z))
    }
    expect_count(s["Response-evaluable set", j], sum(z$RESPFL == "Y"), nrow(z))
  }

  safe <- d[d$SAFFL == "Y", ]
  N <- arm_n(safe)
  expect_equal(N, c(vapply(x$arms, function(k) sum(safe$TRT01A == k), 1L), Total = nrow(safe)), ignore_attr = "names")
  ae <- x$adae
  o <- rows_of(tlf_ae_overview(ae, N, kinds = ae_kinds(grades = TRUE)))
  t <- rows_of(tlf_ae_terms(ae, N))
  for (j in 1:4) {
    z <- of(ae, j, "TRTA")
    expect_count(o["Any adverse event", j], length(unique(z$USUBJID)), N[[j]], nrow(z))
    y <- z[z$AESER == "Y", ]
    expect_count(o["Serious", j], length(unique(y$USUBJID)), N[[j]], if (nrow(y)) nrow(y))
    y <- z[z$AETOXGR %in% c("3", "4", "5"), ]
    expect_count(o["Grade 3 or higher", j], length(unique(y$USUBJID)), N[[j]], if (nrow(y)) nrow(y))
    y <- z[z$AEDECOD == "Hypertension", ]
    expect_count(t["Hypertension", j], length(unique(y$USUBJID)), N[[j]], if (nrow(y)) nrow(y))
  }
  b <- block(tlf_baseline(safe, c("Age (years)" = "AGE"), arm = "TRT01A"), "Age (years)")
  expect_summary(b[, 4], safe$AGE, 0)
})

test_that("each participant is in the row of the highest grade", {
  x <- example_of("single_arm")
  N <- arm_n(x$adsl[x$adsl$SAFFL == "Y", ])
  t <- tlf_ae_terms(x$adae, N, events = FALSE, severity = "AETOXGR",
                    severity_levels = c("Grade 1" = "1", "Grade 2" = "2", "Grade 3" = "3", "Grade 4" = "4", "Grade 5" = "5"))
  m <- rows_of(t)
  for (term in c("Diarrhoea", "Fatigue")) {
    at <- which(rownames(m) == term)
    expect_identical(rownames(m)[at + 1:5], paste("Grade", 1:5))
    z <- x$adae[x$adae$AEDECOD == term, ]
    worst <- tapply(as.integer(z$AETOXGR), z$USUBJID, max)
    arm <- z$TRTA[match(names(worst), z$USUBJID)]
    for (j in 1:4) for (g in 1:5) {
      expect_count(m[at + g, j], sum(worst == g & (j == 4 | arm == names(N)[j])), N[[j]])
    }
  }
})

test_that("the shift table names its rows and columns", {
  x <- example_of("single_arm")
  d <- x$adlb[x$adlb$PARAMCD == "ALT" & x$adlb$WORSTFL == "Y", ]
  t <- tlf_shift(d, "BTOXGR", "ATOXGR", categories = c("Grade 0" = "0", "Grade 1" = "1", "Grade 2" = "2", "Grade 3" = "3"),
                 columns = "highest grade after baseline")
  expect_identical(headers(t)[-1], c("Grade 0", "Grade 1", "Grade 2", "Grade 3", "Total"))
  m <- rows_of(t)
  expect_true(all(c("Baseline grade 0", "Baseline grade 3") %in% rownames(m)))
  expect_match(unlist(t$footer$dataset), "Columns: highest grade after baseline", all = FALSE)
  all <- m[tail(which(startsWith(rownames(m), "Total (N")), 1) + 1:4, ]
  for (i in 0:3) for (j in 0:3) expect_count(all[i + 1, j + 1], sum(d$BTOXGR == i & d$ATOXGR == j), nrow(d))
  expect_error(tlf_shift(transform(d, ATOXGR = "9"), "BTOXGR", "ATOXGR", categories = as.character(0:3)), "Not in categories: 9")
})

test_that("a column for all participants needs one arm for each", {
  s <- read_study(example_study("single_arm"))
  d <- data.frame(USUBJID = c(1, 1, 2), TRT01A = arm_labels(s))
  expect_error(arm_n(d), "A participant is in several arms")
  expect_equal(unname(arm_n(d, total = FALSE)), c(1, 1, 1))
  read_study(example_study())
  expect_identical(names(arm_n(data.frame(USUBJID = 1:2, TRT01A = c("Product X", "Vehicle")))), c("Product X", "Vehicle"))
})
