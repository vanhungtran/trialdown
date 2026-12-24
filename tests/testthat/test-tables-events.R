for (design in designs) {
  test_that(paste("adverse events are counted right:", design), {
    x <- example_of(design)
    ae <- x$adae[x$adae$TRTEMFL == "Y", ]
    treated <- x$adtrt[x$adtrt$TRTA != "", ]
    N <- arm_n(treated, "TRTA")
    expect_equal(c(N), vapply(names(N), function(k) length(unique(treated$USUBJID[treated$TRTA == k])), 1L))
    check <- function(m, row, z) {
      for (j in seq_along(N)) {
        y <- z[z$TRTA == names(N)[j], ]
        expect_count(m[row, j], length(unique(y$USUBJID)), N[[j]], if (nrow(y)) nrow(y))
      }
    }

    m <- rows_of(tlf_ae_terms(ae, N))
    check(m, "Any adverse event", ae)
    for (s in unique(ae$AEBODSYS)) check(m, s, ae[ae$AEBODSYS == s, ])
    for (p in unique(ae$AEDECOD)) check(m, p, ae[ae$AEDECOD == p, ])
    expect_equal(nrow(m), 1 + length(unique(ae$AEBODSYS)) + length(unique(ae$AEDECOD)))

    o <- rows_of(tlf_ae_overview(ae, N))
    check(o, "Any adverse event", ae)
    check(o, "Related to treatment", ae[ae$AEREL == "RELATED", ])
    check(o, "Severe", ae[ae$AESEV == "SEVERE", ])
    check(o, "Serious", ae[ae$AESER == "Y", ])
    check(o, "Serious and related to treatment", ae[ae$AESER == "Y" & ae$AEREL == "RELATED", ])
    check(o, "Leading to discontinuation of treatment", ae[ae$AEACN == "DRUG WITHDRAWN", ])
    check(o, "Leading to death", ae[ae$AEOUT == "FATAL", ])
  })

  test_that(paste("each participant counts under the highest severity:", design), {
    x <- example_of(design)
    ae <- x$adae
    N <- arm_n(x$adtrt[x$adtrt$TRTA != "", ], "TRTA")
    m <- rows_of(tlf_ae_terms(ae, N, severity = "AESEV", events = FALSE))
    grade <- c(MILD = 1, MODERATE = 2, SEVERE = 3)
    for (p in unique(ae$AEDECOD)) {
      i <- which(rownames(m) == p)
      expect_equal(rownames(m)[i + 1:3], c("Mild", "Moderate", "Severe"))
      for (j in seq_along(N)) {
        z <- ae[ae$AEDECOD == p & ae$TRTA == names(N)[j], ]
        top <- vapply(split(grade[z$AESEV], z$USUBJID), max, 1)
        for (g in 1:3) expect_count(m[i + g, j], sum(top == g), N[[j]])
      }
    }
  })

  test_that(paste("medication and history are counted right:", design), {
    x <- example_of(design)
    by <- if (design == "crossover") "TRTSEQP" else "TRTA"
    people <- x$adsl[x$adsl$SAFFL == "Y", ]
    N <- arm_n(people, if (design == "crossover") "TRTSEQP" else "TRT01A")
    for (kind in c("cm", "mh")) {
      d <- x[[paste0("ad", kind)]]
      class <- if (kind == "cm") "CMCLAS" else "MHBODSYS"
      term <- if (kind == "cm") "CMDECOD" else "MHDECOD"
      m <- rows_of(tlf_terms(d, N, class = class, term = term, arm = by, any = "Any"))
      for (row in rownames(m)) {
        hit <- if (row == "Any") rep(TRUE, nrow(d)) else d[[class]] == row | d[[term]] == row
        for (j in seq_along(N)) {
          expect_count(m[row, j], length(unique(d$USUBJID[hit & d[[by]] == names(N)[j]])), N[[j]])
        }
      }
    }
  })
}

small_events <- function() {
  study <- read_study(example_study())
  data.frame(USUBJID = c(1, 1, 1, 2, 3, 3), TRTA = rep(arm_labels(study), c(4, 2)),
             AEBODSYS = c("Skin", "Skin", "Nerves", "Skin", "Nerves", NA),
             AEDECOD = c("Itch", "Itch", "Headache", "Rash", "Headache", "Fall"),
             AESEV = c("MILD", "SEVERE", "MILD", "MILD", "MODERATE", "MILD"))
}

test_that("a participant with two events of one kind counts once", {
  ae <- small_events()
  N <- setNames(c(10L, 5L), arm_labels())
  m <- rows_of(tlf_ae_terms(ae, N))
  expect_equal(m["Any adverse event", ], c("2 (20.0) 4", "1 (20.0) 2"), ignore_attr = TRUE)
  expect_equal(m["Itch", ], c("1 (10.0) 2", "0"), ignore_attr = TRUE)
  expect_equal(m["Not coded", ], c("0", "1 (20.0) 1"), ignore_attr = TRUE)
  s <- rows_of(tlf_ae_terms(ae, N, severity = "AESEV", events = FALSE))
  i <- which(rownames(s) == "Itch")
  expect_equal(s[i + 1:3, 1], c("0", "0", "1 (10.0)"), ignore_attr = TRUE)
})

test_that("rows are sorted by frequency or by name, and rare terms can go", {
  ae <- small_events()
  N <- setNames(c(10L, 5L), arm_labels())
  expect_equal(rownames(rows_of(tlf_ae_terms(ae, N)))[2:3], c("Nerves", "Headache"))
  expect_equal(rownames(rows_of(tlf_ae_terms(ae[!is.na(ae$AEBODSYS), ], N, sort = "alphabet"))),
               c("Any adverse event", "Nerves", "Headache", "Skin", "Itch", "Rash"))
  m <- tlf_ae_terms(ae, N, at_least = 15)
  # Headache: 1 of 5 in one arm. Itch and Rash: 1 of 10. The class goes with them.
  expect_equal(rownames(rows_of(m)), c("Any adverse event", "Nerves", "Headache", "Not coded", "Fall"))
  expect_match(m$footer$dataset[[1]], "at least 15%", all = FALSE)
})

test_that("events that cannot be placed stop the table", {
  ae <- small_events()
  N <- setNames(c(10L, 5L), arm_labels())
  expect_error(tlf_ae_terms(ae), "arm_n()", fixed = TRUE)
  expect_error(tlf_ae_overview(ae), "arm_n()", fixed = TRUE)
  expect_error(tlf_ae_terms(ae, N[1]), "arm without participants in N: Vehicle")
  bad <- ae
  bad$TRTA[1] <- NA
  expect_error(tlf_ae_terms(bad, N), "1 record(s) have no arm", fixed = TRUE)
  expect_error(tlf_ae_overview(bad, N, list(Any = function(d) rep(TRUE, nrow(d)))), "no arm")
  bad <- ae
  bad$AESEV[1] <- "LIFE-THREATENING"
  expect_error(tlf_ae_terms(bad, N, severity = "AESEV"), "LIFE-THREATENING")
  expect_error(tlf_ae_overview(ae, N, list(Other = function(d) d$NOTHERE == "Y")), "is its column in the data")
})

test_that("a device has its own rows", {
  expect_equal(names(ae_kinds(TRUE))[2], "Adverse device effect")
  expect_length(ae_kinds(TRUE), length(ae_kinds()))
})

test_that("an overview without any record of a kind shows 0", {
  study <- read_study(example_study())
  N <- setNames(c(10L, 5L), arm_labels())
  none <- example_trial_data(study)$adae[0, ]
  expect_true(all(rows_of(tlf_ae_overview(none, N)) == "0"))
  expect_true(all(rows_of(tlf_ae_terms(none, N)) == "0"))
})
