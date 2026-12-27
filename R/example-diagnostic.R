# Simulated data of a diagnostic accuracy study: one group of participants with the
# suspected target condition, one or two index tests and the reference standard on the day
# of enrolment, and a call one week later. The first index test has the sensitivity and the
# specificity of sample_size:, the second one a lower sensitivity and a higher specificity.
# The two tests err together more often than by chance (conditional dependence).
sim_diagnostic <- function(study) {
  group <- if (length(study$arms)) arm_labels(study)[1] else "All participants"
  tests <- index_tests(study)
  if (!nrow(tests)) tests <- data.frame(id = "INDEX", label = "Index test")
  k <- min(2L, nrow(tests))
  plan <- tryCatch(sample_size(study), error = function(e) list())
  value <- function(x, default) if (is.numeric(x) && length(x) == 1 && !is.na(x)) x else default
  n <- as.integer(value(plan$randomised, 200))
  prevalence <- value(plan$prevalence, 0.3)
  se1 <- value(plan$sensitivity, 0.85)
  sp1 <- value(plan$specificity, 0.95)
  se <- c(se1, max(0.05, se1 - 0.12))
  sp <- c(sp1, min(0.99, sp1 + 0.02))

  n_fail <- max(3L, round(0.08 * n))
  m <- n + n_fail
  enrolled <- c(rep(TRUE, n), rep(FALSE, n_fail))
  # Two enrolled participants withdraw before a sample is taken
  tested <- enrolled & seq_len(m) > 2
  turn <- sample(m)
  adsl <- data.frame(USUBJID = sprintf("%s-%04d", gsub("[^A-Za-z0-9-]", "", study$id %||% "S"), turn),
                     SITEID = pick(sprintf("%02d", 1:4), m, c(4, 3, 2, 2)), ENRLFL = ifelse(enrolled, "Y", "N"),
                     SFREAS = NA_character_)
  adsl$SFREAS[!enrolled] <- pick(c("Eligibility criteria not met", "Withdrawal of consent", "Other"), n_fail, c(6, 2, 1))
  adsl$TRT01P <- ifelse(enrolled, group, NA)
  adsl$TRT01A <- ifelse(tested, group, NA)
  adsl$AGE <- round(pmin(85, pmax(18, stats::rnorm(m, 44, 16))))
  adsl$SEX <- pick(c("Female", "Male"), m, c(0.55, 0.45))
  adsl$RACE <- pick(c("White", "Black", "Asian", "Other"), m, c(0.78, 0.07, 0.11, 0.04))

  # The target condition by the reference standard; a few samples give no result
  condition <- runif_flag(m, prevalence)
  reference <- ifelse(condition, "Positive", "Negative")
  reference[!tested | runif_flag(m, 0.03)] <- NA
  # Severity of the condition in those with it, the final diagnosis in those without
  adsl$SEVCAT <- ifelse(tested & condition, pick(c("Mild", "Moderate", "Severe"), m, c(5, 3, 1)), NA)
  adsl$ALTDX <- ifelse(tested & !condition, pick(c("Other infection", "Non-infectious cause", "No diagnosis"), m, c(5, 2, 3)), NA)

  # Index tests: correlated errors through a common normal variable
  z1 <- stats::rnorm(m)
  z <- cbind(z1, 0.4 * z1 + sqrt(1 - 0.4^2) * stats::rnorm(m))
  result <- vapply(seq_len(k), function(j) {
    r <- ifelse(z[, j] < stats::qnorm(ifelse(condition, se[j], 1 - sp[j])), "Positive", "Negative")
    r[runif_flag(m, 0.015)] <- "Indeterminate"
    r[runif_flag(m, 0.005) | !tested] <- NA
    r
  }, character(m))
  who <- which(tested)
  adeff <- do.call(rbind, lapply(seq_len(k), function(j) {
    data.frame(USUBJID = adsl$USUBJID[who], SITEID = adsl$SITEID[who], PARAMCD = tests$id[j], PARAM = tests$label[j],
               AVALC = result[who, j], REFC = reference[who])
  }))
  adeff <- adeff[order(adeff$USUBJID, match(adeff$PARAMCD, tests$id)), ]
  rownames(adeff) <- NULL

  # Deviations; the important ones leave the per-protocol set
  dv <- data.frame(DVCAT = c("Assessments", "Assessments", "Eligibility", "Assessments"),
                   DVTERM = c("Reference sample taken more than 2 hours after the index test",
                              "Index test read outside the reading time", "Exclusion criterion met",
                              "Questionnaire on symptoms incomplete"),
                   DVIMP = c("Y", "Y", "Y", "N"), w = c(3, 2, 1, 4))
  j <- sample(nrow(dv), max(4, round(0.06 * length(who))), TRUE, dv$w)
  i <- who[sample.int(length(who), length(j), TRUE)]
  addv <- unique(data.frame(USUBJID = adsl$USUBJID[i], TRTP = group, dv[j, 1:3], DVSTDY = 1L))
  addv <- addv[order(addv$USUBJID), ]
  rownames(addv) <- NULL
  important <- unique(addv$USUBJID[addv$DVIMP == "Y"])
  adsl$SAFFL <- ifelse(tested, "Y", "N")
  adsl$FASFL <- ifelse(tested & !is.na(reference), "Y", "N")
  adsl$PPROTFL <- ifelse(adsl$FASFL == "Y" & !adsl$USUBJID %in% important, "Y", "N")
  # The call after one week is missed by a few
  lost <- tested & runif_flag(m, 0.02)
  adsl$EOSSTT <- ifelse(!enrolled, NA, ifelse(tested & !lost, "COMPLETED", "DISCONTINUED"))
  adsl$DCSREAS <- ifelse(enrolled & !tested, "Withdrawal of consent", ifelse(lost, "Lost to follow-up", NA))

  # Events of the sampling, on the day of the tests
  terms <- data.frame(AEBODSYS = c("Injury, poisoning and procedural complications", "Respiratory, thoracic and mediastinal disorders",
                                   "Nervous system disorders", "Nervous system disorders"),
                      AEDECOD = c("Procedural pain", "Epistaxis", "Headache", "Presyncope"),
                      related = c(TRUE, TRUE, FALSE, TRUE), w = c(6, 3, 3, 1))
  e <- max(3L, round(0.07 * length(who)))
  t <- sample(nrow(terms), e, TRUE, terms$w)
  adae <- data.frame(USUBJID = adsl$USUBJID[who[sample.int(length(who), e, TRUE)]], TRTA = group, AEBODSYS = terms$AEBODSYS[t],
                     AEDECOD = terms$AEDECOD[t], ASTDY = 1L, AENDY = 1L + pick(0:1, e, c(3, 1)),
                     AESEV = pick(c("MILD", "MODERATE"), e, c(5, 1)), AEREL = ifelse(terms$related[t], "RELATED", "NOT RELATED"),
                     AESER = "N", AEACN = "NOT APPLICABLE", AEOUT = "RECOVERED/RESOLVED", TRTEMFL = "Y")
  adae <- adae[!duplicated(adae[c("USUBJID", "AEDECOD")]), ]
  adae <- adae[order(adae$USUBJID), ]
  rownames(adae) <- NULL

  people <- adsl[tested, ]
  list(adsl = adsl, adeff = adeff, adae = adae,
       admh = sim_terms(people, data.frame(USUBJID = people$USUBJID, TRTA = group), "MH"), addv = addv)
}
