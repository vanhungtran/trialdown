# Simulated data of a single-arm trial: cohorts with a response rate, the two
# stages of the design, and tumour assessments every 8 weeks (every 12 weeks
# after week 48). Times are simulated in days and given in months.
sim_single <- function(study) {
  arms <- arm_labels(study)
  k <- length(arms)
  plan <- tryCatch(sample_size(study), error = function(e) list(planned = NA))
  two <- plan$stages
  size <- if (!is.null(two)) two$n else if (is.na(plan$planned)) 25L else as.integer(ceiling(plan$planned / k))
  first <- if (is.null(two)) size else two$n1
  # The second cohort has the rate that is of no interest
  rate <- rep_len(c(1.25, 0.25, 1), k) * (two$p1 %||% 0.3)

  d <- do.call(rbind, lapply(seq_len(k), function(i) {
    best <- ifelse(runif_flag(size, rate[i]), "R", pick(c("SD", "PD", "NE"), size, c(58, 34, 8)))
    if (!is.null(two) && sum(best[seq_len(first)] == "R") <= two$r1) best <- best[seq_len(first)]
    n <- length(best)
    start <- 40 * (i - 1) + cumsum(ceiling(stats::rexp(n, 1 / 18)))
    # Recruitment waits until the last participant of stage 1 can be assessed
    if (n > first) start[(first + 1):n] <- start[(first + 1):n] + 112
    data.frame(arm = arms[i], stage = 1L + (seq_len(n) > first), best = best, start = start)
  }))
  n <- nrow(d)
  d$best[d$best == "R"] <- pick(c("CR", "PR"), sum(d$best == "R"), c(1, 6))
  d <- d[order(d$start), ]

  # Days from the first dose
  visits <- c(56 * 1:6, 336 + 84 * 1:20)
  seen <- function(day) vapply(day, function(x) visits[visits >= x - 0.5][1], 0)
  responds <- d$best %in% c("CR", "PR")
  d$response <- ifelse(responds, pick(c(56, 112), n, c(3, 2)), NA)
  gone <- ifelse(responds, seen(d$response + 57 + stats::rexp(n, 1 / 240)),
                 ifelse(d$best == "SD", visits[pick(2:6, n, c(5, 4, 3, 2, 1))], 56))
  # Not evaluable: death before the first assessment, or lost to follow-up before it
  early <- d$best == "NE"
  quit <- early & cumsum(early) %% 2 == 0
  d$progression <- ifelse(early, Inf, gone)
  d$death <- ceiling(ifelse(early, stats::runif(n, 20, 50), gone + 10 + stats::rexp(n, 1 / 260)))
  lost <- ifelse(runif_flag(n, 0.06) & !early, ceiling(stats::runif(n, 130, 500)), Inf)
  lost[quit] <- d$death[quit]
  d$death[quit] <- Inf
  cut <- max(d$start) + 365 - d$start
  last <- pmin(cut, lost)
  assessed <- vapply(last, function(x) max(1, visits[visits <= x]), 0)
  why <- ifelse(lost < cut, "Lost to follow-up", "Still in follow-up")
  event <- pmin(d$progression, d$death)
  pfs <- event <= last
  dead <- d$death <= last

  total <- n + 1L
  n_fail <- max(2L, round(0.14 * n))
  enrolled <- c(rep(TRUE, total), rep(FALSE, n_fail))
  m <- length(enrolled)
  turn <- sample(m)
  adsl <- data.frame(
    USUBJID = sprintf("%s-%04d", gsub("[^A-Za-z0-9-]", "", study$id %||% "S"), turn),
    SITEID = pick(sprintf("%02d", 1:12), m), ENRLFL = ifelse(enrolled, "Y", "N"), SFREAS = NA_character_
  )
  adsl$SFREAS[!enrolled] <- pick(c("Eligibility criteria not met", "Withdrawal of consent", "Other"), n_fail, c(7, 2, 1))
  i <- seq_len(n)
  # One participant is enrolled and leaves before the first dose
  adsl$TRT01P <- c(d$arm, arms[k], rep(NA, n_fail))
  adsl$TRT01A <- c(d$arm, rep(NA, n_fail + 1))
  adsl$STAGE <- c(d$stage, rep(NA, n_fail + 1))
  adsl$TRTSDT <- as.Date("2027-03-01") + c(d$start, rep(NA, n_fail + 1))
  adsl$AGE <- round(pmin(84, pmax(24, stats::rnorm(m, 61, 10))))
  adsl$SEX <- pick(c("Female", "Male"), m, c(0.46, 0.54))
  adsl$RACE <- pick(c("White", "Black", "Asian", "Other"), m, c(0.8, 0.06, 0.11, 0.03))
  adsl$HEIGHTBL <- round(stats::rnorm(m, ifelse(adsl$SEX == "Male", 176, 163), 7))
  adsl$WEIGHTBL <- round(stats::rnorm(m, 24.4, 3) * (adsl$HEIGHTBL / 100)^2, 1)
  adsl$BMIBL <- round(adsl$WEIGHTBL / (adsl$HEIGHTBL / 100)^2, 1)
  adsl$ECOGBL <- as.character(pick(0:1, m, c(0.45, 0.55)))
  adsl$PRIORLN <- pick(c("1", "2", "3 or more"), m, c(0.5, 0.35, 0.15))
  adsl$SAFFL <- adsl$FASFL <- ifelse(seq_len(m) <= n, "Y", "N")
  # Death before the first assessment counts as evaluable
  adsl$RESPFL <- ifelse(seq_len(m) <= n & c(!early | dead, rep(FALSE, n_fail + 1)), "Y", "N")

  # End of treatment: progression, death, an adverse event or a decision
  other <- ifelse(runif_flag(n, 0.12) & !early, ceiling(stats::runif(n, 30, 250)), Inf)
  other <- ifelse(responds, pmax(other, d$response + 60), other)
  off <- pmin(d$progression + 7, d$death, other, lost)
  goes_on <- off > cut
  days <- pmin(off, cut)
  reason <- ifelse(off == other, pick(c("Adverse event", "Decision of the participant"), n, c(3, 1)),
                   ifelse(off == d$death, "Death", ifelse(off == lost, "Lost to follow-up", "Progression")))
  adsl$DCTREAS <- c(ifelse(goes_on, NA, reason), rep(NA, n_fail + 1))
  adsl$DCSREAS <- c(ifelse(lost < pmin(cut, d$death), "Lost to follow-up", NA), "Withdrawal of consent", rep(NA, n_fail))
  adsl$EOSSTT <- ifelse(!enrolled, NA, ifelse(is.na(adsl$DCSREAS), "COMPLETED", "DISCONTINUED"))
  adsl$DTHFL <- c(ifelse(dead, "Y", "N"), rep("N", n_fail + 1))
  after <- c(ifelse(dead, d$death - pmin(days, d$death), NA), rep(NA, n_fail + 1))
  adsl$LDDTHGR1 <- ifelse(after <= 30, "Up to 30 days after the last dose", "More than 30 days after the last dose")

  id <- adsl$USUBJID[i]
  month <- function(x) round(x / 30.4375, 2)
  base <- data.frame(USUBJID = id, TRT01A = d$arm, STAGE = d$stage)
  change <- c(CR = 0, PR = 0, SD = 0, PD = 0)[d$best]
  change[d$best %in% "CR"] <- -100
  change[d$best %in% "PR"] <- -round(stats::runif(sum(d$best == "PR"), 31, 84))
  change[d$best %in% "SD"] <- round(stats::runif(sum(d$best == "SD"), -29, 19))
  change[d$best %in% "PD"] <- round(stats::runif(sum(d$best == "PD"), -8, 62))
  adrs <- data.frame(base, PARAMCD = "BOR", PARAM = "Best overall response, confirmed", AVALC = d$best,
                     PCHGBEST = unname(change),
                     DCRFL = ifelse(responds | (!early & event > 112), "Y", "N"))
  tte <- function(code, label, days, event, reason, keep = TRUE) {
    data.frame(base, PARAMCD = code, PARAM = label, AVAL = month(days), CNSR = ifelse(event, 0, 1), EVNTDESC = reason)[keep, ]
  }
  at <- ifelse(pfs, event, assessed)
  what <- ifelse(pfs, ifelse(event == d$death, "Death", "Progression"), why)
  adtte <- rbind(
    tte("PFS", "Progression-free survival (months)", at, pfs, what),
    tte("OS", "Overall survival (months)", ifelse(dead, d$death, last), dead, ifelse(dead, "Death", why)),
    tte("DOR", "Duration of response (months)", at - d$response, pfs, what, responds)
  )
  mark <- function(day, kind, keep) data.frame(USUBJID = id, AVAL = month(day), EVENT = kind)[keep & day <= last, ]
  kinds <- c("First response", "Progression", "Death")
  admark <- rbind(mark(ifelse(responds, d$response, Inf), kinds[1], responds), mark(d$progression, kinds[2], TRUE),
                  mark(d$death, kinds[3], TRUE))
  admark$EVENT <- factor(admark$EVENT, kinds)
  rownames(adrs) <- rownames(adtte) <- rownames(admark) <- NULL

  treated <- data.frame(USUBJID = id, SITEID = adsl$SITEID[i], APERIOD = 1L, TRTP = d$arm, TRTA = d$arm)
  interrupted <- stats::rpois(n, 0.7)
  reduced <- pmin(2L, stats::rpois(n, 0.35))
  dose <- round(400 * pmin(1, 1 - 0.045 * interrupted - 0.11 * reduced + stats::rnorm(n, 0, 0.015)))
  adex <- data.frame(treated[c("USUBJID", "APERIOD", "TRTA")], TRTDURD = days, TRTDURM = round(month(days), 1), NCYCLE = ceiling(days / 28),
                     ONGOFL = ifelse(goes_on, "Y", "N"), AVGDOSE = dose, RDI = round(dose / 4, 1),
                     NINTER = interrupted, NREDUC = reduced)
  pk <- sim_pk(treated, study)
  adsl$PKFL <- ifelse(adsl$USUBJID %in% pk$adpc$USUBJID, "Y", "N")
  adsl$DTHCAUS <- NA_character_
  adsl$DTHCAUS[adsl$DTHFL == "Y"] <- pick(c("The cancer", "Another cause", "Unknown"), sum(dead), c(17, 2, 1))
  people <- adsl[i, ]
  c(list(
    adsl = adsl, adtrt = treated, adrs = adrs, adtte = adtte, admark = admark,
    adae = sim_graded_events(treated, days, reason == "Adverse event" & !goes_on, reduced > 0),
    adlb = sim_grades(sim_lab(treated, "single_arm")), advs = sim_vitals(treated),
    adcm = sim_terms(people, treated, "CM"), admh = sim_terms(people, treated, "MH"),
    addv = sim_deviations(adsl[enrolled, ], treated), adex = adex
  ), pk)
}

# Events with a grade of 1 to 5; `stopped` participants have one that ended the
# treatment, `reduced` ones an event that led to a lower dose
sim_graded_events <- function(treated, days, stopped, reduced) {
  terms <- data.frame(
    AEBODSYS = c(rep("Gastrointestinal disorders", 3), rep("General disorders and administration site conditions", 2),
                 "Vascular disorders", "Metabolism and nutrition disorders", rep("Investigations", 2),
                 "Blood and lymphatic system disorders", "Nervous system disorders", "Skin and subcutaneous tissue disorders"),
    AEDECOD = c("Diarrhoea", "Nausea", "Vomiting", "Fatigue", "Oedema peripheral", "Hypertension", "Decreased appetite",
                "Alanine aminotransferase increased", "Aspartate aminotransferase increased", "Anaemia", "Headache", "Rash"),
    weight = c(16, 13, 7, 15, 4, 12, 9, 6, 5, 6, 5, 5)
  )
  n <- pmax(stopped + reduced, stats::rpois(nrow(treated), 3.2))
  i <- rep(seq_len(nrow(treated)), n)
  m <- length(i)
  k <- sample(nrow(terms), m, TRUE, terms$weight)
  grade <- pick(1:4, m, c(48, 34, 16, 2))
  out <- data.frame(treated[i, c("USUBJID", "APERIOD", "TRTA")], terms[k, 1:2], AETOXGR = grade,
                    AEREL = pick(c("NOT RELATED", "RELATED"), m, c(2, 3)), row.names = NULL)
  out$ASTDY <- pmax(1, ceiling(stats::runif(m) * pmin(days[i], 200)))
  out$AEACN <- ifelse(grade == 3 & runif_flag(m, 0.5), "DRUG INTERRUPTED", "DOSE NOT CHANGED")
  last <- !duplicated(i, fromLast = TRUE)
  start <- !duplicated(i)
  out$AEACN[start & reduced[i]] <- "DOSE REDUCED"
  out$AEACN[last & stopped[i]] <- "DRUG WITHDRAWN"
  changed <- out$AEACN %in% c("DOSE REDUCED", "DRUG WITHDRAWN")
  out$AETOXGR[changed] <- pmax(out$AETOXGR[changed], pick(2:3, sum(changed)))
  out$AESER <- ifelse(out$AETOXGR >= 3 & runif_flag(m, 0.3), "Y", "N")
  out$AEOUT <- pick(c("RECOVERED/RESOLVED", "NOT RECOVERED/NOT RESOLVED"), m, c(85, 15))
  out$AENDY <- out$ASTDY + stats::rpois(m, 9)
  out$TRTEMFL <- "Y"
  out$AETOXGR <- as.character(out$AETOXGR)
  out <- out[order(out$USUBJID, out$ASTDY), ]
  rownames(out) <- NULL
  out
}

# Grades of the liver enzymes by multiples of the upper limit, those of the other
# parameters by the reference range alone, and the worst value after baseline
sim_grades <- function(adlb) {
  liver <- adlb$PARAMCD %in% c("ALT", "AST")
  after <- adlb$AVISIT != "Baseline"
  high <- liver & after & runif_flag(nrow(adlb), 0.12)
  adlb$AVAL[high] <- round(adlb$A1HI[high] * stats::runif(sum(high), 1.1, 6.5))
  adlb$CHG[after] <- adlb$AVAL[after] - adlb$BASE[after]
  adlb$ANRIND <- ifelse(adlb$AVAL < adlb$A1LO, "Low", ifelse(adlb$AVAL > adlb$A1HI, "High", "Normal"))
  grade <- function(x) {
    g <- ifelse(x > adlb$A1HI, 1, 0) + (x > 3 * adlb$A1HI) + (x > 5 * adlb$A1HI) + (x > 20 * adlb$A1HI)
    ifelse(adlb$PARAMCD == "HGB", ifelse(x < adlb$A1LO, 1, 0) + (x < 100) + (x < 80), g)
  }
  adlb$ATOXGR <- as.character(grade(adlb$AVAL))
  adlb$BTOXGR <- as.character(grade(adlb$BASE))
  key <- paste(adlb$USUBJID, adlb$PARAMCD)
  rank <- ifelse(after, as.numeric(adlb$ATOXGR) * 100 + as.integer(adlb$AVISIT), -1)
  adlb$WORSTFL <- ifelse(after & rank == stats::ave(rank, key, FUN = max), "Y", "N")
  adlb
}
