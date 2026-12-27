#' Simulated trial data
#'
#' Invented data for the arms, the design and the planned number of participants
#' of a study, to try the report template before real data exist. From the
#' moment the function is called, every table and figure of the document carries
#' the note "Simulated data"; [trial_setup()] clears it.
#'
#' The data frames follow the naming of CDISC ADaM: `adsl` (participants), `adtrt`
#' (one row per participant and treatment received), `adeff` (primary endpoint by
#' visit or time point), `adae` (adverse events, with `TRTEMFL` for those that
#' began after the first dose), `adlb` (laboratory), `advs` (vital signs), `adcm`
#' (medication), `admh` (medical history), `addv` (protocol deviations) and
#' `adex` (exposure). `adpc` (concentrations) and `adpp` (pharmacokinetic
#' parameters) cover all arms except the control. A dose escalation has no
#' `adeff`. In a cross-over trial `adsl`, `adcm`, `admh`, `addv` and `adlb` hold
#' the treatment sequence in `TRTSEQP`. In a within-person trial they and `advs` hold
#' the allocation of the treatments to the sites in `TRTSEQP`; `adtrt` and `adeff` have one
#' row for each site, with the site in `LOC` and its treatment in `TRTP`, and an adverse event
#' at a treated site has the site in `AELOC` and its treatment in `TRTA`.
#'
#' A diagnostic accuracy study has `adsl`, `adeff`, `adae`, `admh` and `addv`. `adeff` has
#' one row for each participant and index test (`PARAMCD`, `PARAM`): the result in `AVALC`
#' (`"Positive"`, `"Negative"` or `"Indeterminate"`; missing if the test gave no result)
#' and the result of the reference standard in `REFC`. The first index test has the
#' `sensitivity` and `specificity` of `sample_size:`, a second one a sensitivity 0.12 lower
#' and a specificity 0.02 higher, and the two tests err together more often than by
#' chance. `adsl` has the severity of the target condition in those with it (`SEVCAT`) and
#' the final diagnosis in those without it (`ALTDX`); `FASFL` marks the participants with a
#' result of the reference standard.
#'
#' A randomised withdrawal (a `run_in:` section in the study file) has in `adsl` the
#' participants who started the open run-in (`ENRLFL`) and the reason why one of them was
#' not randomised (`RUNREAS`); `share_randomised` of `sample_size:` gives their number.
#' `adtte` has the time from randomisation to relapse in weeks, in a randomised period of
#' 36 weeks; with a binary endpoint, `adeff` has instead the maintained response (no relapse
#' from randomisation up to the visit) at weeks 4, 12, 24 and 36. `adae` has the events of
#' the run-in and of the randomised period, told apart by `APHASE`. The randomised period
#' ends at a relapse, when a participant leaves, or after 36 weeks: the duration of
#' treatment in `adex`, the study days of adverse events and protocol deviations, and the
#' last laboratory visit (`"End of treatment"`) follow this time.
#'
#' The data follow `primary_endpoint:` in the study file. If it is `binary`, `adeff` has
#' the response as `"Y"` or `"N"` in `AVALC` and as 1 or 0 in `AVAL`. If it is
#' `time_to_event`, `adtte` takes the place of `adeff`: the time in `AVAL`, 0 for an
#' event and 1 for a censored time in `CNSR`, the kind of event or the reason for
#' censoring in `EVNTDESC`, and the stratum of the randomisation in `STRAT1R`. In a trial
#' that randomises clusters, `CLUSTID` holds the cluster, and the included participants
#' have `ENRLFL`. In a trial with an interim analysis, `STAGE` in `adsl` holds the stage:
#' the participants randomised first form stage 1, as many as the share of the interim
#' analysis says.
#'
#' A single-arm trial has its cohorts in `TRT01A` and `TRTA`, and the enrolled
#' participants have `ENRLFL`. With a success rate as endpoint it has `adeff` with the
#' success in `AVALC`. With a tumour response there is no `adeff`, and `STAGE` holds the
#' stage of the design.
#' `adsl` has the flag `DTHFL` of participants who died, with the cause in
#' `DTHCAUS` and the time after the last dose in `LDDTHGR1`. In place of the
#' primary endpoint there are `adrs` (best overall response, best change in tumour
#' size and disease control),
#' `adtte` (progression-free survival, overall survival and duration of response,
#' with `CNSR` and the reason in `EVNTDESC`) and `admark` (response, progression
#' and death for [fig_swimmer()]). Events have a grade in `AETOXGR`; `adlb` has the
#' grades `ATOXGR` and `BTOXGR` and marks the worst value after baseline with
#' `WORSTFL`.
#'
#' @inheritParams cover_page
#' @param seed Seed of the random numbers. The state of the generator is
#'   restored afterwards.
#' @return A named list of data frames.
#' @export
#' @examples
#' d <- example_trial_data(read_study(example_study("crossover")))
#' names(d)
#' head(d$adeff)
example_trial_data <- function(study = current_study(), seed = 2027) {
  if (exists(".Random.seed", globalenv(), inherits = FALSE)) {
    old <- get(".Random.seed", globalenv())
    on.exit(assign(".Random.seed", old, globalenv()))
  } else {
    on.exit(rm(".Random.seed", envir = globalenv()))
  }
  set.seed(seed)
  design <- study$design %||% "parallel"
  if (is_tumour(study) || is_diagnostic(study)) {
    out <- if (is_diagnostic(study)) sim_diagnostic(study) else sim_single(study)
    the$simulated <- TRUE
    return(out)
  }
  # One arm with a success rate has the visits of a trial with parallel groups
  if (design == "single_arm") design <- "parallel"
  adsl <- sim_participants(study, design)
  adtrt <- sim_treatments(adsl, study, design)
  out <- list(adsl = adsl, adtrt = adtrt)
  be <- is_bioequivalence(study)
  if (design == "crossover" && !be) out$adeff <- sim_crossover(adtrt, study)
  if (design == "within_person") out$adeff <- sim_within(adtrt, study, adsl)
  if (design == "parallel") {
    type <- primary_type(study)
    out[[if (type == "time_to_event") "adtte" else "adeff"]] <-
      switch(type, continuous = sim_parallel, binary = if (is_withdrawal(study)) sim_maintained else sim_responses,
             time_to_event = if (is_withdrawal(study)) sim_relapse else sim_times)(adsl, study)
  }
  treated <- adtrt[adtrt$TRTA != "", ]
  # In a within-person trial the two treated sites of a participant are one record each; the
  # data of the participant come once
  people <- if (design == "within_person") treated[!duplicated(treated$USUBJID), ] else treated
  out <- c(out, list(
    adae = sim_events(people, adsl, design, control_arm(study),
                      device = identical(study$product_type, "device"), gap = if (be) washout_days(study) else 10),
    adlb = sim_lab(people, design),
    advs = sim_vitals(people),
    adcm = sim_terms(adsl[adsl$SAFFL == "Y", ], treated, "CM"),
    admh = sim_terms(adsl[adsl$SAFFL == "Y", ], treated, "MH"),
    addv = sim_deviations(adsl[adsl$RANDFL == "Y", ], treated),
    adex = sim_exposure(treated, design)
  ), if (be) sim_be(treated, study) else sim_pk(treated, study))
  if (is_withdrawal(study)) {
    out <- withdrawal_timing(out)
    out$adae <- run_in_events(out$adae, adsl, study)
  }
  if (design == "within_person") {
    out$adae <- within_events(out$adae, adsl, study)
    out$advs$TRTSEQP <- adsl$TRTSEQP[match(out$advs$USUBJID, adsl$USUBJID)]
  }
  pk_ids <- out$adpc$USUBJID
  # In a study of bioequivalence the pharmacokinetic set needs Cmax and AUC0-t of both products.
  # Its healthy volunteers have no chronic disease that the protocol excludes and take only the
  # medicines that it allows, and their blood is taken again on the day before the second dose
  if (be) {
    out$admh <- out$admh[!out$admh$MHDECOD %in% c("Hypertension", "Asthma"), ]
    women <- adsl$USUBJID[adsl$SEX == "Female"]
    out$adcm <- out$adcm[out$adcm$CMDECOD == "Paracetamol" | (grepl("estradiol", out$adcm$CMDECOD) & out$adcm$USUBJID %in% women), ]
    rownames(out$admh) <- rownames(out$adcm) <- NULL
    levels(out$adlb$AVISIT)[levels(out$adlb$AVISIT) == "Day 3"] <- "Period 2, day \u22121"
    pp <- out$adpp[out$adpp$PARAMCD %in% c("CMAX", "AUCLST") & !is.na(out$adpp$AVAL) & out$adpp$AVAL > 0, ]
    k <- tapply(paste(pp$TRTA, pp$PARAMCD), pp$USUBJID, function(x) length(unique(x)))
    pk_ids <- names(k)[k %in% 4]
  }
  out$adsl$PKFL <- ifelse(adsl$USUBJID %in% pk_ids, "Y", "N")
  # Who is not randomised as a person is enrolled
  names(out$adsl)[names(out$adsl) == "RANDFL"] <- entry(study)$flag
  if (is_external_control(study)) out <- sim_external(out, study)
  the$simulated <- TRUE
  out
}

pick <- function(x, n, prob = NULL) sample(x, n, replace = TRUE, prob = prob)

# Advantages over the control of the k arms that are not the control, from delta of
# sample_size() (one value for each dose of a trial that selects a dose); NULL while delta
# or sd is open
sim_advantages <- function(s, k) {
  delta <- s$delta
  if (is.null(delta) || anyNA(delta) || is.null(s$sd) || is.na(s$sd)) return(NULL)
  if (length(delta) == k) delta else rep(delta[1], k)
}

sim_participants <- function(study, design) {
  arms <- arm_labels(study)
  planned <- tryCatch(sample_size(study), error = function(e) list(planned = NA, randomised = NA))
  n <- planned$planned
  if (is.na(n)) n <- planned$randomised
  if (is.na(n)) n <- if (design == "parallel") 60 * length(arms) else 32
  n <- as.integer(n)
  cluster <- is_cluster(study)
  if (cluster) {
    per_arm <- if (is.null(planned$clusters) || is.na(planned$clusters)) 8L else planned$clusters
    k <- per_arm * length(arms)
    n <- max(n, 4L * k)
  }
  # In a randomised withdrawal some of those who start the open run-in are not randomised.
  # The other designs draw the same random numbers as before.
  run_in <- is_withdrawal(study)
  n_run <- if (run_in) run_in_only(planned, n) else 0L
  n_fail <- max(2L, round(0.14 * (n + n_run)))
  total <- n + n_run + n_fail
  sites <- if (design == "parallel") sprintf("%02d", 1:8) else "01"
  if (run_in) {
    status <- sample(rep(c("R", "O", "F"), c(n, n_run, n_fail)))
    rand <- status == "R"
    fail <- status == "F"
  } else {
    rand <- sample(c(rep(TRUE, n), rep(FALSE, n_fail)))
    fail <- !rand
  }
  adsl <- data.frame(
    USUBJID = sprintf("%s-%04d", gsub("[^A-Za-z0-9-]", "", study$id %||% "S"), seq_len(total)),
    SITEID = pick(sites, total), RANDFL = ifelse(rand, "Y", "N")
  )
  adsl$SFREAS <- NA_character_
  adsl$SFREAS[fail] <- pick(c("Eligibility criteria not met", "Withdrawal of consent", "Other"), sum(fail), c(6, 2, 1))
  if (run_in) adsl <- run_in_flags(adsl, status)
  adsl$TRT01P <- adsl$TRT01A <- NA_character_
  if (primary_type(study) == "time_to_event") adsl$STRAT1R <- pick(c("Stratum 1", "Stratum 2"), total, c(3, 2))
  if (cluster) {
    # The clusters are randomised, and all participants of a cluster have its treatment
    ids <- sprintf("C%02d", seq_len(k))
    trt <- sample(rep(arms, per_arm))
    of <- sample(rep_len(seq_len(k), total))
    adsl$CLUSTID <- ids[of]
    adsl$TRT01P[rand] <- trt[of][rand]
  } else if (design == "crossover") {
    seqs <- unlist(study$sequences) %||% paste(arms[1:2], collapse = " then ")
    if (any(is_placeholder(seqs)) || !all(unlist(strsplit(seqs, "\\s+then\\s+")) %in% c(arms, arm_ids(study)))) {
      seqs <- c(paste(arms[1], "then", arms[2]), paste(arms[2], "then", arms[1]))
    }
    adsl$TRTSEQP <- NA_character_
    adsl$TRTSEQP[rand] <- blocks(seqs, sum(rand))
    first <- vapply(strsplit(adsl$TRTSEQP, "\\s+then\\s+"), `[`, "", 1)
    adsl$TRT01P <- as.character(as_arm(first, study))
  } else if (design == "within_person") {
    # Each participant gets one of the two allocations of the treatments to the two sites
    alloc <- within_allocations(study)
    adsl$TRTSEQP <- NA_character_
    adsl$TRTSEQP[rand] <- blocks(alloc$label, sum(rand))
    adsl$TRT01P <- alloc$first[match(adsl$TRTSEQP, alloc$label)]
  } else if (design == "dose_escalation") {
    control <- control_arm(study)
    doses <- setdiff(arms, control)
    size <- max(4L, n %/% length(doses))
    cohort <- pmin((seq_len(n) - 1) %/% size + 1, length(doses))
    adsl$COHORT <- NA_integer_
    adsl$COHORT[rand] <- cohort
    trt <- unlist(lapply(split(seq_len(n), cohort), function(i) {
      k <- max(1L, round(length(i) / 4))
      sample(c(rep(control, k), rep(doses[cohort[i[1]]], length(i) - k)))
    }), use.names = FALSE)
    adsl$TRT01P[rand] <- trt
  } else {
    for (s in sites) {
      i <- which(rand & adsl$SITEID == s)
      adsl$TRT01P[i] <- blocks(arms, length(i))
    }
  }
  adsl$TRT01A <- adsl$TRT01P
  if (interim_type(study) != "none") {
    # The participants randomised first form stage 1, as many as the shares of the interim
    # analyses say; 0.5 while the share is a placeholder
    plan <- tryCatch(interim_design(study), error = function(e) NULL)
    shares <- if (is.null(plan) || anyNA(plan$t)) c(0.5, 1) else plan$t
    i <- which(rand)
    selection <- interim_type(study) == "dose_selection"
    if (selection) {
      # All arms in stage 1, the selected dose and the control in stage 2: the number
      # randomised per arm in stage 1, or the share per arm as a share of all participants
      k <- length(arms)
      r <- planned$randomised_per_arm
      shares <- c(if (length(r) == 2 && !anyNA(r)) min(1, k * r[1] / length(i)) else
        k * shares[1] / (k * shares[1] + 2 * (1 - shares[1])), 1)
    }
    cuts <- ceiling(shares[-length(shares)] * length(i) - 1e-9)
    adsl$STAGE <- NA_integer_
    adsl$STAGE[i] <- 1L + findInterval(seq_along(i), cuts + 1L)
    if (selection) {
      # The simulated interim analysis selects the dose with the largest assumed advantage
      control <- control_arm(study)
      doses <- setdiff(arms, control)
      chosen <- doses[which.max(sim_advantages(planned, length(doses)) %||% seq_along(doses))]
      for (s in sites) {
        j <- which(rand & adsl$SITEID == s & adsl$STAGE %in% 2L)
        adsl$TRT01P[j] <- blocks(c(chosen, control), length(j))
      }
      adsl$TRT01A <- adsl$TRT01P
    }
  }

  adsl$AGE <- round(pmin(65, pmax(18, rnorm(total, 38, 12))))
  adsl$SEX <- pick(c("Female", "Male"), total, c(0.54, 0.46))
  adsl$RACE <- pick(c("White", "Black", "Asian", "Other"), total, c(0.82, 0.06, 0.09, 0.03))
  adsl$HEIGHTBL <- round(rnorm(total, ifelse(adsl$SEX == "Male", 179, 166), 7))
  adsl$WEIGHTBL <- round(rnorm(total, 23.8, 2.6) * (adsl$HEIGHTBL / 100)^2, 1)
  adsl$BMIBL <- round(adsl$WEIGHTBL / (adsl$HEIGHTBL / 100)^2, 1)

  # One participant leaves before the first dose; others leave later
  adsl$SAFFL <- adsl$FASFL <- adsl$RANDFL
  adsl$DCSREAS <- NA_character_
  i <- which(rand)
  untreated <- if (design == "parallel") sample(i, 1) else integer()
  adsl$SAFFL[untreated] <- "N"
  adsl$DCSREAS[untreated] <- "Withdrawal of consent"
  adsl$TRT01A[untreated] <- NA
  out <- sample(setdiff(i, untreated), round(0.07 * length(i)))
  adsl$DCSREAS[out] <- pick(c("Withdrawal of consent", "Adverse event", "Lost to follow-up"), length(out), c(4, 3, 2))
  adsl$EOSSTT <- ifelse(!rand, NA, ifelse(is.na(adsl$DCSREAS), "COMPLETED", "DISCONTINUED"))
  adsl$PPROTFL <- adsl$FASFL
  adsl$PPROTFL[c(untreated, out, sample(setdiff(i, c(untreated, out)), round(0.05 * length(i))))] <- "N"
  adsl
}

# Random permuted blocks of two per arm
blocks <- function(x, n) {
  if (!n) return(character())
  b <- 2 * length(x)
  head(unlist(lapply(seq_len(ceiling(n / b)), function(i) sample(rep(x, 2)))), n)
}

sim_treatments <- function(adsl, study, design) {
  d <- adsl[adsl$RANDFL == "Y", ]
  if (design == "within_person") {
    # One record for each of the two sites, treated at the same time
    alloc <- within_allocations(study)
    k <- match(d$TRTSEQP, alloc$label)
    out <- data.frame(USUBJID = rep(d$USUBJID, each = 2), SITEID = rep(d$SITEID, each = 2),
                      TRTSEQP = rep(d$TRTSEQP, each = 2), APERIOD = 1L, LOC = rep(alloc$sites, nrow(d)),
                      TRTP = as.vector(rbind(alloc$first[k], alloc$second[k])))
    out$TRTA <- ifelse(rep(d$SAFFL, each = 2) == "Y", out$TRTP, "")
    return(out)
  }
  if (design != "crossover") {
    return(data.frame(d[c("USUBJID", "SITEID")], APERIOD = 1L, TRTP = d$TRT01P,
                      TRTA = ifelse(d$SAFFL == "Y", d$TRT01P, ""), row.names = NULL))
  }
  steps <- strsplit(d$TRTSEQP, "\\s+then\\s+")
  out <- do.call(rbind, lapply(seq_along(steps), function(i) {
    trt <- as.character(as_arm(steps[[i]], study))
    # Those who leave the trial miss the second period
    k <- if (is.na(d$DCSREAS[i])) length(trt) else 1L
    data.frame(USUBJID = d$USUBJID[i], SITEID = d$SITEID[i], TRTSEQP = d$TRTSEQP[i],
               APERIOD = seq_len(k), TRTP = trt[seq_len(k)], TRTA = trt[seq_len(k)])
  }))
  rownames(out) <- NULL
  out
}

# Effect of the cluster of each participant, as a multiple of the standard deviation
# between the participants of a cluster
cluster_effect <- function(d, study) {
  if (is.null(d$CLUSTID)) return(0)
  icc <- suppressWarnings(as.numeric(study$sample_size$icc %||% NA))
  if (is.na(icc)) icc <- 0.05
  ids <- unique(d$CLUSTID)
  rnorm(length(ids), 0, sqrt(icc / (1 - icc)))[match(d$CLUSTID, ids)]
}

sim_parallel <- function(adsl, study) {
  d <- adsl[adsl$FASFL == "Y", ]
  s <- tryCatch(sample_size(study), error = function(e) list())
  sdev <- s$sd %||% NA
  control <- control_arm(study)
  doses <- setdiff(arm_labels(study), control)
  # One advantage for each arm that is not the control; in a factorial trial the sum of
  # those of the treatments that the arm receives
  delta <- if (is_factorial(study) && !is.null(s$delta) && !anyNA(s$delta) && !is.na(s$sd %||% NA)) {
    drop(arm_receives(study) %*% s$delta)[doses]
  } else sim_advantages(s, length(doses))
  if (is.null(delta) || is.na(sdev)) {
    delta <- if (length(doses) > 1) 4 * seq_along(doses) / length(doses) else 4
    sdev <- 7.5
  }
  delta <- c(delta, 0)[match(d$TRT01P, c(doses, control))]
  delta[is.na(delta)] <- 0
  weeks <- c(0, 4, 8, 12)
  n <- nrow(d)
  base <- round(pmin(21, pmax(7, rnorm(n, 14, 3.5))), 1)
  person <- rnorm(n, 0, 0.72 * sdev)
  site <- rnorm(length(unique(d$SITEID)), 0, 0.08 * sdev)[match(d$SITEID, unique(d$SITEID))]
  site <- site + 0.5 * sdev * cluster_effect(d, study)
  leave <- ifelse(is.na(d$DCSREAS), Inf, pick(c(2, 6, 10), n))
  rescue <- ifelse(runif_flag(n, ifelse(d$TRT01P == control, 0.12, 0.05)), pick(c(6, 10), n), Inf)
  rescue[rescue >= leave] <- Inf
  out <- do.call(rbind, lapply(weeks, function(w) {
    growth <- (1 - exp(-w / 5)) / (1 - exp(-12 / 5))
    drop <- growth * (0.25 * base + 0.9 * delta)
    y <- round(pmax(0, base - drop + (w > 0) * (person * 0.55 + site + rnorm(n, 0, 0.42 * sdev) * 0.7)), 1)
    y[w >= leave] <- NA
    data.frame(USUBJID = d$USUBJID, SITEID = d$SITEID, TRTP = d$TRT01P,
               PARAMCD = "PRIM", PARAM = "Primary endpoint",
               AVISITN = w, AVISIT = if (w == 0) "Baseline" else paste("Week", w),
               AVAL = if (w == 0) base else y, BASE = base, RESCFL = ifelse(w >= rescue, "Y", "N"))
  }))
  out$AVISIT <- factor(out$AVISIT, c("Baseline", paste("Week", weeks[-1])))
  out$CHG <- ifelse(out$AVISITN == 0, NA, round(out$AVAL - out$BASE, 2))
  out$CLUSTID <- d$CLUSTID[match(out$USUBJID, d$USUBJID)]
  out[order(out$USUBJID, out$AVISITN), ]
}

# A response, yes or no, at each visit. It becomes less frequent with a high baseline.
sim_responses <- function(adsl, study) {
  d <- adsl[adsl$FASFL == "Y", ]
  s <- tryCatch(sample_size(study), error = function(e) list())
  single <- is_single(study)
  p <- as.numeric(if (single) c(s$p1 %||% NA, NA) else c(s$p_test %||% NA, s$p_control %||% NA))
  if (is.na(p[1])) p <- if (single) c(0.85, NA) else c(0.55, 0.35)
  test <- d$TRT01P != control_arm(study)
  weeks <- c(4, 8, 12)
  n <- nrow(d)
  base <- round(pmin(21, pmax(7, rnorm(n, 14, 3.5))), 1)
  person <- 0.4 * (base - 14) / 3.5 + rnorm(n, 0, sqrt(0.7)) + (shared <- cluster_effect(d, study))
  spread <- sqrt(1.16 + if (length(shared) > 1) stats::var(shared) else 0)
  leave <- ifelse(is.na(d$DCSREAS), Inf, pick(c(2, 6, 10), n))
  rescue <- ifelse(runif_flag(n, ifelse(test, 0.05, 0.12)), pick(c(6, 10), n), Inf)
  if (single) rescue[] <- Inf
  rescue[rescue >= leave] <- Inf
  out <- do.call(rbind, lapply(weeks, function(w) {
    rate <- ifelse(test, p[1], p[2]) * c(0.45, 0.8, 1)[match(w, weeks)]
    y <- as.numeric(person + rnorm(n, 0, sqrt(0.3)) < stats::qnorm(rate) * spread)
    y[w >= leave] <- NA
    data.frame(USUBJID = d$USUBJID, SITEID = d$SITEID, TRTP = d$TRT01P, PARAMCD = "PRIM",
               PARAM = if (single) "Success" else "Response", AVISITN = w, AVISIT = paste("Week", w),
               AVAL = y, AVALC = ifelse(y == 1, "Y", "N"), BASE = base, RESCFL = ifelse(w >= rescue, "Y", "N"))
  }))
  out$AVISIT <- factor(out$AVISIT, paste("Week", weeks))
  out$CLUSTID <- d$CLUSTID[match(out$USUBJID, d$USUBJID)]
  out <- out[order(out$USUBJID, out$AVISITN), ]
  rownames(out) <- NULL
  out
}

# Time to an event in months. The follow-up ends after 24 months or, for those who came
# late, on the last day of the trial. Those who leave the trial are censored on their last day.
sim_times <- function(adsl, study) {
  d <- adsl[adsl$FASFL == "Y", ]
  s <- tryCatch(sample_size(study), error = function(e) list())
  hr <- s$hazard_ratio %||% NA
  share <- s$event_control %||% NA
  if (is.na(hr)) hr <- 0.65
  if (is.na(share)) share <- 0.5
  n <- nrow(d)
  end <- pmin(24, stats::runif(n, 12, 27))
  stratum <- ifelse(d$STRAT1R == "Stratum 2", 1.5, 1)
  hazard <- -log(1 - share) / 18 * ifelse(d$TRT01P == control_arm(study), 1, hr) * stratum / 1.2
  event <- stats::rexp(n, hazard)
  gone <- ifelse(is.na(d$DCSREAS), Inf, stats::runif(n, 0.5, 0.9 * end))
  gone[d$SAFFL != "Y"] <- 0
  time <- pmin(event, gone, end)
  out <- data.frame(USUBJID = d$USUBJID, SITEID = d$SITEID, STRAT1R = d$STRAT1R, TRTP = d$TRT01P, PARAMCD = "PRIM",
                    PARAM = "Time to the event (months)", AVAL = round(time, 2), CNSR = ifelse(event == time, 0, 1),
                    EVNTDESC = ifelse(event == time, "Event", ifelse(gone == time, d$DCSREAS, "End of the trial")))
  out <- out[order(out$USUBJID), ]
  rownames(out) <- NULL
  out
}

runif_flag <- function(n, p) stats::runif(n) < p

# Two sites of each participant: the correlation between them comes from an effect of the
# participant, and the treatment acts on its own site only
sim_within <- function(adtrt, study, adsl) {
  s <- tryCatch(sample_size(study), error = function(e) list())
  r <- s$correlation %||% NA
  if (is.na(r)) r <- 0.6
  delta <- s$delta %||% NA
  sdev <- s$sd_site %||% if (is.na(s$sd %||% NA)) NA else s$sd / sqrt(2 * (1 - r))
  if (is.na(delta) || is.na(sdev)) {
    delta <- 1.5
    sdev <- 2.5
  }
  control <- control_arm(study)
  weeks <- c(0, 1, 2, 4)
  ids <- unique(adtrt$USUBJID)
  m <- nrow(adtrt)
  at <- match(adtrt$USUBJID, ids)
  base <- round(pmax(1, rnorm(length(ids), 4 * sdev, 0.6 * sdev)[at] + rnorm(m, 0, 0.3 * sdev)), 1)
  person <- rnorm(length(ids), 0, sqrt(r) * sdev)[at]
  site <- rnorm(m, 0, sqrt(1 - r) * sdev)
  active <- adtrt$TRTP != control
  # Those who leave the trial miss the visits after their last one, at both sites
  gone <- adsl$USUBJID[!is.na(adsl$DCSREAS) & adsl$RANDFL == "Y"]
  last <- setNames(sample(1:3, length(gone), TRUE), gone)
  out <- do.call(rbind, lapply(seq_along(weeks), function(v) {
    share <- c(0, 0.45, 0.75, 1)[v]
    chg <- share * (-1.2 * sdev - delta * active + person + site) + (v %in% 2:3) * rnorm(m, 0, 0.25 * sdev)
    y <- round(pmax(0, base + chg), 1)
    y[adtrt$USUBJID %in% gone & v > 1 & v > last[adtrt$USUBJID] + 1] <- NA
    data.frame(adtrt[c("USUBJID", "TRTSEQP", "LOC", "TRTP")], PARAMCD = "PRIM", PARAM = "Primary endpoint",
               AVISITN = weeks[v], AVISIT = if (v == 1) "Baseline" else paste("Week", weeks[v]),
               AVAL = y, BASE = base, RESCFL = "N")
  }))
  out <- out[!is.na(out$AVAL), ]
  out$AVISIT <- factor(out$AVISIT, c("Baseline", paste("Week", weeks[-1])))
  out$CHG <- ifelse(out$AVISITN == 0, NA, round(out$AVAL - out$BASE, 2))
  out <- out[order(out$USUBJID, out$LOC, out$AVISITN), ]
  rownames(out) <- NULL
  out
}

# Adverse events of a within-person trial: a reaction at a treated site belongs to that site
# and its treatment, more often the active one; other events belong to the participant only
within_events <- function(ae, adsl, study) {
  alloc <- within_allocations(study)
  ae$TRTSEQP <- adsl$TRTSEQP[match(ae$USUBJID, adsl$USUBJID)]
  ae$TRTA <- NA_character_
  ae$AELOC <- NA_character_
  at <- startsWith(ae$AEDECOD, "Application site")
  k <- match(ae$TRTSEQP[at], alloc$label)
  first <- stats::runif(sum(at)) < ifelse(alloc$first[k] == control_arm(study), 0.35, 0.65)
  ae$AELOC[at] <- ifelse(first, alloc$sites[1], alloc$sites[2])
  ae$TRTA[at] <- ifelse(first, alloc$first[k], alloc$second[k])
  ae
}

sim_crossover <- function(adtrt, study) {
  s <- tryCatch(sample_size(study), error = function(e) list())
  delta <- s$delta %||% NA
  sdev <- s$sd %||% NA
  if (is.na(delta) || is.na(sdev)) {
    delta <- 0.15
    sdev <- 0.25
  }
  control <- control_arm(study)
  hours <- c(0, 0.5, 1, 2, 4, 6)
  ids <- unique(adtrt$USUBJID)
  base <- rnorm(length(ids), 13 * sdev, 2.4 * sdev)[match(adtrt$USUBJID, ids)]
  person <- rnorm(length(ids), 0, 0.5 * sdev)[match(adtrt$USUBJID, ids)]
  m <- nrow(adtrt)
  start <- round(base + rnorm(m, 0, 0.35 * sdev), 2)
  within <- rnorm(m, 0, 0.45 * sdev)
  out <- do.call(rbind, lapply(hours, function(h) {
    shape <- if (h == 0) 0 else exp(-((log(h) - log(2))^2) / 3)
    y <- start + (h > 0) * (0.15 * delta + person + within + 0.05 * sdev * (adtrt$APERIOD == 2)) +
      shape * delta * (adtrt$TRTP != control) + (h > 0) * rnorm(m, 0, 0.3 * sdev)
    data.frame(adtrt[c("USUBJID", "TRTSEQP", "APERIOD", "TRTP")], PARAMCD = "PRIM",
               PARAM = "Primary endpoint", ATPTN = h, ATPT = if (h == 0) "Baseline" else paste(h, "h"),
               AVAL = if (h == 0) start else round(y, 2), BASE = start, RESCFL = "N")
  }))
  out$ATPT <- factor(out$ATPT, c("Baseline", paste(hours[-1], "h")))
  out$CHG <- ifelse(out$ATPTN == 0, NA, round(out$AVAL - out$BASE, 3))
  out <- out[order(out$USUBJID, out$APERIOD, out$ATPTN), ]
  rownames(out) <- NULL
  out
}

sim_pk <- function(treated, study) {
  control <- control_arm(study)
  d <- treated[treated$TRTA != control, ]
  mg <- suppressWarnings(as.numeric(sub("^([0-9.]+).*$", "\\1", d$TRTA)))
  # The cohorts of a single-arm trial receive one dose
  if (is_single(study)) mg <- rep(200, nrow(d))
  if (anyNA(mg)) mg <- 10 * 3^(match(d$TRTA, setdiff(arm_labels(study), control)) - 1)
  hours <- c(0, 0.5, 1, 2, 3, 4, 6, 8, 12, 24, 36, 48)
  lloq <- 0.5
  n <- nrow(d)
  cl <- 22 * exp(rnorm(n, 0, 0.28))
  v <- 240 * exp(rnorm(n, 0, 0.2))
  ka <- 1.1 * exp(rnorm(n, 0, 0.35))
  ke <- cl / v
  adpc <- do.call(rbind, lapply(seq_len(n), function(i) {
    conc <- 1000 * mg[i] / v[i] * ka[i] / (ka[i] - ke[i]) * (exp(-ke[i] * hours) - exp(-ka[i] * hours))
    conc <- conc * exp(rnorm(length(hours), 0, 0.09))
    conc[1] <- 0
    data.frame(USUBJID = d$USUBJID[i], APERIOD = d$APERIOD[i], TRTA = d$TRTA[i], ATPTN = hours,
               AVAL = ifelse(conc < lloq, 0, signif(conc, 4)), BLQFL = ifelse(conc < lloq, "Y", "N"))
  }))
  adpp <- do.call(rbind, lapply(split(adpc, paste(adpc$USUBJID, adpc$APERIOD)), function(z) {
    t <- z$ATPTN
    y <- z$AVAL
    last <- max(which(y > 0))
    k <- seq_len(last)
    auc <- trapezoid(t[k], y[k])
    tail3 <- utils::tail(k, 3)
    lz <- -unname(stats::coef(stats::lm(log(y[tail3]) ~ t[tail3]))[2])
    dose <- mg[match(z$USUBJID[1], d$USUBJID)]
    inf <- auc + y[last] / lz
    data.frame(USUBJID = z$USUBJID[1], APERIOD = z$APERIOD[1], TRTA = z$TRTA[1],
               PARAM = c("Cmax (ng/mL)", "Tmax (h)", "AUC0-t (ng h/mL)", "AUC0-inf (ng h/mL)", "t1/2 (h)", "CL/F (L/h)", "Vz/F (L)"),
               AVAL = c(max(y), t[which.max(y)], auc, inf, log(2) / lz, 1000 * dose / inf, 1000 * dose / inf / lz),
               DOSE = dose)
  }))
  rownames(adpc) <- rownames(adpp) <- NULL
  adpp$PARAM <- factor(adpp$PARAM, unique(adpp$PARAM))
  list(adpc = adpc, adpp = adpp)
}

# Concentrations of a bioequivalence study: both formulations in each participant, with a
# variability between participants and from period to period; the parameters by nca()
sim_be <- function(treated, study) {
  arms <- be_arms(study)
  s <- tryCatch(sample_size(study), error = function(e) list())
  cv <- s$cv %||% NA
  if (is.na(cv)) cv <- 0.22
  facts <- study$facts %||% list()
  hours <- as.numeric(unlist(facts$times %||% c(0, 0.25, 0.5, 0.75, 1, 1.25, 1.5, 2, 2.5, 3, 4, 6, 8, 12, 16, 24, 36, 48)))
  dose <- as.numeric(facts$dose %||% 20)
  lloq <- as.numeric(facts$lloq %||% 0.2)
  ids <- unique(treated$USUBJID)
  who <- match(treated$USUBJID, ids)
  n <- length(ids)
  m <- nrow(treated)
  # Between participants: clearance (L/h), volume (L) and absorption (1/h)
  cl <- (20 * exp(rnorm(n, 0, 0.3)))[who]
  v <- (170 * exp(rnorm(n, 0, 0.2)))[who]
  ka <- (1.8 * exp(rnorm(n, 0, 0.25)))[who]
  # From period to period: the share absorbed and the rate of absorption
  sw <- sqrt(log(cv^2 + 1))
  test <- treated$TRTA == arms$test
  f <- exp(rnorm(m, 0, 0.75 * sw)) * ifelse(test, 0.97, 1)
  ka <- ka * exp(rnorm(m, 0, 0.6 * sw)) * ifelse(test, 1.04, 1)
  ke <- cl / v
  adpc <- do.call(rbind, lapply(seq_len(m), function(i) {
    conc <- f[i] * dose * 1000 / v[i] * ka[i] / (ka[i] - ke[i]) * (exp(-ke[i] * hours) - exp(-ka[i] * hours))
    conc <- conc * exp(rnorm(length(hours), 0, 0.06))
    conc[hours == 0] <- 0
    actual <- ifelse(hours == 0, 0, round(hours + stats::runif(length(hours), -2, 2) / 60 * (hours > 0.5), 3))
    data.frame(USUBJID = treated$USUBJID[i], TRTSEQP = treated$TRTSEQP[i], APERIOD = treated$APERIOD[i],
               TRTA = treated$TRTA[i], ATPTN = hours, ARRLT = actual,
               AVAL = ifelse(conc < lloq, 0, signif(conc, 4)), BLQFL = ifelse(conc < lloq, "Y", "N"))
  }))
  rownames(adpc) <- NULL
  adpp <- nca(adpc, by = c("USUBJID", "TRTSEQP", "APERIOD", "TRTA"))
  list(adpc = adpc, adpp = adpp)
}

# Linear while rising, logarithmic while falling
trapezoid <- function(t, y) {
  i <- seq_len(length(t) - 1)
  a <- y[i]
  b <- y[i + 1]
  fall <- b < a & b > 0
  sum(diff(t) * ifelse(fall, (a - b) / log(ifelse(fall, a / b, 2)), (a + b) / 2))
}

# Days from one dose to the next in a study of bioequivalence, from `washout:` in study.yml
washout_days <- function(study) {
  w <- paste(study$washout)
  gap <- suppressWarnings(as.numeric(sub("^\\D*(\\d+).*$", "\\1", w)))
  if (!is.na(gap) && grepl("week", w)) gap <- 7 * gap
  if (is.na(gap) || gap < 3) 7 else gap
}

sim_events <- function(treated, adsl, design, control, device, gap = 10) {
  terms <- data.frame(
    AEBODSYS = c("Infections and infestations", "Infections and infestations", "Nervous system disorders",
                 "Nervous system disorders", "Gastrointestinal disorders", "Gastrointestinal disorders",
                 "General disorders and administration site conditions",
                 "General disorders and administration site conditions",
                 "Musculoskeletal and connective tissue disorders", "Skin and subcutaneous tissue disorders"),
    AEDECOD = c("Nasopharyngitis", "Influenza", "Headache", "Dizziness", "Nausea", "Diarrhoea",
                "Fatigue", "Application site pain", "Back pain", "Pruritus"),
    weight = c(16, 4, 14, 5, 7, 5, 6, 5, 5, 4)
  )
  # Short periods of a cross-over or of single doses; a within-person trial has the weeks of a
  # parallel one
  short <- !design %in% c("parallel", "within_person")
  if (short) {
    terms$AEDECOD[terms$AEDECOD == "Application site pain"] <- "Asthenia"
  }
  # Reactions at the treated sites are the local events of a within-person trial
  if (design == "within_person") {
    terms <- rbind(terms, data.frame(AEBODSYS = "General disorders and administration site conditions",
                                     AEDECOD = c("Application site erythema", "Application site pruritus"),
                                     weight = c(6, 5)))
  }
  # A participant who stopped because of an adverse event has one that says so
  last <- !duplicated(treated$USUBJID, fromLast = TRUE)
  stopped <- last & treated$USUBJID %in% adsl$USUBJID[adsl$DCSREAS %in% "Adverse event"]
  n <- pmax(stopped, stats::rpois(nrow(treated), ifelse(treated$TRTA == control, 0.55, 0.7)))
  i <- rep(seq_len(nrow(treated)), n)
  k <- sample(nrow(terms), length(i), TRUE, terms$weight)
  m <- length(i)
  sev <- pick(c("MILD", "MODERATE", "SEVERE"), m, c(70, 26, 4))
  out <- data.frame(treated[i, c("USUBJID", "APERIOD", "TRTA")], terms[k, 1:2], AESEV = sev,
                    AEREL = pick(c("NOT RELATED", "RELATED"), m, c(3, 1)),
                    AESER = ifelse(sev == "SEVERE" & runif_flag(m, 0.5), "Y", "N"), row.names = NULL)
  # Study day of the first dose of the period, and a few events before it. With a washout
  # shorter than 10 days the events of a period begin before the next dose.
  start <- if (!short) 0 else gap * (treated$APERIOD[i] - 1)
  day <- pick(if (!short) 1:(if (design == "within_person") 28 else 70) else 1:8, m)
  if (short && gap < 10) day <- ceiling(day * (gap - 2) / 8)
  out$ASTDY <- start + day
  early <- treated$APERIOD[i] == 1 & runif_flag(m, 0.05)
  out$ASTDY[early] <- -pick(1:7, sum(early))
  out$AENDY <- out$ASTDY + stats::rpois(m, 4)
  out$AENDY[out$AENDY == 0] <- 1
  out$TRTEMFL <- ifelse(early, "N", "Y")
  # Terms of the CDISC code lists ACN and OUT. ACN is made for drugs.
  at <- stopped[i] & !duplicated(i, fromLast = TRUE)
  action <- if (device) c("NONE", "DEVICE WITHDRAWN") else c("DOSE NOT CHANGED", "DRUG WITHDRAWN")
  out$AEACN <- action[1 + at]
  out$TRTEMFL[at] <- "Y"
  out$ASTDY[at] <- abs(out$ASTDY[at])
  out$AENDY[at] <- pmax(out$ASTDY[at], out$AENDY[at])
  out$AESEV[at & out$AESEV == "MILD"] <- "MODERATE"
  out$AEOUT <- pick(c("RECOVERED/RESOLVED", "NOT RECOVERED/NOT RESOLVED"), m, c(94, 6))
  out <- out[order(out$USUBJID, out$APERIOD, out$ASTDY), ]
  rownames(out) <- NULL
  out
}

sim_lab <- function(treated, design) {
  visits <- c("Baseline", switch(design, parallel = c("Week 4", "Week 12"), within_person = c("Week 2", "Week 4"),
                                 single_arm = c("Cycle 2", "End of treatment"), c("Day 3", "Follow-up")))
  par <- data.frame(PARAMCD = c("ALT", "AST", "CREAT", "HGB"),
                    PARAM = c("Alanine aminotransferase (U/L)", "Aspartate aminotransferase (U/L)",
                              "Creatinine (\u00b5mol/L)", "Haemoglobin (g/L)"),
                    mean = c(24, 23, 74, 143), sd = c(8, 6, 12, 11), lo = c(7, 8, 45, 120), hi = c(41, 40, 104, 170), dig = 0)
  people <- treated[!duplicated(treated$USUBJID), ]
  n <- nrow(people)
  out <- do.call(rbind, lapply(seq_len(nrow(par)), function(j) {
    p <- par[j, ]
    base <- rnorm(n, p$mean, p$sd)
    do.call(rbind, lapply(visits, function(v) {
      y <- if (v == "Baseline") base else p$mean + 0.7 * (base - p$mean) + rnorm(n, 0, 0.75 * p$sd)
      data.frame(people[intersect(c("USUBJID", "TRTA", "TRTSEQP"), names(people))],
                 PARAMCD = p$PARAMCD, PARAM = p$PARAM, AVISITN = match(v, visits) - 1, AVISIT = v,
                 AVAL = round(pmax(1, y)), BASE = round(pmax(1, base)), A1LO = p$lo, A1HI = p$hi)
    }))
  }))
  range_of <- function(x) ifelse(x < out$A1LO, "Low", ifelse(x > out$A1HI, "High", "Normal"))
  out$ANRIND <- range_of(out$AVAL)
  out$BNRIND <- range_of(out$BASE)
  out$CHG <- ifelse(out$AVISIT == "Baseline", NA, out$AVAL - out$BASE)
  out$AVISIT <- factor(out$AVISIT, visits)
  rownames(out) <- NULL
  out
}

sim_vitals <- function(treated) {
  par <- data.frame(PARAMCD = c("SYSBP", "DIABP", "PULSE"),
                    PARAM = c("Systolic blood pressure (mmHg)", "Diastolic blood pressure (mmHg)", "Pulse rate (beats/min)"),
                    mean = c(122, 77, 70), sd = c(11, 8, 9))
  n <- nrow(treated)
  out <- do.call(rbind, lapply(seq_len(nrow(par)), function(j) {
    p <- par[j, ]
    base <- round(rnorm(n, p$mean, p$sd))
    do.call(rbind, lapply(c("Baseline", "End of treatment"), function(v) {
      y <- if (v == "Baseline") base else round(p$mean + 0.75 * (base - p$mean) + rnorm(n, 0, 0.65 * p$sd))
      data.frame(treated[c("USUBJID", "APERIOD", "TRTA")], PARAMCD = p$PARAMCD, PARAM = p$PARAM,
                 AVISITN = if (v == "Baseline") 0 else 1, AVISIT = v, AVAL = y, BASE = base,
                 CHG = if (v == "Baseline") NA else y - base)
    }))
  }))
  out$AVISIT <- factor(out$AVISIT, c("Baseline", "End of treatment"))
  rownames(out) <- NULL
  out
}

sim_terms <- function(people, treated, kind) {
  lookup <- if (kind == "CM") {
    data.frame(a = c("Analgesics", "Analgesics", "Antihistamines for systemic use", "Vitamins",
                     "Sex hormones and modulators of the genital system", "Drugs for acid related disorders"),
               b = c("Paracetamol", "Ibuprofen", "Cetirizine", "Colecalciferol", "Ethinylestradiol with levonorgestrel", "Pantoprazole"),
               w = c(9, 6, 5, 5, 4, 2))
  } else {
    data.frame(a = c("Immune system disorders", "Respiratory, thoracic and mediastinal disorders", "Nervous system disorders",
                     "Surgical and medical procedures", "Vascular disorders"),
               b = c("Seasonal allergy", "Asthma", "Migraine", "Appendicectomy", "Hypertension"), w = c(8, 5, 3, 3, 3))
  }
  n <- stats::rpois(nrow(people), if (kind == "CM") 0.8 else 0.9)
  i <- rep(seq_len(nrow(people)), n)
  k <- sample(nrow(lookup), length(i), TRUE, lookup$w)
  first <- treated[!duplicated(treated$USUBJID), ]
  out <- data.frame(USUBJID = people$USUBJID[i], a = lookup$a[k], b = lookup$b[k])
  out <- unique(out)
  names(out)[2:3] <- if (kind == "CM") c("CMCLAS", "CMDECOD") else c("MHBODSYS", "MHDECOD")
  # The arm or, in a cross-over trial, the sequence
  by <- if ("TRTSEQP" %in% names(first)) "TRTSEQP" else "TRTA"
  out[[by]] <- first[[by]][match(out$USUBJID, first$USUBJID)]
  rownames(out) <- NULL
  out
}

sim_deviations <- function(people, treated) {
  lookup <- data.frame(DVCAT = c("Visit schedule", "Investigational product", "Assessments", "Eligibility"),
                       DVTERM = c("Visit outside the time window", "Compliance below 80%", "Assessment missed", "Exclusion criterion met"),
                       DVIMP = c("N", "Y", "N", "Y"), w = c(6, 3, 5, 1))
  k <- sample(nrow(lookup), max(4, round(0.16 * nrow(people))), TRUE, lookup$w)
  i <- sample(nrow(people), length(k), TRUE)
  out <- data.frame(people[i, intersect(c("USUBJID", "TRT01P", "TRTSEQP"), names(people))],
                    lookup[k, 1:3], DVSTDY = pick(1:84, length(k)))
  names(out)[names(out) == "TRT01P"] <- "TRTP"
  out <- out[order(out$USUBJID, out$DVSTDY), ]
  rownames(out) <- NULL
  out
}

sim_exposure <- function(treated, design) {
  n <- nrow(treated)
  long <- design %in% c("parallel", "within_person")
  most <- if (design == "within_person") 28 else 84
  days <- if (long) pmin(most, round(ifelse(runif_flag(n, 0.9), rnorm(n, most - 1, 2), stats::runif(n, if (design == "within_person") 5 else 10, most - 14)))) else rep(1, n)
  compl <- if (long) round(pmin(105, rnorm(n, 94, 7)), 1) else rep(100, n)
  # In a within-person trial both sites of a participant are treated on the same days
  if (design == "within_person") {
    first <- match(treated$USUBJID, treated$USUBJID)
    days <- days[first]
    compl <- compl[first]
  }
  data.frame(treated[intersect(c("USUBJID", "APERIOD", "LOC", "TRTA"), names(treated))], TRTDURD = days,
             COMPL = compl, row.names = NULL)
}
