# Randomised withdrawal: all participants take the test product open label in a run-in, and
# those who meet the criterion for randomisation are randomised to continue it or to switch
# to placebo. study.yml has design: parallel and a section run_in: (see template.R)

is_withdrawal <- function(study) length(study$run_in) > 0

# The fields of run_in: that the documents print
run_in_fields <- c(treatment = "the open treatment of the run-in", duration = "the length of the run-in",
                   criterion = "who is randomised at the end of the run-in")

withdrawal_problems <- function(study) {
  r <- study$run_in
  if (!is.list(r) || is.null(names(r))) return("run_in: is a section with treatment, duration and criterion")
  out <- character()
  for (f in names(run_in_fields)) {
    if (is_blank(r[[f]])) out <- c(out, paste0("run_in: has no ", f, " (", run_in_fields[[f]], ")"))
  }
  if (!identical(study$design %||% "parallel", "parallel") || length(study$arms) != 2 || is_noninferiority(study) ||
      is_equivalence(study) || is_cluster(study) || !is.null(study$interim) || is_factorial(study) ||
      !primary_type(study) %in% c("time_to_event", "binary") || identical(study$product_type, "device")) {
    out <- c(out, paste("a randomised withdrawal is written for a drug in two parallel groups, a test of superiority",
                        "and a time to event or binary endpoint, without clusters or an interim analysis"))
  }
  out
}

# The number who start the run-in, from the share of them that is expected to be randomised
run_in_size <- function(out) {
  share <- out$share_randomised
  if (is.null(share) || is.na(share)) return(out)
  if (share <= 0 || share > 1) {
    stop2("share_randomised is the proportion of the participants who start the run-in that is randomised: above 0 and at most 1")
  }
  if (!is.na(out$randomised)) out$enrolled <- as.integer(ceiling(out$randomised / share - 1e-9))
  out
}

# The sentence of the sample size on the run-in
run_in_text <- function(n, show, past) {
  paste0(" If ", show("share_randomised", "proportion"), " of the participants who start the open run-in meet the ",
         "criterion for randomisation, ", if (is.null(n$enrolled) || is.na(n$enrolled)) "[number]" else n$enrolled,
         if (past) " were" else " are", " to start the run-in.")
}

# The length of the run-in in days, from its duration in study.yml; 12 weeks if it has no number
run_in_days <- function(study) {
  x <- tolower(as.character(study$run_in$duration %||% ""))
  m <- regmatches(x, regexec("([0-9]+(\\.[0-9]+)?)\\s*(day|week|month)", x))[[1]]
  if (!length(m)) return(84)
  as.numeric(m[2]) * c(day = 1, week = 7, month = 30.4375)[[m[4]]]
}

# Simulated data: the number who start the run-in and are not randomised, from share_randomised
run_in_only <- function(planned, n) {
  share <- planned$share_randomised %||% NA
  if (is.na(share)) share <- 0.6
  max(0L, as.integer(round(n / share)) - n)
}

# Who started the run-in, and why a participant who started it was not randomised
run_in_flags <- function(adsl, status) {
  adsl$ENRLFL <- ifelse(status == "F", "N", "Y")
  adsl$RUNREAS <- NA_character_
  adsl$RUNREAS[status == "O"] <- pick(c("Criterion for randomisation not met", "Adverse event", "Withdrawal of consent",
                                        "Lost to follow-up"), sum(status == "O"), c(10, 3, 2, 1))
  adsl
}

# Time from randomisation to relapse, in weeks. The randomised period lasts 36 weeks, and
# event_control of sample_size: is the proportion of the control arm with a relapse in it.
# hr and share, if given, take the place of those of sample_size:.
sim_relapse <- function(adsl, study, hr = NULL, share = NULL) {
  d <- adsl[adsl$FASFL == "Y", ]
  s <- tryCatch(sample_size(study), error = function(e) list())
  hr <- hr %||% s$hazard_ratio %||% NA
  share <- share %||% s$event_control %||% NA
  if (is.na(hr)) hr <- 0.4
  if (is.na(share)) share <- 0.6
  weeks <- 36
  n <- nrow(d)
  # Relapse 1.5 times as likely in stratum 2; without strata no such factor
  stratum <- if (is.null(d$STRAT1R)) rep(1, n) else ifelse(d$STRAT1R == "Stratum 2", 1.5, 1) / 1.2
  hazard <- -log(1 - share) / weeks * ifelse(d$TRT01P == control_arm(study), 1, hr) * stratum
  event <- stats::rexp(n, hazard)
  gone <- ifelse(is.na(d$DCSREAS), Inf, stats::runif(n, 1, 0.9 * weeks))
  gone[d$SAFFL != "Y"] <- 0
  time <- pmin(event, gone, weeks)
  out <- data.frame(USUBJID = d$USUBJID, SITEID = d$SITEID, STRAT1R = d$STRAT1R %||% NA, TRTP = d$TRT01P, PARAMCD = "PRIM",
                    PARAM = "Time to relapse (weeks)", AVAL = round(time, 1), CNSR = ifelse(event == time, 0, 1),
                    EVNTDESC = ifelse(event == time, "Relapse",
                                      ifelse(gone == time, d$DCSREAS, "End of the randomised period")))
  if (is.null(d$STRAT1R)) out$STRAT1R <- NULL
  out <- out[order(out$USUBJID), ]
  rownames(out) <- NULL
  out
}

# Maintained response at weeks 4, 12, 24 and 36: no relapse from randomisation up to the
# visit, from the relapse times of sim_relapse(). p_test and p_control of sample_size: are
# the proportions without a relapse at week 36. A participant who left before a visit
# without a relapse has no value there.
sim_maintained <- function(adsl, study) {
  s <- tryCatch(sample_size(study), error = function(e) list())
  p <- as.numeric(c(s$p_test %||% NA, s$p_control %||% NA))
  if (anyNA(p) || any(p <= 0 | p >= 1)) p <- c(0.65, 0.35)
  times <- sim_relapse(adsl, study, hr = log(p[1]) / log(p[2]), share = 1 - p[2])
  base <- round(pmin(21, pmax(7, stats::rnorm(nrow(times), 14, 3.5))), 1)
  weeks <- c(4, 12, 24, 36)
  out <- do.call(rbind, lapply(weeks, function(w) {
    y <- ifelse(times$CNSR == 0 & times$AVAL <= w, 0, ifelse(times$AVAL < w, NA, 1))
    data.frame(USUBJID = times$USUBJID, SITEID = times$SITEID, TRTP = times$TRTP, PARAMCD = "PRIM",
               PARAM = "Maintained response", AVISITN = w, AVISIT = paste("Week", w),
               AVAL = y, AVALC = ifelse(y == 1, "Y", "N"), BASE = base, RESCFL = "N")
  }))
  out$AVISIT <- factor(out$AVISIT, paste("Week", weeks))
  out$CLUSTID <- adsl$CLUSTID[match(out$USUBJID, adsl$USUBJID)]
  out <- out[order(out$USUBJID, out$AVISITN), ]
  rownames(out) <- NULL
  out
}

# The randomised period ends at a relapse, when the participant leaves, or after 36 weeks.
# Exposure, the days of adverse events and protocol deviations, and the last laboratory visit
# follow this time. No random numbers are drawn, so the other data stay as they are.
treated_days <- function(out) {
  if (!is.null(out$adtte)) {
    x <- out$adtte[out$adtte$PARAMCD == "PRIM", ]
    return(stats::setNames(pmax(1, round(7 * x$AVAL)), x$USUBJID))
  }
  # Binary endpoint: the visit at which the response was lost, the last visit with a value,
  # or week 36
  e <- out$adeff
  week <- e$AVISITN
  lost <- tapply(ifelse(e$AVAL %in% 0, week, Inf), e$USUBJID, min)
  seen <- tapply(ifelse(is.na(e$AVAL), -Inf, week), e$USUBJID, max)
  stats::setNames(pmax(1, 7 * ifelse(is.finite(lost), lost, pmax(0, seen))), names(lost))
}

withdrawal_timing <- function(out) {
  days <- treated_days(out)
  out$adex$TRTDURD <- unname(days[out$adex$USUBJID])
  # Events that began before randomisation belong to the run-in, which has its own events
  ae <- out$adae[out$adae$ASTDY >= 1, ]
  long <- ae$AENDY - ae$ASTDY
  span <- days[ae$USUBJID]
  stop <- ae$AEACN %in% c("DRUG WITHDRAWN", "DEVICE WITHDRAWN")
  # The events of sim_events() begin in the first 70 days: spread them over the time on
  # treatment and the 4 weeks of follow-up; an event that stopped the treatment ends it
  ae$ASTDY <- ifelse(stop, span, pmax(1, ceiling(ae$ASTDY * (span + 28) / 70)))
  ae$AENDY <- ae$ASTDY + long
  rownames(ae) <- NULL
  out$adae <- ae
  dv <- out$addv
  dv$DVSTDY <- pmax(1, ceiling(dv$DVSTDY * days[dv$USUBJID] / 84))
  out$addv <- dv[order(dv$USUBJID, dv$DVSTDY), ]
  rownames(out$addv) <- NULL
  # Laboratory values at the end of the run-in (baseline), week 4 and the end of treatment
  lb <- out$adlb
  lb <- lb[!(lb$AVISIT == "Week 4" & days[lb$USUBJID] < 28), ]
  levels(lb$AVISIT)[levels(lb$AVISIT) == "Week 12"] <- "End of treatment"
  rownames(lb) <- NULL
  out$adlb <- lb
  out
}

# Adverse events of the open run-in, for all who started it, with APHASE "Run-in"; those of
# the randomised period get APHASE "Randomised period". ASTDY counts from the first dose of
# the phase.
run_in_events <- function(adae, adsl, study) {
  started <- adsl[adsl$ENRLFL %in% "Y", ]
  people <- data.frame(USUBJID = started$USUBJID, APERIOD = 1L, TRTA = "Run-in")
  # Only those who left in the run-in because of an adverse event have one that says so
  who <- adsl
  who$DCSREAS <- ifelse(who$RANDFL %in% "Y", NA, who$RUNREAS)
  run <- sim_events(people, who, "parallel", control = "", device = FALSE)
  # The events of sim_events() begin in the first 70 days; those of the run-in lie inside it
  long <- run$AENDY - run$ASTDY
  inside <- run$ASTDY > 0
  run$ASTDY[inside] <- ceiling(run$ASTDY[inside] * run_in_days(study) / 70)
  run$AENDY <- run$ASTDY + long
  run$AENDY[run$AENDY == 0] <- 1
  run$APHASE <- "Run-in"
  adae$APHASE <- rep("Randomised period", nrow(adae))
  out <- rbind(run, adae)
  out <- out[order(out$USUBJID, match(out$APHASE, c("Run-in", "Randomised period")), out$ASTDY), ]
  rownames(out) <- NULL
  out
}

# The box of the open run-in in the schema, between screening and randomisation
run_in_edges <- function() c(1.06, 2.26) * diagram_width() / 6.4
run_in_box <- function(study, y) {
  r <- run_in_edges()
  head <- fit("Open run-in", diff(r), TRUE)
  parts <- c(study$run_in$duration, study$run_in$treatment)
  parts <- as.character(parts[!vapply(parts, is_blank, NA)])
  label <- if (length(parts)) paste(fit(parts, diff(r)), collapse = "\n") else ""
  box(r[1], r[2], mean(range(y)), box_height(head, label, max(0.5, diff(range(y)) * 0.6 + 0.3)), label, head)
}
run_in_lines <- function(e, mid) {
  r <- run_in_edges()
  rbind(line(e[1], mid, r[1], mid), line(r[2], mid, e[2], mid))
}
