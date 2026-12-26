# Simulated data of the invented trial DEMO-06: analysis data sets as in CDISC ADaM.
#
# Your own trial: put your analysis data sets into the folder "data" (for example
# adsl.sas7bdat, adeff.xpt, adae.csv), with the stage of each participant in STAGE of
# adsl, and replace this whole file by one line:
#   d <- read_trial_data("data")
# Each part below makes one or two data sets. Rates, means and terms can be changed;
# the report calculates all its numbers from the result.
#
# The trial is simulated at its largest size, with a second stage twice as large as
# planned. Part 11 does the interim analysis of the plan with the participants of the first
# stage and keeps as many participants as the second stage needs after its rule.

# ---- 1. Participants, centres and treatments ----
# One seed for everything, and the same random numbers on every computer. The seed was picked from
# several: with this one the interim analysis enlarges the second stage, and at the end the first
# two tests of the trial are significant and the third (itch) is not.
seed <- 59
set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
largest <- study
largest$sample_size$planned <- sample_size(study)$largest_randomised
d <- example_trial_data(largest, seed = seed)
d$adpc <- d$adpp <- d$adsl$PKFL <- NULL                                      # no drug concentrations in this trial

adsl <- d$adsl
arms <- arm_labels(study)
visits <- c("Baseline" = 1, "Week 4" = 29, "Week 8" = 57, "Week 12" = 85, "Follow-up" = 113)   # planned study days
# Normal values between two limits
between <- function(n, mean, sd, low, high) qnorm(runif(n, pnorm(low, mean, sd), pnorm(high, mean, sd)), mean, sd)

# Consent from 15 March 2027 on, Monday to Friday; participants are numbered in this order. In the
# largest trial the last one gives consent on 31 July 2028
days <- seq(as.Date("2027-03-15"), as.Date("2028-07-31"), by = "day")
days <- days[as.POSIXlt(days)$wday %in% 1:5]
adsl$RFICDT <- sort(c(range(days), sample(days, nrow(adsl) - 2, replace = TRUE)))
adsl$COUNTRY <- ifelse(adsl$SITEID <= "05", "Country 1", "Country 2")

# From here on: the randomised participants. Day 1 is 8 to 14 days after consent and never on a weekend
p <- adsl[adsl$RANDFL == "Y", ]
n <- nrow(p)
active <- p$TRT01P == arms[1]
treated <- p$SAFFL == "Y"
p$RANDDT <- p$RFICDT + sample(8:14, n, replace = TRUE)
p$RANDDT <- p$RANDDT + c(1, 0, 0, 0, 0, 0, 2)[as.POSIXlt(p$RANDDT)$wday + 1]

# Stage 1: the participants randomised first, half of the planned number. The planned number is
# randomised whatever the interim analysis decides; the participants with a special history below
# are chosen among them, so that they stay in the data after part 11
order_rand <- rank(as.numeric(p$RANDDT), ties.method = "first")
planned <- as.numeric(study$sample_size$planned)
p$STAGE <- ifelse(order_rand <= ceiling(as.numeric(study$interim$information) * planned - 1e-9), 1L, 2L)
sure <- order_rand <= planned

# Disease at baseline: most have had it since childhood; the affected area goes with the EASI
p$DURDIS <- p$AGE - ifelse(runif(n) < 0.7, sample(0:6, n, replace = TRUE), round(runif(n, 7, p$AGE - 1)))
p$EASIBL <- round(between(n, 14, 4, 7.1, 21), 1)
p$EASIBL[sample(which(treated & sure & is.na(p$DCSREAS)), 1)] <- 22.4        # randomised by mistake
p$BSABL <- round(pmin(20, pmax(5, 2.5 + 0.7 * p$EASIBL + rnorm(n, 0, 2))))

# Study days of the visits, a few outside the window of 3 days, and the last day in the trial
visit_day <- sapply(visits, function(v) if (v == 1) rep(1, n) else {
  v + pmax(-7, pmin(8, round(rnorm(n, 0, 1.3) * ifelse(runif(n) < 0.05, 3.5, 1))))
})
left <- treated & !is.na(p$DCSREAS)
p$DCSREAS[left] <- sample(c("Withdrawal of consent", "Lost to follow-up"), sum(left), replace = TRUE)
p$EOSDY <- ifelse(left, sample(18:106, n, replace = TRUE), ifelse(treated, visit_day[, "Follow-up"], NA))
p$EOSDT <- p$RANDDT + p$EOSDY - 1

# ---- 2. Adverse events that do not depend on the eczema ----
# Share of participants with the event under Product X and vehicle, and share of related events
terms <- read.table(sep = "|", header = TRUE, strip.white = TRUE, text = "
AEBODSYS | AEDECOD | X | V | REL
General disorders and administration site conditions | Application site pain | 0.12 | 0.04 | 0.95
General disorders and administration site conditions | Application site pruritus | 0.06 | 0.04 | 0.9
General disorders and administration site conditions | Application site erythema | 0.04 | 0.02 | 0.9
General disorders and administration site conditions | Fatigue | 0.02 | 0.02 | 0.2
Infections and infestations | Nasopharyngitis | 0.13 | 0.12 | 0
Infections and infestations | Upper respiratory tract infection | 0.04 | 0.04 | 0
Infections and infestations | Influenza | 0.02 | 0.03 | 0
Infections and infestations | Folliculitis | 0.03 | 0.01 | 0.5
Infections and infestations | Skin infection | 0.01 | 0.03 | 0.1
Infections and infestations | Urinary tract infection | 0.01 | 0.02 | 0
Nervous system disorders | Headache | 0.08 | 0.07 | 0.15
Nervous system disorders | Dizziness | 0.01 | 0.02 | 0.1
Gastrointestinal disorders | Diarrhoea | 0.03 | 0.02 | 0
Gastrointestinal disorders | Nausea | 0.02 | 0.02 | 0.1
Musculoskeletal and connective tissue disorders | Back pain | 0.03 | 0.04 | 0
Musculoskeletal and connective tissue disorders | Arthralgia | 0.01 | 0.02 | 0
Respiratory, thoracic and mediastinal disorders | Cough | 0.02 | 0.03 | 0
Respiratory, thoracic and mediastinal disorders | Oropharyngeal pain | 0.02 | 0.02 | 0
Injury, poisoning and procedural complications | Ligament sprain | 0.01 | 0.02 | 0
Psychiatric disorders | Insomnia | 0.01 | 0.01 | 0
")
event <- function(i, soc, pt, start, end, sev = "MILD", rel = "NOT RELATED", ser = "N", acn = "DOSE NOT CHANGED") {
  data.frame(i = i, AEBODSYS = soc, AEDECOD = pt, ASTDY = start, AENDY = end,
             AESEV = sev, AEREL = rel, AESER = ser, AEACN = acn)
}
ae <- do.call(rbind, lapply(seq_len(nrow(terms)), function(j) {
  t <- terms[j, ]
  i <- which(treated & runif(n) < ifelse(active, t$X, t$V))
  i <- c(i, i[runif(length(i)) < 0.08])                                      # some have the event twice
  if (!length(i)) return(NULL)
  k <- length(i)
  site <- startsWith(t$AEDECOD, "Application site")                          # these start early
  start <- if (site) 1 + rgeom(k, 0.07) else sample(1:112, k, replace = TRUE)
  event(i, t$AEBODSYS, t$AEDECOD, start, start + rpois(k, if (site) 9 else 6),
        sample(c("MILD", "MODERATE", "SEVERE"), k, replace = TRUE, prob = c(0.68, 0.29, 0.03)),
        ifelse(runif(k) < t$REL, "RELATED", "NOT RELATED"))
}))

# Serious events, and one raised liver value, in participants who stayed in the trial
stay <- treated & is.na(p$DCSREAS)
serious <- c(sample(which(stay & sure & active), 1), sample(which(stay & sure & !active), 2))
liver <- sample(setdiff(which(stay & sure & active), serious), 1)
stay[c(serious, liver)] <- FALSE                                             # from here on: without these four
ae <- rbind(
  ae[!(ae$i %in% c(serious, liver) & startsWith(ae$AEDECOD, "Application site")), ],
  event(serious[1], "Infections and infestations", "Appendicitis", 41, 48, "SEVERE",
        ser = "Y", acn = "DRUG INTERRUPTED"),
  event(serious[2], "Infections and infestations", "Eczema herpeticum", 23, 36, "SEVERE",
        ser = "Y", acn = "DRUG WITHDRAWN"),
  event(serious[3], "Injury, poisoning and procedural complications", "Tibia fracture", 66, 200, "SEVERE", ser = "Y"),
  event(liver, "Investigations", "Alanine aminotransferase increased", visit_day[liver, "Week 4"],
        visit_day[liver, "Week 4"] + 28, "MODERATE", "RELATED", acn = "DRUG INTERRUPTED")
)

# Some participants with a moderate or severe application site reaction stop the cream
stop_day <- rep(Inf, n)
stop_why <- rep(NA_character_, n)
bad <- which(startsWith(ae$AEDECOD, "Application site") & ae$AESEV != "MILD")
bad <- bad[!duplicated(ae$i[bad]) & runif(length(bad)) < 0.55]
ae$AEACN[bad] <- "DRUG WITHDRAWN"
bad <- which(ae$AEACN == "DRUG WITHDRAWN")
stop_day[ae$i[bad]] <- ae$ASTDY[bad] + sample(0:4, length(bad), replace = TRUE)
stop_why[ae$i[bad]] <- "Adverse event"
wish <- sample(which(stay & sure & stop_day == Inf), 3)
stop_day[wish] <- sample(20:75, 3)
stop_why[wish] <- "Decision of the participant"

# ---- 3. EASI, rescue medication and lack of efficacy ----
# Under vehicle the EASI falls by a share of the baseline, under Product X by `effect` points more. Most of
# this is lost after the cream is stopped. A high EASI makes rescue medication more likely. The effect
# is smaller than the 4 points that the sample size assumed.
effect <- 2.5
growth <- c(0, 0.60, 0.86, 1)                                                # course of the change over the visits
person <- rnorm(n, 0, 5.4)
centre <- rnorm(8, 0, 0.6)[as.integer(p$SITEID)]
easi <- matrix(p$EASIBL, n, 4, dimnames = list(NULL, names(visits)[1:4]))
rescue <- rep(Inf, n)
for (v in 2:4) {
  new <- treated & rescue == Inf & runif(n) < plogis(-6.4 + 0.23 * easi[, v - 1] - (v == 2))
  rescue[new] <- visits[v - 1] + sample(if (v == 2) 14:26 else 3:26, sum(new), replace = TRUE)
  gain <- growth[v] * (0.27 * p$EASIBL + effect * active * ifelse(stop_day > visits[v], 1, 0.35))
  y <- p$EASIBL - gain + centre + person * sqrt(growth[v]) + rnorm(n, 0, 3.6) - 3.5 * (rescue < visits[v])
  easi[, v] <- round(1.3 * log1p(exp(y / 1.3)), 1)                           # bent, so that it stays above 0
  none <- v < 4 & stay & stop_day == Inf & easi[, v] > p$EASIBL & runif(n) < 0.13
  stop_day[none] <- visits[v] + sample(1:12, sum(none), replace = TRUE)
  stop_why[none] <- "Lack of efficacy"
}
rescue[rescue > ifelse(is.na(p$EOSDY), 0, p$EOSDY)] <- Inf                   # nothing is known after a participant left
p$RESCDY <- ifelse(rescue < Inf, rescue, NA)

# The visits that took place; a few are missed
came <- visit_day[, 1:4] <= ifelse(is.na(p$EOSDY), 1, p$EOSDY)
missed <- came & col(came) > 1 & matrix(runif(4 * n), n) < 0.013
adeff <- do.call(rbind, lapply(1:4, function(v) data.frame(
  p[c("USUBJID", "SITEID")], TRTP = p$TRT01P, PARAMCD = "EASI", PARAM = "Eczema Area and Severity Index",
  AVISITN = c(0, 4, 8, 12)[v], AVISIT = names(visits)[v],
  ADY = ifelse(came[, v] & !missed[, v], visit_day[, v], NA),
  AVAL = ifelse(came[, v] & !missed[, v], easi[, v], NA), BASE = p$EASIBL,
  RESCFL = ifelse(rescue < visit_day[, v], "Y", "N")
)))
adeff$AVISIT <- factor(adeff$AVISIT, names(visits)[1:4])
adeff$CHG <- ifelse(adeff$AVISITN == 0, NA, round(adeff$AVAL - adeff$BASE, 1))
adeff <- adeff[order(adeff$USUBJID, adeff$AVISITN), ]

# ---- 4. Peak itch score: daily entries in the diary, then weekly means ----
# The itch falls with the EASI, but it also varies between participants and from day to day
weeks <- list("Baseline" = -7:-1, "Week 4" = 22:28, "Week 8" = 50:56, "Week 12" = 78:84)
itch <- between(n, 6.7, 1.2, 4.9, 9.3)
own <- rnorm(n, 0.6, 1.5)
diligence <- rbeta(n, 9, 1)                                                  # share of the days with an entry
diary <- do.call(rbind, lapply(names(weeks), function(w) {
  level <- if (w == "Baseline") itch else itch - own - 0.30 * itch * (1 - easi[, w] / p$EASIBL)
  do.call(rbind, lapply(weeks[[w]], function(day) data.frame(
    i = seq_len(n), AVISIT = w, ADY = day,
    AVAL = ifelse(day < 0 | runif(n) < diligence, round(pmin(10, pmax(0, level + rnorm(n, 0, 1.1)))), NA)
  )))
}))
diary <- diary[!is.na(diary$AVAL) & diary$ADY <= ifelse(is.na(p$EOSDY), 0, p$EOSDY)[diary$i], ]
# A week counts with at least 4 of the 7 daily scores
weekly <- function(x) {
  y <- tapply(x$AVAL, list(factor(x$i, seq_len(n)), factor(x$AVISIT, names(weeks))),
              function(v) if (length(v) >= 4) round(mean(v), 2) else NA)
  y[, , drop = FALSE]
}
p$ITCHBL <- weekly(diary)[, "Baseline"]
aditch <- do.call(rbind, lapply(1:2, function(k) {
  # The second parameter leaves out all scores from the first day of rescue medication on
  y <- weekly(if (k == 1) diary else diary[diary$ADY < rescue[diary$i], ])
  do.call(rbind, lapply(1:4, function(v) data.frame(
    p[c("USUBJID", "SITEID")], TRTP = p$TRT01P, PARAMCD = c("ITCH", "ITCHH")[k],
    PARAM = c("Peak itch score, weekly mean", "Peak itch score, weekly mean before rescue medication")[k],
    AVISITN = c(0, 4, 8, 12)[v], AVISIT = names(weeks)[v], AVAL = y[, v], BASE = p$ITCHBL,
    CHG = if (v == 1) NA else round(y[, v] - p$ITCHBL, 2)
  )))
}))
aditch$AVISIT <- factor(aditch$AVISIT, names(weeks))

# ---- 5. End of treatment and exposure ----
gone <- left & p$EOSDY < visit_day[, "Week 12"]
stop_why[gone & stop_day > p$EOSDY] <- p$DCSREAS[gone & stop_day > p$EOSDY]
stop_day <- pmin(stop_day, ifelse(gone, p$EOSDY, Inf))
stop_day[!is.na(stop_day) & stop_day >= visit_day[, "Week 12"]] <- Inf
stop_why[stop_day == Inf] <- NA
# The last application is in the evening before the visit of week 12, or earlier
p$TRTEDY <- ifelse(treated, pmin(stop_day, visit_day[, "Week 12"] - 1), NA)
p$EOTSTT <- ifelse(!treated, NA, ifelse(stop_day < Inf, "DISCONTINUED", "COMPLETED"))
p$DCTREAS <- stop_why
share <- ifelse(runif(n) < 0.04, runif(n, 0.55, 0.79), between(n, 0.95, 0.05, 0.81, 1))
adex <- data.frame(p["USUBJID"], TRTA = p$TRT01A, TRTDURD = p$TRTEDY, NAPPL = round(2 * p$TRTEDY * share))
paused <- ae$i[ae$AEACN == "DRUG INTERRUPTED"]            # the cream was left out for a week
adex$NAPPL[paused] <- pmin(adex$NAPPL[paused], 2 * adex$TRTDURD[paused] - 14)
adex$COMPL <- round(100 * adex$NAPPL / (2 * adex$TRTDURD), 1)
# Half a gram covers about 2% of the body surface; participants take a little more or less
adex$AMOUNT <- round(0.25 * p$BSABL * adex$NAPPL * between(n, 0.95, 0.2, 0.5, 1.6))
adex <- adex[treated, ]

# ---- 6. Adverse events ----
# Worsening of the eczema that needed rescue medication, a few events before day 1, one missing judgement
worse <- which(rescue < Inf)
k <- length(worse)
ae <- rbind(ae, event(
  worse, "Skin and subcutaneous tissue disorders", "Dermatitis atopic", pmax(2, rescue[worse] - sample(0:5, k, TRUE)),
  rescue[worse] + sample(7:20, k, TRUE), sample(c("MODERATE", "SEVERE"), k, TRUE, c(0.8, 0.2))
))
early <- sample(which(treated & sure), 5)
kind <- c(1, 1, 2, 2, 1)
ae <- rbind(ae, event(early, c("Infections and infestations", "Nervous system disorders")[kind],
                      c("Nasopharyngitis", "Headache")[kind], -sample(2:8, 5), sample(1:4, 5, TRUE)))
ae$AENDY[ae$ASTDY < 0] <- pmin(-1, ae$ASTDY[ae$ASTDY < 0] + 3)
ae <- ae[ae$ASTDY <= p$EOSDY[ae$i], ]                                        # nothing starts after the last visit
ae$AEREL[sample(which(ae$AEDECOD == "Headache" & ae$ASTDY > 0), 1)] <- NA
open <- ae$AENDY > p$EOSDY[ae$i] | (ae$AESER == "N" & ae$AEACN == "DOSE NOT CHANGED" & runif(nrow(ae)) < 0.04)
ae$AENDY[open] <- NA
ae$AEOUT <- ifelse(open, "NOT RECOVERED/NOT RESOLVED", "RECOVERED/RESOLVED")
ae$TRTEMFL <- ifelse(ae$ASTDY > 0, "Y", "N")
adae <- data.frame(USUBJID = p$USUBJID[ae$i], TRTA = p$TRT01A[ae$i], ae[-1])
adae <- unique(adae[order(adae$USUBJID, adae$ASTDY), ])

# ---- 7. Laboratory values and vital signs ----
# Median, variation between and within participants, and reference range of women and men
lab <- read.table(sep = "|", header = TRUE, strip.white = TRUE, text = "
PARAMCD | PARAM | MF | MM | SB | SW | LOF | HIF | LOM | HIM | DIG
HGB | Haemoglobin (g/L) | 134 | 149 | 0.06 | 0.025 | 118 | 156 | 134 | 172 | 0
WBC | Leucocytes (10^9/L) | 6.7 | 6.5 | 0.20 | 0.13 | 3.9 | 10.2 | 3.9 | 10.2 | 1
NEUT | Neutrophils (10^9/L) | 3.8 | 3.6 | 0.25 | 0.17 | 1.8 | 7.5 | 1.8 | 7.5 | 1
EOS | Eosinophils (10^9/L) | 0.27 | 0.29 | 0.45 | 0.22 | 0.02 | 0.50 | 0.02 | 0.50 | 2
PLAT | Platelets (10^9/L) | 262 | 240 | 0.17 | 0.07 | 150 | 400 | 150 | 400 | 0
CREAT | Creatinine (\u00b5mol/L) | 65 | 80 | 0.12 | 0.06 | 45 | 84 | 59 | 104 | 0
ALT | Alanine aminotransferase (U/L) | 17 | 23 | 0.32 | 0.19 | 5 | 35 | 5 | 50 | 0
AST | Aspartate aminotransferase (U/L) | 20 | 23 | 0.20 | 0.14 | 5 | 35 | 5 | 50 | 0
ALP | Alkaline phosphatase (U/L) | 66 | 72 | 0.22 | 0.08 | 35 | 105 | 40 | 130 | 0
BILI | Total bilirubin (\u00b5mol/L) | 8 | 10 | 0.32 | 0.18 | 3 | 21 | 3 | 21 | 0
")
lab$PARAM <- gsub("\\u00b5", "\u00b5", gsub("10^9", "10\u2079", lab$PARAM, fixed = TRUE), fixed = TRUE)
male <- p$SEX == "Male"
lab_visit <- c("Baseline", "Week 4", "Week 12")
adlb <- do.call(rbind, lapply(seq_len(nrow(lab)), function(j) {
  t <- lab[j, ]
  level <- ifelse(male, t$MM, t$MF) * exp(rnorm(n, 0, t$SB))
  y <- sapply(lab_visit, function(v) round(level * exp(rnorm(n, 0, t$SW)), t$DIG))
  if (t$PARAMCD == "ALT") y[liver, ] <- c(28, 3.4 * c(t$HIF, t$HIM)[1 + male[liver]], 31)
  if (t$PARAMCD == "AST") y[liver, ] <- c(25, round(1.9 * c(t$HIF, t$HIM)[1 + male[liver]]), 27)
  do.call(rbind, lapply(1:3, function(v) data.frame(
    p["USUBJID"], TRTA = p$TRT01A, PARAMCD = t$PARAMCD, PARAM = t$PARAM,
    AVISITN = c(0, 4, 12)[v], AVISIT = lab_visit[v],
    ADY = if (v == 1) as.numeric(p$RFICDT - p$RANDDT) else visit_day[, lab_visit[v]],
    AVAL = y[, v], BASE = y[, 1], A1LO = ifelse(male, t$LOM, t$LOF), A1HI = ifelse(male, t$HIM, t$HIF),
    here = treated & came[, lab_visit[v]] & !missed[, lab_visit[v]]
  )))
}))
# A few samples are lost
adlb <- subset(adlb, here & (runif(nrow(adlb)) > 0.005 | USUBJID == p$USUBJID[liver]), select = -here)
# The liver tests of the participant with the raised value are repeated twice
again <- adlb[adlb$USUBJID == p$USUBJID[liver] & adlb$PARAMCD %in% c("ALT", "AST", "ALP", "BILI") & adlb$AVISITN > 0, ]
again$AVISITN <- c(91, 92)
again$AVISIT <- c("Unscheduled 1", "Unscheduled 2")
again$ADY <- visit_day[liver, "Week 4"] + c(5, 28)
again$AVAL <- c(66, 33, 38, 26, 60, 63, 9, 6)
adlb <- rbind(adlb, again)
range_of <- function(x) ifelse(x < adlb$A1LO, "Low", ifelse(x > adlb$A1HI, "High", "Normal"))
adlb$ANRIND <- range_of(adlb$AVAL)
adlb$BNRIND <- range_of(adlb$BASE)
adlb$CHG <- ifelse(adlb$AVISITN == 0, NA, round(adlb$AVAL - adlb$BASE, 2))
adlb$AVISIT <- factor(adlb$AVISIT, c(lab_visit, "Unscheduled 1", "Unscheduled 2"))
# The investigator judges values as clinically significant
adlb$CLINSIG <- ifelse(adlb$PARAMCD %in% c("ALT", "AST") & adlb$AVAL > 1.5 * adlb$A1HI, "Y", "N")

vital <- data.frame(PARAMCD = c("SYSBP", "DIABP", "HR"),
                    PARAM = c("Systolic blood pressure (mmHg)", "Diastolic blood pressure (mmHg)",
                              "Heart rate (beats/min)"),
                    mean = c(123, 77, 72), sb = c(10, 6, 8), sw = c(6, 5, 5), low = c(86, 48, 46))
older <- 0.35 * (p$AGE - 40)                                                 # blood pressure rises with age
advs <- do.call(rbind, lapply(1:3, function(j) {
  t <- vital[j, ]
  level <- t$mean + older * (j < 3) / j + rnorm(n, 0, t$sb)
  y <- sapply(names(visits), function(v) pmax(t$low, round(level + rnorm(n, 0, t$sw))))
  do.call(rbind, lapply(1:5, function(v) data.frame(
    p["USUBJID"], TRTA = p$TRT01A, PARAMCD = t$PARAMCD, PARAM = t$PARAM,
    AVISITN = c(0, 4, 8, 12, 16)[v], AVISIT = names(visits)[v],
    AVAL = y[, v], BASE = y[, 1], CHG = if (v == 1) NA else y[, v] - y[, 1],
    here = treated & visit_day[, v] <= p$EOSDY & (v %in% c(1, 5) | !missed[, min(v, 4)])
  )))
}))
advs <- subset(advs, here %in% TRUE, select = -here)
advs$AVISIT <- factor(advs$AVISIT, names(visits))

# ---- 8. Medical history, physical examination and medication ----
history <- read.table(sep = "|", header = TRUE, strip.white = TRUE, text = "
MHBODSYS | MHDECOD | RATE | CMCLAS | CMDECOD | USE
Respiratory, thoracic and mediastinal disorders | Rhinitis allergic | 0.36 | Antihistamines for systemic use | Cetirizine | 0.5
Respiratory, thoracic and mediastinal disorders | Asthma | 0.22 | Drugs for obstructive airway diseases | Salbutamol | 0.8
Eye disorders | Conjunctivitis allergic | 0.10 | Ophthalmologicals | Azelastine | 0.4
Immune system disorders | Food allergy | 0.12 | | | 0
Nervous system disorders | Migraine | 0.07 | Analgesics | Sumatriptan | 0.6
Vascular disorders | Hypertension | 0.10 | Agents acting on the renin-angiotensin system | Ramipril | 0.9
Endocrine disorders | Hypothyroidism | 0.05 | Thyroid therapy | Levothyroxine | 1
Gastrointestinal disorders | Gastrooesophageal reflux disease | 0.05 | Drugs for acid related disorders | Pantoprazole | 0.7
Psychiatric disorders | Depression | 0.04 | Psychoanaleptics | Sertraline | 0.7
Surgical and medical procedures | Appendicectomy | 0.06 | | | 0
")
admh <- adcm <- NULL
for (j in seq_len(nrow(history))) {
  t <- history[j, ]
  i <- which(treated & runif(n) < t$RATE * if (t$MHDECOD == "Hypertension") pmax(0, p$AGE - 25) / 13 else 1)
  if (t$MHDECOD == "Appendicectomy") i <- setdiff(i, serious[1])             # appendicitis during the trial
  admh <- rbind(admh, data.frame(i = i, t[rep(1, length(i)), c("MHBODSYS", "MHDECOD")]))
  i <- i[runif(length(i)) < t$USE]
  adcm <- rbind(adcm, data.frame(i = i, t[rep(1, length(i)), c("CMCLAS", "CMDECOD")]))
}
# Abnormal findings of the physical examination that go with the history, and two others
finding <- function(i, visit, system, text) {
  k <- length(i)
  data.frame(USUBJID = p$USUBJID[i], TRTA = p$TRT01A[i], AVISIT = rep(visit, k),
             PESYS = rep(system, k), PEFIND = rep(text, k))
}
with_history <- function(term) intersect(admh$i[admh$MHDECOD == term], which(stay & sure))
adpe <- rbind(
  finding(with_history("Appendicectomy"), "Screening", "Abdomen", "Scar after appendicectomy"),
  finding(with_history("Asthma")[1:2], "Screening", "Lungs", "Expiratory wheeze"),
  finding(with_history("Asthma")[2:3], "Week 12", "Lungs", "Expiratory wheeze"),
  finding(with_history("Hypothyroidism")[1], "Screening", "Neck", "Goitre"),
  finding(sample(which(stay & sure), 2), "Week 12", "Lymph nodes", "Enlarged nodes of the neck")
)
# Medication for adverse events, contraception and rescue medication
drug <- function(i, class, name) data.frame(i = i, CMCLAS = rep(class, length(i)), CMDECOD = rep(name, length(i)))
pain <- unique(ae$i[ae$AEDECOD %in% c("Headache", "Back pain", "Influenza", "Tibia fracture", "Nasopharyngitis")])
prednisolone <- sample(which(stay & sure & !active & rescue < Inf & p$RESCDY > 30), 1)   # not allowed by the protocol
adcm <- unique(rbind(
  adcm, drug(pain[runif(length(pain)) < 0.6], "Analgesics", "Paracetamol"),
  drug(pain[runif(length(pain)) < 0.2], "Antiinflammatory and antirheumatic products", "Ibuprofen"),
  drug(which(treated & !male & p$AGE < 48 & runif(n) < 0.4),
       "Sex hormones and modulators of the genital system", "Levonorgestrel and ethinylestradiol"),
  drug(serious[2], "Antivirals for systemic use", "Aciclovir"),
  drug(serious[1], "Antibacterials for systemic use", "Cefuroxime"),
  drug(which(rescue < Inf), "Corticosteroids, dermatological preparations", "Clobetasone"),
  drug(prednisolone, "Corticosteroids for systemic use", "Prednisolone")
))
coded <- function(x) {
  x <- data.frame(USUBJID = p$USUBJID[x$i], TRTA = p$TRT01A[x$i], x[-1], row.names = NULL)
  x[order(x$USUBJID), ]
}

# ---- 9. Protocol deviations and per-protocol set, derived from the data above ----
deviation <- function(i, cat, term, day, important) {
  k <- length(i)
  data.frame(i = i, DVCAT = rep(cat, k), DVTERM = rep(term, k), DVSTDY = day, DVIMP = rep(important, k))
}
low <- match(adex$USUBJID[adex$COMPL < as.numeric(study$facts$compliance)], p$USUBJID)     # study.yml holds text
late <- which(came[, 2:4] & !missed[, 2:4] & abs(visit_day[, 2:4] - rep(visits[2:4], each = n)) > 3, arr.ind = TRUE)
skip <- which(missed, arr.ind = TRUE)
other <- sample(which(stay & sure), 7)
dv <- rbind(
  deviation(which(p$EASIBL > 21), "Eligibility", "EASI above 21 at baseline", 1, "Y"),
  deviation(prednisolone, "Prohibited medication", "Systemic corticosteroid for atopic dermatitis",
            p$RESCDY[prednisolone] + 4, "Y"),
  deviation(low, "Study cream", "Compliance below 80%", p$TRTEDY[low], "Y"),
  deviation(skip[skip[, 2] == 4, 1], "Assessments", "Visit of week 12 missed", rep(85, sum(skip[, 2] == 4)), "Y"),
  deviation(skip[skip[, 2] < 4, 1], "Assessments", "Visit of week 4 or 8 missed", visits[skip[skip[, 2] < 4, 2]], "N"),
  deviation(late[, 1], "Visit schedule", "Visit outside the window of 3 days", visit_day[, 2:4][late], "N"),
  deviation(other[1:4], "Assessments", "EASI by another assessor than at baseline",
            visit_day[cbind(other[1:4], c(2, 3, 3, 4))], "N"),
  deviation(other[5:7], "Study cream", "Tubes not returned", visit_day[cbind(other[5:7], c(2, 3, 4))], "N")
)
addv <- data.frame(p[dv$i, "USUBJID", drop = FALSE], TRTP = p$TRT01P[dv$i], dv[-1], row.names = NULL)
addv <- addv[order(addv$USUBJID, addv$DVSTDY), ]

# Reasons for exclusion from the per-protocol set, as listed in the analysis plan
week12 <- adeff[adeff$AVISIT == "Week 12", ]
no_value <- is.na(week12$AVAL[match(p$USUBJID, week12$USUBJID)])
why <- cbind(ifelse(p$EASIBL > 21, "EASI above 21 at baseline", NA),
             ifelse(seq_len(n) %in% prednisolone, "Systemic treatment for atopic dermatitis", NA),
             ifelse(seq_len(n) %in% low, "Compliance below 80%", NA), ifelse(no_value, "No EASI at week 12", NA))
p$PPSREAS <- apply(why, 1, function(x) if (all(is.na(x))) NA else paste(x[!is.na(x)], collapse = "; "))
p$PPROTFL <- ifelse(is.na(p$PPSREAS), "Y", "N")

# ---- 10. The list d, from which the report reads ----
new <- c(setdiff(names(p), names(adsl)), "DCSREAS", "PPROTFL", "STAGE")
adsl[new] <- p[match(adsl$USUBJID, p$USUBJID), new]
adsl$PPROTFL[adsl$RANDFL == "N"] <- "N"
diary <- data.frame(USUBJID = p$USUBJID[diary$i], diary[-1])
d[c("adsl", "adeff", "aditch", "addiary", "adae", "adlb", "advs", "adpe", "adcm", "admh", "addv", "adex")] <-
  list(adsl, adeff, aditch, diary, adae, adlb, advs, adpe, coded(adcm), coded(admh), addv, adex)

# ---- 11. The interim analysis and the size of the second stage ----
# The participants of stage 1 are analysed as the plan says (statistics.R), and the rule of the
# plan gives the size of stage 2. Participants randomised after the last one that stage 2 needs,
# and people screened after the last consent, are taken out of all data sets.
facts_now <- type.convert(study$facts, as.is = TRUE)
stage1 <- primary_data(d$adeff, d$adsl, arms)
first <- stage_ancova(stage1$changes, stage1$people, stage1$people$STAGE %in% 1, facts_now$imputations, facts_now$seed)
decision <- interim_decision(interim_design(study), first, sample_size(study), as.numeric(study$sample_size$dropout))
if (decision$action != "continue") stop("With this seed the trial stops at the interim analysis (", decision$action, ").")
needed <- order_rand <= decision$randomised
stay_in <- c(p$USUBJID[needed], adsl$USUBJID[adsl$RANDFL == "N" & adsl$RFICDT <= max(p$RFICDT[needed])])
d[] <- lapply(d, function(x) {
  if ("USUBJID" %in% names(x)) x <- x[x$USUBJID %in% stay_in, , drop = FALSE]
  rownames(x) <- NULL
  x
})
