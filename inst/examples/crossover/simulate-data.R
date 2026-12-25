# Simulated data of the invented trial DEMO-02: analysis data sets as in CDISC ADaM.
#
# Your own trial: put your analysis data sets into the folder "data" (for example
# adsl.sas7bdat, adeff.xpt, adae.csv) and replace this whole file by one line:
#   d <- read_trial_data("data")
# Each part below makes one or two data sets. Rates, means and terms can be changed;
# the report calculates all its numbers from the result.

# ---- 1. Participants, sequences and treatment days ----
# One seed for everything, and the same random numbers on every computer
seed <- 1
set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
d <- example_trial_data(study, seed = seed)
d$adpc <- d$adpp <- d$adsl$PKFL <- NULL                                      # no drug concentrations in this trial

adsl <- d$adsl
arms <- arm_labels(study)                                                    # Product Y, then placebo
# Normal values between two limits
between <- function(n, mean, sd, low, high) qnorm(runif(n, pnorm(low, mean, sd), pnorm(high, mean, sd)), mean, sd)
# For each date a day from Monday to Friday that is `first` to `last` days later
day_after <- function(date, first, last) {
  out <- date
  open <- seq_along(date)
  while (length(open)) {
    out[open] <- date[open] + sample(first:last, length(open), replace = TRUE)
    open <- open[!as.POSIXlt(out[open])$wday %in% 1:5]
  }
  out
}

# Consent from 8 March to 3 September 2027, Monday to Friday; participants are numbered in this order
days <- seq(as.Date("2027-03-08"), as.Date("2027-09-03"), by = "day")
days <- days[as.POSIXlt(days)$wday %in% 1:5]
adsl$RFICDT <- sort(c(range(days), sample(days, nrow(adsl) - 2, replace = TRUE)))

# From here on: the randomised participants. All of them received the first dose
p <- adsl[adsl$RANDFL == "Y", ]
n <- nrow(p)
male <- p$SEX == "Male"
given <- cbind(p$TRT01P, ifelse(p$TRT01P == arms[1], arms[2], arms[1]))      # treatment of period 1 and of period 2
left <- which(!is.na(p$DCSREAS))                                             # these did not get the second dose
stay <- setdiff(seq_len(n), left)

# Participants with something special, each of them once: a serious exacerbation after placebo in period 1,
# then small and large deviations from the protocol
attack <- c(left[given[left, 1] == arms[2]], left)[1]
role <- setNames(sample(stay, 9), c("cold", "salbutamol", "no_value", "gap4", "gap6", "long", "late", "vital", "blood"))
gone <- setdiff(left, attack)
p$DCSREAS[gone] <- rep_len(c("Withdrawal of consent", "Lost to follow-up"), length(gone))
p$DCSREAS[attack] <- "Adverse event"

# The two treatment days are 7 to 14 days apart, once 16 days; the follow-up visit is 5 to 9 days after the last
# dose, once 12 days. Two of those who left early did not come to it
p$TR01SDT <- day_after(p$RFICDT, 3, 21)
p$TR02SDT <- day_after(p$TR01SDT, 7, 14)
p$TR01SDT[role["long"]] <- day_after(p$RFICDT[role["long"]], 3, 21)
p$TR02SDT[role["long"]] <- p$TR01SDT[role["long"]] + c(16, 16, 16, 18, 18)[as.POSIXlt(p$TR01SDT[role["long"]])$wday]
p$TR02SDT[left] <- NA
last_dose <- p$TR02SDT
last_dose[left] <- p$TR01SDT[left]
p$EOSDT <- day_after(last_dose, 5, 9)
p$EOSDT[role["late"]] <- day_after(last_dose[role["late"]], 11, 13)
p$EOSDT[gone] <- p$TR01SDT[gone] + rep_len(c(4, 0), length(gone))
dose_day <- cbind(1, as.numeric(p$TR02SDT - p$TR01SDT) + 1)                  # study day of each dose
p$EOSDY <- as.numeric(p$EOSDT - p$TR01SDT) + 1
p[c("TRT02P", "TRT02A")] <- list(given[, 2], ifelse(is.na(p$TR02SDT), NA, given[, 2]))

adtrt <- d$adtrt                                                             # one row for each dose given
who <- match(adtrt$USUBJID, p$USUBJID)
adtrt$TRTSDT <- p$TR01SDT[who] + dose_day[cbind(who, adtrt$APERIOD)] - 1

# ---- 2. FEV1: at screening, then six times in each period ----
# The predicted value follows from sex, height and age by a simple equation for adults
p$FEV1PRED <- round(ifelse(male, 4.30, 3.95) * p$HEIGHTBL / 100 - ifelse(male, 0.029, 0.025) * pmax(25, p$AGE) -
                      ifelse(male, 2.49, 2.60), 2)
p$FEV1SC <- round(between(n, 0.87, 0.08, 0.71, 1.08) * p$FEV1PRED, 2)
p$FEV1PRSC <- round(100 * p$FEV1SC / p$FEV1PRED)
p$DURDIS <- p$AGE - ifelse(runif(n) < 0.6, sample(3:14, n, replace = TRUE), round(runif(n, 15, p$AGE - 1)))

# All in L. The true effect at 2 hours is a little larger than the assumption of the sample size
hours <- c(0, 0.5, 1, 2, 4, 6)
times <- c("Baseline", "0.5 hours", "1 hour", "2 hours", "4 hours", "6 hours")
effect <- c(0, 0.11, 0.16, 0.17, 0.14, 0.09)                                 # Product Y minus placebo
course <- c(0, 0.02, 0.03, 0.04, 0.04, 0.02)                                 # course over the day without a drug
spread <- c(0, 0.6, 0.8, 1, 1.1, 1.1)                                        # the days drift apart
own <- pmax(0.1, rnorm(n, 1, 0.45))                                          # participants respond more or less
person <- rnorm(n, 0, 0.09)                                                  # their own course over the day, in both periods
fev1 <- array(NA_real_, c(n, 6, 2))                                          # participant, time, period
for (k in 1:2) {
  level <- p$FEV1SC + rnorm(n, 0, 0.07)
  drift <- rnorm(n, 0, 0.14)
  for (h in 1:6) {
    fev1[, h, k] <- level + course[h] + effect[h] * own * (given[, k] == arms[1]) + spread[h] * (person + drift) +
      rnorm(n, 0, 0.05)
  }
}
# A cold before the second treatment day, and salbutamol taken 4 hours before the dose instead of 6 or more
fev1[role["cold"], , 2] <- fev1[role["cold"], , 2] - fev1[role["cold"], 1, 2] + 0.82 * fev1[role["cold"], 1, 1]
fev1[role["salbutamol"], , 2] <- fev1[role["salbutamol"], , 2] + c(0.12, 0.10, 0.08, 0.05, 0.01, 0)

# Two participants with a low FEV1 need salbutamol on the placebo day: one before the 2-hour measurement, one after it
rescue <- setdiff(stay[order(p$FEV1PRSC[stay])], role)[1:2]
rescue_hour <- matrix(Inf, n, 2)
fall <- rbind(c(0, -0.14, -0.39, 0.21, 0.24, 0.12), c(0, -0.03, -0.11, -0.20, 0.17, 0.13))
for (j in 1:2) {
  k <- which(given[rescue[j], ] == arms[2])
  rescue_hour[rescue[j], k] <- c(1.4, 2.6)[j]
  fev1[rescue[j], , k] <- fev1[rescue[j], 1, k] + fall[j, ]
}

# Three times no acceptable manoeuvre, one of them at 2 hours
fev1[role["no_value"], 4, 2] <- NA
fev1[role["gap4"], 5, 1] <- NA
fev1[role["gap6"], 6, 2] <- NA
fev1[left, , 2] <- NA
fev1 <- round(fev1, 2)

# Minutes between the planned and the actual time; three measurements are outside the limits of the plan
delay <- array(pmax(-9, pmin(9, round(rnorm(12 * n, 1, 3)))), c(n, 6, 2))
delay[, 1, ] <- -sample(10:30, 2 * n, replace = TRUE)                        # the baseline is measured before the dose
for (j in 1:3) delay[sample(setdiff(stay, c(role, rescue)), 1), c(2, 5, 6)[j], c(1, 2, 2)[j]] <- c(13, 19, 22)[j]

adeff <- do.call(rbind, lapply(1:2, function(k) do.call(rbind, lapply(1:6, function(h) {
  there <- !is.na(dose_day[, k])
  data.frame(
    p[c("USUBJID", "SITEID", "TRTSEQP")], APERIOD = k, TRTP = given[, k], PARAMCD = "FEV1", PARAM = "FEV1 (L)",
    ATPTN = hours[h], ATPT = times[h], ADY = dose_day[, k],
    ARRLT = ifelse(there, round(hours[h] + delay[, h, k] / 60, 2), NA),      # hours from the dose to the measurement
    AVAL = fev1[, h, k], BASE = fev1[, 1, k], CHG = if (h == 1) NA else round(fev1[, h, k] - fev1[, 1, k], 2),
    RESCFL = ifelse(hours[h] > rescue_hour[, k], "Y", "N")
  )
}))))
adeff$ATPT <- factor(adeff$ATPT, times)
adeff <- adeff[order(adeff$USUBJID, adeff$APERIOD, adeff$ATPTN), ]

# ---- 3. Adverse events ----
# Share of participants with the event after Product Y and after placebo, share of related events, and whether the
# event begins within hours of the dose
terms <- read.table(sep = "|", header = TRUE, strip.white = TRUE, text = "
AEBODSYS | AEDECOD | Y | P | REL | SAMEDAY
Nervous system disorders | Tremor | 0.11 | 0.01 | 0.95 | 1
Nervous system disorders | Headache | 0.09 | 0.06 | 0.4 | 1
Nervous system disorders | Dizziness | 0.03 | 0.02 | 0.4 | 1
Cardiac disorders | Palpitations | 0.06 | 0.01 | 0.9 | 1
Respiratory, thoracic and mediastinal disorders | Cough | 0.04 | 0.03 | 0.5 | 1
Respiratory, thoracic and mediastinal disorders | Throat irritation | 0.03 | 0.03 | 0.7 | 1
Gastrointestinal disorders | Nausea | 0.03 | 0.02 | 0.3 | 1
General disorders and administration site conditions | Fatigue | 0.02 | 0.03 | 0.2 | 1
Infections and infestations | Nasopharyngitis | 0.05 | 0.05 | 0 | 0
Infections and infestations | Gastroenteritis | 0.01 | 0.02 | 0 | 0
Musculoskeletal and connective tissue disorders | Back pain | 0.02 | 0.03 | 0 | 0
Musculoskeletal and connective tissue disorders | Muscle spasms | 0.03 | 0.01 | 0.6 | 0
Injury, poisoning and procedural complications | Ligament sprain | 0.01 | 0.02 | 0 | 0
")
# start and end: study days; from and to: hours after the dose, for events on a treatment day
event <- function(i, k, soc, pt, start, end, from = NA, to = NA, sev = "MILD", rel = "NOT RELATED", ser = "N") {
  data.frame(i = i, APERIOD = k, AEBODSYS = soc, AEDECOD = pt, ASTDY = start, AENDY = end, ASTHR = from, AENHR = to,
             AESEV = sev, AEREL = rel, AESER = ser)
}
ae <- do.call(rbind, lapply(seq_len(nrow(terms)), function(j) do.call(rbind, lapply(1:2, function(k) {
  t <- terms[j, ]
  i <- which(!is.na(dose_day[, k]) & runif(n) < ifelse(given[, k] == arms[1], t$Y, t$P))
  if (!length(i)) return(NULL)
  m <- length(i)
  first <- dose_day[i, k] + if (t$SAMEDAY == 1) 0 else sample(1:6, m, replace = TRUE)
  from <- if (t$SAMEDAY == 1) round(runif(m, 0.2, if (t$AEDECOD %in% c("Tremor", "Palpitations")) 1.2 else 5), 1) else NA
  event(i, k, t$AEBODSYS, t$AEDECOD, first, first + if (t$SAMEDAY == 1) 0 else sample(2:8, m, replace = TRUE),
        from, from + round(runif(m, 0.5, 3), 1), sample(c("MILD", "MODERATE"), m, replace = TRUE, prob = c(0.8, 0.2)),
        ifelse(runif(m) < t$REL, "RELATED", "NOT RELATED"))
}))))
lungs <- "Respiratory, thoracic and mediastinal disorders"
placebo_period <- 1 + (given[, 2] == arms[2])
ae <- ae[!ae$i %in% c(attack, rescue, role["cold"]), ]
# With an infection of the airways in the washout the second dose would not have been given
ae <- ae[!(ae$AEDECOD == "Nasopharyngitis" & ae$APERIOD == 1 & ae$i %in% stay), ]
ae <- rbind(
  ae,
  event(attack, 1, lungs, "Asthma", 5, 10, sev = "SEVERE", ser = "Y"),
  event(rescue[1], placebo_period[rescue[1]], lungs, "Bronchospasm", dose_day[cbind(rescue[1], placebo_period[rescue[1]])],
        dose_day[cbind(rescue[1], placebo_period[rescue[1]])], 0.7, 2.2, "MODERATE", "RELATED"),
  event(rescue[2], placebo_period[rescue[2]], lungs, "Wheezing", dose_day[cbind(rescue[2], placebo_period[rescue[2]])],
        dose_day[cbind(rescue[2], placebo_period[rescue[2]])], 1.5, 3.4),
  # The cold begins in the washout and belongs to the treatment of period 1
  event(role["cold"], 1, "Infections and infestations", "Nasopharyngitis", dose_day[role["cold"], 2] - 3,
        dose_day[role["cold"], 2] + 4)
)
# One judgement of the relation is missing, and two events began before the first dose
ae$AEREL[which(ae$AEDECOD == "Headache")[1]] <- NA
early <- sample(setdiff(stay, c(role, rescue)), 2)
ae <- rbind(ae, event(early, NA, "Nervous system disorders", "Headache", -c(5, 3), -c(4, 2)))
ae <- ae[ae$ASTDY <= p$EOSDY[ae$i], ]                                        # nothing starts after the last visit
open <- ae$AENDY > p$EOSDY[ae$i] & ae$AESER == "N"                         # a serious event is followed to its end
ae$AENDY[open] <- NA
ae$AEOUT <- ifelse(open, "NOT RECOVERED/NOT RESOLVED", "RECOVERED/RESOLVED")
ae$TRTEMFL <- ifelse(ae$ASTDY > 0, "Y", "N")
ae$AEACN <- ifelse(ae$i == attack & ae$AESER == "Y", "DRUG WITHDRAWN",
                   ifelse(ae$APERIOD %in% 1, "DOSE NOT CHANGED", "NOT APPLICABLE"))
adae <- data.frame(p[ae$i, c("USUBJID", "TRTSEQP")], TRTA = given[cbind(ae$i, ae$APERIOD)], ae[-1])
adae <- adae[order(adae$USUBJID, adae$ASTDY, adae$ASTHR), ]

# ---- 4. Laboratory values and vital signs ----
# Median, variation between and within participants, and reference range of women and men
lab <- read.table(sep = "|", header = TRUE, strip.white = TRUE, text = "
PARAMCD | PARAM | MF | MM | SB | SW | LOF | HIF | LOM | HIM | DIG
HGB | Haemoglobin (g/L) | 134 | 149 | 0.06 | 0.025 | 118 | 156 | 134 | 172 | 0
WBC | Leucocytes (10^9/L) | 6.7 | 6.5 | 0.20 | 0.11 | 3.9 | 10.2 | 3.9 | 10.2 | 1
NEUT | Neutrophils (10^9/L) | 3.8 | 3.6 | 0.24 | 0.14 | 1.8 | 7.5 | 1.8 | 7.5 | 1
EOS | Eosinophils (10^9/L) | 0.26 | 0.28 | 0.45 | 0.20 | 0.02 | 0.50 | 0.02 | 0.50 | 2
PLAT | Platelets (10^9/L) | 262 | 240 | 0.17 | 0.06 | 150 | 400 | 150 | 400 | 0
K | Potassium (mmol/L) | 4.2 | 4.3 | 0.055 | 0.045 | 3.5 | 5.1 | 3.5 | 5.1 | 1
CREAT | Creatinine (\u00b5mol/L) | 65 | 80 | 0.12 | 0.06 | 45 | 84 | 59 | 104 | 0
GLUC | Glucose (mmol/L) | 4.9 | 5.0 | 0.06 | 0.06 | 3.9 | 5.8 | 3.9 | 5.8 | 1
ALT | Alanine aminotransferase (U/L) | 17 | 23 | 0.32 | 0.17 | 5 | 35 | 5 | 50 | 0
AST | Aspartate aminotransferase (U/L) | 20 | 23 | 0.20 | 0.12 | 5 | 35 | 5 | 50 | 0
ALP | Alkaline phosphatase (U/L) | 66 | 72 | 0.22 | 0.07 | 35 | 105 | 40 | 130 | 0
BILI | Total bilirubin (\u00b5mol/L) | 8 | 10 | 0.32 | 0.17 | 3 | 21 | 3 | 21 | 0
")
lab$PARAM <- gsub("\\u00b5", "\u00b5", gsub("10^9", "10\u2079", lab$PARAM, fixed = TRUE), fixed = TRUE)
came <- !seq_len(n) %in% gone                                                # follow-up visit took place
prednisolone <- c(WBC = 14.2, NEUT = 11.4, EOS = 0.03, GLUC = 8.1)           # days after an exacerbation was treated
adlb <- do.call(rbind, lapply(seq_len(nrow(lab)), function(j) {
  t <- lab[j, ]
  level <- ifelse(male, t$MM, t$MF) * exp(rnorm(n, 0, t$SB))
  y <- sapply(1:2, function(v) round(level * exp(rnorm(n, 0, t$SW)), t$DIG))
  if (t$PARAMCD == "K") y[, 1] <- pmax(3.6, y[, 1])                          # an eligibility criterion
  if (t$PARAMCD %in% names(prednisolone)) y[attack, 2] <- prednisolone[t$PARAMCD]
  if (t$PARAMCD == "K") y[role["blood"], 2] <- NA                            # the sample was haemolysed
  do.call(rbind, lapply(1:2, function(v) data.frame(
    p[c("USUBJID", "TRTSEQP")], PARAMCD = t$PARAMCD, PARAM = t$PARAM, AVISITN = c(0, 1)[v],
    AVISIT = c("Baseline", "Follow-up")[v], ADY = if (v == 1) as.numeric(p$RFICDT - p$TR01SDT) else p$EOSDY,
    AVAL = y[, v], BASE = y[, 1], A1LO = ifelse(male, t$LOM, t$LOF), A1HI = ifelse(male, t$HIM, t$HIF),
    here = v == 1 | came
  )))
}))
adlb <- subset(adlb, here & !is.na(AVAL), select = -here)
range_of <- function(x) ifelse(x < adlb$A1LO, "Low", ifelse(x > adlb$A1HI, "High", "Normal"))
adlb$ANRIND <- range_of(adlb$AVAL)
adlb$BNRIND <- range_of(adlb$BASE)
adlb$CHG <- ifelse(adlb$AVISITN == 0, NA, round(adlb$AVAL - adlb$BASE, 2))
adlb$AVISIT <- factor(adlb$AVISIT, c("Baseline", "Follow-up"))
# The investigator judges values as clinically significant. Raised eosinophils are common in allergic asthma
adlb$CLINSIG <- ifelse(adlb$AVISITN == 1 & adlb$AVAL > 1.3 * adlb$A1HI & adlb$PARAMCD != "EOS", "Y", "N")

# Vital signs: before each dose, 2 and 6 hours after it, at screening and at the follow-up visit
vital <- data.frame(PARAMCD = c("SYSBP", "DIABP", "HR"),
                    PARAM = c("Systolic blood pressure (mmHg)", "Diastolic blood pressure (mmHg)",
                              "Heart rate (beats/min)"),
                    mean = c(122, 76, 71), sb = c(9, 6, 8), sw = c(5, 4, 4), low = c(88, 48, 46),
                    at2 = c(1, -1, 5), at6 = c(0, 0, 1))                     # mean effect of Product Y
older <- 0.35 * (p$AGE - 40)                                                 # blood pressure rises with age
advs <- do.call(rbind, lapply(1:3, function(j) {
  t <- vital[j, ]
  level <- t$mean + older * (j < 3) / j + rnorm(n, 0, t$sb)
  one <- function(k, visit, number, add = 0) {
    data.frame(p["USUBJID"], APERIOD = k, TRTA = if (is.na(k)) NA else given[, k], PARAMCD = t$PARAMCD, PARAM = t$PARAM,
               AVISITN = number, AVISIT = visit, ADY = if (is.na(k)) NA else dose_day[, k],
               AVAL = pmax(t$low, round(level + add + rnorm(n, 0, t$sw))))
  }
  y <- rbind(one(NA, "Screening", -1), do.call(rbind, lapply(1:2, function(k) {
    active <- given[, k] == arms[1]
    x <- rbind(one(k, "Baseline", 0), one(k, "2 hours", 2, t$at2 * active), one(k, "6 hours", 6, t$at6 * active))
    x[!is.na(x$ADY), ]
  })), one(NA, "Follow-up", 99)[came, ])
  y
}))
advs$ADY[advs$AVISIT == "Screening"] <- as.numeric(p$RFICDT - p$TR01SDT)
advs$ADY[advs$AVISIT == "Follow-up"] <- p$EOSDY[came]
advs <- advs[!(advs$USUBJID == p$USUBJID[role["vital"]] & advs$APERIOD %in% 1 & advs$AVISIT == "6 hours"), ]
key <- paste(advs$USUBJID, advs$PARAMCD, advs$APERIOD)
start <- advs$AVISIT == "Baseline"
advs$BASE <- advs$AVAL[start][match(key, key[start])]
advs$CHG <- ifelse(start, NA, advs$AVAL - advs$BASE)
advs$AVISIT <- factor(advs$AVISIT, c("Screening", "Baseline", "2 hours", "6 hours", "Follow-up"))

# ---- 5. Medical history, physical examination and medication ----
history <- read.table(sep = "|", header = TRUE, strip.white = TRUE, text = "
MHBODSYS | MHDECOD | RATE | CMCLAS | CMDECOD | USE
Respiratory, thoracic and mediastinal disorders | Rhinitis allergic | 0.45 | Antihistamines for systemic use | Cetirizine | 0.5
Skin and subcutaneous tissue disorders | Dermatitis atopic | 0.14 | Corticosteroids, dermatological preparations | Hydrocortisone butyrate | 0.4
Immune system disorders | Food allergy | 0.09 | | | 0
Nervous system disorders | Migraine | 0.08 | Analgesics | Sumatriptan | 0.6
Vascular disorders | Hypertension | 0.07 | Agents acting on the renin-angiotensin system | Ramipril | 0.9
Endocrine disorders | Hypothyroidism | 0.05 | Thyroid therapy | Levothyroxine | 1
Gastrointestinal disorders | Gastrooesophageal reflux disease | 0.07 | Drugs for acid related disorders | Pantoprazole | 0.7
Surgical and medical procedures | Appendicectomy | 0.08 | | | 0
")
admh <- adcm <- NULL
for (j in seq_len(nrow(history))) {
  t <- history[j, ]
  i <- which(runif(n) < t$RATE * if (t$MHDECOD == "Hypertension") pmax(0, p$AGE - 25) / 13 else 1)
  admh <- rbind(admh, data.frame(i = i, t[rep(1, length(i)), c("MHBODSYS", "MHDECOD")]))
  i <- i[runif(length(i)) < t$USE]
  adcm <- rbind(adcm, data.frame(i = i, t[rep(1, length(i)), c("CMCLAS", "CMDECOD")]))
}
finding <- function(i, visit, system, text) {
  k <- length(i)
  data.frame(p[i, c("USUBJID", "TRTSEQP")], AVISIT = rep(visit, k), PESYS = rep(system, k), PEFIND = rep(text, k))
}
adpe <- rbind(
  finding(admh$i[admh$MHDECOD == "Appendicectomy"], "Screening", "Abdomen", "Scar after appendicectomy"),
  finding(admh$i[admh$MHDECOD == "Dermatitis atopic"][1:2], "Screening", "Skin", "Eczema of the elbows"),
  finding(admh$i[admh$MHDECOD == "Rhinitis allergic"][1:3], "Screening", "Nose", "Pale and swollen nasal mucosa"),
  finding(attack, "Follow-up", "Lungs", "Expiratory wheeze")
)
# All participants use an inhaled corticosteroid every day and have salbutamol at home
asthma <- "Drugs for obstructive airway diseases"
drug <- function(i, class, name) data.frame(i = i, CMCLAS = rep(class, length(i)), CMDECOD = rep(name, length(i)))
steroid <- runif(n)
pain <- unique(ae$i[ae$AEDECOD %in% c("Headache", "Back pain", "Ligament sprain", "Nasopharyngitis")])
adcm <- unique(rbind(
  adcm, drug(seq_len(n), asthma, "Salbutamol"),
  drug(which(steroid < 0.6), asthma, "Budesonide"),
  drug(which(steroid >= 0.6), asthma, "Beclometasone"),
  drug(pain[runif(length(pain)) < 0.7], "Analgesics", "Paracetamol"),
  drug(which(!male & p$AGE < 48 & runif(n) < 0.4),
       "Sex hormones and modulators of the genital system", "Levonorgestrel and ethinylestradiol"),
  drug(attack, "Corticosteroids for systemic use", "Prednisolone")
))
coded <- function(x) {
  x <- data.frame(p[x$i, c("USUBJID", "TRTSEQP")], x[-1], row.names = NULL)
  x[order(x$USUBJID), ]
}

# ---- 6. Doses ----
adex <- data.frame(adtrt[c("USUBJID", "TRTSEQP", "APERIOD", "TRTA", "TRTSDT")], TRTDURD = 1, NPUFF = 2, COMPL = 100)
adex$RESCHR <- rescue_hour[cbind(who, adex$APERIOD)]                         # hours from the dose to the first salbutamol
adex$RESCHR[adex$RESCHR == Inf] <- NA

# ---- 7. Protocol deviations and per-protocol set, derived from the data above ----
deviation <- function(i, cat, term, day, important, k = NA) {
  m <- length(i)
  data.frame(i = i, APERIOD = rep_len(k, m), DVCAT = rep(cat, m), DVTERM = rep(term, m), DVSTDY = day,
             DVIMP = rep(important, m))
}
base <- fev1[, 1, ]
unlike <- which(abs(base[, 1] - base[, 2]) > as.numeric(study$facts$baseline_limit) / 100 * pmax(base[, 1], base[, 2]))
off <- which(abs(delay[, 2:6, ]) > rep(rep(c(10, 10, 10, 15, 15), each = n), 2) & !is.na(fev1[, 2:6, ]), arr.ind = TRUE)
none <- which(is.na(fev1[, 4, ]) & !is.na(dose_day), arr.ind = TRUE)
wide <- which(dose_day[, 2] - 1 > 14)
after <- as.numeric(p$EOSDT - last_dose)
dv <- rbind(
  deviation(unlike, "Study treatment", "Baseline FEV1 of the periods differing by more than 15%", dose_day[unlike, 2], "Y", 2),
  deviation(role["salbutamol"], "Prohibited medication", "Short-acting bronchodilator within 6 hours before the dose",
            dose_day[role["salbutamol"], 2], "Y", 2),
  deviation(none[, 1], "Assessments", "No FEV1 at 2 hours", dose_day[none], "Y", none[, 2]),
  deviation(off[, 1], "Assessments", "FEV1 measured outside the time limits", dose_day[off[, c(1, 3), drop = FALSE]], "N", off[, 3]),
  deviation(role["vital"], "Assessments", "Vital signs not measured at 6 hours", 1, "N", 1),
  deviation(role["blood"], "Assessments", "Potassium not determined, sample haemolysed", p$EOSDY[role["blood"]], "N"),
  deviation(wide, "Visit schedule", "More than 14 days between the doses", dose_day[wide, 2], "N", 2),
  deviation(which(came & abs(after - 7) > 2), "Visit schedule", "Follow-up visit outside the window of 2 days",
            p$EOSDY[came & abs(after - 7) > 2], "N")
)
addv <- data.frame(p[dv$i, c("USUBJID", "TRTSEQP")], dv[-1], row.names = NULL)
addv <- addv[order(addv$USUBJID, addv$DVSTDY), ]

# Reasons for exclusion from the per-protocol set, as listed in the analysis plan
why <- cbind(ifelse(seq_len(n) %in% left, "No second period", NA),
             ifelse(seq_len(n) %in% unlike, "Baselines differing by more than 15%", NA),
             ifelse(seq_len(n) %in% role["salbutamol"], "Short-acting bronchodilator within 6 hours before a dose", NA),
             ifelse(seq_len(n) %in% none[, 1], "No FEV1 at 2 hours in one period", NA))
p$PPSREAS <- apply(why, 1, function(x) if (all(is.na(x))) NA else paste(x[!is.na(x)], collapse = "; "))
p$PPROTFL <- ifelse(is.na(p$PPSREAS), "Y", "N")

# ---- 8. The list d, from which the report reads ----
new <- c(setdiff(names(p), names(adsl)), "DCSREAS", "PPROTFL")
adsl[new] <- p[match(adsl$USUBJID, p$USUBJID), new]
adsl$PPROTFL[adsl$RANDFL == "N"] <- "N"
d[c("adsl", "adtrt", "adeff", "adae", "adlb", "advs", "adpe", "adcm", "admh", "addv", "adex")] <-
  list(adsl, adtrt, adeff, adae, adlb, advs, adpe, coded(adcm), coded(admh), addv, adex)
d[] <- lapply(d, function(x) { rownames(x) <- NULL; x })
