# Simulated data of the invented trial DEMO-09: analysis data sets as in CDISC ADaM.
#
# Your own trial: put your analysis data sets into the folder "data" (for example
# adsl.sas7bdat, adpc.xpt, adpp.csv) and replace this whole file by one line:
#   d <- read_trial_data("data")
# example_trial_data() makes the participants, the concentrations of a one-compartment model
# with the pharmacokinetic parameters derived from them, the adverse events, laboratory values
# and vital signs. This file adds the calendar dates and makes the other data sets agree with
# them and with the protocol. The report calculates all its numbers from the result.

# ---- 1. The data sets of the package ----
# One seed for everything, and the same random numbers on every computer
seed <- 2027
d <- example_trial_data(study, seed = seed)
set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
adsl <- d$adsl

# ---- 2. Calendar dates ----
# For each date a day from Monday to Friday that is `first` to `last` days later (earlier if negative)
day_after <- function(date, first, last) {
  out <- date
  open <- seq_along(date)
  while (length(open)) {
    out[open] <- date[open] + sample(first:last, length(open), replace = TRUE)
    open <- open[!as.POSIXlt(out[open])$wday %in% 1:5]
  }
  out
}
# The unit doses four groups, each on a Wednesday and 7 days later. The last sample of the study,
# 48 hours after the last dose, was taken on the date in study.yml
last_dose <- as.Date(study$milestones$last_sample) - 2
first_dose <- last_dose - 7 - 14 * (3:0)
p <- which(adsl$RANDFL == "Y")
adsl[c("RFICDT", "TR01SDT", "TR02SDT", "EOSDT")] <- list(as.Date(NA))
adsl$TR01SDT[p] <- first_dose[ceiling(seq_along(p) * 4 / length(p))]
adsl$TR02SDT[p] <- adsl$TR01SDT[p] + 7
# Screening 3 to 21 days before the first dose; those who were not randomised came for one of the groups
adsl$RFICDT <- day_after(first_dose[sample(4, nrow(adsl), replace = TRUE)], -21, -3)
adsl$RFICDT[p] <- day_after(adsl$TR01SDT[p], -21, -3)

# Who did not take the second dose came to the follow-up visit 5 to 7 days after the first one,
# except the participant lost to follow-up, last seen at the sample 48 hours after the first dose
left <- p[adsl$EOSSTT[p] %in% "DISCONTINUED"]
lost <- left[adsl$DCSREAS[left] %in% "Lost to follow-up"]
adsl$TR02SDT[left] <- NA
adsl$EOSDT[p] <- day_after(pmax(adsl$TR01SDT[p], adsl$TR02SDT[p], na.rm = TRUE), 5, 7)
adsl$EOSDT[lost] <- adsl$TR01SDT[lost] + 2
d$adsl <- adsl

# One row for each dose
who <- match(d$adtrt$USUBJID, adsl$USUBJID)
d$adtrt$TRTSDT <- adsl$TR01SDT[who] + 7 * (d$adtrt$APERIOD - 1)
d$adtrt$TRTSDT[d$adtrt$TRTA == ""] <- NA

# ---- 3. Adverse events, laboratory values and vital signs agree with the dates ----
# Nothing begins after the last visit. An event that continues at that visit is followed until it
# ends, for at most 30 days; one of the participant lost to follow-up stays open
last_day <- function(id) as.numeric(adsl$EOSDT - adsl$TR01SDT)[match(id, adsl$USUBJID)] + 1
d$adae <- d$adae[d$adae$ASTDY <= last_day(d$adae$USUBJID), ]
open <- d$adae$AENDY > last_day(d$adae$USUBJID) + ifelse(d$adae$USUBJID %in% adsl$USUBJID[lost], 0, 30)
d$adae$AENDY[open] <- NA
d$adae$AEOUT <- ifelse(open, "NOT RECOVERED/NOT RESOLVED", "RECOVERED/RESOLVED")

# Blood is taken before the first dose, on the day before the second dose and at the follow-up
# visit; the participant lost to follow-up gave only the first sample
levels(d$adlb$AVISIT)[levels(d$adlb$AVISIT) == "Day 3"] <- "Period 2, day \u22121"
d$adlb <- subset(d$adlb, !(USUBJID %in% adsl$USUBJID[lost] & AVISIT != "Baseline"))

# ---- 4. Medical history and medication of healthy adults ----
# Hypertension or asthma would have excluded a participant. The protocol allows hormonal
# contraception and paracetamol for pain; here paracetamol is taken after some of the headaches
d$admh <- subset(d$admh, !MHDECOD %in% c("Hypertension", "Asthma"))
women <- adsl$USUBJID[adsl$SEX == "Female"]
pill <- subset(d$adcm, grepl("estradiol", CMDECOD) & USUBJID %in% women)
pain <- sort(unique(d$adae$USUBJID[d$adae$AEDECOD == "Headache"]))
pain <- pain[runif(length(pain)) < 0.6]
para <- d$adcm[rep(match("Paracetamol", d$adcm$CMDECOD), length(pain)), ]
para$USUBJID <- pain
para$TRTSEQP <- adsl$TRTSEQP[match(pain, adsl$USUBJID)]
d$adcm <- rbind(pill, para)
d[] <- lapply(d, function(x) { rownames(x) <- NULL; x })
