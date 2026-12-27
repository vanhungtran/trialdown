# Simulated data of the invented trial DEMO-13: analysis data sets as in CDISC ADaM.
#
# Your own trial: put your analysis data sets into the folder "data" (for example
# adsl.sas7bdat, adtte.xpt, adae.csv) and replace this whole file by one line:
#   d <- read_trial_data("data")
# example_trial_data() makes, from study.yml, the participants of the screening, of the
# open run-in and of the randomised period (ENRLFL marks those who started the run-in,
# RUNREAS says why one of them was not randomised), the time from randomisation to the
# first relapse in weeks (adtte), the adverse events of both phases (told apart by
# APHASE), laboratory values and vital signs. The lines below add what this trial needs
# beyond that. The report calculates all its numbers from the result.
d <- example_trial_data(study, seed = 2030)
set.seed(2031)

# ---- 1. The stratum of the randomisation: the EASI on the first day of the run-in ----
strata <- c("Stratum 1" = "EASI up to 30", "Stratum 2" = "EASI above 30")
d$adsl$STRAT1R <- unname(strata[d$adsl$STRAT1R])
d$adtte$STRAT1R <- unname(strata[d$adtte$STRAT1R])

# ---- 2. Relapses as the investigators judged them (sensitivity analysis 4) ----
# The committee confirmed the relapses of PARAMCD "PRIM". The investigators judged six
# more participants to have relapsed, whom the committee did not confirm.
judged <- subset(d$adtte, PARAMCD == "PRIM")
k <- sample(which(judged$CNSR == 1 & judged$AVAL >= 8), 6)
judged$AVAL[k] <- round(stats::runif(6, 4, judged$AVAL[k]), 1)
judged$CNSR[k] <- 0
judged$EVNTDESC[k] <- "Relapse"
judged$PARAMCD <- "PRIMINV"
judged$PARAM <- "Time to relapse as judged by the investigator (weeks)"
d$adtte <- rbind(d$adtte, judged)

# ---- 3. Protocol deviations, and the per-protocol set derived from them ----
randomised <- d$adsl[d$adsl$RANDFL == "Y", ]
treated <- randomised$USUBJID[randomised$SAFFL == "Y"]
primary <- subset(d$adtte, PARAMCD == "PRIM")
days <- stats::setNames(pmax(1, round(7 * primary$AVAL)), primary$USUBJID)   # days in the randomised period
deviation <- function(who, category, term, important) {
  if (length(who)) data.frame(USUBJID = who, DVCAT = category, DVTERM = term, DVIMP = important)
}
low <- d$adex$USUBJID[d$adex$COMPL < as.numeric(study$facts$compliance)]
addv <- rbind(
  deviation(sample(treated, 1), "Eligibility", "Randomised without EASI-75 at week 12 of the run-in", "Y"),
  deviation(low, "Investigational product", "Compliance below 80% in the randomised period", "Y"),
  deviation(sample(treated, 2), "Concomitant medication", "Topical corticosteroid that the protocol does not allow", "Y"),
  deviation(sample(randomised$USUBJID, 8, TRUE), "Visit schedule", "Visit outside the time window", "N"),
  deviation(sample(randomised$USUBJID, 4, TRUE), "Assessments", "EASI not assessed at a visit", "N")
)
addv$TRTP <- randomised$TRT01P[match(addv$USUBJID, randomised$USUBJID)]
# Day of the deviation in the randomised period: randomisation, the last day of treatment,
# or a day in between
addv$DVSTDY <- ifelse(addv$DVCAT == "Eligibility", 1,
                      ifelse(addv$DVCAT == "Investigational product", days[addv$USUBJID],
                             ceiling(stats::runif(nrow(addv)) * days[addv$USUBJID])))
addv <- addv[order(addv$USUBJID, addv$DVSTDY), c("USUBJID", "TRTP", "DVCAT", "DVTERM", "DVIMP", "DVSTDY")]
rownames(addv) <- NULL
d$addv <- addv
# Out of the per-protocol set: an important deviation, or no dose of the randomised treatment
excluded <- union(addv$USUBJID[addv$DVIMP == "Y"], setdiff(randomised$USUBJID, treated))
d$adsl$PPROTFL <- ifelse(d$adsl$FASFL %in% "Y", ifelse(d$adsl$USUBJID %in% excluded, "N", "Y"), "N")

# ---- 4. Adverse events of a tablet: none at an application site ----
site <- d$adae$AEDECOD == "Application site pain"
d$adae$AEDECOD[site] <- "Abdominal pain upper"
d$adae$AEBODSYS[site] <- "Gastrointestinal disorders"
