# Simulated data of the invented trial DEMO-11: analysis data sets as in CDISC ADaM.
#
# Your own trial: put your analysis data sets into the folder "data" (for example
# adsl.sas7bdat, adeff.xpt, adae.csv) and replace this whole file by one line:
#   d <- read_trial_data("data")
# The data start from example_trial_data(), which makes all data sets of a within-person
# trial from study.yml. The parts below give them the scores, the rescue treatment and the
# local reactions of this trial; the report calculates all its numbers from the result.

# ---- 1. Participants ----
# One seed for everything, and the same random numbers on every computer
seed <- 1111
set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
d <- example_trial_data(study, seed = seed)
d$adpc <- d$adpp <- d$adsl$PKFL <- NULL                    # no drug concentrations in this trial

adsl <- d$adsl
adsl$AGE <- pmin(65, pmax(18, adsl$AGE))                   # age 18 to 65 years
n <- nrow(adsl)
# Most have had the disease since childhood
adsl$DURDIS <- pmax(1, adsl$AGE - ifelse(runif(n) < 0.7, sample(1:8, n, replace = TRUE),
                                          round(runif(n, 10, adsl$AGE - 2))))
# Body region of the two target lesions
adsl$LESREG <- sample(c("Arms", "Legs", "Trunk"), n, replace = TRUE, prob = c(0.6, 0.3, 0.1))

# ---- 2. Target lesion sign score ----
# Erythema, papulation, excoriation, lichenification, and oozing and crusting, each 0 to 3:
# whole points from 0 to 15. At baseline 6 to 12 at each lesion, and the two lesions of a
# participant differ by at most 2 points (inclusion criteria).
e <- d$adeff
e$PARAMCD <- "TLSS"
e$PARAM <- "Target lesion sign score"
base <- pmin(12, pmax(6, round(e$BASE)))
left <- base[e$LOC == "Left" & e$AVISITN == 0][match(e$USUBJID, e$USUBJID[e$LOC == "Left" & e$AVISITN == 0])]
base <- ifelse(e$LOC == "Right", pmin(left + 2, pmax(left - 2, base)), base)
e$AVAL <- ifelse(e$AVISITN == 0, base, pmin(15, pmax(0, round(base + e$AVAL - e$BASE))))
e$BASE <- base
e$CHG <- ifelse(e$AVISITN == 0, NA, e$AVAL - e$BASE)

# ---- 3. Rescue treatment of a target lesion ----
# Two participants put hydrocortisone cream on the lesion that improved least, between weeks 2
# and 4. Its score at week 4 is flagged (RESCFL) and set to missing in the primary analysis.
w2 <- e[e$AVISIT == "Week 2", ]
w4 <- e[e$AVISIT == "Week 4", ]
worst <- w2[w2$TRTP == "Vehicle" & w2$USUBJID %in% w4$USUBJID, ]
worst <- worst[order(-worst$CHG, worst$USUBJID), ][1:2, ]
rescued <- e$AVISIT == "Week 4" & paste(e$USUBJID, e$LOC) %in% paste(worst$USUBJID, worst$LOC)
e$RESCFL[rescued] <- "Y"
e$AVAL[rescued] <- pmax(0, e$AVAL[rescued] - 2)            # the corticosteroid works
e$CHG[rescued] <- e$AVAL[rescued] - e$BASE[rescued]
rescue_day <- sort(sample(16:26, 2))

# ---- 4. Medication and protocol deviations of the rescue treatment ----
cm <- d$adcm[rep(1, 2), ]
cm$USUBJID <- worst$USUBJID
cm$CMCLAS <- "Corticosteroids, dermatological preparations"
cm$CMDECOD <- "Hydrocortisone"
cm$TRTSEQP <- worst$TRTSEQP
d$adcm <- rbind(d$adcm, cm)
dv <- d$addv[rep(1, 2), ]
dv$USUBJID <- worst$USUBJID
dv$TRTP <- adsl$TRT01P[match(worst$USUBJID, adsl$USUBJID)]
dv$TRTSEQP <- worst$TRTSEQP
dv$DVCAT <- "Prohibited medication"
dv$DVTERM <- "Topical corticosteroid on a target lesion"
dv$DVIMP <- "Y"
dv$DVSTDY <- rescue_day
d$addv <- rbind(d$addv, dv)
# Deviations happen during the 6 weeks: criteria are checked on day 1, visits have a window of 2 days
d$addv$DVSTDY[d$addv$DVCAT == "Eligibility"] <- 1
late <- d$addv$DVCAT == "Visit schedule"
d$addv$DVSTDY[late] <- sample(c(12, 19, 34), sum(late), replace = TRUE)
# Per-protocol set: randomised, without an important deviation and with a score at week 4
important <- d$addv$USUBJID[d$addv$DVIMP == "Y"]
week4 <- unique(e$USUBJID[e$AVISIT == "Week 4"])
adsl$PPROTFL <- ifelse(adsl$FASFL == "Y" & !adsl$USUBJID %in% important & adsl$USUBJID %in% week4, "Y", "N")

# ---- 5. Local reactions ----
# Burning or stinging (coded as application site pain) and redness, more often at the lesion
# with Product Z; they began in the first week and lasted a few days
ae <- d$adae
treated <- adsl$USUBJID[adsl$SAFFL == "Y"]
who <- sample(setdiff(treated, ae$USUBJID[startsWith(ae$AEDECOD, "Application site")]), 4)
local <- ae[rep(1, 4), ]
local$USUBJID <- who
local$TRTSEQP <- adsl$TRTSEQP[match(who, adsl$USUBJID)]
local$AEBODSYS <- "General disorders and administration site conditions"
local$AEDECOD <- c("Application site pain", "Application site pain", "Application site erythema", "Application site pruritus")
local$TRTA <- c("Product Z", "Product Z", "Product Z", "Vehicle")
# The side of the lesion: Product Z is on the left in the first allocation
first <- local$TRTSEQP == "Product Z left, vehicle right"
local$AELOC <- ifelse(first == (local$TRTA == "Product Z"), "Left", "Right")
local$AESEV <- c("MILD", "MILD", "MODERATE", "MILD")
local$AEREL <- "RELATED"
local$AESER <- "N"
local$ASTDY <- sample(1:6, 4, replace = TRUE)
local$AENDY <- local$ASTDY + sample(2:6, 4, replace = TRUE)
local$TRTEMFL <- "Y"
local$AEACN <- "DOSE NOT CHANGED"
local$AEOUT <- "RECOVERED/RESOLVED"
ae <- rbind(ae, local)
ae$AEREL[startsWith(ae$AEDECOD, "Application site")] <- "RELATED"   # a reaction where a cream was put on
d$adae <- ae[order(ae$USUBJID, ae$ASTDY), ]

# ---- 6. The list d, from which the report reads ----
d$adsl <- adsl
d$adeff <- e
