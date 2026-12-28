# Simulated data of the invented trial DEMO-14: analysis data sets as in CDISC ADaM.
d <- example_trial_data(study, seed = 2032)

# Rescale the target ulcer area to a common 2 to 40 cm2 map in both cohorts.
scale_to_range <- function(x, low, high) {
  z <- range(x, na.rm = TRUE)
  if (!all(is.finite(z)) || z[1] == z[2]) return(rep((low + high) / 2, length(x)))
  round(low + (x - z[1]) / (z[2] - z[1]) * (high - low), 1)
}
d$adsl$AREAULC <- scale_to_range(d$adsl$AREAULC, 2, 40)

# Rescale the target ulcer duration to a common 1 to 24 month map in both cohorts.
d$adsl$DURULC <- scale_to_range(d$adsl$DURULC, 1, 24)

# Relabel every non-baseline visit in one lookup so weeks 4, 8 and 12 become 6, 12 and 26.
visit_map <- c("4" = 6, "8" = 12, "12" = 26)
new_visit <- unname(visit_map[as.character(d$adeff$AVISITN)])
changed <- !is.na(new_visit)
d$adeff$AVISITN[changed] <- as.numeric(new_visit[changed])
d$adeff$AVISIT <- ifelse(d$adeff$AVISITN == 0, "Baseline",
                         paste("Week", d$adeff$AVISITN))
visit_levels <- unique(d$adeff$AVISIT[order(d$adeff$AVISITN)])
d$adeff$AVISIT <- factor(d$adeff$AVISIT, levels = visit_levels)

# Replace the generic application-site event with the Product Q injection-site event.
site <- d$adae$AEDECOD == "Application site pain"
d$adae$AEDECOD[site] <- "Injection site reaction"
d$adae$AEBODSYS[site] <- "General disorders and administration site conditions"

# Add the protocol deviations that define the per-protocol set for the trial cohort.
trial <- d$adsl$SOURCE == "Trial"
treated <- d$adsl$USUBJID[trial & d$adsl$SAFFL == "Y"]
deviation <- function(who, term, important) {
  if (length(who)) data.frame(USUBJID = who, DVCAT = "Trial conduct",
                              DVTERM = term, DVIMP = important)
}
addv <- rbind(
  deviation(sample(treated, 2), "Photograph outside the visit window", "N"),
  deviation(sample(treated, 1), "Systemic treatment changed before week 26", "Y")
)
addv$TRTP <- d$adsl$TRT01P[match(addv$USUBJID, d$adsl$USUBJID)]
addv$DVSTDY <- sample(c(42, 84, 182), nrow(addv), replace = TRUE)
d$addv <- addv[, c("USUBJID", "TRTP", "DVCAT", "DVTERM", "DVIMP", "DVSTDY")]
d$adsl$PPROTFL <- ifelse(d$adsl$FASFL == "Y" & !d$adsl$USUBJID %in% addv$USUBJID, "Y", "N")
