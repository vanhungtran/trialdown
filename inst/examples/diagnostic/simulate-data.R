# Simulated data of the invented study DEMO-12: analysis data sets as in CDISC ADaM.
#
# Your own study: put your analysis data sets into the folder "data" (for example
# adsl.sas7bdat, adeff.xpt, adae.csv) and replace this whole file by one line:
#   d <- read_trial_data("data")
# example_trial_data() makes, from study.yml, the participants with the result of the
# reference standard, the results of the two index tests (in adeff one record for each
# participant and test, with the result in AVALC and that of the reference standard in
# REFC), the adverse events of the swabs, the medical history and the protocol
# deviations. The report calculates all its numbers from the result.
d <- example_trial_data(study, seed = 2029)
