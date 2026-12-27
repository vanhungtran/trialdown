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
