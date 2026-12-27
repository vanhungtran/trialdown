#' Sample size from the assumptions in the study file
#'
#' The assumptions are stated once, under `sample_size:` in `study.yml`. The
#' protocol, the synopsis and the analysis plan then print the same numbers, and
#' [check_study()] reports a planned number that is too small for them.
#'
#' @section Comparison of two arms:
#' * `type: continuous` compares means with a t-test ([stats::power.t.test()]):
#'   two-sample for a parallel design, paired for a cross-over design, where `sd` is
#'   the standard deviation of the within-participant differences. `delta` is the
#'   difference to detect. A within-person design is paired too: `sd` is the standard
#'   deviation of the within-participant differences between the two sites, or, with
#'   `correlation` (the correlation between the two sites of a participant), the
#'   standard deviation at one site, so that the differences have the standard
#'   deviation `sd * sqrt(2 * (1 - correlation))` (Pandis et al. 2017).
#' * `type: binary` compares two proportions, `p_control` and `p_test`
#'   ([stats::power.prop.test()]).
#' * `type: time_to_event` gives the number of events for a log-rank test (Schoenfeld
#'   1983) from `hazard_ratio`, and the number of participants from `event_control`, the
#'   proportion of the control group that has an event during follow-up. The proportion
#'   in the other arm follows from proportional hazards.
#'
#' In a randomised withdrawal (a `run_in:` section in `study.yml`) the numbers are those
#' randomised; `share_randomised`, the proportion of the participants who start the open
#' run-in that is expected to meet the criterion for randomisation, gives `enrolled`, the
#' number who are to start the run-in.
#'
#' With more than two arms the number per arm is that for one comparison with
#' the control, at the `alpha` stated.
#'
#' @section Non-inferiority:
#' With `comparison: noninferiority` in `study.yml` a `margin` is needed. It is the
#' difference test product minus control that the confidence interval has to exclude:
#' below zero if a high value is good, above zero if a low value is good. For a time to
#' event it is a hazard ratio, above 1 if the event is bad. The test has one side, so
#' `sides` is 1 and `alpha` usually 0.025, which agrees with a two-sided 95% confidence
#' interval. `delta` is then the true difference that is assumed, often 0. For two
#' proportions the variance is that of the assumed proportions.
#'
#' @section Clusters:
#' If groups of participants are randomised, `cluster_size` (participants per cluster),
#' `icc` (intracluster correlation) and, if the sizes differ, `cluster_cv` (their
#' coefficient of variation) are needed. The number of clusters per arm is that of a
#' t-test of the cluster means, whose variance contains the design effect
#' 1 + ((1 + cv^2) m - 1) icc (Eldridge and others 2006).
#'
#' @section One arm:
#' * `type: two_stage` is for a tumour response. Each cohort gets the design that
#'   [two_stage()] finds for the rates `p0` and `p1`, the one-sided `alpha`, `power` and
#'   the `criterion` (`optimal` or `minimax`). A design that is already chosen is typed
#'   as `stages: "2/18 6/29"`: the numbers of responses with which the first stage
#'   and the whole trial miss the criterion, each with the number of participants.
#' * `type: performance_goal` compares the success rate with a fixed rate `p0` by an exact
#'   one-sided binomial test. The number is the smallest one that has the `power` if the
#'   true rate is `p1`.
#'
#' @section Bioequivalence:
#' `type: bioequivalence` is for a 2 x 2 cross-over of a test and a reference product
#' with a `bioequivalence:` section in `study.yml`. The number is the smallest even
#' number, at least 12, for which the two one-sided tests at `alpha` (usually 0.05,
#' a 90% confidence interval) reach the `power`, given the intra-subject coefficient of
#' variation `cv` and the assumed ratio test/reference `ratio` (usually 0.95). The
#' power is exact ([be_power()]); the limits are those of `bioequivalence:`.
#'
#' @section Diagnostic accuracy:
#' `type: accuracy` is for `design: diagnostic`. The numbers with and without the target
#' condition are those for which the two-sided confidence interval at `alpha` of the
#' sensitivity and of the specificity has the full `width` (normal approximation:
#' z^2 p (1 - p) / (width / 2)^2), given the expected `sensitivity` and `specificity`;
#' `width_specificity` gives the specificity another width. The evaluable participants
#' are the smallest number that holds both at the expected `prevalence`, and `dropout` is
#' the proportion without a result of the index test or the reference standard.
#'
#' @section Interim analyses:
#' A trial with an `interim:` section ([interim_design()]) needs more participants than one
#' that is analysed once: the number for a single analysis is multiplied by the inflation
#' factor of the design (Jennison and Turnbull 2000, chapter 2). The result also has the
#' numbers at each analysis, the expected numbers with and without the assumed effect, and
#' for an adaptive design the largest number, reached if the second stage is enlarged as
#' far as `max_increase` allows. This is covered for two arms, a test of superiority and a
#' continuous or binary endpoint.
#'
#' @section Other calculations:
#' With `type: none` the text states the planned number and the reason given under
#' `rationale`. For anything else (unequal allocation, counts, interim analyses of a time
#' to event) use a dedicated program, set `type: none`, and describe the calculation there.
#'
#' In a cross-over trial the sequences decide how many participants a comparison
#' needs. If all of them hold every arm, each participant counts for each
#' comparison. If a participant receives only some of the arms, as with two dose
#' groups that each cross over with placebo, only the sequences that hold both the
#' arm and the control count, and the total is larger by that factor.
#'
#' @inheritParams cover_page
#' @return `sample_size()` returns a list with `per_arm` (parallel design, or
#'   cohort of a single-arm trial), `per_comparison` (cross-over design),
#'   `evaluable`, `randomised` (in a single-arm trial: enrolled) and `planned`; the
#'   numbers are `NA` if an assumption is still a placeholder. Further elements depend on
#'   the type: `events` (in the two arms of a comparison), `clusters` (per arm) and
#'   `design_effect`, `successes` (needed to meet a performance goal), `stages`, the
#'   two-stage design, and with an interim analysis `interim` (from [interim_design()]),
#'   `fixed_per_arm` (the number for a single analysis), `looks_per_arm` (the number per
#'   arm at each analysis), `expected_per_arm` (without and with the assumed effect, if the
#'   size is not changed) and for an adaptive design `largest_per_arm` and
#'   `largest_randomised`. A randomised withdrawal has `share_randomised` and `enrolled` (the
#'   number to start the run-in). A diagnostic accuracy study has `with_condition` and
#'   `without_condition`, the participants needed with and without the target condition.
#'   A design that selects a dose ([selection_test()]) has `per_arm`
#'   for the selected dose and the control, `stage_per_arm` and `randomised_per_arm` (each
#'   stage), `delta` (one for each dose) and `operating` (from [selection_operating()]).
#'   `sample_size_text()` returns a character string.
#' @references
#' Schoenfeld DA (1983). Sample-size formula for the proportional-hazards regression
#' model. *Biometrics* 39, 499-503. \doi{10.2307/2531021}
#'
#' Eldridge SM, Ashby D, Kerry S (2006). Sample size for cluster randomized trials: effect
#' of coefficient of variation of cluster size and analysis method. *International Journal
#' of Epidemiology* 35, 1292-1300. \doi{10.1093/ije/dyl129}
#' @export
#' @examples
#' study <- read_study(example_study())
#' str(sample_size())
#' writeLines(strwrap(sample_size_text()))
#'
#' # The same trial with a time to an event
#' study$primary_endpoint <- "time_to_event"
#' study$sample_size <- list(type = "time_to_event", hazard_ratio = 0.65, event_control = 0.5,
#'                           alpha = 0.05, power = 0.9, dropout = 0.1)
#' writeLines(strwrap(sample_size_text(study)))
sample_size <- function(study = current_study()) {
  s <- study$sample_size %||% list()
  type <- tolower(s$type %||% "none")
  num <- function(f, default = NA_real_) {
    v <- s[[f]]
    if (is_blank(v)) return(default)
    if (is_placeholder(v)) return(NA_real_)
    out <- suppressWarnings(as.numeric(sub("%$", "", v)))
    if (is.na(out)) stop2("'", f, "' is not a number: ", v)
    if (grepl("%$", v)) out / 100 else out
  }
  planned <- num("planned")
  if (!is.na(planned)) planned <- as.integer(planned)
  single <- is_single(study)
  k <- max(if (single || is_diagnostic(study)) 1L else 2L, length(study$arms))
  # Paired: a cross-over, or two sites of each participant
  within <- is_within_person(study)
  crossover <- identical(study$design, "crossover") || within
  empty <- list(type = type, per_arm = NA_integer_, per_comparison = NA_integer_, evaluable = NA_integer_,
                randomised = NA_integer_, planned = planned, crossover = crossover, arms = k)
  # A randomised withdrawal randomises a share of those who start the open run-in
  if (is_withdrawal(study)) empty <- c(empty, list(share_randomised = num("share_randomised"), enrolled = NA_integer_))
  if (type == "none") return(empty)
  if (type == "accuracy" || is_diagnostic(study)) {
    if (type != "accuracy" || !is_diagnostic(study)) stop2("type accuracy belongs to design: diagnostic, which has type accuracy or none")
    return(accuracy_size(num, empty))
  }
  if (is_external_control(study)) return(external_sample_size(study, s, num, empty, type))
  if (type == "bioequivalence") return(be_sample_size(study, s, num, empty, type, is_noninferiority(study), is_cluster(study)))
  one_arm <- c("two_stage", "performance_goal")
  two_arms <- c("continuous", "binary", "time_to_event")
  if (!type %in% c(one_arm, two_arms)) {
    stop2("type is '", type, "'; use ", paste(c(two_arms, "bioequivalence", one_arm, "accuracy"), collapse = ", "), " or none")
  }
  if (single != (type %in% one_arm)) {
    stop2("type ", type, if (single) " needs a control; for design: single_arm use two_stage, performance_goal or none" else
      " belongs to design: single_arm")
  }
  if (type == "two_stage") return(two_stage_size(s, num, empty))
  if (type == "performance_goal") return(goal_size(num, empty))

  inferiority <- is_noninferiority(study)
  cluster <- is_cluster(study)
  interim <- interim_design(study)
  if (identical(interim$type, "dose_selection")) {
    return(selection_sample_size(study, s, num, empty, interim, type, k, inferiority, cluster, crossover))
  }
  if (is_factorial(study)) {
    if (!is.null(interim)) stop2("an interim analysis of a factorial trial is not covered; use type: none")
    return(factorial_sample_size(study, s, num, empty, type, k, inferiority, cluster, crossover))
  }
  if (is_equivalence(study)) return(equivalence_sample_size(study, num, empty, type, k, cluster, crossover, interim))
  a <- list(alpha = num("alpha", if (inferiority) 0.025 else 0.05), power = num("power"),
            sides = num("sides", if (inferiority) 1 else 2), dropout = num("dropout", 0),
            delta = num("delta", if (inferiority) 0 else NA), sd = num("sd"), p_control = num("p_control"), p_test = num("p_test"),
            hazard_ratio = num("hazard_ratio", if (inferiority) 1 else NA), event_control = num("event_control"),
            margin = num("margin"), cluster_size = num("cluster_size"), icc = num("icc"), cluster_cv = num("cluster_cv", 0))
  # Within-person: the standard deviation at one site and the correlation between the two
  # sites give the standard deviation of the within-participant differences
  if (within && !is_blank(s$correlation)) {
    a$correlation <- num("correlation")
    if (!is.na(a$correlation) && (a$correlation <= -1 || a$correlation >= 1)) {
      stop2("correlation is the correlation between the two sites of a participant, between -1 and 1")
    }
    a$sd_site <- a$sd
    a$sd <- a$sd * sqrt(2 * (1 - a$correlation))
  }
  needed <- c("alpha", "power", "sides", "dropout",
              switch(type, continuous = c("delta", "sd"), binary = c("p_control", "p_test"),
                     time_to_event = c("hazard_ratio", "event_control")),
              if (inferiority) "margin", if (cluster) c("cluster_size", "icc", "cluster_cv"))
  out <- c(empty, a, list(inferiority = inferiority))
  if (inferiority && is_blank(s$margin)) stop2("a non-inferiority trial needs a margin")
  if (type == "time_to_event" && (crossover || cluster)) {
    stop2("a time to event is covered for a parallel trial that randomises participants; use type: none")
  }
  if (crossover && type == "binary") stop2("a binary endpoint in a cross-over design is not covered; use type: none")
  if (crossover && cluster) stop2("clusters are covered for a parallel trial only; use type: none")
  if (!is.null(interim) && (crossover || cluster || inferiority || k != 2 || type == "time_to_event")) {
    stop2("an interim analysis is covered for two arms in parallel groups, a test of superiority and a continuous ",
          "or binary endpoint; use type: none")
  }
  out$interim <- interim
  if (anyNA(unlist(a[needed]))) return(out)
  check_assumptions(a, type, inferiority, cluster)

  # Distance between the true value that is assumed and the value of the null hypothesis
  gap <- abs(switch(type,
    continuous = a$delta - if (inferiority) a$margin else 0,
    binary = a$p_test - a$p_control - if (inferiority) a$margin else 0,
    time_to_event = log(a$hazard_ratio) - if (inferiority) log(a$margin) else 0
  ))
  z <- stats::qnorm(1 - a$alpha / a$sides) + stats::qnorm(a$power)
  alternative <- if (a$sides == 2) "two.sided" else "one.sided"
  whole <- function(x) as.integer(ceiling(x - 1e-6))

  if (cluster) {
    m <- a$cluster_size * (1 - a$dropout)
    out$design_effect <- 1 + ((1 + a$cluster_cv^2) * m - 1) * a$icc
    spread <- if (type == "continuous") a$sd else sqrt(mean(c(a$p_test * (1 - a$p_test), a$p_control * (1 - a$p_control))))
    out$clusters <- whole(stats::power.t.test(delta = gap, sd = spread * sqrt(out$design_effect / m), sig.level = a$alpha,
                                              power = a$power, alternative = alternative)$n)
    out$per_arm <- as.integer(round(out$clusters * m))
    out$evaluable <- out$per_arm * k
    out$randomised <- as.integer(out$clusters * k * a$cluster_size)
    return(out)
  }
  if (type == "time_to_event") {
    out$events <- whole(4 * z^2 / gap^2)
    out$event_test <- 1 - (1 - a$event_control)^a$hazard_ratio
    n <- out$events / (a$event_control + out$event_test)
  } else if (type == "continuous") {
    n <- stats::power.t.test(delta = gap, sd = a$sd, sig.level = a$alpha, power = a$power,
                             type = if (crossover) "paired" else "two.sample", alternative = alternative)$n
  } else if (inferiority) {
    n <- z^2 * (a$p_test * (1 - a$p_test) + a$p_control * (1 - a$p_control)) / gap^2
  } else {
    n <- stats::power.prop.test(p1 = a$p_control, p2 = a$p_test, sig.level = a$alpha, power = a$power,
                                alternative = alternative)$n
  }
  if (!is.null(interim)) {
    out$fixed_per_arm <- whole(n)
    if (is.na(interim$inflation)) return(out)
    n <- n * interim$inflation
  }
  n <- whole(n)
  if (crossover) {
    # Whole blocks of sequences
    q <- max(2L, length(study$sequences))
    share <- comparison_share(study)
    out$evaluable <- as.integer(ceiling(n / share / q - 1e-9) * q)
    out$per_comparison <- as.integer(round(out$evaluable * share))
    out$randomised <- as.integer(ceiling(n / share / (1 - a$dropout) / q - 1e-9) * q)
  } else {
    out$per_arm <- n
    out$evaluable <- n * k
    out$randomised <- as.integer(ceiling(n / (1 - a$dropout) - 1e-9) * k)
  }
  if (!is.null(interim)) {
    out$looks_per_arm <- whole(interim$t * n)
    out$expected_per_arm <- c(h0 = interim$h0$expected, h1 = interim$h1$expected) * n
    if (interim$type == "adaptive") {
      first <- out$looks_per_arm[1]
      out$largest_per_arm <- first + whole(interim$max_increase * (n - first))
      out$largest_randomised <- as.integer(ceiling(out$largest_per_arm / (1 - a$dropout) - 1e-9) * k)
    }
  }
  if (is_withdrawal(study)) out <- run_in_size(out)
  out
}

# What the study file says about the comparison. Files from before version 0.2 have no
# such entries and are superiority trials that randomise participants.
is_noninferiority <- function(study) identical(tolower(study$comparison %||% ""), "noninferiority")

# Is a high value good? The sign of the margin says so. An open margin is taken as one
# below zero, or above 1 for a hazard ratio.
high_is_good <- function(study) {
  ratio <- primary_type(study) == "time_to_event"
  v <- study$sample_size$margin
  x <- if (is_blank(v) || is_placeholder(v)) NA else suppressWarnings(as.numeric(sub("%$", "", as.character(v))))
  if (is.na(x)) !ratio else x < if (ratio) 1 else 0
}
is_cluster <- function(study) !is_blank(study$cluster)

check_assumptions <- function(a, type, inferiority, cluster) {
  between <- function(f) if (any(a[[f]] <= 0 | a[[f]] >= 1)) stop2(f, " is a proportion between 0 and 1")
  if (!a$sides %in% 1:2) stop2("sides is 1 or 2")
  if (a$dropout < 0 || a$dropout >= 1) stop2("dropout is a proportion below 1")
  between("power")
  between("alpha")
  if (type == "binary") for (f in c("p_control", "p_test")) between(f)
  if (type == "time_to_event") {
    between("event_control")
    if (a$hazard_ratio <= 0) stop2("hazard_ratio is above 0")
    if (!inferiority && a$hazard_ratio == 1) stop2("hazard_ratio is 1, which leaves nothing to detect")
  }
  if (type == "continuous" && a$sd <= 0) stop2("sd is above 0")
  if (cluster) {
    if (a$cluster_size * (1 - a$dropout) < 1) stop2("cluster_size is the number of participants per cluster")
    if (a$icc < 0 || a$icc >= 1) stop2("icc is a proportion below 1")
    if (a$cluster_cv < 0) stop2("cluster_cv is not below 0")
  }
  if (!inferiority) return(invisible())
  if (a$sides != 1) stop2("a non-inferiority test has one side: use sides: 1 with alpha: 0.025")
  ratio <- type == "time_to_event"
  none <- if (ratio) 1 else 0
  if (ratio && a$margin <= 0) stop2("the margin of a time to event is a hazard ratio, above 1 if the event is bad")
  if (a$margin == none) stop2("the margin is ", none, ", which is no difference; that is a test of superiority")
  assumed <- switch(type, continuous = a$delta, binary = a$p_test - a$p_control, time_to_event = a$hazard_ratio)
  if ((a$margin < none && assumed <= a$margin) || (a$margin > none && assumed >= a$margin)) {
    stop2("the assumed ", if (ratio) "hazard ratio" else "difference", " of ", format(assumed),
          " is not better than the margin of ", format(a$margin))
  }
}

# The two-stage design of each cohort of a single-arm trial
two_stage_size <- function(s, num, empty) {
  a <- list(alpha = num("alpha", 0.05), power = num("power"), p0 = num("p0"), p1 = num("p1"),
            criterion = tolower(s$criterion %||% "optimal"))
  out <- c(empty, a, list(stages = NULL))
  if (is_placeholder(a$criterion) || anyNA(unlist(a[1:4]))) return(out)
  if (!a$criterion %in% c("optimal", "minimax")) stop2("criterion is optimal or minimax")
  v <- list()
  if (!is_blank(s$stages)) {
    if (is_placeholder(s$stages)) return(out)
    v <- as.numeric(regmatches(s$stages, gregexpr("[0-9]+", s$stages))[[1]])
    if (length(v) != 4) stop2("stages is written as r1/n1 r/n, for example \"2/18 6/29\"")
    v <- list(r1 = v[1], n1 = v[2], r = v[3], n = v[4])
  }
  d <- do.call(two_stage, c(list(p0 = a$p0, p1 = a$p1, alpha = a$alpha, power = a$power, criterion = a$criterion), v))
  out$stages <- d
  out$per_arm <- d$n
  out$evaluable <- out$randomised <- as.integer(d$n * out$arms)
  out
}

# One arm in one stage against a fixed rate: the smallest number of participants for
# which an exact binomial test has the power
goal_size <- function(num, empty) {
  a <- list(alpha = num("alpha", 0.025), power = num("power"), p0 = num("p0"), p1 = num("p1"), dropout = num("dropout", 0))
  out <- c(empty, a)
  if (anyNA(unlist(a))) return(out)
  for (f in c("alpha", "power", "p0", "p1")) if (a[[f]] <= 0 || a[[f]] >= 1) stop2(f, " is a proportion between 0 and 1")
  if (a$dropout < 0 || a$dropout >= 1) stop2("dropout is a proportion below 1")
  if (a$p1 <= a$p0) stop2("p1, the rate that is assumed, has to be above the goal p0")
  n <- seq_len(5000)
  r <- successes_needed(n, a$p0, a$alpha)
  enough <- which(stats::pbinom(r - 1, n, a$p1, lower.tail = FALSE) >= a$power)
  if (!length(enough)) stop2("p0 and p1 are too close: more than 5000 participants would be needed")
  out$per_arm <- n[enough[1]]
  out$successes <- as.integer(r[enough[1]])
  out$type1 <- stats::pbinom(out$successes - 1, out$per_arm, a$p0, lower.tail = FALSE)
  out$reached <- stats::pbinom(out$successes - 1, out$per_arm, a$p1, lower.tail = FALSE)
  out$evaluable <- as.integer(out$per_arm * out$arms)
  out$randomised <- as.integer(ceiling(out$per_arm / (1 - a$dropout) - 1e-9) * out$arms)
  out
}

# Diagnostic accuracy: the participants with and without the target condition for which
# the interval of the sensitivity and of the specificity has the stated full width (normal
# approximation), and the evaluable participants that hold both at the expected prevalence
accuracy_size <- function(num, empty) {
  a <- list(alpha = num("alpha", 0.05), sensitivity = num("sensitivity"), specificity = num("specificity"),
            prevalence = num("prevalence"), width = num("width"), dropout = num("dropout", 0))
  a$width_specificity <- num("width_specificity", a$width)
  out <- c(empty, a)
  out$arms <- 1L
  if (anyNA(unlist(a))) return(out)
  for (f in c("alpha", "sensitivity", "specificity", "prevalence")) if (a[[f]] <= 0 || a[[f]] >= 1) stop2(f, " is a proportion between 0 and 1")
  for (f in c("width", "width_specificity")) {
    if (a[[f]] <= 0 || a[[f]] >= 1) stop2(f, " is the full width of the confidence interval, a proportion between 0 and 1")
  }
  if (a$dropout < 0 || a$dropout >= 1) stop2("dropout is a proportion below 1")
  z <- stats::qnorm(1 - a$alpha / 2)
  needed <- function(p, w) as.integer(ceiling(z^2 * p * (1 - p) / (w / 2)^2 - 1e-9))
  out$with_condition <- needed(a$sensitivity, a$width)
  out$without_condition <- needed(a$specificity, a$width_specificity)
  out$per_arm <- as.integer(max(ceiling(out$with_condition / a$prevalence - 1e-9),
                                ceiling(out$without_condition / (1 - a$prevalence) - 1e-9)))
  out$evaluable <- out$per_arm
  out$randomised <- as.integer(ceiling(out$per_arm / (1 - a$dropout) - 1e-9))
  out
}

# Fewest successes with a one-sided p-value of at most alpha
successes_needed <- function(n, p0, alpha) stats::qbinom(alpha, n, p0, lower.tail = FALSE) + 1

# Share of the sequences that hold both an arm and the control; the smallest one
# over the arms. It is 1 if every participant receives every treatment.
comparison_share <- function(study) {
  labels <- arm_labels(study)
  control <- control_arm(study)
  steps <- lapply(strsplit(sequence_labels(study), "\\s+then\\s+"), function(s) {
    s <- trimws(s)
    ifelse(s %in% arm_ids(study), labels[match(s, arm_ids(study))], s)
  })
  # Sequences that are still placeholders say nothing about the design
  if (!length(steps) || !all(unlist(steps) %in% labels)) return(1)
  both <- vapply(setdiff(labels, control), function(a) {
    mean(vapply(steps, function(s) all(c(a, control) %in% s), NA))
  }, 0)
  if (!length(both) || any(both == 0)) 1 else min(both)
}

#' @rdname sample_size
#' @param document `"protocol"`, `"sap"` or `"report"`; the default is the document that is
#'   being rendered. A report says "were to be randomised".
#' @export
sample_size_text <- function(study = current_study(), document = NULL) {
  s <- study$sample_size %||% list()
  n <- sample_size(study)
  raw <- function(f, label) if (is_blank(s[[f]])) paste0("[", label, "]") else as.character(s[[f]])
  # A value that is still open keeps one pair of brackets
  show <- function(f, label) {
    v <- n[[f]]
    if (is.null(v) || is.na(v)) paste0("[", gsub("^\\[|\\]$", "", raw(f, label)), "]") else short_pct(v)
  }
  # A report looks back
  past <- identical(document %||% the$document, "report")
  plan <- paste("The trial", if (past) "was" else "is", "planned with", if (is.na(n$planned)) "[number]" else n$planned, "participants.")
  rationale <- if (is_blank(s$rationale)) NULL else as.character(s$rationale)
  if (n$type == "none") {
    return(paste(c(plan, rationale %||% "[Reason for this number]"), collapse = " "))
  }
  if (n$type == "two_stage") return(paste(c(two_stage_text(n, show, past), rationale), collapse = " "))
  if (identical(n$interim$type, "dose_selection")) {
    more <- !is.na(n$planned) && !is.na(n$randomised) && n$planned > n$randomised
    return(paste(c(selection_text(study, n, show, past), if (more) plan, rationale), collapse = " "))
  }
  if (isTRUE(n$bioequivalence)) {
    more <- !is.na(n$planned) && !is.na(n$randomised) && n$planned > n$randomised
    return(paste(c(be_text(study, n, show, past), if (more) plan, rationale), collapse = " "))
  }
  if (n$type == "accuracy") {
    more <- !is.na(n$planned) && !is.na(n$randomised) && n$planned > n$randomised
    return(paste(c(accuracy_text(study, n, show, past), if (more) plan, rationale), collapse = " "))
  }
  if (isTRUE(n$external)) return(paste(c(external_sample_size_text(study, n, show, past), if (!is.na(n$planned) && n$planned > n$randomised) plan, rationale), collapse = " "))
  if (isTRUE(n$factorial)) {
    more <- !is.na(n$planned) && !is.na(n$randomised) && n$planned > n$randomised
    return(paste(c(factorial_text(study, n, show, past), if (more) plan, rationale), collapse = " "))
  }

  known <- !is.na(n$evaluable)
  count <- function(x) if (known) x else "[number]"
  cluster <- is_cluster(study)
  text <- if (n$type == "performance_goal") goal_text(n, show, count) else
    comparison_text(study, n, raw, show, count, cluster)
  dropout <- n$dropout
  if (!cluster && (is.na(dropout) || dropout > 0)) {
    total <- if (n$crossover || (n$type == "performance_goal" && n$arms == 1)) paste(count(n$randomised), "participants") else
      paste0(count(n$randomised / n$arms), " per ", if (n$type == "performance_goal") "cohort" else "arm",
             " (", count(n$randomised), " in total)")
    who <- if (n$type == "time_to_event") " of participants who leave the trial early without an event, " else
      " of participants without a value for the primary endpoint, "
    text <- paste0(text, " To allow for ", show("dropout", "10%"), who, total, if (past) " were" else " are", " to be ", entry(study)$text, ".")
  }
  if (identical(n$interim$type, "adaptive")) {
    text <- paste0(text, " If the second stage is enlarged as far as allowed, ", count(n$largest_randomised / n$arms), " per arm (",
                   count(n$largest_randomised), " in total) ", if (past) "were" else "are", " to be ", entry(study)$text, ".")
  }
  if (is_withdrawal(study)) text <- paste0(text, run_in_text(n, show, past))
  if (!is.na(n$planned) && known && n$planned > n$randomised) text <- paste(text, plan)
  paste(c(text, rationale), collapse = " ")
}

# Test, effect and numbers of a comparison of two arms
comparison_text <- function(study, n, raw, show, count, cluster) {
  s <- study$sample_size
  unit <- if (is_blank(s$unit)) "" else paste0(" ", s$unit)
  sides <- if (isTRUE(n$sides == 1)) "one-sided" else "two-sided"
  known <- !is.na(n$evaluable)
  test <- switch(n$type, continuous = if (n$crossover) "paired t-test" else "two-sample t-test",
                 binary = "comparison of two proportions", time_to_event = "log-rank test")
  if (cluster) test <- paste("t-test of the cluster", if (n$type == "binary") "proportions" else "means")
  proportions <- paste0(show("p_test", "proportion"), " under the test product and ", show("p_control", "proportion"), " under the control")
  effect <- if (n$inferiority) {
    # No difference is assumed unless the study file says otherwise
    usual <- function(f, value) if (is_blank(s[[f]])) value else raw(f, value)
    assumed <- switch(n$type,
      continuous = paste0("the true difference is ", minus(usual("delta", "0")), unit),
      binary = paste0("the true proportions are ", proportions),
      time_to_event = paste0("the true hazard ratio is ", usual("hazard_ratio", "1")))
    paste0("show that the test product is not inferior to the control with a margin of ", margin_label(study),
           if (n$type == "time_to_event") " for the hazard ratio", " if ", assumed)
  } else {
    paste0("detect ", switch(n$type,
      continuous = paste0("a mean difference of ", raw("delta", "difference"), unit),
      binary = paste0("a difference between ", show("p_test", "proportion"), " and ", show("p_control", "proportion")),
      time_to_event = paste0("a hazard ratio of ", raw("hazard_ratio", "hazard ratio"))))
  }
  spread <- if (n$type == "continuous" && !is.null(n$sd_site)) paste0(
    if (n$inferiority) " and " else " if ", "the standard deviation at one site is ", raw("sd", "SD"), unit,
    " and the correlation between the two sites of a participant ", raw("correlation", "correlation"),
    ", so that the standard deviation of the within-participant differences is ",
    if (is.na(n$sd)) "[SD]" else format(signif(n$sd, 3)), unit) else if (n$type == "continuous") paste0(
    if (n$inferiority) " and " else " if ", "the standard deviation ",
    if (n$crossover) "of the within-participant differences ", "is ", raw("sd", "SD"), unit)
  who <- if (cluster) {
    paste0(count(n$clusters), " clusters per arm with ", raw("cluster_size", "number"), " participants each")
  } else if (n$type == "time_to_event") {
    paste0(count(n$events), " events", if (n$arms > 2) " in the two arms of a comparison")
  } else if (n$crossover && known && n$per_comparison < n$evaluable) {
    paste0(n$per_comparison, " evaluable participants for each comparison with ", in_text(control_arm(study)), " (", n$evaluable, " in total)")
  } else if (n$crossover) {
    paste(count(n$evaluable), "evaluable participants")
  } else {
    paste(count(n$per_arm), "evaluable participants per arm")
  }
  if (isTRUE(n$equivalence)) return(equivalence_size_text(study, n, raw, show, who))
  if (!is.null(n$interim)) {
    fixed <- if (is.null(n$fixed_per_arm) || is.na(n$fixed_per_arm)) "[number]" else n$fixed_per_arm
    text <- paste0("Analysed once, a ", sides, " ", test, " at the ", show("alpha", "5%"), " level would need ", fixed,
                   " evaluable participants per arm for ", show("power", "power"), " power to ", effect, spread, ".")
    return(paste(text, interim_text(n, count)))
  }
  text <- paste0("With ", who, ", a ", sides, " ", test, " at the ", show("alpha", if (n$inferiority) "2.5%" else "5%"),
                 " level has ", show("power", "power"), " power to ", effect, spread, ".")
  if (n$type == "time_to_event") {
    alike <- n$inferiority && isTRUE(n$hazard_ratio == 1)
    text <- paste0(text, " If ", show("event_control", "percentage"), " of the control group ",
                   if (alike) "and of the other arm have an event during follow-up, " else paste0(
                     "have an event during follow-up and the hazards are proportional, ",
                     if (known) short_pct(n$event_test) else "[percentage]", " have one under the test product, and "),
                   count(n$per_arm), " participants per arm are needed.")
  }
  if (cluster) {
    text <- paste0(text, " The intracluster correlation is taken as ", raw("icc", "ICC"),
                   if (isTRUE(n$cluster_cv > 0)) paste0(" and the coefficient of variation of the cluster size as ", raw("cluster_cv", "CV")),
                   if (is.na(n$dropout) || n$dropout > 0) paste0(", and ", show("dropout", "10%"), " of the participants of a cluster have no value for the primary endpoint"),
                   ", which gives a design effect of ", if (known) fmt_num(n$design_effect, 2) else "[number]", ". The trial needs ",
                   count(n$clusters * n$arms), " clusters with ", count(n$randomised), " participants.")
  }
  text
}

# Numbers of a diagnostic accuracy study
accuracy_text <- function(study, n, show, past) {
  known <- !is.na(n$evaluable)
  count <- function(x) if (known) x else "[number]"
  level <- if (is.na(n$alpha)) "[95%]" else short_pct(1 - n$alpha)
  half <- function(w) {
    if (is.na(w)) return("[half the width]")
    paste(format(round(100 * w / 2, 1), drop0trailing = TRUE, trim = TRUE), "percentage points")
  }
  with <- if (known) round(n$evaluable * n$prevalence) else NA
  text <- paste0("With ", count(n$evaluable), " evaluable participants and a prevalence of the target condition of ",
                 show("prevalence", "prevalence"), ", about ", count(with), " participants with the condition and ",
                 count(n$evaluable - with), " without it are expected. ", count(n$with_condition),
                 " participants with the condition give a two-sided ", level, " confidence interval that reaches about ",
                 half(n$width), " on either side of an expected sensitivity of ", show("sensitivity", "sensitivity"), ", and ",
                 count(n$without_condition), " participants without it an interval of about ", half(n$width_specificity),
                 " on either side of an expected specificity of ", show("specificity", "specificity"), " (normal approximation).")
  if (is.na(n$dropout) || n$dropout > 0) {
    text <- paste0(text, " To allow for ", show("dropout", "10%"), " of participants without a result of the index test ",
                   "or the reference standard, ", count(n$randomised), " participants ", if (past) "were" else "are",
                   " to be ", entry(study)$text, ".")
  }
  text
}

goal_text <- function(n, show, count) {
  who <- if (n$arms > 1) "evaluable participants per cohort" else "evaluable participants"
  paste0("With ", count(n$per_arm), " ", who, ", an exact one-sided binomial test at the ", show("alpha", "2.5%"),
         " level has ", if (is.na(n$evaluable)) show("power", "power") else short_pct(n$reached),
         " power to show that the success rate is above the performance goal of ", show("p0", "performance goal"),
         " if the true rate is ", show("p1", "rate"), ". The goal is met if ", count(n$successes), " or more of ",
         count(n$per_arm), " participants have a success.")
}

# The margin with its unit: "-2 points", "-10 percentage points", "1.3"
margin_label <- function(study) {
  s <- study$sample_size
  v <- s$margin
  if (is_blank(v)) return("[margin]")
  v <- as.character(v)
  if (is_placeholder(v)) return(v)
  type <- tolower(s$type %||% primary_type(study))
  if (type == "binary") {
    x <- as.numeric(sub("%$", "", v)) * if (grepl("%$", v)) 1 else 100
    return(paste(minus(format(x, drop0trailing = TRUE, trim = TRUE)), "percentage points"))
  }
  if (type == "continuous" && !is_blank(s$unit)) paste(minus(v), s$unit) else minus(v)
}

#' Hypotheses and decision rule of a non-inferiority trial
#'
#' Two sentences for the protocol and the analysis plan, from `margin` under
#' `sample_size:` in `study.yml`. The sign of the margin says which limit of the
#' confidence interval decides: a margin below zero is compared with the lower limit
#' (a high value is good), a margin above zero with the upper one. For a time to event the
#' margin is a hazard ratio: above 1 it is compared with the upper limit.
#'
#' @inheritParams cover_page
#' @return A character string.
#' @seealso [sample_size()]
#' @export
#' @examples
#' study <- read_study(example_study())
#' study$comparison <- "noninferiority"
#' study$sample_size$margin <- 2
#' noninferiority_text(study)
noninferiority_text <- function(study = current_study()) {
  type <- primary_type(study)
  ratio <- type == "time_to_event"
  low <- high_is_good(study)
  effect <- switch(type, continuous = "\\mu_T - \\mu_C", binary = "\\pi_T - \\pi_C", time_to_event = "\\mathrm{HR}")
  sides <- if (low) c("\\leq", ">") else c("\\geq", "<")
  level <- suppressWarnings(100 * (1 - 2 * as.numeric(study$sample_size$alpha %||% 0.025)))
  if (is.na(level)) level <- 95
  paste0(
    "The null hypothesis $H_0: ", effect, " ", sides[1], " \\Delta$ is tested against the alternative $H_1: ", effect, " ", sides[2],
    " \\Delta$, where $\\Delta$ is the margin of ", margin_label(study), ". The test product is not inferior to the control if the ",
    if (low) "lower" else "upper", " limit of the two-sided ", format(level), "% confidence interval of the ",
    if (ratio) "hazard ratio" else "difference (test product minus control)", " is ", if (low) "above" else "below", " the margin."
  )
}

two_stage_text <- function(n, show, past = FALSE) {
  d <- n$stages
  known <- !is.null(d)
  num <- function(x) if (known) as.character(x) else "[number]"
  pct <- function(x) if (known) paste0(fmt_num(100 * x, 1), "%") else "[percentage]"
  who <- if (n$arms > 1) "Each cohort" else "The trial"
  it <- if (n$arms > 1) "the cohort" else "the trial"
  # "2 or fewer", but "none" and not "0 or fewer"
  few <- if (known && d$r1 == 0) "none of them responds" else paste(num(d$r1), "or fewer of them respond")
  text <- paste0(
    who, " has two stages (", if (n$criterion %in% c("optimal", "minimax")) n$criterion else "[optimal or minimax]",
    " design of Simon). In the first stage ", num(d$n1), " participants are treated. If ", few, ", ", it,
    " ends. Otherwise ", num(d$n - d$n1), " more are treated, and the criterion is met if ", num(d$r + 1),
    " or more of the ", num(d$n), " participants respond. If the true response rate is ", show("p0", "rate of no interest"),
    ", the criterion is met with a probability of ", pct(d$type1), " (type I error, one-sided, at most ",
    show("alpha", "2.5%"), "), and ", it, " ends after the first stage with a probability of ", pct(d$stop_early),
    ". If the true rate is ", show("p1", "rate of interest"), ", the criterion is met with a probability of ",
    pct(d$power), " (power)."
  )
  if (n$arms > 1) {
    text <- paste0(text, " The ", n$arms, " cohorts need between ", num(d$n1 * n$arms), " and ", num(d$n * n$arms), " participants.")
  }
  if (known && !is.na(n$planned) && n$planned > n$randomised) {
    text <- paste(text, "The trial", if (past) "was" else "is", "planned with", n$planned, "participants.")
  }
  text
}
