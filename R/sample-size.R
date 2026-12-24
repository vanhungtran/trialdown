#' Sample size from the assumptions in the study file
#'
#' The assumptions are stated once, under `sample_size:` in `study.yml`. The
#' protocol, the synopsis and the analysis plan then print the same numbers, and
#' [check_study()] reports a planned number that is too small for them.
#'
#' Two kinds of endpoint are covered. `type: continuous` compares means with a
#' t-test ([stats::power.t.test()]): two-sample for a parallel design, paired for
#' a cross-over design, where `sd` is the standard deviation of the
#' within-participant differences. `type: binary` compares two proportions
#' ([stats::power.prop.test()]). With `type: none` the text states the planned
#' number and the reason given under `rationale`. For anything else (unequal
#' allocation, non-inferiority, events, clusters) use a dedicated program, set
#' `type: none`, and describe the calculation under `rationale`.
#'
#' `type: two_stage` is for a single-arm trial (`design: single_arm`) whose
#' endpoint is a response rate. Each cohort gets the design that [two_stage()]
#' finds for the rates `p0` and `p1`, the one-sided `alpha`, `power` and the
#' `criterion` (`optimal` or `minimax`). A design that is already chosen is typed
#' as `stages: "2/18 6/29"`: the numbers of responses with which the first stage
#' and the whole trial miss the criterion, each with the number of participants.
#'
#' With more than two arms the number per arm is that for one comparison with
#' the control, at the `alpha` stated.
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
#'   `evaluable`, `randomised` (in a single-arm trial: enrolled) and `planned`, and
#'   with `stages`, the two-stage design; the numbers are `NA` if an assumption is
#'   still a placeholder.
#'   `sample_size_text()` returns a character string.
#' @export
#' @examples
#' study <- read_study(example_study())
#' str(sample_size())
#' writeLines(strwrap(sample_size_text()))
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
  k <- max(if (single) 1L else 2L, length(study$arms))
  crossover <- identical(study$design, "crossover")
  empty <- list(type = type, per_arm = NA_integer_, per_comparison = NA_integer_, evaluable = NA_integer_,
                randomised = NA_integer_, planned = planned, crossover = crossover, arms = k)
  if (type == "none") return(empty)
  if (!type %in% c("continuous", "binary", "two_stage")) {
    stop2("type is '", type, "'; use continuous, binary, two_stage or none")
  }
  if (single != (type == "two_stage")) {
    stop2("type two_stage belongs to design: single_arm, which otherwise has type none")
  }
  if (single) return(two_stage_size(s, num, empty))

  a <- list(alpha = num("alpha", 0.05), power = num("power"), sides = num("sides", 2),
            dropout = num("dropout", 0), delta = num("delta"), sd = num("sd"),
            p_control = num("p_control"), p_test = num("p_test"))
  needed <- c("alpha", "power", "sides", "dropout",
              if (type == "continuous") c("delta", "sd") else c("p_control", "p_test"))
  out <- c(empty, a)
  if (anyNA(unlist(a[needed]))) return(out)
  if (!a$sides %in% 1:2) stop2("sides is 1 or 2")
  if (a$dropout < 0 || a$dropout >= 1) stop2("dropout is a proportion below 1")
  if (a$power <= 0 || a$power >= 1) stop2("power is a proportion between 0 and 1")
  alternative <- if (a$sides == 2) "two.sided" else "one.sided"

  if (type == "continuous") {
    n <- stats::power.t.test(
      delta = abs(a$delta), sd = a$sd, sig.level = a$alpha, power = a$power,
      type = if (crossover) "paired" else "two.sample", alternative = alternative
    )$n
  } else {
    if (crossover) stop2("a binary endpoint in a cross-over design is not covered; use type: none")
    n <- stats::power.prop.test(
      p1 = a$p_control, p2 = a$p_test, sig.level = a$alpha, power = a$power,
      alternative = alternative
    )$n
  }
  n <- ceiling(n - 1e-6)
  if (crossover) {
    # Whole blocks of sequences
    q <- max(2L, length(study$sequences))
    share <- comparison_share(study)
    out$evaluable <- as.integer(ceiling(n / share / q - 1e-9) * q)
    out$per_comparison <- as.integer(round(out$evaluable * share))
    out$randomised <- as.integer(ceiling(n / share / (1 - a$dropout) / q - 1e-9) * q)
  } else {
    out$per_arm <- as.integer(n)
    out$evaluable <- as.integer(n * k)
    out$randomised <- as.integer(ceiling(n / (1 - a$dropout) - 1e-9) * k)
  }
  out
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
#' @export
sample_size_text <- function(study = current_study()) {
  s <- study$sample_size %||% list()
  n <- sample_size(study)
  raw <- function(f, label) if (is_blank(s[[f]])) paste0("[", label, "]") else as.character(s[[f]])
  # A value that is still open keeps one pair of brackets
  show <- function(f, label) {
    v <- n[[f]]
    if (is.null(v) || is.na(v)) paste0("[", gsub("^\\[|\\]$", "", raw(f, label)), "]") else short_pct(v)
  }
  plan <- paste("The trial is planned with", if (is.na(n$planned)) "[number]" else n$planned, "participants.")
  rationale <- if (is_blank(s$rationale)) NULL else as.character(s$rationale)
  if (n$type == "none") {
    return(paste(c(plan, rationale %||% "[Reason for this number]"), collapse = " "))
  }
  if (n$type == "two_stage") return(paste(c(two_stage_text(n, show), rationale), collapse = " "))

  unit <- if (is_blank(s$unit)) "" else paste0(" ", s$unit)
  sides <- if (isTRUE(n$sides == 1)) "one-sided" else "two-sided"
  if (n$type == "continuous") {
    test <- if (n$crossover) "paired t-test" else "two-sample t-test"
    effect <- paste0("a mean difference of ", raw("delta", "difference"), unit)
    spread <- paste0("the standard deviation is ", raw("sd", "SD"), unit)
    if (n$crossover) {
      spread <- paste0("the standard deviation of the within-participant differences is ", raw("sd", "SD"), unit)
    }
  } else {
    test <- "comparison of two proportions"
    effect <- paste0("a difference between ", show("p_test", "proportion"), " and ",
                     show("p_control", "proportion"))
    spread <- NULL
  }
  known <- !is.na(n$evaluable)
  count <- function(x) if (known) x else "[number]"
  who <- if (n$crossover && known && n$per_comparison < n$evaluable) {
    paste0(n$per_comparison, " evaluable participants for each comparison with ",
           in_text(control_arm(study)), " (", n$evaluable, " in total)")
  } else if (n$crossover) {
    paste(count(n$evaluable), "evaluable participants")
  } else {
    paste(count(n$per_arm), "evaluable participants per arm")
  }
  text <- paste0(
    "With ", who, ", a ", sides, " ", test, " at the ", show("alpha", "5%"),
    " level has ", show("power", "power"), " power to detect ", effect,
    if (!is.null(spread)) paste0(" if ", spread), "."
  )
  dropout <- n$dropout
  if (is.na(dropout) || dropout > 0) {
    total <- if (n$crossover) paste(count(n$randomised), "participants") else
      paste0(count(n$randomised / n$arms), " per arm (", count(n$randomised), " in total)")
    text <- paste0(text, " To allow for ", show("dropout", "10%"),
                   " of participants without a value for the primary endpoint, ", total,
                   " are to be randomised.")
  }
  if (!is.na(n$planned) && known && n$planned > n$randomised) text <- paste(text, plan)
  paste(c(text, rationale), collapse = " ")
}

two_stage_text <- function(n, show) {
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
    text <- paste(text, "The trial is planned with", n$planned, "participants.")
  }
  text
}
