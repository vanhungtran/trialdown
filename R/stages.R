# The two stages of a single-arm trial in the documents: numbers for the text and
# tables of the analysis plan. As long as an assumption is open they hold
# [placeholders].

#' Two stages of a cohort in the text and in tables
#'
#' The documents of a single-arm trial repeat the numbers of its two-stage design
#' in many places. `stage_numbers()` gives them as text for the sentences, and
#' `stages_table()` makes the tables. Both read `sample_size:` in `study.yml`, so a
#' new assumption changes all places at once. As long as an assumption is open,
#' they print `[placeholders]`.
#'
#' @param what Which table: the `"decisions"` after each stage, the `"properties"`
#'   of the design for several true response rates, or the `"results"` for several
#'   numbers of responses after both stages.
#' @param level Confidence level of the results. The interval of 95% fits a
#'   one-sided test at the level of 2.5%, that of 90% a test at 5%.
#' @param rates True response rates for the properties. By default `p0` and `p1`
#'   with one rate below, one between and one above them.
#' @param responses Numbers of responses for the results. By default those around
#'   the criterion.
#' @inheritParams cover_page
#' @return `stages_table()` returns a flextable, `stage_numbers()` a list of
#'   strings:
#'   * `n1`, `more` and `n`: participants of the first stage, those added in the
#'     second, and both together;
#'   * `r1` and `few`: most responses with which the cohort ends after the first
#'     stage, as a number and as words ("2 or fewer", or "none");
#'   * `go`: responses needed for the second stage;
#'   * `r` and `met`: most responses with which the criterion is not met, and
#'     responses needed to meet it;
#'   * `p0`, `p1` and `alpha`: the assumptions in percent;
#'   * `cohorts` and `any`: number of cohorts, and the probability that at least
#'     one of them meets the criterion if the true rate is `p0` in all;
#'   * `bias`: by how many percentage points the observed percentage is too low on
#'     average, at most;
#'   * `other`: responses needed if the second stage has another number of
#'     participants, with the p-value of [two_stage_rate()] at most `alpha`.
#' @seealso [two_stage()] for the design, [tlf_response()] for the result.
#' @export
#' @examples
#' study <- read_study(example_study("single_arm"))
#' stage <- stage_numbers()
#' stage$met
#' stage$other
#' stages_table()
#' stages_table("results", responses = 6:8)
stage_numbers <- function(study = current_study()) {
  n <- sample_size(study)
  if (n$type != "two_stage") {
    stop2("There are no numbers of two stages without type: two_stage under sample_size in study.yml. ",
          "For another design delete the parts about the two stages.")
  }
  d <- n$stages
  # An open field prints the text that it holds
  given <- function(f, label) {
    if (!is.na(n[[f]])) return(short_pct(n[[f]]))
    v <- study$sample_size[[f]]
    if (is_blank(v)) paste0("[", label, "]") else as.character(v)
  }
  out <- list(p0 = given("p0", "rate of no interest"), p1 = given("p1", "rate of interest"),
              alpha = given("alpha", "one-sided level"), cohorts = as.character(length(study$arms)))
  if (is.null(d)) {
    open <- c("n1", "more", "n", "r1", "go", "r", "met")
    return(c(out, setNames(rep(list("[number]"), length(open)), open),
             list(few = "[number] or fewer", any = "[percentage]", bias = "[number]", other = "[numbers of responses]")))
  }
  c(out, lapply(list(n1 = d$n1, more = d$n - d$n1, n = d$n, r1 = d$r1, go = d$r1 + 1L, r = d$r, met = d$r + 1L), as.character),
    list(few = if (d$r1 == 0) "none" else paste(d$r1, "or fewer"),
         any = paste0(fmt_num(100 * (1 - (1 - d$type1)^length(study$arms)), 1), "%"),
         bias = fmt_num(100 * stage_bias(d), 1), other = other_sizes(d, n$alpha)))
}

# 10% and 2.5%, not 10.0%
short_pct <- function(x) paste0(format(round(100 * x, 1), drop0trailing = TRUE, trim = TRUE), "%")

# Largest difference between the true rate and the mean of the observed one
stage_bias <- function(d) {
  x <- 0:d$n1
  below <- function(p) {
    seen <- ifelse(x <= d$r1, x / d$n1, (x + (d$n - d$n1) * p) / d$n)
    p - sum(stats::dbinom(x, d$n1, p) * seen)
  }
  max(vapply(seq(0.001, 0.999, 0.001), below, 0))
}

# Fewest responses in n participants whose p-value is at most alpha
responses_needed <- function(d, alpha, n) {
  s <- d$r1 + 1
  while (outcome_tail(s, d$p0, d$n1, d$r1, n - d$n1) > alpha) s <- s + 1
  s
}

# "6 or more responses with 19 to 23 participants, 7 or more with 24 to 30 and ..."
other_sizes <- function(d, alpha) {
  size <- seq(d$n1 + 1, d$n + 4)
  need <- vapply(size, function(n) responses_needed(d, alpha, n), 0)
  need[size == d$n] <- d$r + 1
  run <- rle(need)
  to <- cumsum(run$lengths)
  from <- to - run$lengths + 1
  first <- seq_along(to) == 1
  part <- paste0(run$values, " or more ", ifelse(first, "responses ", ""), "with ", size[from],
                 ifelse(to > from, paste(" to", size[to]), ""), ifelse(first, " participants", ""))
  k <- length(part)
  if (k == 1) part else paste(paste(part[-k], collapse = ", "), "and", part[k])
}

#' @rdname stage_numbers
#' @export
stages_table <- function(what = c("decisions", "properties", "results"), rates = NULL, responses = NULL,
                         level = 0.95, study = current_study()) {
  what <- match.arg(what)
  s <- stage_numbers(study)
  d <- sample_size(study)$stages
  known <- !is.null(d)
  if (what == "decisions") {
    ends <- paste0("Recruitment ", if (length(study$arms) > 1) "into the cohort ", "ends, and the criterion is not met")
    x <- data.frame(
      Stage = c("1", "1", "2", "2"),
      Participants = c(rep(paste("The first", s$n1), 2), rep(paste(s$n, "in both stages"), 2)),
      Responses = c(if (s$r1 == "0") "0" else paste("0 to", s$r1), paste(s$go, "or more"),
                    if (s$go == s$r && known) s$r else paste(s$go, "to", s$r), paste(s$met, "or more")),
      Decision = c(ends, paste(s$more, "more participants are treated"), "The criterion is not met", "The criterion is met")
    )
    # In some designs every result of the second stage meets the criterion
    if (known && d$r == d$r1) x <- x[-3, ]
    return(trial_ft(x, "grid", widths = c(0.7, 1.5, 1.2, 3.1)))
  }

  # These numbers follow from the design, also in a report on simulated data
  simulated <- the$simulated
  the$simulated <- FALSE
  on.exit(the$simulated <- simulated)
  if (what == "properties") {
    x <- if (!known) data.frame("[rate]", "[percentage]", "[percentage]", "[number]") else {
      gap <- d$p1 - d$p0
      rates <- rates %||% c(d$p0 / 2, d$p0, d$p0 + gap / 2, d$p1, min(0.99, d$p1 + gap / 2))
      pct <- function(p) ifelse(p < 0.001, "<0.1%", ifelse(p > 0.999, ">99.9%", paste0(fmt_num(100 * p, 1), "%")))
      early <- stats::pbinom(d$r1, d$n1, rates)
      met <- vapply(rates, function(p) outcome_tail(d$r + 1, p, d$n1, d$r1, d$n - d$n1), 0)
      data.frame(vapply(rates, short_pct, ""), pct(early), pct(met), fmt_num(d$n1 + (1 - early) * (d$n - d$n1), 1))
    }
    names(x) <- c("True response rate", "Probability that the cohort ends after stage 1",
                  "Probability that the criterion is met", "Expected number of participants")
    if (length(study$arms) < 2) names(x)[2] <- "Probability that the trial ends after stage 1"
    return(tlf_table(x, widths = c(1.4, 1.9, 1.8, 1.5)))
  }
  x <- if (!known) data.frame("[number]", "[percentage]", "[percentage]", "[limits]", "[p-value]", "[Met or not met]") else {
    responses <- responses %||% seq(max(d$r1 + 1, d$r - 2), min(d$n, d$r + 4))
    r <- do.call(rbind, lapply(responses, two_stage_rate, n = d$n, design = d, level = level))
    data.frame(paste(r$responses, "of", r$n), fmt_num(100 * r$rate), fmt_num(100 * r$unbiased),
               limits_text(100 * r$lower, 100 * r$upper), fmt_p(r$p), ifelse(r$met, "Met", "Not met"))
  }
  names(x) <- c("Responses", "Observed percentage", "Unbiased estimate (%)", paste0(format(100 * level), "% confidence interval (%)"),
                "One-sided p-value", "Criterion")
  tlf_table(x, widths = c(0.9, 1, 1.05, 1.35, 1.35, 0.8))
}
