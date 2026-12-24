#' Two-stage design for a response rate
#'
#' For a trial without a control whose endpoint is a response or no response,
#' such as a tumour response. A first group of participants is treated. If too few
#' of them respond, the trial (or the cohort) ends; otherwise a second group
#' follows, and the treatment meets its criterion if enough of all participants
#' respond. `two_stage()` finds the design of Simon (1989) by an exact search, or
#' gives the properties of a design that is already chosen.
#'
#' `criterion = "optimal"` has the smallest expected number of participants if the
#' true rate is `p0`, `criterion = "minimax"` the smallest maximum number.
#'
#' @param p0,p1 Response rate that is of no interest, and response rate that the
#'   trial is to find.
#' @param alpha One-sided type I error: the highest probability of meeting the
#'   criterion if the true rate is `p0`.
#' @param power Lowest probability of meeting the criterion if the true rate is
#'   `p1`.
#' @param criterion `"optimal"` or `"minimax"`.
#' @param n1,r1,n,r A design that is already chosen: number of participants in the
#'   first stage, number of responses with which the trial still ends after it,
#'   number of participants in both stages, and number of responses with which the
#'   criterion is still not met. Give all four or none.
#' @param max_n Largest number of participants in the search.
#' @return A list of class `two_stage` with `n1`, `r1`, `n`, `r`, the two rates,
#'   the exact error rates `type1` and `power`, the probability `stop_early` of
#'   ending after the first stage and the `expected` number of participants, both
#'   for the rate `p0`.
#' @references
#' Simon R (1989). Optimal two-stage designs for phase II clinical trials.
#' *Controlled Clinical Trials* 10, 1-10. \doi{10.1016/0197-2456(89)90015-9}
#' @seealso [two_stage_rate()] for the analysis, [sample_size()] for the text.
#' @export
#' @examples
#' two_stage(p0 = 0.1, p1 = 0.3, alpha = 0.05, power = 0.8)
#' two_stage(p0 = 0.1, p1 = 0.3, n1 = 18, r1 = 2, n = 29, r = 6)
two_stage <- function(p0, p1, alpha = 0.05, power = 0.8, criterion = c("optimal", "minimax"),
                      n1 = NULL, r1 = NULL, n = NULL, r = NULL, max_n = 100) {
  criterion <- match.arg(criterion)
  if (!(p0 > 0 && p1 < 1 && p0 < p1)) stop2("p0 and p1 are proportions, and p0 is the smaller one")
  given <- !vapply(list(n1, r1, n, r), is.null, NA)
  if (any(given)) {
    if (!all(given)) stop2("Give n1, r1, n and r, or none of them.")
    v <- c(n1, r1, n, r)
    if (any(v != round(v)) || r1 < 0 || r1 >= n1 || n <= n1 || r < r1 || r >= n) {
      stop2("n1, r1, n and r do not make a two-stage design: ", paste(v, collapse = ", "))
    }
    return(two_stage_design(v, p0, p1))
  }
  if (!(alpha > 0 && alpha < 1 && power > 0 && power < 1)) stop2("alpha and power are proportions")
  key <- paste(p0, p1, alpha, power, criterion, max_n)
  if (is.null(the$two_stage[[key]])) {
    v <- two_stage_search(p0, p1, alpha, power, criterion, max_n)
    if (is.null(v)) stop2("No two-stage design with at most ", max_n, " participants has these error rates.")
    the$two_stage[[key]] <- two_stage_design(v, p0, p1)
  }
  the$two_stage[[key]]
}

two_stage_design <- function(v, p0, p1) {
  met <- function(p) outcome_tail(v[4] + 1, p, v[1], v[2], v[3] - v[1])
  early <- stats::pbinom(v[2], v[1], p0)
  structure(list(
    n1 = as.integer(v[1]), r1 = as.integer(v[2]), n = as.integer(v[3]), r = as.integer(v[4]),
    p0 = p0, p1 = p1, type1 = met(p0), power = met(p1), stop_early = early,
    expected = v[1] + (1 - early) * (v[3] - v[1])
  ), class = "two_stage")
}

# Probability of reaching the second stage and then having s or more responses in all
outcome_tail <- function(s, p, n1, r1, n2) {
  x <- seq(r1 + 1, n1)
  sum(stats::dbinom(x, n1, p) * stats::pbinom(s - x - 1, n2, p, lower.tail = FALSE))
}

two_stage_search <- function(p0, p1, alpha, power, criterion, max_n) {
  best <- NULL
  expected <- Inf
  # Sums over more than i - 1 responses in the first stage (row i), for each r
  met <- function(p, n1, n) {
    x <- 0:n1
    tail_p <- stats::pbinom(seq(-n1, n - 1), n - n1, p, lower.tail = FALSE)
    m <- stats::dbinom(x, n1, p) * matrix(tail_p[outer(-x, seq_len(n) + n1, "+")], n1 + 1)
    apply(m, 2, function(v) rev(cumsum(rev(v))))[-1, , drop = FALSE]
  }
  for (n in 2:max_n) {
    if (criterion == "minimax" && !is.null(best)) break
    n1 <- seq_len(n - 1)
    # Most responses with which the first stage may end without losing the power;
    # no design with this n1 has a smaller expected number than this one
    most <- stats::qbinom(1 - power, n1, p1)
    least <- n1 + (1 - stats::pbinom(most, n1, p0)) * (n - n1)
    for (k in n1[least < expected]) {
      a <- met(p0, k, n)
      row <- seq_len(k)
      first <- max.col(a <= alpha, ties.method = "first")
      r1 <- row - 1
      r <- first - 1
      b <- met(p1, k, n)[cbind(row, first)]
      size <- k + (1 - stats::pbinom(r1, k, p0)) * (n - k)
      ok <- which(a[cbind(row, first)] <= alpha & b >= power & r >= r1)
      if (!length(ok)) next
      i <- ok[which.min(size[ok])]
      if (size[i] < expected - 1e-9) {
        expected <- size[i]
        best <- c(k, r1[i], n, r[i])
      }
    }
  }
  best
}

#' @export
print.two_stage <- function(x, ...) {
  pct <- function(p) paste0(fmt_num(100 * p, 1), "%")
  cat("Two-stage design for a response rate, ", pct(x$p0), " against ", pct(x$p1), "\n", sep = "")
  cat("  stage 1: ", x$n1, " participants; ends with ", x$r1, " or fewer responses\n", sep = "")
  cat("  stage 2: ", x$n - x$n1, " more; criterion met with ", x$r + 1, " or more of ", x$n, "\n", sep = "")
  cat("  type I error ", pct(x$type1), ", power ", pct(x$power), "\n", sep = "")
  cat("  for a true rate of ", pct(x$p0), ": ends after stage 1 with a probability of ", pct(x$stop_early),
      ",\n    expected number of participants ", fmt_num(x$expected, 1), "\n", sep = "")
  invisible(x)
}

#' Response rate after a two-stage design
#'
#' The usual estimate and confidence interval of a proportion take the number of
#' participants as fixed. In a two-stage design it depends on the responses: a
#' treatment with few responses ends early. `two_stage_rate()` gives the observed
#' proportion together with the unbiased estimate of Jung and Kim (2004), the
#' one-sided p-value for the rate `p0` and an exact confidence interval, both
#' calculated with the two stages as in Koyama and Chen (2008).
#'
#' The outcomes are ordered from no response in the first stage up to a response
#' in every participant of both stages; an end after the first stage counts as
#' less than any result of the second. The p-value is the probability of the
#' observed outcome or a higher one. The confidence limits are the rates for which
#' this probability, or that of the observed outcome or a lower one, is
#' `(1 - level) / 2`. The lower limit is therefore above `p0` exactly if the
#' p-value is below `(1 - level) / 2`.
#'
#' If the number in the second stage differs from the plan, the limit `r` of the
#' design no longer applies, and `met` compares the p-value with `alpha`.
#'
#' @param responses Number of participants with a response, in both stages.
#' @param n Number of participants, in both stages.
#' @param design Design from [two_stage()].
#' @param stage Stage after which the trial or the cohort ended: 1 or 2.
#' @param level Confidence level of the two-sided interval.
#' @param alpha One-sided significance level for `met`, used if `n` is not the
#'   number planned.
#' @return A data frame with one row: `responses`, `n`, `stage`, `rate` (observed),
#'   `unbiased`, `lower`, `upper`, `p` and `met`.
#' @references
#' Jung SH, Kim KM (2004). On the estimation of the binomial probability in
#' multistage clinical trials. *Statistics in Medicine* 23, 881-896.
#' \doi{10.1002/sim.1653}
#'
#' Koyama T, Chen H (2008). Proper inference from Simon's two-stage designs.
#' *Statistics in Medicine* 27, 3145-3154. \doi{10.1002/sim.3123}
#' @export
#' @examples
#' d <- two_stage(p0 = 0.1, p1 = 0.3, n1 = 18, r1 = 2, n = 29, r = 6)
#' two_stage_rate(7, 29, d)
#' two_stage_rate(1, 18, d, stage = 1)
two_stage_rate <- function(responses, n, design, stage = if (n > design$n1) 2 else 1,
                           level = 0.95, alpha = 0.025) {
  if (!inherits(design, "two_stage")) stop2("design is a result of two_stage().")
  if (responses < 0 || responses > n) stop2("There are ", responses, " responses in ", n, " participants.")
  half <- (1 - level) / 2
  n1 <- design$n1
  r1 <- design$r1
  root <- function(f) stats::uniroot(f, c(1e-9, 1 - 1e-9), tol = 1e-10)$root
  if (stage == 1) {
    # Any number of participants, also if some were treated after the first n1
    exact <- exact_interval(responses, n, level)
    return(data.frame(
      responses = responses, n = n, stage = 1L, rate = responses / n, unbiased = responses / n,
      lower = exact[1], upper = exact[2],
      p = stats::pbinom(responses - 1, n, design$p0, lower.tail = FALSE), met = FALSE
    ))
  }
  n2 <- n - n1
  if (n2 < 1) stop2("A second stage needs more than ", n1, " participants.")
  if (responses <= r1) {
    stop2(responses, " responses do not lead to the second stage of this design. If the trial ended after the first one, set stage = 1.")
  }
  tail_p <- function(s, p) outcome_tail(s, p, n1, r1, n2)
  x <- seq(max(r1 + 1, responses - n2), min(responses, n1))
  unbiased <- sum(choose(n1 - 1, x - 1) * choose(n2, responses - x)) / sum(choose(n1, x) * choose(n2, responses - x))
  p <- tail_p(responses, design$p0)
  data.frame(
    responses = responses, n = n, stage = 2L, rate = responses / n, unbiased = unbiased,
    lower = root(function(q) tail_p(responses, q) - half),
    upper = if (responses == n) 1 else root(function(q) 1 - tail_p(responses + 1, q) - half),
    p = p, met = if (n == design$n) responses > design$r else p <= alpha
  )
}

# Interval of Clopper and Pearson for a proportion
exact_interval <- function(x, n, level = 0.95) {
  half <- (1 - level) / 2
  c(if (x == 0) 0 else stats::qbeta(half, x, n - x + 1),
    if (x == n) 1 else stats::qbeta(1 - half, x + 1, n - x))
}
