# Diagnostic accuracy: one or two index tests against a reference standard

#' Accuracy of a diagnostic test
#'
#' `accuracy()` gives the sensitivity, specificity, predictive values and likelihood
#' ratios of an index test against a reference standard. `paired_accuracy()` compares
#' the sensitivity and the specificity of two index tests done in the same participants.
#'
#' Results are `"Positive"` or `"Negative"` (in any case), `TRUE` or `FALSE`, or 1 or 0.
#' Any other value of an index test, such as `"Indeterminate"`, is an indeterminate
#' result, and `NA` is a missing result. Participants without a positive or negative
#' result of the reference standard are left out and counted.
#'
#' The intervals of the proportions are score intervals (Wilson), which the FDA guidance
#' on diagnostic tests of 2007 recommends; they agree with [stats::prop.test()] without
#' continuity correction. The intervals of the likelihood ratios are those of the
#' logarithm of a ratio of two independent proportions. The predictive values estimate
#' those of the population only if the participants are a consecutive or random series,
#' so that the prevalence in the study is that of the population.
#'
#' `paired_accuracy()` uses the participants with a positive or negative result of both
#' index tests and of the reference standard. In the participants with the target
#' condition it compares the proportions with a positive result, in those without it the
#' proportions with a negative result. Only the pairs in which the two tests disagree
#' carry information on the difference: the p-value is that of the exact McNemar test (a
#' binomial test of the discordant pairs), and the interval of the difference is the score
#' interval of Tango (1998) for paired proportions.
#'
#' @param test,test1,test2 Results of an index test, one for each participant.
#' @param reference Results of the reference standard, in the same order.
#' @param level Confidence level.
#' @param indeterminate `"exclude"` leaves indeterminate results of the index test out of
#'   the 2 x 2 table; they are counted in the attribute `counts`. `"worst"` counts them as
#'   wrong: as negative in participants with the target condition and as positive in
#'   those without.
#' @return `accuracy()`: a data frame with one row for each of sensitivity, specificity,
#'   positive and negative predictive value and positive and negative likelihood ratio:
#'   `measure`, `n` and `N` (numerator and denominator of a proportion), `estimate`,
#'   `lower` and `upper`. The attribute `counts` holds the true positives (`tp`), false
#'   positives (`fp`), false negatives (`fn`), true negatives (`tn`), the indeterminate
#'   results with and without the condition, and the participants without a result of the
#'   index test or of the reference standard.
#'
#'   `paired_accuracy()`: a data frame with one row for the sensitivity and one for the
#'   specificity: `N` (participants compared), `estimate1` and `estimate2` (first and
#'   second test), `difference` (first minus second), `lower`, `upper` and `p`. The
#'   attribute `tables` holds the two cross-tabulations of the tests, `excluded` the number
#'   of participants left out.
#' @references
#' U.S. Food and Drug Administration (2007). Statistical guidance on reporting results from
#' studies evaluating diagnostic tests. Guidance for industry and FDA staff, 13 March 2007.
#'
#' Tango T (1998). Equivalence test and confidence interval for the difference in
#' proportions for the paired-sample design. *Statistics in Medicine* 17, 891-908.
#' @export
#' @examples
#' reference <- rep(c("Positive", "Negative"), c(60, 140))
#' test <- c(rep(c("Positive", "Negative", "Indeterminate"), c(52, 6, 2)),
#'           rep(c("Positive", "Negative"), c(9, 131)))
#' accuracy(test, reference)
#'
#' other <- c(rep(c("Positive", "Negative"), c(47, 13)), rep(c("Positive", "Negative"), c(5, 135)))
#' paired_accuracy(test, other, reference)
accuracy <- function(test, reference, level = 0.95, indeterminate = c("exclude", "worst")) {
  indeterminate <- match.arg(indeterminate)
  if (length(test) != length(reference)) stop2("test and reference need one result for each participant")
  t <- dx_code(test)
  r <- dx_code(reference)
  known <- r %in% c("pos", "neg")
  counts <- c(tp = sum(t %in% "pos" & r %in% "pos"), fp = sum(t %in% "pos" & r %in% "neg"),
              fn = sum(t %in% "neg" & r %in% "pos"), tn = sum(t %in% "neg" & r %in% "neg"),
              indeterminate_with = sum(t %in% "ind" & r %in% "pos"), indeterminate_without = sum(t %in% "ind" & r %in% "neg"),
              missing_test = sum(is.na(t) & known), missing_reference = sum(!known))
  k <- counts
  if (indeterminate == "worst") {
    k[["fn"]] <- k[["fn"]] + k[["indeterminate_with"]]
    k[["fp"]] <- k[["fp"]] + k[["indeterminate_without"]]
  }
  prop <- function(x, n) c(x, n, if (n > 0) x / n else NA_real_, wilson_ci(x, n, level))
  p <- rbind(prop(k[["tp"]], k[["tp"]] + k[["fn"]]), prop(k[["tn"]], k[["tn"]] + k[["fp"]]),
             prop(k[["tp"]], k[["tp"]] + k[["fp"]]), prop(k[["tn"]], k[["tn"]] + k[["fn"]]))
  lr <- rbind(ratio_ci(k[["tp"]], k[["tp"]] + k[["fn"]], k[["fp"]], k[["fp"]] + k[["tn"]], level),
              ratio_ci(k[["fn"]], k[["tp"]] + k[["fn"]], k[["tn"]], k[["fp"]] + k[["tn"]], level))
  out <- data.frame(measure = c("Sensitivity", "Specificity", "Positive predictive value", "Negative predictive value",
                                "Positive likelihood ratio", "Negative likelihood ratio"),
                    n = as.integer(c(p[, 1], NA, NA)), N = as.integer(c(p[, 2], NA, NA)),
                    estimate = c(p[, 3], lr[, 1]), lower = c(p[, 4], lr[, 2]), upper = c(p[, 5], lr[, 3]))
  attr(out, "counts") <- counts
  out
}

#' @rdname accuracy
#' @export
paired_accuracy <- function(test1, test2, reference, level = 0.95) {
  if (length(test1) != length(reference) || length(test2) != length(reference)) {
    stop2("test1, test2 and reference need one result for each participant")
  }
  a <- dx_code(test1)
  b <- dx_code(test2)
  r <- dx_code(reference)
  ok <- r %in% c("pos", "neg") & a %in% c("pos", "neg") & b %in% c("pos", "neg")
  # The first test right or wrong (rows) against the second (columns)
  one <- function(group, right) {
    x1 <- a[ok & r == group] == right
    x2 <- b[ok & r == group] == right
    tab <- matrix(c(sum(x1 & x2), sum(!x1 & x2), sum(x1 & !x2), sum(!x1 & !x2)), 2,
                  dimnames = list(first = c("right", "wrong"), second = c("right", "wrong")))
    n <- sum(tab)
    only1 <- tab["right", "wrong"]
    only2 <- tab["wrong", "right"]
    p <- if (only1 + only2 == 0) 1 else stats::binom.test(only1, only1 + only2, 0.5)$p.value
    list(tab = tab, row = c(n, if (n > 0) c(sum(x1), sum(x2), only1 - only2) / n else rep(NA_real_, 3),
                            tango_ci(only1, only2, n, level), p))
  }
  s <- list(Sensitivity = one("pos", "pos"), Specificity = one("neg", "neg"))
  m <- rbind(s$Sensitivity$row, s$Specificity$row)
  out <- data.frame(measure = names(s), N = as.integer(m[, 1]), estimate1 = m[, 2], estimate2 = m[, 3],
                    difference = m[, 4], lower = m[, 5], upper = m[, 6], p = m[, 7])
  attr(out, "tables") <- lapply(s, `[[`, "tab")
  attr(out, "excluded") <- sum(!ok)
  out
}

# The index tests of a diagnostic accuracy study (index_tests: in study.yml): id and label
index_tests <- function(study = current_study()) {
  t <- study$index_tests %||% list()
  data.frame(id = vapply(t, function(x) as.character(x$id %||% ""), ""),
             label = vapply(t, function(x) as.character(x$label %||% x$id %||% "[index test]"), ""))
}

# "pos", "neg", "ind" (indeterminate) or NA (missing)
dx_code <- function(x) {
  if (is.logical(x)) return(ifelse(is.na(x), NA_character_, ifelse(x, "pos", "neg")))
  if (is.numeric(x)) return(ifelse(is.na(x), NA_character_, ifelse(x == 1, "pos", ifelse(x == 0, "neg", "ind"))))
  x <- tolower(trimws(as.character(x)))
  ifelse(is.na(x) | x == "", NA_character_, ifelse(x == "positive", "pos", ifelse(x == "negative", "neg", "ind")))
}

# Score interval of Wilson for a proportion x / n
wilson_ci <- function(x, n, level = 0.95) {
  if (is.na(n) || n == 0) return(c(NA_real_, NA_real_))
  z <- stats::qnorm(1 - (1 - level) / 2)
  p <- x / n
  centre <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  half <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  c(max(0, centre - half), min(1, centre + half))
}

# Ratio of two independent proportions (x1 / n1) / (x2 / n2), with the interval of its
# logarithm; no interval if a count is 0
ratio_ci <- function(x1, n1, x2, n2, level = 0.95) {
  if (n1 == 0 || n2 == 0) return(rep(NA_real_, 3))
  ratio <- (x1 / n1) / (x2 / n2)
  if (x1 == 0 || x2 == 0) return(c(ratio, NA_real_, NA_real_))
  z <- stats::qnorm(1 - (1 - level) / 2)
  se <- sqrt(1 / x1 - 1 / n1 + 1 / x2 - 1 / n2)
  c(ratio, ratio * exp(-z * se), ratio * exp(z * se))
}

# Score interval of Tango (1998) for the difference of two paired proportions: b pairs
# have a success of the first test only, c pairs of the second test only, n pairs in all
tango_ci <- function(b, c, n, level = 0.95) {
  if (n == 0) return(c(NA_real_, NA_real_))
  z <- stats::qnorm(1 - (1 - level) / 2)
  est <- (b - c) / n
  score <- function(d) {
    # Maximum likelihood estimate of the probability of the cell c if the difference is d
    A <- 2 * n
    B <- -b - c + (2 * n - b + c) * d
    C <- -c * d * (1 - d)
    q <- (sqrt(max(B^2 - 4 * A * C, 0)) - B) / (2 * A)
    (b - c - n * d) / sqrt(max(n * (2 * q + d * (1 - d)), 1e-300))
  }
  eps <- 1e-9
  lower <- if (est <= -1 + eps || score(-1 + eps) <= z) -1 else
    stats::uniroot(function(d) score(d) - z, c(-1 + eps, est), tol = 1e-12)$root
  upper <- if (est >= 1 - eps || score(1 - eps) >= -z) 1 else
    stats::uniroot(function(d) score(d) + z, c(est, 1 - eps), tol = 1e-12)$root
  c(lower, upper)
}
