#' Designs that select a dose at the interim analysis
#'
#' A trial with `design = "dose_selection"` compares several doses of the test product
#' with one control in its first stage. At the interim analysis the dose with the best
#' result is selected and the other doses stop; the second stage compares the selected
#' dose with the control. The trial can also stop for futility. The final analysis tests
#' the selected dose by a closed test: its null hypothesis is rejected if every
#' intersection of null hypotheses that contains it is rejected. An intersection is tested
#' by the inverse normal combination of a p-value of the first stage, from a test of the
#' doses in the intersection, and the p-value of the selected dose in the second stage
#' (Bretz and others 2006; Posch and others 2005). The
#' weights of the stages are fixed before the start, so the familywise type I error holds
#' whichever dose is selected, also if the data monitoring committee selects another
#' dose than the best one.
#'
#' `selection_test()` does the closed test from the z statistics of the stages.
#' `selection_operating()` gives the operating characteristics of the design: the
#' probability of selecting each dose, of stopping for futility and of rejecting the null
#' hypothesis of the selected dose. [sample_size()] finds the number of participants with it.
#'
#' @section Settings in study.yml:
#' * `type`: `dose_selection`.
#' * `information`: the share of the participants per arm of the selected dose and the
#'   control that comes from the first stage, for example `0.5`. All arms have this number
#'   of participants in the first stage.
#' * `test`: the test of an intersection in the first stage: `dunnett` (the default; the
#'   test of Dunnett for several doses against one control) or `bonferroni`.
#' * `futility`: a bound on the z scale for the best dose at the interim analysis, or empty
#'   for none. The trial stops if the z statistic of the best dose is below it. The bound is
#'   non-binding: the type I error holds if the trial goes on against it; the power assumes
#'   that it stops.
#' * `better`: `high` or `low`, the values of the primary endpoint that are better for the
#'   participant.
#'
#' The differences that are assumed for the doses stand under `sample_size:` as `delta`,
#' one value for each dose in the order of `arms`, with the standard deviation `sd`. The
#' design is covered for a continuous primary endpoint, a test of superiority and one
#' control.
#'
#' @section Calculation:
#' The z statistic of a dose in the first stage is its difference from the control
#' divided by its standard error. The Dunnett test uses the normal distribution with the
#' correlations that a common control gives, sqrt(n_i n_j / ((n_i + n_0) (n_j + n_0))) for
#' doses i and j with n_0 participants in the control arm. If the dose with the largest z
#' statistic is selected, the intersection of all doses decides the closed test, for the
#' Dunnett and for the Bonferroni test.
#'
#' `selection_operating()` integrates over the results of the first stage numerically
#' instead of simulating them: given the mean of the control arm, the z statistics of the
#' doses are independent. It assumes the same number of participants in all arms of the
#' first stage and the selection of the dose with the largest z statistic. The tests of
#' this package compare it with simulations and with the package rpact.
#'
#' @param design Result of [interim_design()] for a trial with `type: dose_selection`.
#' @param z1 z statistics of the doses in the first stage, a positive value favouring the
#'   dose; named by the doses, if wanted.
#' @param z2 z statistic of the selected dose in the second stage, from the participants of
#'   the second stage only.
#' @param selected The selected dose: its position in `z1` or its name. The default is the
#'   dose with the largest z statistic.
#' @param n1 Numbers of participants in the first stage, the control first and then each
#'   dose, for the correlations of the Dunnett test. The default is the same number in all
#'   arms.
#' @return `selection_test()`: a list with `hypotheses`, a data frame with one row for each
#'   intersection that contains the selected dose (`doses`, `size`, `p1` and `p2`, the
#'   p-values of the stages, `z`, the combined statistic, `p`, its p-value, and
#'   `rejected`); `selected`, the name of the selected dose; `p`, the adjusted p-value of
#'   the selected dose (the largest p-value of these intersections); `bound`, the critical
#'   value of the combined statistic; and `rejected`.
#' @references
#' Bretz F and others (2006). Confirmatory seamless phase II/III clinical trials with
#' hypotheses selection at interim: general concepts. *Biometrical Journal* 48, 623-634.
#' \doi{10.1002/bimj.200510232}
#'
#' Posch M and others (2005). Testing and estimation in flexible group sequential designs
#' with adaptive treatment selection. *Statistics in Medicine* 24, 3697-3714.
#' \doi{10.1002/sim.2389}
#' @seealso [interim_design()] for the settings of the other designs with an interim
#'   analysis.
#' @export
#' @examples
#' study <- read_study(example_study())
#' study$arms <- list(list(label = "10 mg"), list(label = "20 mg"), list(label = "40 mg"),
#'                    list(label = "Placebo", control = TRUE))
#' study$interim <- list(type = "dose_selection", information = 0.5, futility = 0)
#' d <- interim_design(study)
#' # Interim analysis: 20 mg is the best dose; second stage of 20 mg against placebo
#' selection_test(d, z1 = c("10 mg" = 0.8, "20 mg" = 2.1, "40 mg" = 1.7), z2 = 2.2)$p
#' # Probability of success with 100 participants per arm of the selected dose and the
#' # control, if the doses are 0.2, 0.35 and 0.4 standard deviations better than placebo
#' selection_operating(d, n = 100, effects = c(0.2, 0.35, 0.4))
selection_test <- function(design, z1, z2, selected = NULL, n1 = NULL) {
  check_selection_design(design)
  K <- length(z1)
  if (K < 2) stop2("give the z statistics of at least two doses")
  if (length(z2) != 1 || !is.finite(z2)) stop2("give one z statistic of the selected dose in the second stage")
  doses <- names(z1) %||% paste("Dose", seq_len(K))
  if (is.null(selected)) selected <- which.max(z1)
  if (is.character(selected)) selected <- match(selected, doses)
  if (length(selected) != 1 || is.na(selected) || selected < 1 || selected > K) stop2("'selected' is not one of the doses")
  lambda <- dunnett_lambda(n1, K)
  others <- setdiff(seq_len(K), selected)
  keep <- subsets(length(others))
  rows <- lapply(seq_len(nrow(keep)), function(r) {
    set <- sort(c(selected, others[keep[r, ]]))
    p1 <- intersection_p(matrix(unname(z1[set]), 1), design$test, lambda[set])
    z <- combine_stage_p(p1, z2, design$t[1])
    data.frame(doses = paste(doses[set], collapse = ", "), size = length(set), p1 = p1,
               p2 = stats::pnorm(z2, lower.tail = FALSE), z = z, p = stats::pnorm(z, lower.tail = FALSE))
  })
  h <- do.call(rbind, rows)
  h <- h[order(-h$size, h$doses), ]
  rownames(h) <- NULL
  h$rejected <- h$z >= design$upper[2]
  list(hypotheses = h, selected = doses[selected], p = max(h$p), bound = design$upper[2], rejected = all(h$rejected))
}

#' @rdname selection_test
#' @param n Number of participants per arm of the selected dose and the control at the
#'   end, both stages together; the first stage has `ceiling(information * n)` in each arm.
#' @param effects Differences of the doses from the control divided by the standard
#'   deviation, one for each dose, with a positive value favouring the dose; a matrix with
#'   one row for each scenario gives several scenarios.
#' @return `selection_operating()`: a data frame with one row for each scenario: `success`,
#'   the probability of rejecting the null hypothesis of the selected dose; `futility`, of
#'   stopping at the interim analysis; `select_1`, `select_2`, ..., of selecting each dose
#'   and going on; `success_1`, `success_2`, ..., of selecting each dose and rejecting its
#'   null hypothesis; and `expected`, the expected number of participants with a value of
#'   the primary endpoint, all arms together.
#' @export
selection_operating <- function(design, n, effects) {
  check_selection_design(design)
  effects <- if (is.matrix(effects)) effects else matrix(effects, 1)
  K <- ncol(effects)
  if (K < 2) stop2("give the effects of at least two doses")
  if (!is.na(design$doses) && K != design$doses) stop2("the design has ", design$doses, " doses, the effects ", K)
  n1 <- ceiling(design$t[1] * n - 1e-9)
  n2 <- n - n1
  if (n1 < 1 || n2 < 1) stop2("with n = ", n, " one of the stages has no participant")
  rows <- lapply(seq_len(nrow(effects)), function(r) {
    p <- selection_integral(design, effects[r, ] * sqrt(n1 / 2), effects[r, ] * sqrt(n2 / 2))
    out <- data.frame(scenario = r, success = sum(p$success), futility = p$futility)
    out[paste0("select_", seq_len(K))] <- as.list(p$select)
    out[paste0("success_", seq_len(K))] <- as.list(p$success)
    out$expected <- (K + 1) * n1 + 2 * n2 * (1 - p$futility)
    out
  })
  do.call(rbind, rows)
}

# ---- Sample size ----

# Smallest number per arm of the selected dose and the control that reaches the power;
# effects: standardised differences of the doses
selection_size <- function(design, effects, power) {
  if (!(max(effects) > 0)) stop2("the assumed differences give no dose an advantage over the control")
  reach <- function(n) selection_operating(design, n, effects)$success
  single <- 2 * (stats::qnorm(1 - design$alpha) + stats::qnorm(power))^2 / max(effects)^2
  lo <- max(2, floor(single))
  while (lo > 2 && reach(lo) >= power) lo <- max(2, floor(lo / 2))
  hi <- max(lo + 1, ceiling(1.5 * single))
  while (reach(hi) < power) {
    lo <- hi
    hi <- 2 * hi
    if (hi > 1e6) stop2("no number of participants up to a million reaches the power")
  }
  while (hi - lo > 1) {
    mid <- (lo + hi) %/% 2
    if (reach(mid) >= power) hi <- mid else lo <- mid
  }
  hi
}

# The same, kept for the session: sample_size() is called many times while a document is rendered
selection_size_cached <- function(design, effects, power) {
  key <- paste(design$t[1], design$alpha, design$lower[1], design$test, paste(format(effects, digits = 15), collapse = ","), power)
  if (is.null(the$selection_sizes[[key]])) the$selection_sizes[[key]] <- selection_size(design, effects, power)
  the$selection_sizes[[key]]
}

# sample_size() of a trial that selects a dose: the assumed differences of the doses stand
# under delta, in the order of arms
selection_sample_size <- function(study, s, num, out, design, type, k, inferiority, cluster, crossover) {
  if (type != "continuous" || inferiority || cluster || crossover) {
    stop2("the selection of a dose is covered for parallel groups, a test of superiority and type: continuous; use type: none")
  }
  if (k < 3) stop2("the selection of a dose needs at least two doses and a control under arms:")
  a <- list(alpha = num("alpha", 0.05), power = num("power"), sides = num("sides", 2), dropout = num("dropout", 0), sd = num("sd"))
  delta <- s$delta
  deltas <- if (is_blank(delta) || any(vapply(delta, is_placeholder, NA))) rep(NA_real_, k - 1) else {
    v <- suppressWarnings(as.numeric(unlist(delta)))
    if (anyNA(v)) stop2("'delta' is not a list of numbers: ", paste(unlist(delta), collapse = ", "))
    if (length(v) != k - 1) stop2("give delta for each of the ", k - 1, " doses, in the order of arms: for example [2, 3, 4]")
    v
  }
  out <- c(out, a, list(delta = deltas, inferiority = FALSE, interim = design))
  if (anyNA(c(unlist(a), deltas, design$t, design$lower[1]))) return(out)
  check_assumptions(a, "continuous", FALSE, FALSE)
  effects <- deltas / a$sd
  n <- selection_size_cached(design, effects, a$power)
  whole <- function(x) as.integer(ceiling(x - 1e-9))
  n1 <- whole(design$t[1] * n)
  n2 <- as.integer(n - n1)
  r <- whole(c(n1, n2) / (1 - a$dropout))
  out$fixed_per_arm <- whole(2 * (stats::qnorm(1 - design$alpha) + stats::qnorm(a$power))^2 / max(effects)^2)
  out$per_arm <- as.integer(n)
  out$looks_per_arm <- c(n1, as.integer(n))
  out$stage_per_arm <- c(n1, n2)
  out$evaluable <- as.integer(k * n1 + 2 * n2)
  out$randomised_per_arm <- r
  out$randomised <- as.integer(k * r[1] + 2 * r[2])
  out$operating <- selection_operating(design, n, effects)
  out
}

# Text of sample_size_text() for a trial that selects a dose
selection_text <- function(study, n, show, past) {
  d <- n$interim
  known <- !is.na(n$evaluable)
  count <- function(x) if (known) format(x) else "[number]"
  unit <- if (is_blank(study$sample_size$unit)) "" else paste0(" ", study$sample_size$unit)
  control <- control_arm(study)
  doses <- setdiff(arm_labels(study), control)
  K <- length(doses)
  deltas <- if (anyNA(n$delta)) rep("[difference]", K) else minus(format(n$delta))
  fut <- d$lower[1]
  t1 <- d$t[1]
  weights <- if (is.na(t1)) "[weights]" else paste(fmt_num(sqrt(t1), 3), "and", fmt_num(sqrt(1 - t1), 3))
  test <- if (identical(d$test, "bonferroni")) "a Bonferroni test" else "a Dunnett test"
  futility <- if (is.na(fut)) "; if this z statistic is below [value], the trial stops for futility" else
    if (is.finite(fut)) paste0("; if this z statistic is below ", minus(format(fut)), ", the trial stops for futility")
  share <- function(x) if (known) short_pct(x) else "[percentage]"
  op <- n$operating
  text <- paste0(
    "The first stage has ", count(n$stage_per_arm[1]), " evaluable participants in each of the ", K + 1, " arms. At the interim ",
    "analysis the dose with the largest z statistic against ", in_text(control), " is selected", futility, ". The second stage has ",
    count(n$stage_per_arm[2]), " evaluable participants each in the selected dose and in ", in_text(control), ". At the end the ",
    "selected dose is tested by a closed test at the one-sided level of ", if (is.na(d$alpha)) "[level]" else short_pct(d$alpha),
    ": each intersection of null hypotheses that contains it is tested by the inverse normal combination, with the weights ",
    weights, ", of ", test, " of the doses of the intersection in the first stage and the test of the selected dose in the ",
    "second stage. The weights are fixed before the start, so the familywise type I error holds whichever dose is selected.")
  text <- paste0(text,
    " With ", count(n$per_arm), " evaluable participants per arm in the selected dose and in ", in_text(control), ", ",
    "the probability of selecting a dose and rejecting its null hypothesis is ", share(op$success), " if the differences from ",
    in_text(control), " are ", paste_and(deltas), unit, " for ", paste_and(doses), " and the standard deviation is ",
    if (is.na(n$sd)) "[SD]" else format(n$sd), unit, ". ",
    if (known) paste0(paste_and(doses), " are selected with probabilities of ", paste_and(vapply(op[paste0("select_", seq_len(K))], short_pct, "")),
                      if (is.finite(fut)) paste0(", and the trial stops for futility with a probability of ", short_pct(op$futility)), ". "),
    "These probabilities come from a numerical integration over the results of the first stage. A single comparison of the ",
    "best dose with ", in_text(control), ", analysed once, would need ", count(n$fixed_per_arm), " evaluable participants per arm. ",
    "In all, ", count(n$evaluable), " evaluable participants are needed, ", count(K + 1), " times ", count(n$stage_per_arm[1]),
    " in the first stage and 2 times ", count(n$stage_per_arm[2]), " in the second.")
  if (is.na(n$dropout) || n$dropout > 0) {
    text <- paste0(text, " To allow for ", show("dropout", "10%"), " of participants without a value for the primary endpoint, ",
                   count(n$randomised_per_arm[1]), " per arm in the first stage and ", count(n$randomised_per_arm[2]),
                   " per arm in the second (", count(n$randomised), " in total) ", if (past) "were" else "are", " to be ",
                   entry(study)$text, ".")
  }
  text
}

# ---- Numerical core ----

check_selection_design <- function(design) {
  if (!identical(design$type, "dose_selection")) stop2("this needs the design of a trial with type: dose_selection")
  if (anyNA(c(design$t, design$alpha, design$lower[1]))) stop2("the design still has open settings under interim:")
}

# Nodes and weights for the expectation over a standard normal variable: E f(U) = sum(w f(x))
normal_nodes <- function(n = 48) {
  k <- seq_len(n - 1)
  J <- matrix(0, n, n)
  J[cbind(k, k + 1)] <- J[cbind(k + 1, k)] <- sqrt(k / 2)
  e <- eigen(J, symmetric = TRUE)
  list(x = sqrt(2) * e$values, w = e$vectors[1, ]^2)
}

# Factors of the correlations of the doses with a common control: corr_ij = lambda_i lambda_j
dunnett_lambda <- function(n1, K) {
  if (is.null(n1)) return(rep(sqrt(0.5), K))
  if (length(n1) != K + 1) stop2("give n1 for the control and each dose: ", K + 1, " numbers")
  sqrt(n1[-1] / (n1[-1] + n1[1]))
}

# P(max Z_i > z) for standard normal Z_i with corr_ij = lambda_i lambda_j, for each z
max_tail <- function(z, lambda) {
  g <- normal_nodes()
  s <- sqrt(1 - lambda^2)
  below <- 0
  for (k in seq_along(g$x)) {
    term <- 1
    for (i in seq_along(lambda)) term <- term * stats::pnorm((z - lambda[i] * g$x[k]) / s[i])
    below <- below + g$w[k] * term
  }
  pmin(pmax(1 - below, 0), 1)
}

# p-value of the intersection of the doses in the columns of z (one row per case)
intersection_p <- function(z, test, lambda) {
  top <- z[cbind(seq_len(nrow(z)), max.col(z, ties.method = "first"))]
  switch(test,
         dunnett = max_tail(top, lambda),
         bonferroni = pmin(1, ncol(z) * stats::pnorm(top, lower.tail = FALSE)),
         stop2("test is '", test, "'; use dunnett or bonferroni"))
}

# Inverse normal combination of the p-value of the first stage and the z statistic of the second
combine_stage_p <- function(p1, z2, t1) sqrt(t1) * stats::qnorm(p1, lower.tail = FALSE) + sqrt(1 - t1) * z2

# All subsets of k items as rows of a logical matrix (the empty set first)
subsets <- function(k) {
  if (k == 0) return(matrix(logical(0), 1, 0))
  as.matrix(expand.grid(rep(list(c(FALSE, TRUE)), k)))
}

# Probabilities of the design for the drifts of the z statistics in stage 1 (theta1) and
# stage 2 (theta2): select (dose selected and the trial goes on), success (selected and
# rejected), futility. Given the standardised mean E0 = v of the control arm, the z
# statistic of dose k is normal with mean theta1_k - v / sqrt(2) and variance 1/2.
selection_integral <- function(design, theta1, theta2, grid = 1201) {
  K <- length(theta1)
  t1 <- design$t[1]
  fut <- design$lower[1]
  crit <- design$upper[2]
  s <- sqrt(0.5)
  v <- normal_nodes()
  lo <- max(if (is.finite(fut)) fut else -Inf, min(theta1) - 12)
  hi <- max(theta1) + 12
  g <- simpson_grid(lo, hi, grid)
  # Closed test with the best dose: the intersection of all doses decides
  p_all <- if (design$test == "dunnett") max_tail(g$z, rep(sqrt(0.5), K)) else pmin(1, K * stats::pnorm(g$z, lower.tail = FALSE))
  q <- stats::qnorm(p_all, lower.tail = FALSE)
  win_bound <- (crit - sqrt(t1) * q) / sqrt(1 - t1)
  select <- success <- numeric(K)
  futility <- 0
  for (a in seq_along(v$x)) {
    m <- theta1 - v$x[a] / sqrt(2)
    # Density of dose j at z times the probability that the other doses are below z
    logcdf <- vapply(seq_len(K), function(k) stats::pnorm((g$z - m[k]) / s, log.p = TRUE), numeric(length(g$z)))
    total <- rowSums(logcdf)
    for (j in seq_len(K)) {
      f <- exp(stats::dnorm((g$z - m[j]) / s, log = TRUE) - log(s) + total - logcdf[, j])
      select[j] <- select[j] + v$w[a] * sum(g$w * f)
      win <- stats::pnorm(theta2[j] - win_bound)
      success[j] <- success[j] + v$w[a] * sum(g$w * f * win)
    }
    if (is.finite(fut)) futility <- futility + v$w[a] * prod(stats::pnorm((fut - m) / s))
  }
  list(select = select, success = success, futility = futility)
}

# Simulation of the design, to check selection_integral(): the dose with the largest z
# statistic goes on unless it is below the futility bound
selection_simulate <- function(design, n, effects, nsim = 1e5, seed = 1) {
  K <- length(effects)
  n1 <- ceiling(design$t[1] * n - 1e-9)
  n2 <- n - n1
  set.seed(seed)
  e <- matrix(stats::rnorm(nsim * (K + 1)), nsim)
  z1 <- (e[, -1, drop = FALSE] - e[, 1]) / sqrt(2) + rep(effects * sqrt(n1 / 2), each = nsim)
  best <- max.col(z1, ties.method = "first")
  top <- z1[cbind(seq_len(nsim), best)]
  go <- !(top < design$lower[1])
  z2 <- stats::rnorm(nsim) + effects[best] * sqrt(n2 / 2)
  # Closed test: every intersection that contains the best dose
  others <- matrix(0, nsim, K - 1)
  for (b in seq_len(K)) {
    r <- best == b
    if (any(r)) others[r, ] <- z1[r, -b, drop = FALSE]
  }
  keep <- subsets(K - 1)
  rejected <- go
  for (r in seq_len(nrow(keep))) {
    z <- cbind(top, others[, keep[r, ], drop = FALSE])
    p1 <- intersection_p(z, design$test, rep(sqrt(0.5), ncol(z)))
    rejected <- rejected & combine_stage_p(p1, z2, design$t[1]) >= design$upper[2]
  }
  list(success = mean(rejected), futility = mean(!go), select = tabulate(best[go], K) / nsim,
       success_k = tabulate(best[rejected], K) / nsim)
}
