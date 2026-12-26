#' Group sequential and adaptive designs
#'
#' A trial with `design = "group_sequential"` has interim analyses at which it can stop
#' early, because the test product works (efficacy) or because it is unlikely to show an
#' effect (futility). A trial with `design = "adaptive"` has one interim analysis, after
#' which the second stage can also be made larger. Both compare two arms in parallel
#' groups. The settings stand under `interim:` in `study.yml`; `interim_design()` turns
#' them into the boundaries of the design.
#'
#' @section Settings in study.yml:
#' * `type`: `group_sequential` or `adaptive`.
#' * `information`: the share of the planned information at each interim analysis, for
#'   example `0.5` when half of the participants have a value of the primary endpoint.
#'   An adaptive design has one interim analysis.
#' * `spending`: the alpha-spending function of Lan and DeMets (1983) that sets the
#'   efficacy bounds: `obf` (O'Brien-Fleming type), `pocock` (Pocock type) or `hsd`
#'   (Hwang, Shih and DeCani 1990, with `gamma`, default -4).
#' * `futility`: a bound on the z scale, the same at each interim analysis, or empty for
#'   none. The trial stops if the z statistic is below it. The bound is non-binding: the
#'   efficacy bounds are computed without it, so the trial may go on against it without
#'   raising the type I error. The power assumes that the trial stops at it.
#' * `better`: `high` or `low`, the values of the primary endpoint that are better for the
#'   participant. The test is one-sided, and a positive z statistic favours the test
#'   product; [interim_result()] turns the differences around if low values are better.
#' * For `type: adaptive`: `conditional_power`, the target of the new size of the second
#'   stage (for example 0.9); `promising`, the conditional power at the observed effect
#'   from which on the size is increased (the promising zone of Mehta and Pocock 2011; 0
#'   increases whenever the target is not reached); and `max_increase`, the largest size of
#'   the second stage as a multiple of its planned size.
#'
#' The level is one-sided: `alpha` / `sides` of `sample_size:`. The stage-wise z statistics
#' are combined by the inverse normal method with weights fixed by the planned information
#' (Lehmacher and Wassmer 1999), so the type I error holds whatever the size of the second
#' stage. Without a change of size the combined statistic is the z statistic of all data,
#' and the design is group sequential.
#'
#' The boundaries come from the recursive numerical integration of Armitage, McPherson and
#' Rowe (1969). The package rpact gives the same bounds, inflation factors and expected
#' sample sizes to at least seven decimals for the designs in the tests of this package.
#'
#' @inheritParams cover_page
#' @return A list with `type`, `t` (information fractions, the last is 1), `alpha`
#'   (one-sided), `power`, `spending`, `upper` (efficacy bounds, z scale), `lower` (futility
#'   bounds, `-Inf` for none), `spent` (cumulative alpha), `inflation` (maximum information
#'   as a multiple of that of a single analysis with the same level and power), `drift`
#'   (expected z statistic at the end under the effect that is assumed), `h0` and `h1`
#'   (probabilities of stopping at each analysis, of rejecting, and the expected
#'   information as a share of the maximum, under no effect and under the assumed effect),
#'   `high_is_good` (from `better`; `NA` while it is open), and for an adaptive design
#'   `conditional_power`, `promising` and `max_increase`. `NULL` for a trial without
#'   interim analysis. The numbers are `NA` while a setting is still a placeholder.
#'
#'   `interim_timing_text()`: the sentence on when the interim analyses are done, with the
#'   numbers of [sample_size()]; a report looks back.
#' @references
#' Armitage P, McPherson CK, Rowe BC (1969). Repeated significance tests on accumulating
#' data. *Journal of the Royal Statistical Society A* 132, 235-244. \doi{10.2307/2343787}
#'
#' Lan KKG, DeMets DL (1983). Discrete sequential boundaries for clinical trials.
#' *Biometrika* 70, 659-663. \doi{10.1093/biomet/70.3.659}
#'
#' Hwang IK, Shih WJ, DeCani JS (1990). Group sequential designs using a family of type I
#' error probability spending functions. *Statistics in Medicine* 9, 1439-1445.
#' \doi{10.1002/sim.4780091207}
#'
#' Lehmacher W, Wassmer G (1999). Adaptive sample size calculations in group sequential
#' trials. *Biometrics* 55, 1286-1290. \doi{10.1111/j.0006-341X.1999.01286.x}
#'
#' Mehta CR, Pocock SJ (2011). Adaptive increase in sample size when interim results are
#' promising: a practical guide with examples. *Statistics in Medicine* 30, 3267-3284.
#' \doi{10.1002/sim.4102}
#' @seealso [interim_inference()] for the analysis, [interim_simulation()] for the
#'   operating characteristics.
#' @export
#' @examples
#' study <- read_study(example_study())
#' study$interim <- list(type = "group_sequential", information = 0.5, spending = "obf", futility = 0)
#' d <- interim_design(study)
#' d$upper
#' d$inflation
interim_design <- function(study = current_study()) {
  it <- study$interim
  type <- tolower(it$type %||% "none")
  if (identical(type, "none") || is.null(it)) return(NULL)
  if (!type %in% c("group_sequential", "adaptive", "dose_selection")) {
    stop2("interim: type is '", type, "'; use group_sequential, adaptive, dose_selection or none")
  }
  num <- function(x, field, default = NA_real_) {
    v <- x[[field]]
    if (is_blank(v)) return(default)
    if (any(vapply(v, is_placeholder, NA))) return(rep(NA_real_, length(v)))
    out <- suppressWarnings(as.numeric(unlist(v)))
    if (anyNA(out)) stop2("'", field, "' is not a number: ", paste(unlist(v), collapse = ", "))
    out
  }
  s <- study$sample_size %||% list()
  info <- num(it, "information")
  spending <- tolower(it$spending %||% "obf")
  if (!spending %in% c("obf", "pocock", "hsd")) stop2("interim: spending is '", spending, "'; use obf, pocock or hsd")
  out <- list(type = type, t = c(info, 1), alpha = num(s, "alpha", 0.05) / num(s, "sides", 2), power = num(s, "power"),
              spending = spending, gamma = num(it, "gamma", -4), futility = num(it, "futility", -Inf))
  # Which values of the primary endpoint are better: the direction of the one-sided test
  better <- it$better
  out$high_is_good <- if (is_blank(better) || is_placeholder(better)) NA else {
    better <- tolower(trimws(as.character(better)))
    if (!better %in% c("high", "low")) stop2("interim: better is '", better, "'; use high or low")
    better == "high"
  }
  if (type == "dose_selection") {
    # No stop for efficacy at the interim analysis; the closed test at the end (selection_test())
    if (length(info) != 1) stop2("a design that selects a dose has one interim analysis: give one value for information")
    if (!is.na(info) && (info <= 0 || info >= 1)) stop2("interim: information must lie between 0 and 1, for example 0.5")
    out$test <- tolower(it$test %||% "dunnett")
    if (!out$test %in% c("dunnett", "bonferroni")) stop2("interim: test is '", out$test, "'; use dunnett or bonferroni")
    out$doses <- if (length(study$arms)) length(study$arms) - 1 else NA_real_
    out$spending <- "none"
    out$upper <- c(Inf, stats::qnorm(1 - out$alpha))
    out$lower <- c(out$futility[1], -Inf)
    out$spent <- c(0, out$alpha)
    out$inflation <- NA_real_
    out$drift <- NA_real_
    return(structure(out, class = "trial_interim"))
  }
  if (type == "adaptive") {
    if (length(info) != 1) stop2("an adaptive design has one interim analysis: give one value for information")
    out$conditional_power <- num(it, "conditional_power", 0.9)
    out$promising <- num(it, "promising", 0)
    out$max_increase <- num(it, "max_increase", 2)
  }
  K <- length(out$t)
  blank <- c(upper = list(rep(NA_real_, K)), lower = list(rep(NA_real_, K)), spent = list(rep(NA_real_, K)),
             inflation = NA_real_, drift = NA_real_)
  if (anyNA(unlist(out[c("t", "alpha", "power", "gamma", "futility")])) ||
      (type == "adaptive" && anyNA(unlist(out[c("conditional_power", "promising", "max_increase")])))) {
    return(structure(c(out, blank), class = "trial_interim"))
  }
  if (any(diff(out$t) <= 0) || out$t[1] <= 0) stop2("interim: information must rise between 0 and 1, for example 0.5")
  if (length(out$futility) == 1) out$futility <- rep(out$futility, K - 1)
  if (length(out$futility) != K - 1) stop2("interim: give one futility bound, or one for each interim analysis")
  b <- gs_bounds(out$t, out$alpha, spending, out$gamma, lower = out$futility)
  out$upper <- b$upper
  out$lower <- b$lower
  out$spent <- b$spent
  out$drift <- gs_drift(b, out$power)
  out$inflation <- (out$drift / (stats::qnorm(1 - out$alpha) + stats::qnorm(out$power)))^2
  out$h0 <- gs_probabilities(b, 0)
  out$h1 <- gs_probabilities(b, out$drift)
  structure(out, class = "trial_interim")
}

#' @rdname interim_design
#' @export
interim_timing_text <- function(study = current_study(), document = NULL) {
  d <- design_of(study)
  n <- sample_size(study)
  past <- identical(document %||% the$document, "report")
  if (identical(d$type, "dose_selection")) {
    known <- !is.null(n$stage_per_arm) && !anyNA(n$stage_per_arm)
    return(paste0(
      if (past) "The interim analysis was planned for the time when " else "The interim analysis is done when ",
      if (known) n$stage_per_arm[1] else "[number]", " participants in each of the ", length(study$arms), " arms, ",
      if (is.na(d$t[1])) "[share]" else short_pct(d$t[1]), " of the ", if (known) paste0(n$per_arm, " ") else "number ",
      "planned per arm for the selected dose and the control, ", if (past) "had" else "have", " a value of the primary endpoint."))
  }
  K <- length(d$t)
  one <- K == 2
  shares <- if (anyNA(d$t)) "[share]" else paste_and(short_pct(d$t[-K]))
  known <- !is.null(n$looks_per_arm) && !anyNA(n$looks_per_arm) && !is.na(n$per_arm)
  numbers <- if (known) paste_and(n$looks_per_arm[-K]) else "[number]"
  planned <- if (known) paste("the planned", n$per_arm) else "the planned number"
  start <- if (past) {
    paste(if (one) "The interim analysis was planned for the time" else "Interim analyses were planned for the times", "when")
  } else if (one) "The interim analysis is done when" else "Interim analyses are done when"
  paste0(start, " ", numbers, " participants per arm, ", shares, " of ", planned, ", ",
         if (past) "had" else "have", " a value of the primary endpoint.")
}

#' @export
print.trial_interim <- function(x, ...) {
  if (identical(x$type, "dose_selection")) {
    cat("Design that selects one of", format(x$doses), "doses at information", format(x$t[1]), "\n")
    cat("Test of an intersection in the first stage:", x$test, "\n")
    cat("Futility bound (z of the best dose):", format(x$lower[1]), "\n")
    cat("Critical value of the combined statistic:", format(round(x$upper[2], 4)), "\n")
    return(invisible(x))
  }
  cat(if (x$type == "adaptive") "Adaptive" else "Group sequential", "design with", length(x$t) - 1,
      "interim analysis(es) at information", paste(format(x$t[-length(x$t)]), collapse = ", "), "\n")
  print(data.frame(information = x$t, efficacy_z = round(x$upper, 4), futility_z = round(x$lower, 4),
                   alpha_spent = signif(x$spent, 4)), row.names = FALSE)
  cat("Inflation factor:", format(round(x$inflation, 4)), "\n")
  invisible(x)
}

#' Analysis of a trial with an interim analysis
#'
#' `interim_inference()` gives the result of a group sequential or adaptive trial with one
#' interim analysis: the decision, the p-value, the median-unbiased estimate and the
#' confidence interval that take the stopping rule into account (stagewise ordering), the
#' repeated confidence interval, and the estimate from all data without adjustment.
#' `conditional_power()` is the probability of success at the end given the interim
#' result, and `interim_size()` the information of the second stage after a change of size.
#'
#' The z statistics are those of each stage alone (`z = c(z1, z2)`), and `info` the
#' information of each stage: for a difference of means, n1 n2 / ((n1 + n2) sd^2) with the
#' numbers per arm of that stage; for two proportions, 1 / (p1 (1 - p1) / n1 + p2 (1 - p2) / n2).
#' The effect is then estimated on the scale of the difference.
#'
#' For the stagewise ordering, a result is more extreme if the trial stops earlier for
#' efficacy, or at the same analysis with a larger z statistic. The probability of a more
#' extreme result is computed with the actual information of the second stage (Wassmer and
#' Brannath 2016, chapter 8); for an adaptive design this is the approach of rpact. The
#' futility bound is ignored, because it is non-binding.
#'
#' @param design Result of [interim_design()].
#' @param z Stage-wise z statistics: one if the trial stopped at the interim analysis, two otherwise.
#' @param info Information of each stage, as long as `z`.
#' @param level Confidence level of the two-sided intervals.
#' @return `interim_inference()`: a list with `stage` (of the decision), `z` (the combined
#'   statistic), `bound`, `rejected`, `p` (one-sided), `estimate` (median-unbiased),
#'   `lower`, `upper`, `rci` (repeated confidence interval) and `naive` (estimate from all
#'   data) with `naive_lower` and `naive_upper`.
#' @references
#' Wassmer G, Brannath W (2016). *Group Sequential and Confirmatory Adaptive Designs in
#' Clinical Trials*. Springer. \doi{10.1007/978-3-319-32562-0}
#'
#' Jennison C, Turnbull BW (2000). *Group Sequential Methods with Applications to Clinical
#' Trials*. Chapman and Hall/CRC.
#' @export
#' @examples
#' study <- read_study(example_study())
#' study$interim <- list(type = "adaptive", information = 0.5, spending = "obf", futility = 0,
#'                       conditional_power = 0.9, promising = 0.3, max_increase = 2)
#' d <- interim_design(study)
#' # Interim analysis: 50 per arm, difference 0.30, standard deviation 1
#' i1 <- 50 * 50 / 100
#' z1 <- 0.30 * sqrt(i1)
#' conditional_power(d, z1, theta = 0.30, info2 = i1)
#' interim_size(d, z1, info1 = i1, info2 = i1) / i1   # stage 2 relative to its plan
#' # Final analysis after a second stage of 80 per arm with a difference of 0.25
#' i2 <- 80 * 80 / 160
#' str(interim_inference(d, z = c(z1, 0.25 * sqrt(i2)), info = c(i1, i2)))
interim_inference <- function(design, z, info, level = 0.95) {
  if (length(design$t) != 2) stop2("interim_inference() is for designs with one interim analysis")
  if (length(z) != length(info) || !length(z) %in% 1:2) stop2("give z and info for one or two stages")
  c1 <- design$upper[1]
  stage <- if (length(z) == 1 || z[1] >= c1) 1L else 2L
  zc <- if (stage == 1) z[1] else combine_z(z[1], z[2], design$t[1])
  i1 <- info[1]; i2 <- if (stage == 2) info[2] else NA_real_
  tail <- function(theta) stagewise_tail(design, theta, stage, zc, i1, i2)
  naive <- if (stage == 1) z[1] / sqrt(i1) else (z[1] * sqrt(i1) + z[2] * sqrt(i2)) / (i1 + i2)
  se <- 1 / sqrt(i1 + if (stage == 2) i2 else 0)
  a <- (1 - level) / 2
  root <- function(target) stats::uniroot(function(th) tail(th) - target, naive + c(-15, 15) * se, tol = 1e-10)$root
  zk <- function(theta) if (stage == 1) z[1] - theta * sqrt(i1) else
    combine_z(z[1] - theta * sqrt(i1), z[2] - theta * sqrt(i2), design$t[1])
  ck <- design$upper[stage]
  rci <- c(stats::uniroot(function(th) zk(th) - ck, naive + c(-20, 0) * se, tol = 1e-10)$root,
           stats::uniroot(function(th) zk(th) + ck, naive + c(0, 20) * se, tol = 1e-10)$root)
  list(stage = stage, z = zc, bound = ck, rejected = zc >= ck, p = tail(0), estimate = root(0.5),
       lower = root(a), upper = root(1 - a), rci = rci, naive = naive,
       naive_lower = naive - stats::qnorm(1 - a) * se, naive_upper = naive + stats::qnorm(1 - a) * se)
}

#' @rdname interim_inference
#' @param z1 z statistic of the first stage.
#' @param theta Effect under which the conditional power is computed, on the scale of the
#'   difference; the observed one is `z1 / sqrt(info1)`.
#' @param info2 Information of the second stage.
#' @export
conditional_power <- function(design, z1, theta, info2) {
  t1 <- design$t[1]
  1 - stats::pnorm((design$upper[2] - sqrt(t1) * z1) / sqrt(1 - t1) - theta * sqrt(info2))
}

#' @rdname interim_inference
#' @param info1 Information of the first stage.
#' @return `interim_size()`: the information of the second stage after the rule of the
#'   design: the planned one unless the conditional power at the observed effect lies
#'   between `promising` and `conditional_power`, and then the information that reaches
#'   `conditional_power`, up to `max_increase` times the planned one.
#' @export
interim_size <- function(design, z1, info1, info2) {
  theta <- z1 / sqrt(info1)
  if (!identical(design$type, "adaptive")) return(rep(info2, length(z1)))
  need <- info_for_cp(design, z1, theta, design$conditional_power)
  now <- conditional_power(design, z1, theta, info2)
  grow <- now >= design$promising & now < design$conditional_power & z1 < design$upper[1]
  ifelse(grow, pmin(pmax(need, info2), design$max_increase * info2), info2)
}

#' Operating characteristics of a group sequential or adaptive design
#'
#' Simulates the trial many times under each effect and gives the probability of
#' rejecting the null hypothesis, of stopping at the interim analysis for efficacy or for
#' futility, of a larger second stage, and the expected and largest number of
#' participants. The z statistics are simulated from their normal distribution, as in
#' the calculation of the sample size. With `effects = 0` the rejection rate checks the
#' type I error.
#'
#' @inheritParams interim_inference
#' @param n Planned number of participants per arm at the end, from [sample_size()].
#' @param unit Information that one participant per arm adds: 1 / (2 sd^2) for a
#'   difference of means, 1 / (p1 (1 - p1) + p2 (1 - p2)) for two proportions.
#' @param effects Effects (differences) under which the trial is simulated.
#' @param nsim Number of simulated trials for each effect.
#' @param seed Seed of the random numbers.
#' @return A data frame with one row for each effect.
#' @export
#' @examples
#' study <- read_study(example_study())
#' study$interim <- list(type = "adaptive", information = 0.5, futility = 0,
#'                       conditional_power = 0.9, promising = 0.3, max_increase = 2)
#' d <- interim_design(study)
#' interim_simulation(d, n = 100, unit = 1 / 2, effects = c(0, 0.3, 0.45), nsim = 2000)
interim_simulation <- function(design, n, unit, effects, nsim = 10000, seed = 1) {
  if (length(design$t) != 2) stop2("interim_simulation() is for designs with one interim analysis")
  n1 <- ceiling(design$t[1] * n - 1e-9)
  i1 <- n1 * unit; i2 <- (n - n1) * unit
  rows <- lapply(effects, function(theta) {
    set.seed(seed)
    z1 <- stats::rnorm(nsim, theta * sqrt(i1))
    eff <- z1 >= design$upper[1]
    fut <- !eff & z1 < design$lower[1]
    go <- !eff & !fut
    info2 <- rep(0, nsim)
    info2[go] <- interim_size(design, z1[go], i1, i2)
    z2 <- stats::rnorm(nsim, theta * sqrt(info2))
    rej <- eff | (go & combine_z(z1, z2, design$t[1]) >= design$upper[2])
    n2 <- ifelse(go, ceiling(info2 / unit - 1e-9), 0)
    data.frame(effect = theta, reject = mean(rej), stop_efficacy = mean(eff), stop_futility = mean(fut),
               larger = mean(go & n2 > n - n1), expected_n = n1 + mean(n2), largest_n = n1 + max(n2))
  })
  do.call(rbind, rows)
}

# ---- Numerical core ----

# Alpha-spending functions of Lan and DeMets (one-sided level alpha)
spend_alpha <- function(t, alpha, type = "obf", gamma = -4) {
  t <- pmin(pmax(t, 0), 1)
  switch(type,
    obf = ifelse(t == 0, 0, 2 * (1 - stats::pnorm(stats::qnorm(1 - alpha / 2) / sqrt(t)))),
    pocock = alpha * log(1 + (exp(1) - 1) * t),
    hsd = if (gamma == 0) alpha * t else alpha * (1 - exp(-gamma * t)) / (1 - exp(-gamma)))
}

# Points and Simpson weights on [a, b]
simpson_grid <- function(a, b, n = 401) {
  if (n %% 2 == 0) n <- n + 1
  z <- seq(a, b, length.out = n)
  h <- (b - a) / (n - 1)
  w <- rep(c(2, 4), length.out = n) * h / 3
  w[c(1, n)] <- h / 3
  list(z = z, w = w)
}

# Z_k = S_k / sqrt(t_k), S_k ~ N(drift t_k, t_k). Sub-density of Z_k on new points, from that of Z_{k-1} on its grid
gs_next_density <- function(g, f, t0, t1, drift, znew) {
  d <- t1 - t0
  m <- outer(znew * sqrt(t1), g$z * sqrt(t0), "-") - drift * d
  as.vector(stats::dnorm(m / sqrt(d)) %*% (g$w * f)) * sqrt(t1 / d)
}

# Probability of continuing to stage k and then Z_k > c (up) or Z_k < c (low)
gs_cross_up <- function(g, f, t0, t1, drift, c) {
  d <- t1 - t0
  sum(g$w * f * stats::pnorm((g$z * sqrt(t0) + drift * d - c * sqrt(t1)) / sqrt(d)))
}
gs_cross_low <- function(g, f, t0, t1, drift, c) {
  if (!is.finite(c)) return(0)
  d <- t1 - t0
  sum(g$w * f * stats::pnorm((c * sqrt(t1) - g$z * sqrt(t0) - drift * d) / sqrt(d)))
}

# Efficacy bounds for the spending function; futility bounds (z) are non-binding unless binding = TRUE
gs_bounds <- function(t, alpha, type = "obf", gamma = -4, lower = NULL, binding = FALSE, n = 401) {
  K <- length(t)
  a <- diff(c(0, spend_alpha(t, alpha, type, gamma)))
  low <- c(if (is.null(lower)) rep(-Inf, K - 1) else lower, -Inf)
  used <- if (binding) low else rep(-Inf, K)
  upper <- numeric(K)
  upper[1] <- stats::qnorm(1 - a[1])
  if (K > 1) {
    g <- simpson_grid(max(used[1], -8), upper[1], n)
    f <- stats::dnorm(g$z)
    for (k in 2:K) {
      upper[k] <- stats::uniroot(function(c) gs_cross_up(g, f, t[k - 1], t[k], 0, c) - a[k], c(-8, 12), tol = 1e-10)$root
      if (k < K) {
        gn <- simpson_grid(max(used[k], -8), upper[k], n)
        f <- gs_next_density(g, f, t[k - 1], t[k], 0, gn$z)
        g <- gn
      }
    }
  }
  list(t = t, upper = upper, lower = low, spent = cumsum(a))
}

# Probabilities of crossing each bound, power and expected information (share of the maximum)
gs_probabilities <- function(b, drift, n = 401) {
  t <- b$t; K <- length(t); up <- b$upper; lo <- b$lower
  p_up <- p_lo <- numeric(K)
  p_up[1] <- 1 - stats::pnorm(up[1] - drift * sqrt(t[1]))
  p_lo[1] <- if (K > 1) stats::pnorm(lo[1] - drift * sqrt(t[1])) else 0
  if (K > 1) {
    g <- simpson_grid(max(lo[1], -8 + drift * sqrt(t[1])), up[1], n)
    f <- stats::dnorm(g$z - drift * sqrt(t[1]))
    for (k in 2:K) {
      p_up[k] <- gs_cross_up(g, f, t[k - 1], t[k], drift, up[k])
      if (k < K) {
        p_lo[k] <- gs_cross_low(g, f, t[k - 1], t[k], drift, lo[k])
        gn <- simpson_grid(max(lo[k], -8 + drift * sqrt(t[k])), up[k], n)
        f <- gs_next_density(g, f, t[k - 1], t[k], drift, gn$z)
        g <- gn
      }
    }
  }
  stop <- p_up + p_lo
  stop[K] <- 1 - sum(stop[-K])
  list(efficacy = p_up, futility = p_lo, reject = sum(p_up), expected = sum(t * stop))
}

# Drift (expected z at the end) for the power
gs_drift <- function(b, power) {
  stats::uniroot(function(d) gs_probabilities(b, d)$reject - power, c(0, 12), tol = 1e-10)$root
}

combine_z <- function(z1, z2, t1) sqrt(t1) * z1 + sqrt(1 - t1) * z2

# Probability for effect theta of a result at least as extreme as the one observed
# (stagewise ordering), with the actual information of the second stage
stagewise_tail <- function(design, theta, stage, z, i1, i2, n = 801) {
  c1 <- design$upper[1]; t1 <- design$t[1]
  m1 <- theta * sqrt(i1)
  if (stage == 1) return(1 - stats::pnorm(z - m1))
  g <- simpson_grid(-10 + m1, c1, n)
  p2 <- 1 - stats::pnorm((z - sqrt(t1) * g$z) / sqrt(1 - t1) - theta * sqrt(i2))
  (1 - stats::pnorm(c1 - m1)) + sum(g$w * stats::dnorm(g$z - m1) * p2)
}

# Information of the second stage that gives conditional power cp at effect theta;
# 0 if no more is needed, Inf if the target cannot be reached
info_for_cp <- function(design, z1, theta, cp) {
  t1 <- design$t[1]
  a <- (design$upper[2] - sqrt(t1) * z1) / sqrt(1 - t1) + stats::qnorm(cp)
  ifelse(a <= 0, 0, ifelse(theta > 0, (a / pmax(theta, 1e-12))^2, Inf))
}

# "a", "a and b", "a, b and c"
paste_and <- function(x) {
  if (length(x) < 2) return(paste(x))
  paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])
}

# Sentences on the interim analyses, after the number for a single analysis
interim_text <- function(n, count) {
  d <- n$interim
  K <- length(d$t)
  known <- !is.na(d$inflation) && !is.na(n$evaluable)
  shares <- if (anyNA(d$t)) "[share]" else paste_and(short_pct(d$t[-K]))
  spending <- switch(d$spending, obf = "of the O'Brien-Fleming type", pocock = "of the Pocock type",
                     hsd = paste0("of Hwang, Shih and DeCani with \u03b3 = ", minus(format(d$gamma))))
  looks <- if (K == 2) "one interim analysis" else paste(K - 1, "interim analyses")
  bounds <- if (!known) "[bounds]" else paste0(
    "z = ", paste_and(fmt_num(d$upper, 3)), if (K == 2) " at the interim and the final analysis" else
      paste0(" at the ", K, " analyses"), " (one-sided p-values of ", paste_and(fmt_num(1 - stats::pnorm(d$upper), 4)), ")")
  text <- paste0(
    "The trial has ", looks, ", when ", shares, " of the participants have a value of the primary endpoint. ",
    "At each analysis it stops for efficacy if the z statistic of the comparison reaches a bound from an alpha-spending ",
    "function ", spending, " at the one-sided level of ", short_pct(d$alpha), ": ", bounds, ".")
  fut <- d$futility
  if (any(is.finite(fut)) || anyNA(fut)) {
    value <- if (anyNA(fut)) "[value]" else if (length(unique(fut)) == 1) minus(format(fut[1])) else paste_and(minus(format(fut)))
    text <- paste0(text, " It stops for futility if the z statistic at ", if (K == 2) "the interim analysis" else "an interim analysis",
                   " is below ", value, ". This bound is non-binding: the efficacy bounds are computed without it, so the trial may ",
                   "continue against it without raising the type I error; the power takes it into account.")
  }
  first <- if (known) paste_and(n$looks_per_arm[-K]) else "[number]"
  text <- paste0(text, " The trial therefore needs ", if (known) fmt_num(d$inflation, 3) else "[number]",
                 " times the number of a single analysis: ", count(n$per_arm), " evaluable participants per arm, ", first,
                 if (K == 2) " of them at the interim analysis." else " of them at the interim analyses.")
  if (known) {
    stop1 <- sum(d$h1$efficacy[-K])
    text <- paste0(text, " If the assumed effect is true, the trial stops early for efficacy with a probability of ",
                   short_pct(stop1), if (d$type == "adaptive") " and, if the size is not changed," else ",",
                   " the expected number is ", fmt_num(n$expected_per_arm[["h1"]], 0), " per arm; without an effect it is ",
                   fmt_num(n$expected_per_arm[["h0"]], 0), " per arm.")
  }
  if (d$type == "adaptive") {
    cp <- if (is.na(d$conditional_power)) "[percentage]" else short_pct(d$conditional_power)
    from <- if (is.na(d$promising)) "is at least [percentage] but below " else if (d$promising > 0) paste0("is at least ", short_pct(d$promising), " but below ") else "is below "
    text <- paste0(text, " At the interim analysis the second stage can be enlarged: if the conditional power, computed with the ",
                   "observed effect, ", from, cp, ", the second stage gets the size that gives a conditional power of ", cp,
                   ", up to ", if (is.na(d$max_increase)) "[number]" else format(d$max_increase), " times its planned size, so that ",
                   "the trial has at most ", count(n$largest_per_arm), " evaluable participants per arm. The z statistics of the two ",
                   "stages are combined with weights fixed before the start (inverse normal method), so the type I error holds ",
                   "whatever the size of the second stage.")
  }
  text
}
