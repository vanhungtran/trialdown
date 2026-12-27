# Equivalence of two arms in parallel groups: the difference of the test product and the
# control lies inside a range around 0, the equivalence range.

is_equivalence <- function(study) identical(tolower(study$comparison %||% ""), "equivalence")

# Lower and upper limit of the equivalence range, from `margin` under `sample_size:`. One
# number m gives -m to m; two numbers [lower, upper] give a range that is not symmetric. For
# a binary endpoint "10%" is 10 percentage points and 0.1 the same as a proportion. NA while
# the margin is open.
equivalence_limits <- function(study) {
  v <- unlist(study$sample_size$margin)
  if (is_blank(v) || is_placeholder(v)) return(c(NA_real_, NA_real_))
  text <- trimws(as.character(v))
  x <- suppressWarnings(as.numeric(sub("%$", "", text)))
  if (anyNA(x) || !length(x) %in% 1:2) {
    stop2("the margin of an equivalence trial is one number, for the range -margin to margin, or two numbers [lower, upper]")
  }
  x <- ifelse(grepl("%$", text), x / 100, x)
  lim <- if (length(x) == 1) c(-abs(x), abs(x)) else sort(x)
  if (lim[1] >= 0 || lim[2] <= 0) stop2("the equivalence range ", format(lim[1]), " to ", format(lim[2]), " has to contain 0")
  lim
}

# The range with its unit: "-15 to 15 points", "-10 to 10 percentage points"
equivalence_label <- function(study) {
  lim <- equivalence_limits(study)
  if (anyNA(lim)) return("[equivalence range]")
  s <- study$sample_size
  binary <- tolower(s$type %||% primary_type(study)) == "binary"
  f <- function(x) minus(format(if (binary) 100 * x else x, drop0trailing = TRUE, trim = TRUE))
  unit <- if (binary) " percentage points" else if (is_blank(s$unit)) "" else paste0(" ", s$unit)
  paste0(f(lim[1]), " to ", f(lim[2]), unit)
}

# Exact power of two one-sided t-tests. Both reject when the estimate, in units of its standard
# error, lies between lo + t S and hi - t S, where S^2 is chi^2 with df degrees of freedom over df
# and t the critical value of each test.
tost_power <- function(lo, hi, df, alpha) {
  crit <- stats::qt(1 - alpha, df)
  top <- (hi - lo) / (2 * crit)
  if (top <= 0) return(0)
  f <- function(x) {
    s <- sqrt(x / df)
    pmax(0, stats::pnorm(hi - crit * s) - stats::pnorm(lo + crit * s)) * stats::dchisq(x, df)
  }
  stats::integrate(f, 0, df * top^2, rel.tol = 1e-10, abs.tol = 0, subdivisions = 500L)$value
}

# Power of an equivalence trial with n evaluable participants per arm: exact with the t
# distribution for a continuous endpoint, with the normal approximation for two proportions
equivalence_power <- function(n, type, a, lim) {
  if (type == "continuous") {
    se <- a$sd * sqrt(2 / n)
    return(tost_power((lim[1] - a$delta) / se, (lim[2] - a$delta) / se, 2 * n - 2, a$alpha))
  }
  d <- a$p_test - a$p_control
  se <- sqrt((a$p_test * (1 - a$p_test) + a$p_control * (1 - a$p_control)) / n)
  z <- stats::qnorm(1 - a$alpha)
  max(0, stats::pnorm((lim[2] - d) / se - z) - stats::pnorm((lim[1] - d) / se + z))
}

# Sample size of an equivalence trial of two arms in parallel groups: the smallest number per
# arm that reaches the power
equivalence_sample_size <- function(study, num, empty, type, k, cluster, crossover, interim) {
  if (!type %in% c("continuous", "binary") || crossover || cluster || !is.null(interim) || k != 2 || is_factorial(study)) {
    stop2("an equivalence trial is covered for two arms in parallel groups with a continuous or binary endpoint; use type: none")
  }
  a <- list(alpha = num("alpha", 0.025), power = num("power"), sides = 2, dropout = num("dropout", 0),
            delta = num("delta", 0), sd = num("sd"), p_control = num("p_control"), p_test = num("p_test"))
  lim <- equivalence_limits(study)
  out <- c(empty, a, list(inferiority = FALSE, equivalence = TRUE, lower = lim[1], upper = lim[2], reached = NA_real_))
  needed <- c("alpha", "power", "dropout", if (type == "continuous") c("delta", "sd") else c("p_control", "p_test"))
  if (anyNA(unlist(a[needed])) || anyNA(lim)) return(out)
  for (f in c("power", "alpha", if (type == "binary") c("p_control", "p_test"))) {
    if (a[[f]] <= 0 || a[[f]] >= 1) stop2(f, " is a proportion between 0 and 1")
  }
  if (a$alpha >= 0.5) stop2("alpha is the level of each one-sided test, for example 0.025")
  if (a$dropout < 0 || a$dropout >= 1) stop2("dropout is a proportion below 1")
  if (type == "continuous" && a$sd <= 0) stop2("sd is above 0")
  assumed <- if (type == "continuous") a$delta else a$p_test - a$p_control
  if (assumed <= lim[1] || assumed >= lim[2]) {
    stop2("the assumed difference of ", format(assumed), " lies outside the equivalence range")
  }
  power <- function(n) equivalence_power(n, type, a, lim)
  hi <- 2L
  while (power(hi) < a$power) {
    hi <- hi * 2L
    if (hi > 1e6) stop2("more than a million participants per arm would be needed")
  }
  lo <- max(2L, hi %/% 2L)
  while (lo < hi) {
    mid <- (lo + hi) %/% 2L
    if (power(mid) >= a$power) hi <- mid else lo <- mid + 1L
  }
  out$per_arm <- hi
  out$reached <- power(hi)
  out$evaluable <- hi * k
  out$randomised <- as.integer(ceiling(hi / (1 - a$dropout) - 1e-9) * k)
  out
}

# The sentence of the sample size on the test, the range and the assumptions
equivalence_size_text <- function(study, n, raw, show, who) {
  s <- study$sample_size
  unit <- if (is_blank(s$unit)) "" else paste0(" ", s$unit)
  level <- if (is.na(n$alpha)) "[95%]" else short_pct(1 - 2 * n$alpha)
  usual <- function(f, value) if (is_blank(s[[f]])) value else raw(f, value)
  assumed <- if (n$type == "continuous") {
    paste0("the true difference is ", minus(usual("delta", "0")), unit, " and the standard deviation is ", raw("sd", "SD"), unit)
  } else {
    paste0("the true proportions are ", show("p_test", "proportion"), " under the test product and ",
           show("p_control", "proportion"), " under the control")
  }
  paste0("With ", who, ", two one-sided tests, each at the ", show("alpha", "2.5%"), " level, have ", show("power", "power"),
         " power to show that the two-sided ", level, " confidence interval of the difference lies inside the equivalence range of ",
         equivalence_label(study), " if ", assumed, ". The power is calculated ",
         if (n$type == "continuous") "exactly with the t distribution." else "with the normal approximation.")
}

#' Hypotheses and decision rule of an equivalence trial
#'
#' Two sentences for the protocol and the analysis plan, from `margin` and `alpha` under
#' `sample_size:` in `study.yml`. One number as margin gives the equivalence range from
#' minus to plus that number, two numbers a range that is not symmetric. `alpha` is the
#' level of each of the two one-sided tests: 0.025 gives a two-sided 95% confidence
#' interval, 0.05 a 90% interval.
#'
#' @inheritParams cover_page
#' @return A character string.
#' @seealso [sample_size()], [noninferiority_text()]
#' @export
#' @examples
#' study <- read_study(example_study())
#' study$comparison <- "equivalence"
#' study$sample_size$margin <- 2
#' equivalence_text(study)
equivalence_text <- function(study = current_study()) {
  type <- primary_type(study)
  effect <- if (type == "binary") "\\pi_T - \\pi_C" else "\\mu_T - \\mu_C"
  a <- as.character(study$sample_size$alpha %||% "0.025")
  alpha <- suppressWarnings(as.numeric(sub("%$", "", a)) / if (grepl("%$", a)) 100 else 1)
  if (is.na(alpha)) alpha <- 0.025
  paste0(
    "The null hypothesis $H_0: ", effect, " \\leq \\Delta_L$ or $", effect, " \\geq \\Delta_U$ is tested against the alternative $H_1: \\Delta_L < ",
    effect, " < \\Delta_U$, where $\\Delta_L$ to $\\Delta_U$ is the equivalence range of ", equivalence_label(study),
    ". The test product is equivalent to the control if the two-sided ", short_pct(1 - 2 * alpha),
    " confidence interval of the difference (test product minus control) lies entirely inside this range, ",
    "the same decision as two one-sided tests, each at the level of ", short_pct(alpha), "."
  )
}
