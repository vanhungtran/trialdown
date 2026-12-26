# Factorial trials. Each arm is a combination of two treatments, each given against its
# own control. study.yml lists the two treatments under factors: and says for each arm
# which of them it receives:
#
#   factors:
#     - id: CREAM                # name of the column in the data, see factorial_data()
#       label: Product Z cream
#       control: Vehicle cream
#     - id: TABLET
#       label: Product V tablets
#       control: Placebo tablets
#   arms:
#     - id: A
#       label: Vehicle and placebo
#       receives: []
#       control: true
#     - id: B
#       label: Cream
#       receives: [CREAM]
#     ...

is_factorial <- function(study) length(study$factors) > 0

# The two treatments, each a list with id, label and control
study_factors <- function(study = current_study()) {
  f <- study$factors
  if (length(f) != 2) stop2("factors: holds the two treatments of a factorial trial, each with id, label and control.")
  out <- lapply(f, function(x) {
    if (!is.list(x)) stop2("factors: each treatment has id, label and control.")
    for (k in c("id", "label", "control")) if (is_blank(x[[k]])) stop2("factors: each treatment needs ", k, ".")
    list(id = as.character(x$id), label = as.character(x$label), control = as.character(x$control))
  })
  ids <- vapply(out, `[[`, "", "id")
  if (ids[1] == ids[2]) stop2("factors: the two treatments need different ids.")
  bad <- ids[make.names(ids) != ids]
  if (length(bad)) stop2("factors: the id of a treatment is the name of a column, such as CREAM, not '", bad[1], "'.")
  out
}

# Which treatments each arm receives: a logical matrix, one row per arm
arm_receives <- function(study = current_study()) {
  ids <- vapply(study_factors(study), `[[`, "", "id")
  m <- matrix(FALSE, length(study$arms), 2, dimnames = list(arm_labels(study), ids))
  for (i in seq_along(study$arms)) {
    got <- as.character(unlist(study$arms[[i]]$receives))
    bad <- setdiff(got, ids)
    if (length(bad)) {
      stop2("arms: ", rownames(m)[i], " receives ", paste(bad, collapse = ", "), ", which is not an id under factors:.")
    }
    m[i, ] <- ids %in% got
  }
  m
}

# What check_study() reports about the factors and arms of a factorial trial
factorial_problems <- function(study) {
  m <- tryCatch(arm_receives(study), error = conditionMessage)
  if (is.character(m)) return(sub("^(factors|arms): ", "", m))
  if (nrow(m) != 4) return("a factorial trial has four arms, one for each combination of the two treatments")
  code <- m[, 1] + 2 * m[, 2]
  if (!setequal(code, 0:3) || anyDuplicated(code)) {
    return("the four arms receive neither treatment, the first, the second and both, each combination once (receives:)")
  }
  if (!identical(control_arm(study), rownames(m)[code == 0])) {
    return("the arm that receives neither treatment is the control: give it control: true")
  }
  character()
}

#' Columns of the treatments of a factorial trial
#'
#' In a factorial trial each arm is a combination of two treatments, each given against
#' its own control. `factorial_data()` adds one column for each treatment under
#' `factors:` in `study.yml`, named by its `id`: a factor whose levels are the labels of
#' its control and of the treatment. These are the factors of the model of
#' [factorial_effects()].
#'
#' @param data Data frame with one row per participant or per record.
#' @param arm Name of the column with the arm, whose values are the labels of `arms:`.
#' @inheritParams cover_page
#' @return `data` with the two columns.
#' @export
#' @examples
#' study <- read_study(example_study("factorial"))
#' d <- example_trial_data(study)$adeff
#' d <- factorial_data(d[d$AVISIT == "Week 12", ])
#' table(d$TRTP, d$CREAM)
factorial_data <- function(data, arm = "TRTP", study = current_study()) {
  need(data, arm)
  f <- study_factors(study)
  gets <- arm_receives(study)
  arms <- as.character(data[[arm]])
  where <- match(arms, rownames(gets))
  bad <- unique(arms[is.na(where) & !is.na(arms)])
  if (length(bad)) stop2("Arms that are not in study.yml: ", paste(bad, collapse = ", "))
  for (j in 1:2) {
    x <- f[[j]]
    data[[x$id]] <- factor(ifelse(gets[where, j], x$label, x$control), c(x$control, x$label))
  }
  data
}

#' Effects of the treatments of a factorial trial
#'
#' The analysis of a 2 x 2 factorial trial "at the margins": each treatment is compared
#' with its control in all participants, in a model that holds both treatments, so that
#' each is adjusted for the other. The model with the interaction of the two treatments
#' adds the interaction, the effect of each treatment at each level of the other (the
#' comparisons "inside the table") and the mean of each of the four cells.
#'
#' The margins estimate the effect of a treatment averaged over the two levels of the
#' other, here with equal weight, as allocated. This is its effect in the absence of the
#' other treatment only if the two do not interact. The analysis is chosen before the
#' data are seen: choosing it after a test of the interaction is not recommended (Kahan
#' and others 2023).
#'
#' @param fit A model from [stats::lm()] that holds the two columns of
#'   [factorial_data()] as main effects, without their interaction, for example
#'   `lm(CHG ~ CREAM + TABLET + SITEID + BASE, data = d)`. Means are taken with the
#'   numeric covariates at their means and equal weights for the levels of the other
#'   factors, as in [arm_means()].
#' @param level Confidence level.
#' @inheritParams cover_page
#' @return A list with
#'   * `effects`: one row per comparison, with `type` (`"margin"`, `"interaction"` or
#'     `"within"`), `group` (the treatment, or `"Interaction"`), `label`, `factor` (the
#'     id of the treatment), `n` (participants in the comparison), `estimate`, `se`,
#'     `df`, `lower`, `upper` and `p`. A difference is the treatment minus its control;
#'     the interaction is the effect of the first treatment with the second minus its
#'     effect without it.
#'   * `margins`: the model means of each level of each treatment from `fit`.
#'   * `cells`: the model means of the four arms from the model with the interaction.
#'   * `level` and `factors`.
#' @references
#' Kahan BC, Hall SS, Beller EM, and others (2023). Reporting of factorial randomized
#' trials: extension of the CONSORT 2010 statement. *JAMA* 330, 2106-2114.
#' \doi{10.1001/jama.2023.19793}
#'
#' Kahan BC, Morris TP, Goulao B, Carpenter J (2022). Estimands for factorial trials.
#' *Statistics in Medicine* 41, 4299-4310. \doi{10.1002/sim.9510}
#'
#' Montgomery AA, Peters TJ, Little P (2003). Design, analysis and presentation of
#' factorial randomised controlled trials. *BMC Medical Research Methodology* 3, 26.
#' \doi{10.1186/1471-2288-3-26}
#' @export
#' @examples
#' study <- read_study(example_study("factorial"))
#' d <- example_trial_data(study)$adeff
#' d <- factorial_data(d[d$AVISIT == "Week 12", ])
#' fit <- lm(CHG ~ CREAM + TABLET + SITEID + BASE, data = d)
#' est <- factorial_effects(fit)
#' est$effects[c("label", "estimate", "lower", "upper", "p")]
#' tlf_factorial(est)
#' tlf_cells(est)
#' fig_factorial(est, xlab = "Difference in the change of the EASI (95% CI)")
factorial_effects <- function(fit, level = 0.95, study = current_study()) {
  if (!identical(class(fit), "lm")) stop2("factorial_effects() handles models from lm().")
  if (!is.null(fit$weights)) stop2("factorial_effects() handles models without weights.")
  f <- study_factors(study)
  ids <- vapply(f, `[[`, "", "id")
  term_labels <- attr(stats::terms(fit), "term.labels")
  if (!all(ids %in% term_labels)) {
    stop2("The model needs both treatments as terms, ", paste(ids, collapse = " and "), "; see factorial_data().")
  }
  if (any(grepl(":", term_labels) & grepl(ids[1], term_labels, fixed = TRUE) & grepl(ids[2], term_labels, fixed = TRUE))) {
    stop2("Fit the model without the interaction of the treatments: factorial_effects() adds it.")
  }
  data <- stats::model.frame(fit)
  for (x in f) {
    if (!is.factor(data[[x$id]]) || !identical(levels(data[[x$id]]), c(x$control, x$label))) {
      stop2("'", x$id, "' needs the levels '", x$control, "' and '", x$label, "': make it with factorial_data().")
    }
  }
  # Margins: each treatment against its control, adjusted for the other
  margin <- lapply(f, function(x) arm_means(fit, x$id, control = x$control, level = level))
  # The model with the interaction gives the cells
  both <- stats::lm(stats::update(stats::formula(fit), stats::as.formula(paste(". ~ . +", ids[1], ":", ids[2]))), data = data)
  beta <- stats::coef(both)
  if (anyNA(beta)) stop2("The model with the interaction has coefficients that cannot be estimated: an arm without values?")
  V <- stats::vcov(both)
  df <- both$df.residual
  tt <- stats::delete.response(stats::terms(both))
  vars <- all.vars(tt)
  levels_of <- function(v) {
    x <- data[[v]]
    if (is.numeric(x)) mean(x) else if (is.factor(x)) levels(droplevels(x)) else sort(unique(as.character(x)))
  }
  lev <- stats::setNames(lapply(vars, levels_of), vars)
  grid <- expand.grid(lev, stringsAsFactors = FALSE)
  for (v in names(Filter(is.character, lev))) grid[[v]] <- factor(grid[[v]], lev[[v]])
  X <- stats::model.matrix(tt, grid, contrasts.arg = if (length(both$contrasts)) both$contrasts)
  if (!identical(colnames(X), names(beta))) stop2("The model matrix could not be rebuilt from the model.")
  cell <- function(a, b) colMeans(X[grid[[ids[1]]] == a & grid[[ids[2]]] == b, , drop = FALSE])
  one <- c(f[[1]]$control, f[[1]]$label)
  two <- c(f[[2]]$control, f[[2]]$label)
  L <- rbind(cell(one[1], two[1]), cell(one[2], two[1]), cell(one[1], two[2]), cell(one[2], two[2]))
  estimate <- function(L) {
    est <- drop(L %*% beta)
    se <- sqrt(rowSums((L %*% V) * L))
    half <- stats::qt(1 - (1 - level) / 2, df) * se
    data.frame(estimate = est, se = se, df = df, lower = est - half, upper = est + half,
               p = 2 * stats::pt(-abs(est / se), df), row.names = NULL)
  }
  n <- as.vector(table(factor(as.character(data[[ids[1]]]), one), factor(as.character(data[[ids[2]]]), two)))
  gets <- arm_receives(study)
  arm <- rownames(gets)[match(c(0, 1, 2, 3), gets[, 1] + 2 * gets[, 2])]
  m <- estimate(L)
  cells <- data.frame(arm = arm, first = one[c(1, 2, 1, 2)], second = two[c(1, 1, 2, 2)], n = n,
                      mean = m$estimate, m[c("se", "df", "lower", "upper")])
  names(cells)[2:3] <- ids
  D <- rbind(L[2, ] - L[1, ], L[4, ] - L[3, ], L[3, ] - L[1, ], L[4, ] - L[2, ], L[4, ] - L[3, ] - L[2, ] + L[1, ])
  inside <- estimate(D)
  with_text <- function(x) paste("With", x)
  effects <- rbind(
    data.frame(type = "margin", group = f[[1]]$label, label = "All participants", factor = ids[1], n = sum(n),
               margin[[1]]$contrasts[c("estimate", "se", "df", "lower", "upper", "p")]),
    data.frame(type = "within", group = f[[1]]$label, label = with_text(c(in_text(two[1]), two[2])), factor = ids[1],
               n = c(n[1] + n[2], n[3] + n[4]), inside[1:2, ]),
    data.frame(type = "margin", group = f[[2]]$label, label = "All participants", factor = ids[2], n = sum(n),
               margin[[2]]$contrasts[c("estimate", "se", "df", "lower", "upper", "p")]),
    data.frame(type = "within", group = f[[2]]$label, label = with_text(c(in_text(one[1]), one[2])), factor = ids[2],
               n = c(n[1] + n[3], n[2] + n[4]), inside[3:4, ]),
    data.frame(type = "interaction", group = "Interaction",
               label = paste("Effect of", f[[1]]$label, "with", two[2], "minus that with", in_text(two[1])),
               factor = paste(ids, collapse = ":"), n = sum(n), inside[5, ]))
  rownames(effects) <- NULL
  margins <- do.call(rbind, lapply(1:2, function(j) {
    x <- margin[[j]]$means
    data.frame(factor = ids[j], level = x$arm, x[c("n", "mean", "se", "df", "lower", "upper")])
  }))
  list(effects = effects, margins = margins, cells = cells, level = level, factors = f)
}

#' Tables and figure of a factorial trial
#'
#' `tlf_factorial()` gives the comparisons of a 2 x 2 factorial trial: each treatment
#' against its control in all participants (the margins), the interaction, and each
#' treatment at each level of the other. `tlf_cells()` gives the model means of the four
#' arms with those of the margins. `fig_factorial()` shows the effect of each treatment
#' in all participants beside its effects at the two levels of the other, as a forest
#' plot. Without data they give the shells of the analysis plan.
#'
#' @param x Result of [factorial_effects()], or `NULL` for the shell.
#' @param digits Decimal places.
#' @param notes Footnotes, for example the model.
#' @inheritParams cover_page
#' @return A flextable; `fig_factorial()` a ggplot.
#' @export
#' @examples
#' read_study(example_study("factorial"))
#' tlf_factorial(notes = "Analysis of covariance with both treatments, centre and baseline EASI.")
#' tlf_cells()
#' fig_factorial()
tlf_factorial <- function(x = NULL, digits = 2, notes = NULL, study = current_study()) {
  shell <- is.null(x)
  f <- if (shell) study_factors(study) else x$factors
  level <- if (shell) 0.95 else x$level
  ci <- paste0(format(100 * level), "% confidence interval")
  columns <- c("n", "Difference", ci, "p-value")
  e <- if (shell) shell_effects(f) else x$effects
  cells <- if (shell) {
    v <- xx(digits)
    data.frame(n = "XX", estimate = v, interval = paste(v, "to", v), p = "0.XXX")
  } else {
    data.frame(n = as.character(e$n), estimate = fmt_num(e$estimate, digits),
               interval = paste(fmt_num(e$lower, digits), "to", fmt_num(e$upper, digits)), p = fmt_p(e$p))
  }
  names(cells) <- columns
  cells <- cells[rep_len(seq_len(nrow(cells)), nrow(e)), , drop = FALSE]
  part <- function(rows, heading) rbind(heading_row(heading, columns), table_rows(e$label[rows], 1, cells[rows, , drop = FALSE]))
  g <- e$group
  x <- rbind(
    part(which(g == f[[1]]$label), paste(f[[1]]$label, "minus", in_text(f[[1]]$control))),
    part(which(g == f[[2]]$label), paste(f[[2]]$label, "minus", in_text(f[[2]]$control))),
    part(which(g == "Interaction"), "Interaction"))
  rownames(x) <- NULL
  output_ft(x, shell = shell, notes = c(notes,
    paste0("All participants: each treatment against its control in all participants, adjusted for the other treatment ",
           "(the margins of the 2 x 2 table; primary analysis). With ...: the comparison within one level of the other ",
           "treatment, from the model with the interaction."),
    paste0("Interaction: the effect of ", f[[1]]$label, " with ", f[[2]]$label, " minus its effect with ",
           in_text(f[[2]]$control), "; the same as the effect of ", f[[2]]$label, " with ", f[[1]]$label,
           " minus its effect with ", in_text(f[[1]]$control), ".")))
}

# The rows of tlf_factorial() and fig_factorial() before there are data
shell_effects <- function(f) {
  one <- c(f[[1]]$control, f[[1]]$label)
  two <- c(f[[2]]$control, f[[2]]$label)
  data.frame(group = c(rep(f[[1]]$label, 3), rep(f[[2]]$label, 3), "Interaction"),
             label = c("All participants", paste("With", c(in_text(two[1]), two[2])),
                       "All participants", paste("With", c(in_text(one[1]), one[2])),
                       paste("Effect of", f[[1]]$label, "with", two[2], "minus that with", in_text(two[1]))),
             type = c("margin", "within", "within", "margin", "within", "within", "interaction"))
}

#' @rdname tlf_factorial
#' @export
tlf_cells <- function(x = NULL, digits = 2, notes = NULL, study = current_study()) {
  shell <- is.null(x)
  f <- if (shell) study_factors(study) else x$factors
  level <- if (shell) 0.95 else x$level
  one <- c(f[[1]]$control, f[[1]]$label)
  two <- c(f[[2]]$control, f[[2]]$label)
  columns <- c(one, "Both levels")
  labels <- c("n", "Model mean (standard error)", paste0(format(100 * level), "% confidence interval"))
  v <- xx(digits)
  show <- function(r) {
    if (shell) return(c("XX", paste0(v, " (", v, ")"), paste(v, "to", v)))
    if (!nrow(r)) return(rep("", 3))
    c(as.character(r$n), paste0(fmt_num(r$mean, digits), " (", fmt_num(r$se, digits), ")"),
      paste(fmt_num(r$lower, digits), "to", fmt_num(r$upper, digits)))
  }
  pick <- function(a, b) if (shell) NULL else x$cells[x$cells[[f[[1]]$id]] == a & x$cells[[f[[2]]$id]] == b, ]
  side <- function(j, l) if (shell) NULL else x$margins[x$margins$factor == f[[j]]$id & x$margins$level == l, ]
  block <- function(b) {
    cells <- cbind(show(pick(one[1], b)), show(pick(one[2], b)), show(side(2, b)))
    colnames(cells) <- columns
    rbind(heading_row(b, columns), table_rows(labels, 1, cells))
  }
  last <- cbind(show(side(1, one[1])), show(side(1, one[2])), rep("", 3))
  colnames(last) <- columns
  x <- rbind(block(two[1]), block(two[2]), rbind(heading_row("Both levels", columns), table_rows(labels, 1, last)))
  rownames(x) <- NULL
  output_ft(x, shell = shell, notes = c(notes,
    paste0("Columns: ", f[[1]]$label, " or ", in_text(f[[1]]$control), "; headings: ", f[[2]]$label, " or ",
           in_text(f[[2]]$control), ". Cells: model with the interaction of the treatments. Both levels: the primary ",
           "model, in which each treatment is adjusted for the other.")))
}

#' @rdname tlf_factorial
#' @param xlab Axis title.
#' @param favours Two texts for the left and the right of the reference line, see
#'   [fig_forest()].
#' @export
fig_factorial <- function(x = NULL, xlab = "Difference between treatments (95% CI)", favours = NULL, digits = 2,
                          study = current_study()) {
  if (is.null(x)) {
    e <- shell_effects(study_factors(study))
    e <- e[e$type != "interaction", ]
    labels <- split(e$label, factor(e$group, unique(e$group)))
    return(fig_forest(xlab = xlab, favours = favours, digits = digits, shell_labels = labels,
                      heads = c("Comparison", "Difference (95% CI)"), study = study))
  }
  e <- x$effects[x$effects$type != "interaction", ]
  fig_forest(e, group = "group", xlab = xlab, favours = favours, digits = digits,
             heads = c("Comparison", "Difference (95% CI)"), study = study)
}

# Sample size of a 2 x 2 factorial trial, one calculation for each treatment against its
# control at the margins, taking the larger (no interaction assumed)
factorial_sample_size <- function(study, s, num, out, type, k, inferiority, cluster, crossover) {
  if (type != "continuous" || inferiority || cluster || crossover) {
    stop2("a factorial trial is covered for parallel groups, a test of superiority and type: continuous; use type: none")
  }
  if (k != 4) stop2("a factorial trial has four arms under arms:")
  a <- list(alpha = num("alpha", 0.05), power = num("power"), sides = num("sides", 2), dropout = num("dropout", 0), sd = num("sd"))
  delta <- s$delta
  deltas <- if (is_blank(delta) || any(vapply(delta, is_placeholder, NA))) rep(NA_real_, 2) else {
    v <- suppressWarnings(as.numeric(unlist(delta)))
    if (anyNA(v)) stop2("'delta' is not a list of numbers: ", paste(unlist(delta), collapse = ", "))
    if (length(v) != 2) stop2("give delta for each of the 2 treatments, in the order of factors: for example [4, 2]")
    v
  }
  out <- c(out, a, list(delta = deltas, inferiority = FALSE, factorial = TRUE))
  if (anyNA(c(unlist(a), deltas))) return(out)
  check_assumptions(a, "continuous", FALSE, FALSE)
  if (any(deltas == 0)) stop2("delta is the difference to detect for each treatment, not 0")
  alternative <- if (a$sides == 2) "two.sided" else "one.sided"
  whole <- function(x) as.integer(ceiling(x - 1e-6))
  # Participants per level of a treatment, for each treatment
  group <- vapply(abs(deltas), function(d) stats::power.t.test(delta = d, sd = a$sd, sig.level = a$alpha, power = a$power,
                                                               alternative = alternative)$n, 0)
  out$per_group_needed <- whole(group)
  m <- whole(max(group) / 2)
  out$per_arm <- m
  out$per_group <- 2L * m
  out$evaluable <- 4L * m
  out$randomised <- as.integer(4L * whole(m / (1 - a$dropout)))
  out$power_each <- vapply(abs(deltas), function(d) stats::power.t.test(n = 2 * m, delta = d, sd = a$sd, sig.level = a$alpha,
                                                                        alternative = alternative)$power, 0)
  # The interaction contrast has twice the standard error of a margin, 2 sd / sqrt(m),
  # with the degrees of freedom of the whole trial (as power.t.test(), one tail)
  out$interaction_delta <- min(abs(deltas))
  out$interaction_level <- a$alpha * 2 / a$sides
  df <- 4 * m - 4
  crit <- stats::qt(1 - out$interaction_level / 2, df)
  out$interaction_power <- stats::pt(crit, df, ncp = out$interaction_delta / (2 * a$sd / sqrt(m)), lower.tail = FALSE)
  out
}

factorial_text <- function(study, n, show, past) {
  f <- study_factors(study)
  known <- !is.na(n$evaluable)
  count <- function(x) if (known) format(x) else "[number]"
  unit <- if (is_blank(study$sample_size$unit)) "" else paste0(" ", study$sample_size$unit)
  deltas <- if (anyNA(n$delta)) rep("[difference]", 2) else minus(format(n$delta, trim = TRUE))
  level <- if (is.na(n$alpha)) "[level]" else short_pct(n$alpha)
  sides <- if (identical(n$sides, 1)) "one-sided" else "two-sided"
  power <- if (is.na(n$power)) "[power]" else short_pct(n$power)
  sdev <- if (is.na(n$sd)) "[SD]" else format(n$sd)
  text <- paste0(
    "Each treatment is compared with its control at the margins of the 2 x 2 table: all participants who receive ",
    f[[1]]$label, " with all who receive ", in_text(f[[1]]$control), ", and all who receive ", f[[2]]$label, " with all who ",
    "receive ", in_text(f[[2]]$control), ". The number of participants is calculated for each of the two comparisons, ",
    "by a t-test at the ", sides, " level of ", level, " with a power of ", power, ", assuming that the two ",
    "treatments do not interact, and the larger number is taken. With a standard deviation of ", sdev, unit, " and ",
    "differences of ", deltas[1], unit, " for ", f[[1]]$label, " and ", deltas[2], unit, " for ", f[[2]]$label, ", the ",
    "comparisons need ", count(n$per_group_needed[1]), " and ", count(n$per_group_needed[2]), " evaluable participants ",
    "per level of the treatment. With ", count(n$per_arm), " evaluable participants in each of the 4 arms (", count(n$evaluable),
    " in all), each treatment has ", count(n$per_group), " participants against ", count(n$per_group), ", which gives powers of ",
    if (known) paste(short_pct(n$power_each[1]), "and", short_pct(n$power_each[2])) else "[power] and [power]", ". ",
    "The interaction of the treatments is estimated with twice the standard error of a main comparison: an interaction ",
    "as large as the smaller difference, ", if (known) paste0(format(n$interaction_delta), unit) else "[difference]",
    ", would be found with a probability of ", if (known) short_pct(n$interaction_power) else "[probability]",
    " at the two-sided level of ", if (known) short_pct(n$interaction_level) else "[level]",
    ". The trial is not designed to show an interaction.")
  if (is.na(n$dropout) || n$dropout > 0) {
    text <- paste0(text, " To allow for ", show("dropout", "10%"), " of participants without a value for the primary endpoint, ",
                   count(n$randomised / 4), " per arm (", count(n$randomised), " in total) ", if (past) "were" else "are",
                   " to be ", entry(study)$text, ".")
  }
  text
}
