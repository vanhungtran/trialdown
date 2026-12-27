#' Tipping point for missing values
#'
#' How much worse would the missing values under the test product have to be to
#' change the conclusion? Missing values of the endpoint are imputed from the
#' analysis model, fitted to the observed values, under the assumption that they
#' are missing at random. A shift is then added to the imputed values of all arms
#' except the control, the model is fitted to each completed data set, and the
#' results are combined by Rubin's rules with the degrees of freedom of Barnard
#' and Rubin. The imputations are the same for all shifts.
#'
#' The function covers a single value per participant analysed with
#' [stats::lm()]. Rows with a missing covariate are left out.
#'
#' @param data Data frame with one row per participant.
#' @param formula Formula of the analysis model.
#' @param arm Name of the treatment factor in the model.
#' @param control Label of the control arm.
#' @param shifts Values added to the imputed values, in the units of the
#'   endpoint. Use the sign that means worse: `0:8` if a high value is bad,
#'   `-(0:8)` if a high value is good. If the difference from the control grows with
#'   the shifts, a warning says so. In an equivalence trial a shift in either
#'   direction can change the conclusion: use shifts of both signs, for example
#'   `seq(-8, 8, 2)`, and no warning is given.
#' @param imputations Number of imputations.
#' @param level Confidence level.
#' @param seed Seed of the random numbers. The state of the generator is
#'   restored afterwards.
#' @return `tipping_point()` returns a data frame with one row per comparison and
#'   shift: `arm`, `shift`, `estimate`, `se`, `df`, `lower`, `upper`, `p`. The
#'   attribute `missing` holds the number of imputed values per arm.
#'   `tlf_tipping()` prints it as a flextable.
#' @references
#' Rubin DB (1987) Multiple Imputation for Nonresponse in Surveys. Wiley.
#'
#' Barnard J, Rubin DB (1999) Small-sample degrees of freedom with multiple
#' imputation. Biometrika 86, 948-955.
#' @export
#' @examples
#' study <- read_study(example_study())
#' d <- example_trial_data(study)$adeff
#' d <- d[d$AVISIT == "Week 12", ]
#' d$TRTP <- factor(d$TRTP, c("Product X", "Vehicle"))
#' x <- tipping_point(d, CHG ~ TRTP + BASE, shifts = c(0, 4, 8), imputations = 20)
#' x
#' tlf_tipping(x)
tipping_point <- function(data, formula, arm = "TRTP", control = control_arm(),
                          shifts = 0:5, imputations = 50, level = 0.95, seed = 1) {
  if (exists(".Random.seed", globalenv(), inherits = FALSE)) {
    old <- get(".Random.seed", globalenv())
    on.exit(assign(".Random.seed", old, globalenv()))
  } else {
    on.exit(rm(".Random.seed", envir = globalenv()))
  }
  set.seed(seed)
  if (imputations < 2) stop2("At least 2 imputations are needed.")

  frame <- stats::model.frame(formula, data, na.action = stats::na.pass)
  covariates <- frame[-1]
  frame <- frame[stats::complete.cases(covariates), , drop = FALSE]
  frame[] <- lapply(frame, function(v) if (is.factor(v)) droplevels(v) else if (is.character(v)) factor(v) else v)
  if (!arm %in% names(frame)) stop2("'", arm, "' is not in the formula.")
  if (!control %in% levels(frame[[arm]])) stop2("Control '", control, "' is not an arm of the data.")
  y <- frame[[1]]
  miss <- is.na(y)
  X <- model.matrix(stats::delete.response(stats::terms(frame)), frame)
  n <- nrow(X)
  k <- ncol(X)
  tested <- frame[[arm]] != control

  # Difference between each arm and the control as a combination of coefficients
  others <- setdiff(levels(frame[[arm]]), control)
  at <- function(a) {
    f <- frame
    f[[arm]] <- factor(rep(a, n), levels(frame[[arm]]))
    colMeans(model.matrix(stats::delete.response(stats::terms(frame)), f))
  }
  L <- t(vapply(others, function(a) at(a) - at(control), numeric(k)))

  # Proper imputation: draw the residual variance and the coefficients first
  qr_obs <- qr(X[!miss, , drop = FALSE])
  if (qr_obs$rank < k) stop2("The model cannot be fitted to the observed values.")
  b <- qr.coef(qr_obs, y[!miss])
  rss <- sum((y[!miss] - X[!miss, , drop = FALSE] %*% b)^2)
  df_obs <- sum(!miss) - k
  root <- t(chol(chol2inv(qr.R(qr_obs))))
  draws <- vapply(seq_len(imputations), function(i) {
    s <- sqrt(rss / stats::rchisq(1, df_obs))
    beta <- b + s * drop(root %*% rnorm(k))
    drop(X[miss, , drop = FALSE] %*% beta) + rnorm(sum(miss), 0, s)
  }, numeric(sum(miss)))
  draws <- matrix(draws, ncol = imputations)

  XtX <- chol2inv(chol(crossprod(X)))
  spread <- rowSums((L %*% XtX) * L)
  df_full <- n - k
  one_shift <- function(delta) {
    est <- matrix(NA_real_, length(others), imputations)
    var <- est
    for (i in seq_len(imputations)) {
      z <- y
      z[miss] <- draws[, i] + delta * tested[miss]
      beta <- drop(XtX %*% crossprod(X, z))
      s2 <- sum((z - drop(X %*% beta))^2) / df_full
      est[, i] <- L %*% beta
      var[, i] <- s2 * spread
    }
    m <- imputations
    q <- rowMeans(est)
    within <- rowMeans(var)
    between <- apply(est, 1, stats::var)
    total <- within + (1 + 1 / m) * between
    lambda <- (1 + 1 / m) * between / total
    df_old <- (m - 1) / pmax(lambda, 1e-12)^2
    df_seen <- (df_full + 1) / (df_full + 3) * df_full * (1 - lambda)
    df <- df_old * df_seen / (df_old + df_seen)
    half <- qt(1 - (1 - level) / 2, df) * sqrt(total)
    data.frame(arm = others, shift = delta, estimate = q, se = sqrt(total), df = df,
               lower = q - half, upper = q + half, p = 2 * stats::pt(-abs(q) / sqrt(total), df))
  }
  out <- do.call(rbind, lapply(shifts, one_shift))
  out <- out[order(match(out$arm, others), match(out$shift, shifts)), ]
  rownames(out) <- NULL
  attr(out, "missing") <- tapply(miss, frame[[arm]], sum)
  # With the wrong sign the analysis would make the test product better. Shifts
  # of both signs look in both directions, as in an equivalence trial.
  one_way <- all(shifts >= 0) || all(shifts <= 0)
  grows <- if (!one_way) logical(0) else vapply(others[attr(out, "missing")[others] > 0], function(a) {
    e <- out$estimate[out$arm == a][order(abs(shifts))]
    e[1] * e[length(e)] > 0 && abs(e[length(e)]) > abs(e[1])
  }, NA)
  if (length(grows) && all(grows)) {
    warning("The difference from the control grows with the shifts. Check that their sign means worse.", call. = FALSE)
  }
  attr(out, "imputations") <- imputations
  attr(out, "level") <- level
  out
}

#' @rdname tipping_point
#' @param x Result of `tipping_point()`.
#' @param digits Decimal places of the estimates.
#' @param margin Non-inferiority margin, or the lower and upper limit of an
#'   equivalence range. The note under the table then says at which shift the
#'   confidence interval first includes the margin instead of zero, or, for each
#'   direction of the shifts, at which shift it first reaches a limit of the range.
#' @export
tlf_tipping <- function(x, digits = 2, margin = 0) {
  need(x, c("arm", "shift", "estimate", "lower", "upper", "p"))
  level <- attr(x, "level") %||% 0.95
  several <- length(unique(x$arm)) > 1
  out <- data.frame(
    arm = x$arm,
    shift = format(x$shift, trim = TRUE),
    difference = fmt_num(x$estimate, digits),
    interval = paste(fmt_num(x$lower, digits), "to", fmt_num(x$upper, digits)),
    p = fmt_p(x$p)
  )
  if (!several) out$arm <- NULL
  out[] <- lapply(out, minus)
  ft <- flextable::flextable(out)
  ft <- flextable::set_header_labels(ft, values = list(
    arm = "Arm", shift = "Shift of the imputed values", difference = "Difference",
    interval = paste0(format(100 * level), "% confidence interval"), p = "p-value"
  ))
  ft <- trial_ft(ft, "output", widths = c(if (several) 1.4, 2, 1.2, 2, 1))
  ft <- flextable::align(ft, align = "center", part = "all")
  if (length(margin) == 2) {
    notes <- if (anyNA(margin)) "[Shifts at which the confidence interval first reaches a limit of the equivalence range]" else
      vapply(unique(x$arm), function(a) equivalence_tip(x[x$arm == a, ], margin, if (several) paste0(a, ": ") else ""), "")
  } else {
    null <- if (is.na(margin)) "the margin" else if (margin == 0) "zero" else paste("the margin of", minus(format(margin)))
    open <- x$lower <= margin & x$upper >= margin
    notes <- if (is.na(margin)) "[Shift at which the confidence interval first includes the margin]" else vapply(unique(x$arm), function(a) {
      i <- which(x$arm == a & open)
      lead <- if (several) paste0(a, ": ") else ""
      if (length(i)) paste0(lead, "The confidence interval first includes ", null, " at a shift of ", minus(format(x$shift[i[1]])), ".") else
        paste0(lead, "The confidence interval excludes ", null, " for all shifts shown.")
    }, "")
  }
  miss <- attr(x, "missing")
  if (!is.null(miss)) {
    notes <- c(paste0("Imputed values: ", paste(names(miss), miss, collapse = ", "), ". Imputations: ",
                      attr(x, "imputations"), "."), notes)
  }
  add_notes(ft, c(notes, data_note_table(FALSE)))
}

# Note under the tipping-point table of an equivalence trial: for each direction
# of the shifts, the first shift at which the interval is not inside the range
equivalence_tip <- function(x, margin, lead) {
  out <- x$lower <= margin[1] | x$upper >= margin[2]
  say <- function(keep, way) {
    s <- x$shift[keep]
    o <- out[keep][order(abs(s))]
    s <- s[order(abs(s))]
    paste0(way, if (any(o)) paste0("the confidence interval first reaches a limit of the equivalence range at a shift of ",
                                   minus(format(s[which(o)[1]]))) else
      "the confidence interval stays inside the equivalence range for all shifts shown", ".")
  }
  text <- if (all(x$shift >= 0) || all(x$shift <= 0)) say(TRUE, "") else
    paste(say(x$shift >= 0, "With positive shifts, "), say(x$shift <= 0, "with negative shifts, "))
  paste0(lead, toupper(substring(text, 1, 1)), substring(text, 2))
}
