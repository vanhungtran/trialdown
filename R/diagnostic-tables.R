#' Tables of a diagnostic accuracy study
#'
#' `tlf_accuracy()` gives the sensitivity, specificity, predictive values and likelihood
#' ratios of each index test with their confidence intervals ([accuracy()]). `tlf_cross()`
#' cross-tabulates the results of each index test against those of the reference standard,
#' as STARD 2015 asks for in item 23, indeterminate results and missing results included.
#' `tlf_paired()` compares two index tests in the same participants ([paired_accuracy()]).
#' Without data they give the shells.
#'
#' @param data Data frame with one row for each participant and index test, such as `adeff`
#'   of [example_trial_data()], or `NULL` for the shell.
#' @param tests Ids of the index tests in the column `test`, by default those under
#'   `index_tests:` in `study.yml`. `tlf_paired()` compares the first two.
#' @param result,reference Columns with the result of the index test and of the reference
#'   standard: `"Positive"`, `"Negative"`, another value for an indeterminate result, or
#'   missing.
#' @param test,label Columns with the id and the name of the index test.
#' @param notes More notes below the table.
#' @inheritParams accuracy
#' @inheritParams cover_page
#' @return A flextable.
#' @export
#' @examples
#' study <- list(design = "diagnostic", id = "DX-1", arms = list(list(id = "ALL", label = "All participants")),
#'               index_tests = list(list(id = "A", label = "Test A"), list(id = "B", label = "Test B")),
#'               sample_size = list(type = "accuracy", sensitivity = 0.85, specificity = 0.95,
#'                                  prevalence = 0.3, width = 0.2, dropout = 0.1))
#' tlf_accuracy(study = study)
#' d <- example_trial_data(study)
#' tlf_accuracy(d$adeff, study = study)
#' tlf_cross(d$adeff, study = study)
#' tlf_paired(d$adeff, study = study)
tlf_accuracy <- function(data = NULL, tests = NULL, result = "AVALC", reference = "REFC", test = "PARAMCD", label = "PARAM",
                         level = 0.95, indeterminate = c("exclude", "worst"), notes = NULL, study = current_study()) {
  indeterminate <- match.arg(indeterminate)
  shell <- is.null(data)
  cols <- dx_columns(data, tests, test, label, study)
  ci <- paste0(format(100 * level), "% CI")
  measures <- c("Sensitivity", "Specificity", "Positive predictive value", "Negative predictive value")
  ratios <- c("Positive likelihood ratio", "Negative likelihood ratio")
  rest <- c("Indeterminate, with the target condition", "Indeterminate, without the target condition",
            "No result of the index test")
  note <- c(paste0("n/N (%): participants with the result among those with the target condition (sensitivity), without it ",
                   "(specificity), with a positive result (positive predictive value) or with a negative result (negative ",
                   "predictive value). Score intervals (Wilson); intervals of the likelihood ratios from their logarithm. ",
                   if (indeterminate == "worst") "Indeterminate results are counted as wrong." else
                     "Indeterminate results are not in the 2 x 2 table."), notes)
  block <- function(cells_p, cells_r, cells_x) {
    rbind(do.call(rbind, lapply(seq_along(measures), function(i) {
      rbind(heading_row(measures[i], cols), table_rows(c("n/N (%)", paste0(ci, " (%)")), 1, cells_p[[i]]))
    })), do.call(rbind, lapply(seq_along(ratios), function(i) {
      rbind(heading_row(ratios[i], cols), table_rows(c("Estimate", ci), 1, cells_r[[i]]))
    })), heading_row("Not in the 2 x 2 table, n", cols), table_rows(rest, 1, cells_x))
  }
  if (shell) {
    p <- rep(list(sapply(unname(cols), function(k) c("XX/XX (XX.X)", "XX.X to XX.X"))), 4)
    r <- rep(list(sapply(unname(cols), function(k) c("X.XX", "X.XX to X.XX"))), 2)
    x <- sapply(unname(cols), function(k) rep("XX", 3))
    return(output_ft(block(p, r, x), shell_n(cols), shell = TRUE, notes = note))
  }
  need(data, c(result, reference, test))
  a <- lapply(names(cols), function(id) {
    z <- data[as.character(data[[test]]) == id, ]
    accuracy(z[[result]], z[[reference]], level, indeterminate)
  })
  named <- function(m) {
    colnames(m) <- unname(cols)
    m
  }
  p <- lapply(1:4, function(i) {
    named(sapply(a, function(x) c(frac_pct(x$n[i], x$N[i]), limits_text(100 * x$lower[i], 100 * x$upper[i]))))
  })
  r <- lapply(5:6, function(i) named(sapply(a, function(x) c(fmt_num(x$estimate[i], 2), limits_text(x$lower[i], x$upper[i], 2)))))
  x <- named(sapply(a, function(x) {
    k <- attr(x, "counts")
    as.character(c(k[["indeterminate_with"]], k[["indeterminate_without"]], k[["missing_test"]]))
  }))
  n <- vapply(a, function(x) sum(attr(x, "counts")[c("tp", "fp", "fn", "tn", "indeterminate_with", "indeterminate_without",
                                                       "missing_test")]), 1)
  output_ft(block(p, r, x), setNames(as.integer(n), unname(cols)), notes = note)
}

#' @rdname tlf_accuracy
#' @export
tlf_cross <- function(data = NULL, tests = NULL, result = "AVALC", reference = "REFC", test = "PARAMCD", label = "PARAM",
                      notes = NULL, study = current_study()) {
  shell <- is.null(data)
  cols <- dx_columns(data, tests, test, label, study)
  head <- c("Reference standard positive", "Reference standard negative", "Total")
  rows <- c("Positive", "Negative", "Indeterminate", "No result", "Total")
  note <- c("Participants without a positive or negative result of the reference standard are not in the table.", notes)
  if (shell) {
    x <- do.call(rbind, lapply(cols, function(k) {
      rbind(heading_row(k, head), table_rows(rows, 1, sapply(head, function(h) rep("XX", 5))))
    }))
    return(output_ft(x, shell_n(head), shell = TRUE, notes = note))
  }
  need(data, c(result, reference, test))
  r_all <- dx_code(data[[reference]])
  n_head <- NULL
  x <- do.call(rbind, lapply(names(cols), function(id) {
    z <- data[as.character(data[[test]]) == id, ]
    t <- dx_code(z[[result]])
    r <- dx_code(z[[reference]])
    keep <- r %in% c("pos", "neg")
    t <- t[keep]
    r <- r[keep]
    count <- function(g) {
      in_g <- if (is.null(g)) rep(TRUE, length(r)) else r == g
      c(sum(t[in_g] %in% "pos"), sum(t[in_g] %in% "neg"), sum(t[in_g] %in% "ind"), sum(is.na(t[in_g])), sum(in_g))
    }
    cells <- cbind(count("pos"), count("neg"), count(NULL))
    colnames(cells) <- head
    if (is.null(n_head)) n_head <<- setNames(as.integer(cells[5, ]), head)
    rbind(heading_row(cols[[id]], head), table_rows(rows, 1, apply(cells, 2, as.character)))
  }))
  dropped <- length(unique(data$USUBJID[!r_all %in% c("pos", "neg")]))
  if ("USUBJID" %in% names(data) && dropped > 0) {
    note[1] <- paste0(note[1], " These are ", dropped, " participant", if (dropped > 1) "s", ".")
  }
  output_ft(x, n_head, notes = note)
}

#' @rdname tlf_accuracy
#' @export
tlf_paired <- function(data = NULL, tests = NULL, result = "AVALC", reference = "REFC", test = "PARAMCD", label = "PARAM",
                       level = 0.95, notes = NULL, study = current_study()) {
  shell <- is.null(data)
  cols <- dx_columns(data, tests, test, label, study)
  if (length(cols) < 2) stop2("tlf_paired() compares two index tests; the data or study.yml name ", length(cols), ".")
  cols <- cols[1:2]
  one <- cols[[1]]
  two <- cols[[2]]
  head <- c("Sensitivity: with the target condition", "Specificity: without the target condition")
  ci <- paste0(format(100 * level), "% CI")
  rows <- c("Participants, n", "Both tests right, n (%)", paste0("Only ", one, " right, n (%)"),
            paste0("Only ", two, " right, n (%)"), "Both tests wrong, n (%)", paste0(one, ", % (", ci, ")"),
            paste0(two, ", % (", ci, ")"), paste0("Difference, percentage points (", ci, ")"), "p-value, exact McNemar test")
  note <- c(paste0("Right: a positive result in participants with the target condition, a negative one in those without it. ",
                   "Participants with an indeterminate or no result of either test or of the reference standard are not in ",
                   "the table. Score intervals (Wilson) of each test, score interval of Tango for the difference; the exact ",
                   "McNemar test is the binomial test of the participants in whom the two tests disagree."), notes)
  if (shell) {
    cells <- sapply(head, function(h) c("XX", rep("XX (XX.X)", 4), rep("XX.X (XX.X to XX.X)", 2), "XX.X (XX.X to XX.X)", "0.XXX"))
    return(output_ft(table_rows(rows, 0, cells), shell_n(head), shell = TRUE, notes = note))
  }
  need(data, c(result, reference, test, "USUBJID"))
  pick_test <- function(id) {
    z <- data[as.character(data[[test]]) == id, ]
    if (anyDuplicated(z$USUBJID)) stop2("The data have more than one row for a participant and index test ", id, ".")
    z
  }
  a <- pick_test(names(cols)[1])
  b <- pick_test(names(cols)[2])
  ids <- union(a$USUBJID, b$USUBJID)
  ra <- a[[reference]][match(ids, a$USUBJID)]
  rb <- b[[reference]][match(ids, b$USUBJID)]
  p <- paired_accuracy(a[[result]][match(ids, a$USUBJID)], b[[result]][match(ids, b$USUBJID)], ifelse(is.na(ra), rb, ra), level)
  tabs <- attr(p, "tables")
  cells <- sapply(1:2, function(i) {
    tab <- tabs[[i]]
    n <- sum(tab)
    w1 <- wilson_ci(sum(tab["right", ]), n, level)
    w2 <- wilson_ci(sum(tab[, "right"]), n, level)
    c(as.character(n), n_pct(c(tab["right", "right"], tab["right", "wrong"], tab["wrong", "right"], tab["wrong", "wrong"]), n),
      paste0(fmt_num(100 * p$estimate1[i]), " (", limits_text(100 * w1[1], 100 * w1[2]), ")"),
      paste0(fmt_num(100 * p$estimate2[i]), " (", limits_text(100 * w2[1], 100 * w2[2]), ")"),
      paste0(fmt_num(100 * p$difference[i]), " (", limits_text(100 * p$lower[i], 100 * p$upper[i]), ")"), fmt_p(p$p[i]))
  })
  colnames(cells) <- head
  output_ft(table_rows(rows, 0, cells), setNames(p$N, head), notes = note)
}

# The index tests that the columns show: id = label. With data, those found in it, in the
# order of study.yml
dx_columns <- function(data, tests, test, label, study) {
  known <- index_tests(study)
  if (is.null(data)) {
    if (!is.null(tests)) return(setNames(ifelse(tests %in% known$id, known$label[match(tests, known$id)], tests), tests))
    return(if (nrow(known)) setNames(known$label, known$id) else c(INDEX = "[Index test]"))
  }
  need(data, test)
  found <- unique(as.character(data[[test]]))
  ids <- tests %||% c(intersect(known$id, found), setdiff(found, known$id))
  missing <- setdiff(ids, found)
  if (length(missing)) stop2("The data have no rows for the index test ", paste(missing, collapse = ", "), " in ", test, ".")
  names_in_data <- if (label %in% names(data)) as.character(data[[label]][match(ids, data[[test]])]) else NA
  setNames(ifelse(ids %in% known$id, known$label[match(ids, known$id)], ifelse(is.na(names_in_data), ids, names_in_data)), ids)
}

# "52/58 (89.7)"; "-" without a denominator
frac_pct <- function(n, N, digits = 1) {
  if (is.na(N) || N == 0) return(paste0(n, "/", N, " (-)"))
  paste0(n, "/", N, " (", if (n == N) "100" else fmt_num(100 * n / N, digits), ")")
}
