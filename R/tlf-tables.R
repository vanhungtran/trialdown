#' Summary of participant characteristics
#'
#' Summarises any set of columns by arm: numeric columns with n, mean, standard
#' deviation, median, quartiles and range, other columns with counts and
#' percentages. Percentages refer to the participants with a value; missing
#' values are counted in a row of their own. In a table with five or more columns of
#' values, the quartiles stand in a row below the median.
#'
#' Without data the function returns the empty shell for the analysis plan. The
#' same call with data then fills it in the report. This holds for all `tlf_`
#' functions.
#'
#' @param data Data frame with one row per participant (or per participant and
#'   treatment in a cross-over trial), or `NULL` for the shell.
#' @param vars Named character vector: columns to summarise, with the row
#'   headings as names.
#' @param levels Named list with the categories of the columns that are not
#'   numeric, in the order wanted. The shell needs it to know which columns are
#'   categorical.
#' @param arm Name of the column with the arm. In a cross-over trial it can hold
#'   the treatment sequence instead, as `TRTSEQP` does; the columns are then the
#'   sequences. Rows without an arm, such as those of participants who were not
#'   randomised, are left out. The tables of events stop instead, because an
#'   event without an arm is an error in the data.
#' @param total Add a column for all participants? By default if there are several arms.
#' @param digits Named numeric vector with the decimal places of the raw values,
#'   for columns where they cannot be read from the data. The shell knows that
#'   `WEIGHTBL` and `BMIBL` have one and takes the others to be whole numbers.
#' @param notes Footnotes. By default the abbreviations are explained, and a table
#'   with categories says what its percentages refer to.
#' @inheritParams cover_page
#' @return A flextable.
#' @export
#' @examples
#' study <- read_study(example_study())
#' tlf_baseline()
#' d <- example_trial_data(study)
#' tlf_baseline(d$adsl[d$adsl$FASFL == "Y", ])
tlf_baseline <- function(data = NULL,
                         vars = c("Age (years)" = "AGE", "Sex" = "SEX", "Race" = "RACE",
                                  "Height (cm)" = "HEIGHTBL", "Weight (kg)" = "WEIGHTBL",
                                  "Body mass index (kg/m\u00b2)" = "BMIBL"),
                         levels = list(SEX = c("Female", "Male"),
                                       RACE = c("White", "Black", "Asian", "Other")),
                         arm = "TRT01P", total = length(column_labels(arm, study)) > 1, digits = NULL,
                         notes = NULL, study = current_study()) {
  shell <- is.null(data)
  arms <- column_labels(arm, study)
  if (is.null(names(vars))) names(vars) <- vars
  if (shell) {
    columns <- c(arms, if (total) "Total")
    n <- shell_n(columns)
    groups <- NULL
  } else {
    need(data, c(vars, arm))
    a <- as_arm(data[[arm]], study)
    data <- data[!is.na(a), , drop = FALSE]
    a <- droplevels(a[!is.na(a)])
    columns <- c(levels(a), if (total) "Total")
    groups <- split(seq_along(a), a)
    if (total) groups$Total <- seq_along(a)
    n <- lengths(groups)
  }
  rows <- list()
  any_category <- any_number <- FALSE
  shell_digits <- c(WEIGHTBL = 1, BMIBL = 1)
  shell_digits[names(digits)] <- unlist(digits)
  for (i in seq_along(vars)) {
    v <- vars[[i]]
    rows <- c(rows, list(heading_row(names(vars)[i], columns)))
    x <- if (shell) NULL else data[[v]]
    categorical <- if (shell) v %in% names(levels) else !is.numeric(x)
    any_category <- any_category || categorical
    any_number <- any_number || !categorical
    if (!categorical) {
      cells <- if (shell) {
        sapply(columns, function(k) describe_shell(if (v %in% names(shell_digits)) shell_digits[[v]]))
      } else {
        d <- if (v %in% names(digits)) digits[[v]] else decimals(x)
        sapply(groups, function(g) describe(x[g], d))
      }
      rows <- c(rows, list(describe_rows(cells)))
    } else {
      lev <- levels[[v]]
      if (!shell) {
        x <- if (is.factor(x)) x else as.character(x)
        found <- if (is.factor(x)) base::levels(x) else sort(unique(x[!is.na(x)]))
        lev <- c(lev, setdiff(found, lev))
        x <- as.character(x)
      }
      cells <- if (shell) sapply(columns, function(k) rep("XX (XX.X)", length(lev))) else {
        sapply(groups, function(g) {
          val <- x[g][!is.na(x[g])]
          n_pct(vapply(lev, function(l) sum(val == l), 1L), length(val))
        })
      }
      if (length(lev) == 1) cells <- matrix(cells, 1, dimnames = list(NULL, columns))
      rows <- c(rows, list(table_rows(lev, 1, cells)))
      if (!shell && anyNA(x)) {
        miss <- vapply(groups, function(g) as.character(sum(is.na(x[g]))), "")
        rows <- c(rows, list(table_rows("Missing", 1, as.list(miss))))
      }
    }
  }
  output_ft(do.call(rbind, rows), n, shell = shell, rule = if (any_number) describe_decimals, notes = notes %||% c(
    if (any_number) describe_note,
    if (any_category) "Categories: number of participants (% of participants with a value)."
  ))
}

#' Disposition and analysis sets
#'
#' `tlf_disposition()` counts participants from screening to the end of the
#' trial. `tlf_sets()` counts the participants of each analysis set, with the
#' percentage of those randomised.
#'
#' @inheritParams tlf_baseline
#' @param adsl Data frame with one row per participant, or `NULL` for the shell.
#' @param randomised,treated Columns with `"Y"` for participants who were
#'   randomised (in a single-arm trial: enrolled) or treated. The default for the
#'   first is `RANDFL`, or `ENRLFL` in a single-arm trial.
#' @param failure Column with the reason why a participant was not randomised.
#' @param discontinued Column with the reason for discontinuation; missing for
#'   participants who completed the trial.
#' @param stopped Column with the reason for the end of treatment, missing while
#'   the treatment goes on, or `NULL`. For trials in which participants are
#'   treated as long as they benefit and are followed after that. The default is
#'   `DCTREAS` in a single-arm trial and `NULL` in the other designs.
#' @param sets Named character vector: columns that flag the analysis sets, with
#'   the labels to print as names.
#' @param run_in In a randomised withdrawal: the column with `"Y"` for the participants
#'   who started the open run-in, and the column with the reason why one of them was not
#'   randomised (by default `ENRLFL` and `RUNREAS`); `NULL` in the other designs.
#' @return A flextable.
#' @export
#' @examples
#' study <- read_study(example_study())
#' tlf_disposition()
#' d <- example_trial_data(study)
#' tlf_disposition(d$adsl)
#' tlf_sets(d$adsl)
tlf_disposition <- function(adsl = NULL, arm = "TRT01P", randomised = entry(study)$flag,
                            treated = "SAFFL", failure = "SFREAS",
                            discontinued = "DCSREAS", stopped = if (is_tumour(study)) "DCTREAS",
                            run_in = if (is_withdrawal(study)) c("ENRLFL", "RUNREAS"), study = current_study()) {
  shell <- is.null(adsl)
  # A randomised withdrawal counts who did not start the run-in, and who started it but was
  # not randomised
  run <- length(run_in) > 0
  not_started <- "Did not start the run-in"
  words <- entry(study)
  note <- paste0("Number of participants (% of participants ", words$text, ").")
  # In a diagnostic study the participants are tested, and the study is not a trial
  dx <- is_diagnostic(study)
  given_word <- if (dx) "Tested" else "Treated"
  done <- if (dx) c("Completed the study", "Discontinued the study") else c("Completed the trial", "Discontinued the trial")
  arms <- column_labels(arm, study)
  # One arm needs no column for all participants
  one <- length(arms) == 1
  columns <- c(arms, if (!one) "Total")
  if (shell) {
    row <- function(label, level = 1, cell = "XX (XX.X)", total_only = FALSE) {
      v <- setNames(rep(cell, length(columns)), columns)
      if (total_only && !one) v[arms] <- ""
      table_rows(label, level, as.list(v))
    }
    x <- rbind(
      row("Screened", 0, "XX", TRUE), row(if (run) not_started else words$no, 1, "XX", TRUE),
      row("<Reason 1>", 2, "XX", TRUE), row("<Reason 2>", 2, "XX", TRUE),
      if (run) rbind(row("Started the open run-in", 0, "XX", TRUE), row(words$no, 1, "XX", TRUE),
                     row("<Reason 1>", 2, "XX", TRUE), row("<Reason 2>", 2, "XX", TRUE)),
      row(words$yes, 0, "XX"), row(given_word),
      if (!is.null(stopped)) rbind(row("Treatment ongoing"), row("Treatment ended"),
                                   row("<Reason 1>", 2), row("<Reason 2>", 2)),
      row(done[1]), row(done[2]), row("<Reason 1>", 2), row("<Reason 2>", 2)
    )
    return(output_ft(x, shell = TRUE, notes = note))
  }
  need(adsl, c(arm, randomised, treated, discontinued, stopped, run_in))
  rand <- adsl[[randomised]] %in% "Y"
  a <- as_arm(adsl[[arm]], study)
  if (anyNA(a[rand])) stop2(sum(is.na(a[rand])), " ", words$text, " participant(s) have no arm in ", arm, ".")
  groups <- c(split(which(rand), droplevels(a[rand])), if (!one) list(Total = which(rand)))
  columns <- names(groups)
  N <- lengths(groups)
  count <- function(label, flag, level = 1, percent = TRUE) {
    n <- vapply(groups, function(g) sum(flag[g]), 1L)
    table_rows(label, level, as.list(setNames(if (percent) n_pct(n, N) else as.character(n), columns)))
  }
  total <- function(label, n, level = 1) {
    v <- setNames(c(rep("", length(columns) - 1), as.character(n)), columns)
    table_rows(label, level, as.list(v))
  }
  reasons <- function(r, among) {
    t <- sort(table(r[among]), decreasing = TRUE)
    lapply(names(t), function(z) count(in_sentence_case(z), r %in% z, 2))
  }
  first <- if (run) !(adsl[[run_in[1]]] %in% "Y") else !rand
  rows <- list(total("Screened", nrow(adsl), 0), total(if (run) not_started else words$no, sum(first)))
  if (failure %in% names(adsl)) {
    t <- sort(table(adsl[[failure]][first]), decreasing = TRUE)
    for (r in names(t)) rows <- c(rows, list(total(in_sentence_case(r), t[[r]], 2)))
  }
  if (run) {
    later <- !first & !rand
    rows <- c(rows, list(total("Started the open run-in", sum(!first), 0), total(words$no, sum(later))))
    t <- sort(table(adsl[[run_in[2]]][later]), decreasing = TRUE)
    for (r in names(t)) rows <- c(rows, list(total(in_sentence_case(r), t[[r]], 2)))
  }
  given <- adsl[[treated]] %in% "Y"
  rows <- c(rows, list(count(words$yes, rand, 0, FALSE), count(given_word, given)))
  if (!is.null(stopped)) {
    reason <- as.character(adsl[[stopped]])
    ended <- given & !is.na(reason) & nzchar(reason)
    rows <- c(rows, list(count("Treatment ongoing", given & !ended), count("Treatment ended", ended)),
              reasons(reason, rand & ended))
  }
  reason <- as.character(adsl[[discontinued]])
  left <- !is.na(reason) & nzchar(reason)
  rows <- c(rows, list(count(done[1], !left), count(done[2], left)),
            reasons(reason, rand & left))
  output_ft(do.call(rbind, rows), notes = note)
}

#' @rdname tlf_disposition
#' @export
tlf_sets <- function(adsl = NULL,
                     sets = c("Full analysis set" = "FASFL", "Per-protocol set" = "PPROTFL",
                              "Safety set" = "SAFFL"),
                     arm = "TRT01P", randomised = entry(study)$flag, study = current_study()) {
  shell <- is.null(adsl)
  words <- entry(study)
  note <- paste0("Number of participants (% of participants ", words$text, ").")
  arms <- column_labels(arm, study)
  one <- length(arms) == 1
  if (shell) {
    cells <- sapply(c(arms, if (!one) "Total"), function(k) c("XX", rep("XX (XX.X)", length(sets))))
    return(output_ft(table_rows(c(words$yes, names(sets)), 1, cells), shell = TRUE, notes = note))
  }
  need(adsl, c(arm, randomised, sets))
  rand <- adsl[[randomised]] %in% "Y"
  a <- as_arm(adsl[[arm]], study)
  if (anyNA(a[rand])) stop2(sum(is.na(a[rand])), " ", words$text, " participant(s) have no arm in ", arm, ".")
  groups <- c(split(which(rand), droplevels(a[rand])), if (!one) list(Total = which(rand)))
  N <- lengths(groups)
  cells <- sapply(groups, function(g) {
    c(as.character(length(g)),
      vapply(sets, function(s) n_pct(sum(adsl[[s]][g] %in% "Y"), length(g)), ""))
  })
  output_ft(table_rows(c(words$yes, names(sets)), 1, cells), notes = note)
}

#' Counts by class and term
#'
#' Participants with at least one record, by class and by term within class:
#' adverse events by system organ class and preferred term, medication by ATC
#' class and substance, medical history, protocol deviations by category. Each
#' participant counts once per row; `E` is the number of records.
#'
#' `tlf_ae_terms()` is the version for adverse events. With `severity` set, each
#' term is split by the highest severity a participant had for it.
#'
#' @inheritParams tlf_baseline
#' @param data Data frame with one row per record, or `NULL` for the shell.
#' @param class,term Names of the columns with the class and the term. `term`
#'   may be `NULL` for a table of classes only.
#' @param id Name of the column that identifies the participant.
#' @param N Number of participants per arm, from [arm_n()]. If it holds a `Total`,
#'   the table has a column for all participants.
#' @param total Has the shell a column for all participants? By default only in a
#'   single-arm trial with several cohorts. With data the columns are those of `N`.
#' @param any Label of the first row.
#' @param events Print the number of records after the percentage?
#' @param sort Order of the rows: by `"frequency"` over all arms, or
#'   `"alphabet"`.
#' @param at_least Leave out terms below this percentage in every arm.
#' @param severity Name of an ordered factor or character column with the
#'   severity, or `NULL`.
#' @param severity_levels Severities from lowest to highest. Names, if there are
#'   any, are printed instead of the values, as in `c("Grade 1" = "1")`.
#' @param shell_labels What the classes and the terms are, for the header of the row
#'   labels and for the rows of the shell. The default follows from the name of the
#'   class column: ATC class and substance for `CMCLAS`, for example.
#' @param ... Other arguments of `tlf_terms()`.
#' @return A flextable.
#' @export
#' @examples
#' study <- read_study(example_study())
#' tlf_ae_terms()
#' d <- example_trial_data(study)
#' N <- arm_n(d$adsl[d$adsl$SAFFL == "Y", ], "TRT01A")
#' tlf_ae_terms(d$adae, N)
#' tlf_terms(d$adcm, N, class = "CMCLAS", term = "CMDECOD",
#'           any = "Any concomitant medication")
tlf_terms <- function(data = NULL, N = NULL, class = "CMCLAS", term = "CMDECOD",
                      arm = "TRTA", id = "USUBJID", any = "Any record",
                      events = FALSE, sort = c("frequency", "alphabet"), at_least = 0,
                      severity = NULL, severity_levels = c("Mild", "Moderate", "Severe"),
                      shell_labels = term_labels(class), total = has_total(study),
                      study = current_study()) {
  sort <- match.arg(sort)
  shell <- is.null(data)
  severity_names <- names(severity_levels) %||% severity_levels
  graded <- !is.null(severity) && all(grepl("^(Grade )?[0-9]$", severity_names))
  scale <- if (graded) "Grade" else "Severity"
  note <- c(
    paste0("n (%): number of participants (% of N)", if (events) paste0("; E: number of ", record_word(class)),
           ". A participant counts once per row."),
    if (!is.null(severity)) paste0(scale, ": highest ", tolower(scale), " of the participant for the term."),
    if (at_least > 0) paste0("Terms reported by at least ", at_least, "% of participants in one arm.")
  )
  head <- c(shell_labels[1], if (!is.null(term)) c(shell_labels[2], if (!is.null(severity)) scale))
  unit <- if (events) "n (%) E" else "n (%)"
  rule <- paste("Rows:", if (sort == "frequency") "most frequent first, over all arms." else "in alphabetical order.")
  cell <- if (events) "XX (XX.X) XX" else "XX (XX.X)"
  if (shell) {
    columns <- c(column_labels(arm, study), if (total) "Total")
    row <- function(label, level) table_rows(label, level, as.list(setNames(rep(cell, length(columns)), columns)))
    one <- function(k) {
      out <- row(paste0("<", shell_labels[1], " ", k, ">"), 0)
      if (is.null(term)) return(out)
      for (t in 1:2) {
        out <- rbind(out, row(paste0("<", shell_labels[2], " ", k, ".", t, ">"), 1))
        if (!is.null(severity)) for (s in severity_names) out <- rbind(out, row(s, 2))
      }
      out
    }
    return(output_ft(rbind(row(any, 0), one(1), one(2)), shell_n(columns), head, note, shell = TRUE,
                     unit = unit, rule = rule))
  }
  need(data, c(class, term, arm, id, severity))
  if (is.null(N)) stop2("Give the number of participants per arm as N, from arm_n().")
  a <- as_arm(data[[arm]], study)
  if (anyNA(a)) stop2(sum(is.na(a)), " record(s) have no arm in ", arm, ".")
  outside <- setdiff(unique(as.character(a)), names(N))
  if (length(outside)) stop2("Records for an arm without participants in N: ", paste(outside, collapse = ", "))
  columns <- names(N)
  d <- data.frame(arm = as.character(a), id = as.character(data[[id]]),
                  class = as.character(data[[class]]),
                  term = if (is.null(term)) "" else as.character(data[[term]]))
  d$class[is.na(d$class)] <- "Not coded"
  d$term[is.na(d$term)] <- "Not coded"
  if (!is.null(severity)) {
    s <- as.character(data[[severity]])
    d$rank <- match(tolower(s), tolower(severity_levels))
    if (anyNA(d$rank)) stop2("Severity not in severity_levels: ", paste(unique(s[is.na(d$rank)]), collapse = ", "))
  }
  people <- function(z) vapply(columns, function(k) length(unique(z$id[in_column(z$arm, k)])), 1L)
  count <- function(z, label, level) {
    v <- n_pct(people(z), N[columns])
    if (events) {
      e <- vapply(columns, function(k) sum(in_column(z$arm, k)), 1L)
      v <- ifelse(e > 0, paste(v, e), v)
    }
    table_rows(label, level, as.list(setNames(v, columns)))
  }
  order_of <- function(z, key) {
    u <- unique(z[[key]])
    if (sort == "alphabet") return(base::sort(u))
    n <- vapply(u, function(k) length(unique(paste(z$id, z$arm)[z[[key]] == k])), 1L)
    u[order(-n, u)]
  }
  often <- function(z) max(100 * people(z) / N[columns]) >= at_least
  rows <- list(count(d, any, 0))
  for (cl in order_of(d, "class")) {
    z <- d[d$class == cl, ]
    terms <- if (is.null(term)) character() else order_of(z, "term")
    terms <- terms[vapply(terms, function(t) often(z[z$term == t, ]), NA)]
    if (!is.null(term) && !length(terms)) next
    rows <- c(rows, list(count(z, cl, 0)))
    for (t in terms) {
      y <- z[z$term == t, ]
      rows <- c(rows, list(count(y, t, 1)))
      if (!is.null(severity)) {
        top <- aggregate(rank ~ id + arm, y, max)
        for (s in seq_along(severity_levels)) {
          n <- vapply(columns, function(k) sum(in_column(top$arm, k) & top$rank == s), 1L)
          rows <- c(rows, list(table_rows(severity_names[s], 2, as.list(setNames(n_pct(n, N[columns]), columns)))))
        }
      }
    }
  }
  output_ft(do.call(rbind, rows), N, head, note, unit = unit)
}

# What the class and the term are, by the name of the class column
term_labels <- function(class) {
  known <- list(
    AEBODSYS = c("System organ class", "Preferred term"), MHBODSYS = c("System organ class", "Preferred term"),
    CMCLAS = c("ATC class", "Substance"), DVCAT = c("Category", "Deviation"),
    LDDTHGR1 = c("Time after the last dose", "Cause"), PARAM = c("Variable", "Limit")
  )
  known[[class]] %||% c("Class", "Term")
}

record_word <- function(class) if (startsWith(class, "AE")) "events" else "records"

#' @rdname tlf_terms
#' @export
tlf_ae_terms <- function(data = NULL, N = NULL, class = "AEBODSYS", term = "AEDECOD",
                         any = "Any adverse event", events = TRUE, severity = NULL,
                         shell_labels = c("System organ class", "Preferred term"), ...) {
  tlf_terms(data, N, class = class, term = term, any = any, events = events,
            severity = severity, shell_labels = shell_labels, ...)
}

#' Overview of adverse events
#'
#' One row per kind of event, with the number of participants, the percentage of
#' the arm and the number of events.
#'
#' `ae_kinds()` returns the default rows as a named list of functions. Each takes
#' the adverse event data and returns `TRUE` for the records that count. Change
#' the list where your data use other values, for example another wording of the
#' causality.
#'
#' @inheritParams tlf_terms
#' @param kinds Named list of functions, see above.
#' @param device Use the terms for a medical device (ISO 14155)?
#' @param grades Are the events graded with the Common Terminology Criteria for
#'   Adverse Events? The rows then use the grade in `AETOXGR`, with 3 or higher in
#'   place of severe, and count interruptions and reductions of the dose.
#' @param diagnostic The rows of a study of diagnostic accuracy, whose events come from
#'   the device or a study procedure and in which no treatment is stopped. The default of
#'   `tlf_ae_overview()` takes it from the study.
#' @return `tlf_ae_overview()` returns a flextable, `ae_kinds()` a named list.
#' @export
#' @examples
#' study <- read_study(example_study())
#' tlf_ae_overview()
#' d <- example_trial_data(study)
#' N <- arm_n(d$adsl[d$adsl$SAFFL == "Y", ], "TRT01A")
#' kinds <- ae_kinds()
#' kinds[["Local reaction"]] <- function(d) d$AEDECOD == "Application site pain"
#' tlf_ae_overview(d$adae, N, kinds)
tlf_ae_overview <- function(data = NULL, N = NULL, kinds = ae_kinds(device, diagnostic = is_diagnostic(study)),
                            arm = "TRTA", id = "USUBJID",
                            device = identical(study$product_type, "device"),
                            total = has_total(study), study = current_study()) {
  shell <- is.null(data)
  note <- "n (%): number of participants (% of N); E: number of events. A participant counts once per row."
  if (shell) {
    columns <- c(arm_labels(study), if (total) "Total")
    cells <- sapply(columns, function(k) rep("XX (XX.X) XX", length(kinds)))
    if (length(kinds) == 1) cells <- matrix(cells, 1, dimnames = list(NULL, columns))
    return(output_ft(table_rows(names(kinds), 1, cells), shell_n(columns), notes = note, shell = TRUE,
                     unit = "n (%) E"))
  }
  need(data, c(arm, id))
  if (is.null(N)) stop2("Give the number of participants per arm as N, from arm_n().")
  a <- as.character(as_arm(data[[arm]], study))
  if (anyNA(a)) stop2(sum(is.na(a)), " record(s) have no arm in ", arm, ".")
  columns <- names(N)
  cells <- lapply(names(kinds), function(k) {
    hit <- kinds[[k]](data)
    if (!is.logical(hit) || length(hit) != nrow(data)) {
      stop2("The rule for '", k, "' does not return one TRUE or FALSE per record; is its column in the data?")
    }
    hit <- hit %in% TRUE
    vapply(columns, function(z) {
      r <- hit & in_column(a, z)
      n <- length(unique(data[[id]][r]))
      if (n == 0) "0" else paste(n_pct(n, N[[z]]), sum(r))
    }, "")
  })
  output_ft(table_rows(names(kinds), 1, do.call(rbind, cells)), N, notes = note, unit = "n (%) E")
}

#' @rdname tlf_ae_overview
#' @export
ae_kinds <- function(device = FALSE, grades = FALSE, diagnostic = FALSE) {
  equals <- function(column, value) {
    force(column)
    force(value)
    function(d) toupper(as.character(d[[column]])) %in% value
  }
  yes <- c("Y", "YES")
  related <- c("Y", "YES", "RELATED", "POSSIBLE", "PROBABLE", "DEFINITE", "CERTAIN")
  stopped <- c("DRUG WITHDRAWN", "DEVICE WITHDRAWN")
  if (grades) {
    high <- function(d) suppressWarnings(as.numeric(as.character(d$AETOXGR))) >= 3
    return(list(
      "Any adverse event" = function(d) rep(TRUE, nrow(d)),
      "Related to treatment" = equals("AEREL", related),
      "Grade 3 or higher" = high,
      "Grade 3 or higher and related" = function(d) high(d) & equals("AEREL", related)(d),
      "Serious" = equals("AESER", yes),
      "Serious and related to treatment" = function(d) equals("AESER", yes)(d) & equals("AEREL", related)(d),
      "Leading to interruption of treatment" = equals("AEACN", "DRUG INTERRUPTED"),
      "Leading to a lower dose" = equals("AEACN", "DOSE REDUCED"),
      "Leading to discontinuation of treatment" = equals("AEACN", stopped),
      "Leading to death" = equals("AEOUT", "FATAL")
    ))
  }
  kinds <- list(
    function(d) rep(TRUE, nrow(d)),
    equals("AEREL", related),
    equals("AESEV", "SEVERE"),
    equals("AESER", yes),
    function(d) equals("AESER", yes)(d) & equals("AEREL", related)(d),
    equals("AEACN", stopped),
    equals("AEOUT", "FATAL")
  )
  # The events of a diagnostic study come from its procedures, and no treatment is stopped
  if (diagnostic) {
    kinds <- kinds[-6]
    names(kinds) <- c("Any adverse event", "Related to the device or a study procedure", "Severe", "Serious adverse event",
                      "Serious and related", "Leading to death")
    return(kinds)
  }
  names(kinds) <- if (device) {
    c("Any adverse event", "Adverse device effect", "Severe", "Serious adverse event",
      "Serious adverse device effect", "Leading to discontinuation of the device",
      "Leading to death")
  } else {
    c("Any adverse event", "Related to treatment", "Severe", "Serious",
      "Serious and related to treatment", "Leading to discontinuation of treatment",
      "Leading to death")
  }
  kinds
}

#' Values by visit with change from baseline
#'
#' Descriptive statistics of a measurement per visit or time point and arm. Up
#' to three arms are set side by side with value and change in neighbouring
#' columns; with more arms the change follows below the value. In a table with five
#' or more columns of values, the quartiles stand in a row below the median.
#'
#' @inheritParams tlf_baseline
#' @param data Data frame with one row per participant and visit for a single
#'   parameter, or `NULL` for the shell.
#' @param value,change Names of the columns with the value and its change from
#'   baseline. `change` may be `NULL`.
#' @param visit Name of the column with the visit. Factor levels give the order;
#'   otherwise the order of appearance is used.
#' @param visits Visits printed in the shell.
#' @param baseline Name of the baseline visit, which has no change.
#' @param digits Decimal places of the raw values. By default they are read from the
#'   data, and the shell takes whole numbers.
#' @param N Number of participants per arm for the header, from [arm_n()]. By default
#'   the participants with a record in the data are counted by their `USUBJID`.
#' @return A flextable.
#' @export
#' @examples
#' study <- read_study(example_study())
#' tlf_visits()
#' d <- example_trial_data(study)
#' tlf_visits(d$adeff)
tlf_visits <- function(data = NULL, value = "AVAL", change = "CHG", visit = "AVISIT",
                       arm = "TRTP", visits = c("Baseline", "Visit 2", "Visit 3"),
                       baseline = "Baseline", digits = NULL, N = NULL, study = current_study()) {
  shell <- is.null(data)
  if (shell) {
    arms <- arm_labels(study)
    N <- shell_n(arms)
  } else {
    need(data, c(value, change, visit, arm))
    a <- as_arm(data[[arm]], study)
    data <- data[!is.na(a), , drop = FALSE]
    a <- droplevels(a[!is.na(a)])
    arms <- levels(a)
    v <- data[[visit]]
    visits <- if (is.factor(v)) levels(droplevels(v)) else unique(as.character(v))
    v <- as.character(v)
    digits <- digits %||% decimals(data[[value]])
    N <- header_n(N, data, a, arms)
  }
  stat <- function(k, z, column) {
    if (shell) return(if (column == "change" && z == baseline) rep("", 4) else describe_shell(digits))
    x <- data[[if (column == "change") change else value]][a == k & v == z]
    if (column == "change" && z == baseline) return(rep("", 4))
    describe(x, digits)
  }
  both <- !is.null(change)
  wide <- both && length(arms) <= 3
  rows <- list()
  for (part in if (both && !wide) c("value", "change") else "value") {
    for (z in if (part == "change") setdiff(visits, baseline) else visits) {
      if (wide) {
        cells <- do.call(cbind, lapply(arms, function(k) cbind(stat(k, z, "value"), stat(k, z, "change"))))
      } else {
        cells <- sapply(arms, function(k) stat(k, z, part))
      }
      columns <- if (wide) paste0(rep(arms, each = 2), c("", "\u200b")) else arms
      colnames(cells) <- columns
      title <- if (!wide && both) paste0(z, if (part == "change") ", change from baseline" else ", value") else z
      rows <- c(rows, list(heading_row(title, columns), describe_rows(cells)))
    }
  }
  x <- do.call(rbind, rows)
  if (!wide) return(output_ft(x, N, notes = describe_note, shell = shell, rule = describe_decimals))
  names(x)[-(1:2)] <- rep(c("Value", "Change"), length(arms))
  names(x) <- make.unique(names(x), sep = " ")
  ft <- output_ft(x, notes = describe_note, shell = shell, rule = describe_decimals)
  ft <- flextable::set_header_labels(ft, values = setNames(
    as.list(c("", rep(c("Value", "Change from baseline"), length(arms)))), ft$col_keys))
  ft <- flextable::add_header_row(ft, values = c("", with_n(arms, N)), colwidths = c(1, rep(2, length(arms))),
                                  top = TRUE)
  finish_header(ft)
}

# Style a spanning header row added after output_ft()
finish_header <- function(ft) {
  pal <- trial_palette()
  k <- length(ft$col_keys)
  ft <- flextable::border(ft, border = officer::fp_border(width = 0), part = "header")
  ft <- flextable::font(ft, fontname = trial_font(), part = "header")
  ft <- flextable::bold(ft, part = "header")
  ft <- flextable::align(ft, align = "center", part = "header")
  ft <- flextable::align(ft, j = 1, align = "left", part = "header")
  ft <- flextable::color(ft, color = "#1F2937", part = "header")
  ft <- flextable::hline_top(ft, border = officer::fp_border(color = pal$dark, width = 1.25), part = "header")
  ft <- flextable::hline(ft, i = 1, j = seq_len(k)[-1], border = officer::fp_border(color = pal$line, width = 0.75), part = "header")
  highlight_placeholders(
    flextable::hline_bottom(ft, border = officer::fp_border(color = pal$dark, width = 0.75), part = "header")
  )
}

#' Table of a treatment comparison
#'
#' Model means per arm and the comparison with the control, as estimated by the
#' planned analysis. The function only formats; the estimates come from
#' [arm_means()] or from any other program. Without `means` the table holds the
#' comparisons only, and without both it is the shell.
#'
#' @param means Data frame with the columns `arm`, `n`, `mean`, `se`, `lower` and
#'   `upper`.
#' @param contrasts Data frame with the columns `arm` (compared with the
#'   control), `estimate`, `lower`, `upper` and, if a test is planned, `p`.
#' @param digits Decimal places; one if `percent` is `TRUE`.
#' @param ratio Are the comparisons ratios?
#' @param percent Are the values proportions? They are printed in percent, and their
#'   differences in percentage points.
#' @param margin Non-inferiority margin in the units of `contrasts`, two numbers for the
#'   lower and upper limit of an equivalence range, or `NULL` for none. With `NA` the row
#'   holds a placeholder.
#' @param label Label of the first rows. `NULL` gives a shell of the comparisons only, for
#'   a hazard ratio for example.
#' @param level Confidence level, for the row labels.
#' @param test Print the p-value? By default not if there is a margin: the confidence
#'   interval is then compared with it.
#' @param notes Footnotes, for example the model.
#' @inheritParams cover_page
#' @return A flextable.
#' @export
#' @examples
#' read_study(example_study())
#' tlf_effect(notes = "Analysis of covariance with treatment, centre and baseline.")
#' # An odds ratio from another program
#' odds <- data.frame(arm = "Product X", estimate = 2.1, lower = 1.2, upper = 3.7, p = 0.01)
#' tlf_effect(contrasts = odds, ratio = TRUE)
#' # A difference between two proportions with a non-inferiority margin of 10 points
#' cured <- data.frame(arm = "Product X", estimate = -0.013, lower = -0.071, upper = 0.045)
#' tlf_effect(contrasts = cured, percent = TRUE, margin = -0.10)
tlf_effect <- function(means = NULL, contrasts = NULL, digits = if (percent) 1 else 2, ratio = FALSE,
                       percent = FALSE, margin = NULL, label = if (percent) "Proportion" else "Model mean",
                       level = 0.95, test = is.null(margin), notes = NULL, study = current_study()) {
  if (is_single(study)) stop2("A single-arm trial has no control to compare with. See tlf_response() and tlf_survival().")
  shell <- is.null(means) && is.null(contrasts)
  arms <- arm_labels(study)
  control <- control_arm(study)
  ci <- paste0(format(100 * level), "% confidence interval")
  what <- paste0(if (ratio) "Ratio to " else "Difference from ", control, if (percent) " (percentage points)")
  labels <- c("n", if (!is.null(label)) paste0(label, if (percent) ", %", " (standard error)"), paste0(ci, if (percent) " (%)"))
  equivalence <- length(margin) == 2
  labels2 <- c("Estimate", ci, if (!is.null(margin)) if (equivalence) "Equivalence range" else "Non-inferiority margin",
               if (test) "p-value")
  scale <- if (percent) 100 else 1
  limit <- if (!is.null(margin)) {
    if (anyNA(margin)) {
      if (equivalence) "[equivalence range]" else "[margin]"
    } else {
      paste(fmt_num(scale * margin, digits), collapse = " to ")
    }
  }
  if (shell) {
    v <- xx(digits)
    if (!is.null(margin) && anyNA(margin)) limit <- if (equivalence) paste(v, "to", v) else v
    if (is.null(label)) arms <- setdiff(arms, control)
    top <- if (!is.null(label)) sapply(arms, function(k) c("XX", paste0(v, " (", v, ")"), paste(v, "to", v)))
    low <- sapply(arms, function(k) if (k == control) rep("", length(labels2)) else
      c(v, paste(v, "to", v), limit, if (test) "0.XXX"))
  } else {
    if (!is.null(means)) {
      need(means, c("arm", "n", "mean", "se", "lower", "upper"))
      means$arm <- as.character(as_arm(means$arm, study))
    }
    if (!is.null(contrasts)) {
      need(contrasts, c("arm", "estimate", "lower", "upper", if (test) "p"))
      contrasts$arm <- as.character(as_arm(contrasts$arm, study))
      for (v in c("estimate", "lower", "upper")) contrasts[[v]] <- scale * contrasts[[v]]
    }
    if (!is.null(means)) for (v in c("mean", "se", "lower", "upper")) means[[v]] <- scale * means[[v]]
    arms <- arms[arms %in% c(means$arm, contrasts$arm)]
    range_text <- function(r) paste(fmt_num(r$lower, digits), "to", fmt_num(r$upper, digits))
    top <- if (!is.null(means)) sapply(arms, function(k) {
      r <- means[means$arm == k, ]
      c(as.character(r$n), paste0(fmt_num(r$mean, digits), " (", fmt_num(r$se, digits), ")"), range_text(r))
    })
    low <- if (!is.null(contrasts)) sapply(arms, function(k) {
      r <- contrasts[contrasts$arm == k, ]
      if (!nrow(r)) return(rep("", length(labels2)))
      c(fmt_num(r$estimate, digits), range_text(r), limit, if (test) fmt_p(r$p))
    })
  }
  x <- rbind(if (!is.null(top)) table_rows(labels, 1, top),
             if (shell || !is.null(contrasts)) rbind(heading_row(what, arms), table_rows(labels2, 1, low)))
  output_ft(x, shell = shell, notes = notes)
}

#' Shift table
#'
#' Category at baseline against the category after baseline, for laboratory
#' values and other graded findings. With other words for the rows and the columns
#' it compares two assessments of the same participants, such as the best response
#' by the investigators and by independent radiologists.
#'
#' @inheritParams tlf_baseline
#' @param data Data frame with one row per participant for a single parameter,
#'   or `NULL` for the shell.
#' @param base,post Names of the columns with the category at baseline and after
#'   it (for example the worst value on treatment).
#' @param categories Categories in the order wanted. Names, if there are any, are
#'   printed instead of the values, as in `c("Grade 0" = "0", "Grade 1" = "1")`.
#' @param total Add a part for all participants? By default only in a single-arm
#'   trial with several cohorts.
#' @param rows Word in front of the category in each row.
#' @param columns What the columns show, for the footnote.
#' @return A flextable.
#' @export
#' @examples
#' study <- read_study(example_study())
#' tlf_shift()
#' d <- example_trial_data(study)
#' alt <- d$adlb[d$adlb$PARAMCD == "ALT" & d$adlb$AVISIT == "Week 12", ]
#' tlf_shift(alt)
tlf_shift <- function(data = NULL, base = "BNRIND", post = "ANRIND", arm = "TRTA",
                      categories = c("Low", "Normal", "High"), total = has_total(study),
                      rows = "Baseline", columns = "category after baseline", study = current_study()) {
  shell <- is.null(data)
  labels <- names(categories) %||% categories
  heads <- c(labels, "Total")
  arms <- column_labels(arm, study)
  if (!shell) {
    need(data, c(base, post, arm))
    if (!nrow(data)) stop2("tlf_shift(): the data have no row. Check the parameter and the visit.")
    a <- as_arm(data[[arm]], study)
    arms <- levels(droplevels(a))
    unknown <- setdiff(unique(c(as.character(data[[base]]), as.character(data[[post]]))), c(categories, NA))
    if (length(unknown)) stop2("Not in categories: ", paste(unknown, collapse = ", "))
  }
  parts <- list()
  missing <- 0
  for (k in c(arms, if (total) "Total")) {
    if (shell) {
      cells <- sapply(heads, function(z) rep("XX (XX.X)", length(categories)))
      title <- paste0(k, " (N = XX)")
    } else {
      z <- data[!is.na(a) & in_column(a, k), ]
      ok <- !is.na(z[[base]]) & !is.na(z[[post]])
      if (k != "Total") missing <- missing + sum(!ok)
      z <- z[ok, ]
      t <- table(factor(z[[base]], categories), factor(z[[post]], categories))
      N <- nrow(z)
      cells <- cbind(unclass(t), Total = rowSums(t))
      cells <- matrix(n_pct(c(cells), N), nrow(cells), dimnames = list(NULL, heads))
      title <- paste0(k, " (N = ", N, ")")
    }
    parts <- c(parts, list(heading_row(title, heads), table_rows(paste(rows, in_text(labels)), 1, cells)))
  }
  note <- c("Number of participants (% of participants with both values).", paste0("Columns: ", columns, "."),
            if (missing > 0) paste(missing, "participant(s) without one of the two values are not shown."))
  output_ft(do.call(rbind, parts), shell = shell, notes = note)
}

# Significant digits, rounded as SAS does (a final 5 away from zero), without a trailing
# decimal point; "-" for a missing value
fmt_sig <- function(x, digits = 3) {
  last <- digits - 1 - floor(log10(abs(x)))
  out <- formatC(ifelse(x == 0, 0, round_half(x, last)), format = "fg", digits = digits, flag = "#", big.mark = "")
  out <- sub("\\.$", "", trimws(out))
  ifelse(is.na(x) | !is.finite(x), "-", out)
}

#' Pharmacokinetic parameters
#'
#' Arithmetic and geometric statistics per parameter and arm. Times such as Tmax
#' are given as median and range only.
#'
#' @inheritParams tlf_visits
#' @param data Data frame with one row per participant and parameter, or `NULL`
#'   for the shell.
#' @param param,value Names of the columns with the parameter and its value.
#' @param params Parameters printed in the shell.
#' @param times Regular expression for parameters that are times.
#' @param digits Significant digits of the values.
#' @param blq Name of a column that is `"Y"` for values below the limit of
#'   quantification, or `NULL`. Where more than half of the values are flagged,
#'   the means are not shown.
#' @return A flextable.
#' @export
#' @examples
#' study <- read_study(example_study("dose_escalation"))
#' tlf_pk()
#' d <- example_trial_data(study)
#' tlf_pk(d$adpp)
tlf_pk <- function(data = NULL, param = "PARAM", value = "AVAL", arm = "TRTA",
                   params = c("Cmax (ng/mL)", "Tmax (h)", "AUC0-t (ng h/mL)", "AUC0-inf (ng h/mL)",
                              "t1/2 (h)", "CL/F (L/h)", "Vz/F (L)"),
                   times = "^(Tmax|Tlag|Tlast)", digits = 3, blq = NULL, N = NULL, study = current_study()) {
  shell <- is.null(data)
  arms <- arm_labels(study)
  if (shell) {
    arms <- if (identical(study$design, "dose_escalation")) setdiff(arms, control_arm(study)) else arms
    N <- shell_n(arms)
  } else {
    need(data, c(param, value, arm, blq))
    a <- as_arm(data[[arm]], study)
    arms <- arms[arms %in% as.character(a)]
    p <- data[[param]]
    params <- if (is.factor(p)) levels(droplevels(p)) else unique(as.character(p))
    N <- header_n(N, data, a, arms)
  }
  sig <- function(x) fmt_sig(x, digits)
  full <- c("n", "Mean (SD)", "CV (%)", "Geometric mean", "Geometric CV (%)", "Median", "Minimum, maximum")
  short <- c("n", "Median", "Minimum, maximum")
  rows <- list()
  hidden <- FALSE
  for (z in params) {
    time <- grepl(times, z)
    labels <- if (time) short else full
    cells <- sapply(arms, function(k) {
      if (shell) {
        return(if (time) c("XX", "XX.X", "XX.X, XX.X") else
          c("XX", "XX.X (XX.X)", "XX.X", "XX.X", "XX.X", "XX.X", "XX.X, XX.X"))
      }
      here <- as.character(p) == z & a %in% k
      known <- !is.na(data[[value]])
      low <- if (is.null(blq)) FALSE else data[[blq]] %in% "Y"
      x <- data[[value]][here & known]
      m <- length(x)
      if (!m) return(c("0", rep("-", length(labels) - 1)))
      range_text <- paste0(sig(min(x)), ", ", sig(max(x)))
      if (time) return(c(m, sig(median(x)), range_text))
      s <- if (m > 1) sd(x) else NA
      pos <- all(x > 0)
      gsd <- if (m > 1 && pos) sd(log(x)) else NA
      # Values below the limit count here also if they were set to missing
      if (sum(here & low) > sum(here & (low | known)) / 2) {
        hidden <<- TRUE
        return(c(m, rep("-", 4), sig(median(x)), range_text))
      }
      c(m, paste0(sig(mean(x)), " (", sig(s), ")"), fmt_num(100 * s / mean(x), 1),
        if (pos) sig(exp(mean(log(x)))) else "-", fmt_num(100 * sqrt(exp(gsd^2) - 1), 1),
        sig(median(x)), range_text)
    })
    rows <- c(rows, list(heading_row(z, arms), table_rows(labels, 1, cells)))
  }
  output_ft(do.call(rbind, rows), N, shell = shell, counts = FALSE, notes = c(
    "SD: standard deviation; CV: coefficient of variation.",
    paste0("Values have ", digits, " significant digits, CV has one decimal."),
    "Geometric CV (%) = 100 \u00d7 square root of (exp(s\u00b2) \u2212 1), with s the standard deviation of the log values.",
    if (hidden) "Means are not shown where more than half of the values are below the limit of quantification."
  ))
}

#' Listing of single records
#'
#' Prints selected columns of the data as a listing, one row per record.
#'
#' CDISC writes controlled terms in capitals, as `"NOT RELATED"`. The listing prints them
#' in sentence case, "Not related", in the columns that hold such terms: severity,
#' relationship, action taken and outcome of adverse events, status and reasons of the
#' disposition, sex, race and ethnic group, and others with a standard name. Free text,
#' abbreviations, identifiers and words with a digit such as `"COVID-19"` stay as they
#' are in the data.
#'
#' @param data Data frame, or `NULL` for the shell.
#' @param columns Named character vector: columns to print, with the headings as
#'   names.
#' @param sort_by Names of the columns that give the order of the rows.
#' @param widths Relative column widths. By default they follow the content.
#' @param orientation `"portrait"` or `"landscape"`.
#' @param empty Text printed if there is no record.
#' @param sentence_case `TRUE` for terms in capitals in sentence case, `FALSE` for the
#'   values as in the data, or the names of the columns to change.
#' @return A flextable.
#' @export
#' @examples
#' tlf_listing(NULL, c("Participant" = "USUBJID", "Event" = "AEDECOD"))
#' ae <- data.frame(USUBJID = "01-001", AEDECOD = "Headache", AEREL = "NOT RELATED")
#' tlf_listing(ae, c("Participant" = "USUBJID", "Event" = "AEDECOD", "Relationship" = "AEREL"))
tlf_listing <- function(data = NULL, columns, sort_by = NULL, widths = NULL,
                        orientation = "landscape", empty = "No record.", sentence_case = TRUE) {
  if (is.null(names(columns))) names(columns) <- columns
  shell <- is.null(data)
  none <- FALSE
  if (shell) {
    x <- as.data.frame(matrix(rep(vapply(columns, shell_cell, ""), each = 3), 3))
  } else {
    need(data, c(columns, sort_by))
    if (length(sort_by)) data <- data[do.call(order, unname(as.list(data[sort_by]))), , drop = FALSE]
    x <- data[unname(columns)]
    coded <- if (is.character(sentence_case)) sentence_case else if (isTRUE(sentence_case)) coded_columns
    need(x, intersect(coded, setdiff(coded, coded_columns)))
    x[] <- Map(function(v, name) {
      v <- if (inherits(v, "Date")) format_date(format(v, "%Y-%m-%d")) else as.character(v)
      if (name %in% coded) v <- in_sentence_case(v)
      ifelse(is.na(v), "", minus(v))
    }, x, columns)
    none <- !nrow(x)
    if (none) x[1, ] <- ""
  }
  keys <- paste0("c", seq_along(columns))
  names(x) <- keys
  widths <- widths %||% listing_widths(x, names(columns), page_width(orientation))
  if (!shell && none) x[1, 1] <- empty
  ft <- flextable::flextable(x)
  ft <- flextable::set_header_labels(ft, values = setNames(as.list(names(columns)), keys))
  ft <- trial_ft(ft, "output", widths = widths, orientation = orientation, size = 8)
  ft <- flextable::valign(ft, valign = "top", part = "body")
  # Numbers such as an age or a day stand below each other at the left edge
  inches <- widths / sum(widths) * page_width(orientation)
  for (j in if (!none) seq_along(x)) {
    v <- line_up(x[[j]])
    if (all(v$numeric | !nzchar(x[[j]])) && !any(grepl("[ (]", x[[j]]))) {
      ft <- place_numbers(ft, j, v, inches[j], 8, left = TRUE)
    }
  }
  if (none && length(columns) > 1) ft <- flextable::merge_h_range(ft, i = 1, j1 = 1, j2 = length(columns))
  notes <- data_note_table(shell, "Xxxxxx stands for text.")
  if (length(notes)) ft <- add_notes(ft, notes)
  ft
}

# What a column of a listing holds, by its CDISC name: a date, text, or a number or code
shell_cell <- function(column) {
  if (grepl("DTC?$", column)) return("DD Mon YYYY")
  text <- "(ID|TERM|DECOD|BODSYS|CLAS|CAT|REAS|REL|ACN|OUT|SEV|DESC|TYPE|VISIT)$|^TRT[0-9A-Z]*[AP]$"
  if (grepl(text, column)) "Xxxxxx" else "XX"
}

# Columns of CDISC data sets that hold controlled terms
coded_columns <- c(
  "AESEV", "ASEV", "AEREL", "AREL", "AEACN", "AEACNOTH", "AEOUT", "AEPATT", "EOSSTT", "EOTSTT", "DCSREAS", "DCTREAS",
  "DCREASCD", "DSDECOD", "DSCAT", "SFREAS", "EPOCH", "SEX", "RACE", "ETHNIC", "ANRIND", "BNRIND", "LBNRIND",
  "CMROUTE", "CMDOSFRM", "EXROUTE", "EXDOSFRM", "MHENRF", "DVCAT"
)

# Each column holds its longest word. What is left of the page goes to the columns whose
# text does not fit on one line, and then to those whose heading needs more than two.
listing_widths <- function(x, header, total, size = 8) {
  gap <- 0.16
  width <- gap + mapply(function(v, h) max(longest_word(v, size), longest_word(h, size, bold = TRUE)), x, header)
  # First to those that need little
  widen <- function(width, wanted) {
    short <- pmax(0, wanted - width)
    left <- max(0, total - sum(width))
    for (k in seq_along(short)) {
      i <- order(short)[k]
      more <- min(short[i], left / (length(short) - k + 1))
      width[i] <- width[i] + more
      left <- left - more
    }
    width
  }
  width <- widen(width, gap + vapply(x, function(v) max(0, text_inches(v, size)), 0))
  unname(widen(width, gap + vapply(header, two_lines, 0, size)))
}

# The width at which a heading fits on two lines
two_lines <- function(heading, size) {
  words <- strsplit(heading, " ", fixed = TRUE)[[1]]
  breaks <- seq_len(length(words) - 1)
  if (!length(breaks)) return(max(0, text_inches(heading, size, bold = TRUE)))
  min(vapply(breaks, function(k) {
    max(text_inches(c(paste(words[seq_len(k)], collapse = " "), paste(words[-seq_len(k)], collapse = " ")), size, bold = TRUE))
  }, 0))
}

#' Any data frame as a result table
#'
#' For results that no other function covers. The table gets the look of the
#' other result tables and, with data from [example_trial_data()], the note that
#' they are simulated.
#'
#' The first column holds the labels of the rows. In the other columns the numbers of a
#' cell, as in `"12 (24.0)"`, stand below those of the cells above. Rows can be set under
#' headings, as in a table of adverse events: with `group` or with `level`. A table of up
#' to 14 rows stays on one page, and a longer one breaks between its groups.
#'
#' All `tlf_` functions return a flextable, so every table can be changed with the
#' functions of that package; see the examples. The columns are called `c1`, `c2` and so
#' on in `tlf_table()` and [tlf_listing()], and `label`, `v1`, `v2` and so on in the other
#' tables. The rows are those that are printed, from 1, headings included. The numbers are
#' placed by the left indentation of the cells: to centre a column yourself, set
#' `padding.left` to 0 as well.
#'
#' @param data Data frame. Its column names become the headings.
#' @param widths Relative column widths. By default they follow the content.
#' @param notes Footnotes.
#' @param orientation `"portrait"` or `"landscape"`.
#' @param group Name of a column with the group of each row, or `NULL`. The column is not
#'   printed: its value becomes a heading above the rows of the group.
#' @param level Level of each row, as numbers or as the name of a column with them, or
#'   `NULL`: 0 for a heading, 1 for a row below it, 2 for a row that belongs to that one.
#' @return A flextable. The first column is aligned to the left.
#' @export
#' @examples
#' tlf_table(data.frame(Factor = c("Sex", "Centre"), `p-value` = c("0.41", "0.73"),
#'                      check.names = FALSE), widths = c(3, 1))
#'
#' x <- data.frame(Part = c("Morning", "Morning", "Evening"), Dose = c("5 mg", "10 mg", "5 mg"),
#'                 Participants = c("9 (15.0)", "51 (85.0)", "60 (100)"))
#' ft <- tlf_table(x, group = "Part")
#' # Changed with flextable: one cell in bold, the first column wider
#' ft <- flextable::bold(ft, i = 3, j = "c2")
#' flextable::width(ft, j = "c1", width = 3)
tlf_table <- function(data, widths = NULL, notes = NULL, orientation = "portrait", group = NULL, level = NULL) {
  x <- as.data.frame(data, check.names = FALSE)
  if (is.character(level)) {
    need(x, level)
    from <- level
    level <- x[[from]]
    x[[from]] <- NULL
  }
  level <- level %||% rep(if (is.null(group)) 0 else 1, nrow(x))
  if (!is.numeric(level) || length(level) != nrow(x) || anyNA(level) || any(level < 0)) {
    stop2("level needs one number per row: 0 for a heading, 1 or more for the rows below it.")
  }
  if (!is.null(group)) {
    need(x, group)
    g <- as.character(x[[group]])
    g[is.na(g)] <- ""
    x[[group]] <- NULL
  }
  x[] <- lapply(x, function(v) minus(ifelse(is.na(v), "", as.character(v))))
  if (!is.null(group) && nrow(x)) {
    run <- cumsum(c(TRUE, g[-1] != g[-length(g)]))
    rows <- lapply(split(seq_along(g), run), function(i) {
      head <- x[1, , drop = FALSE]
      head[1, ] <- c(g[i[1]], rep("", length(x) - 1))
      rbind(head, x[i, , drop = FALSE])
    })
    level <- unlist(lapply(split(level, run), function(l) c(0, pmax(1, l))), use.names = FALSE)
    x <- do.call(rbind, unname(rows))
    rownames(x) <- NULL
  }
  header <- names(x)
  names(x) <- paste0("c", seq_along(x))
  heading <- level == 0 & any(level > 0)
  values <- lapply(x[-1], line_up, block = cumsum(heading))
  widths <- widths %||% listing_widths(x, header, page_width(orientation), size = 9)
  if (length(widths) != length(x)) stop2("widths needs ", length(x), " values, not ", length(widths), ".")
  result_ft(x, header, level, values, widths, notes = c(notes, data_note_table(FALSE)), orientation = orientation)
}

#' Change from baseline for several parameters
#'
#' A compact table for laboratory values and vital signs: mean and standard
#' deviation at baseline, at one later visit, and of the change, one block per
#' parameter. Only participants with both values count, so the change is the
#' difference of the two means.
#'
#' @inheritParams tlf_visits
#' @param data Data frame with one row per participant, parameter and visit, or
#'   `NULL` for the shell.
#' @param param Name of the column with the parameter.
#' @param at The later visit. Default: the last level of the visit column.
#' @param params Parameters printed in the shell.
#' @param total Add a column for all participants? By default only in a single-arm
#'   trial with several cohorts.
#' @param digits Decimal places of the raw values in the shell, one number or one per
#'   parameter. With data they are read from the values.
#' @return A flextable.
#' @export
#' @examples
#' study <- read_study(example_study())
#' tlf_change()
#' d <- example_trial_data(study)
#' tlf_change(d$advs)
tlf_change <- function(data = NULL, at = NULL, param = "PARAM", value = "AVAL",
                       change = "CHG", visit = "AVISIT", arm = "TRTA",
                       params = c("<Parameter 1 (unit)>", "<Parameter 2 (unit)>"),
                       total = has_total(study), digits = 0, N = NULL, study = current_study()) {
  shell <- is.null(data)
  if (shell) {
    arms <- column_labels(arm, study)
    at <- at %||% "Last visit"
    digits <- setNames(rep_len(digits, length(params)), params)
    N <- shell_n(c(arms, "Total"))
  } else {
    need(data, c(param, value, change, visit, arm))
    v <- data[[visit]]
    at <- at %||% (if (is.factor(v)) tail(levels(droplevels(v)), 1) else tail(unique(as.character(v)), 1))
    if (!at %in% as.character(v)) stop2("No visit '", at, "' in ", visit, ".")
    data <- data[as.character(v) == at & !is.na(data[[value]]) & !is.na(data[[change]]), , drop = FALSE]
    if (!nrow(data)) stop2("tlf_change(): no value and change at '", at, "'.")
    a <- as_arm(data[[arm]], study)
    arms <- levels(droplevels(a))
    p <- data[[param]]
    params <- if (is.factor(p)) levels(droplevels(p)) else unique(as.character(p))
  }
  if (total) arms <- c(arms, "Total")
  if (!shell) N <- header_n(N, data, a, arms)
  labels <- c("n", "Baseline, mean (SD)", paste0(at, ", mean (SD)"), "Change, mean (SD)")
  mean_sd <- function(x, d) paste0(fmt_num(mean(x), d), " (", if (length(x) > 1) fmt_num(sd(x), d) else "-", ")")
  rows <- list()
  for (z in params) {
    cells <- sapply(arms, function(k) {
      if (shell) return(c("XX", rep(describe_shell(digits[[z]])[2], 3)))
      r <- as.character(p) == z & !is.na(a) & in_column(a, k)
      if (!any(r)) return(c("0", "-", "-", "-"))
      y <- data[[value]][r]
      g <- data[[change]][r]
      d <- decimals(data[[value]][as.character(p) == z]) + 1
      c(sum(r), mean_sd(y - g, d), mean_sd(y, d), mean_sd(g, d))
    })
    rows <- c(rows, list(heading_row(z, arms), table_rows(labels, 1, cells)))
  }
  output_ft(do.call(rbind, rows), N, shell = shell, rule = "Mean and SD have one decimal more than the data.",
            notes = "Participants with a value at baseline and at the later visit. SD: standard deviation.")
}
