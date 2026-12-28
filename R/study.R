#' Read the metadata of a trial
#'
#' `study.yml` holds what the protocol, the analysis plan and the report have in
#' common: identifiers, sponsor, arms, objectives with their estimands, analysis
#' sets, sample size assumptions, and the version, date and history of each
#' document. `read_study()` reads the file and makes it the current study, which
#' all table functions use unless they are given another one.
#'
#' Numbers are kept as they are typed, so version `1.0` stays "1.0" and an arm
#' called `N` is not read as "no".
#'
#' @param file Path to the YAML file.
#' @return A list of class `trial_study`. `current_study()` returns the study
#'   read last, or the empty template if none has been read.
#' @seealso [check_study()], [create_trial()]
#' @export
#' @examples
#' study <- read_study(example_study())
#' study$id
#' current_study()$title
read_study <- function(file = "study.yml") {
  if (!file.exists(file)) {
    stop2("No study file at '", file, "'. create_trial() makes one.")
  }
  keep <- function(x) x
  yes <- function(x) if (tolower(x) == "true") TRUE else x
  no <- function(x) if (tolower(x) == "false") FALSE else x
  lines <- read_lines(file)
  study <- tryCatch(
    yaml::yaml.load(
      paste(lines, collapse = "\n"),
      handlers = list(
        "float#fix" = keep, "float#exp" = keep, "int" = keep, "int#hex" = keep,
        "int#oct" = keep, "bool#yes" = yes, "bool#no" = no
      ),
      eval.expr = FALSE
    ),
    error = function(e) stop2(unreadable(file, lines, conditionMessage(e)))
  )
  if (!is.list(study)) stop2("'", file, "' holds no fields.")
  study <- structure(study, class = "trial_study", file = normalizePath(file))
  if (!is_blank(study[["theme"]])) {
    theme <- study[["theme"]]
    if (!identical(theme, "clinical_teal")) theme <- file_of_study("theme", study, c("yml", "yaml"))
    study <- themed_study(study, theme)
  }
  the$study <- study
  study
}

# What to do about a study file that YAML cannot read. The reader names the line on
# which it gave up; the slip is on that line or on the one before.
unreadable <- function(file, lines, problem) {
  problem <- trimws(gsub("\\s+", " ", problem))
  if (!all(validUTF8(lines))) {
    return(paste0("'", file, "' is not saved as UTF-8 (line ", which(!validUTF8(lines))[1],
                  "). Save it again with this encoding; RStudio has it under File > Save with Encoding."))
  }
  at <- as.integer(sub("^line ", "", utils::tail(regmatches(problem, gregexpr("line [0-9]+", problem))[[1]], 1)))
  shown <- if (length(at)) {
    i <- intersect(c(at - 1L, at), seq_along(lines))
    paste0("\n", paste0(format(i, width = 5), " | ", lines[i], collapse = "\n"), "\n")
  }
  paste0("'", file, "' cannot be read", if (length(at)) paste0(" at line ", at, " or the one before it"), ".", shown %||% " ",
         "Text stands between \"double quotes\"; a quotation mark inside is written \\\". ",
         "Indent with blanks, not with tabs, and like the lines around.\n(", problem, ")")
}

#' @rdname read_study
#' @export
current_study <- function() {
  if (is.null(the$study)) {
    old <- the$study
    on.exit(the$study <- old)
    file <- tempfile(fileext = ".yml")
    on.exit(unlink(file), add = TRUE)
    write_lines(resolve_template(read_lines(pkg_file("templates", "study.yml"))), file)
    return(read_study(file))
  }
  the$study
}

#' Path to the study file of a finished example
#'
#' The filled-in `study.yml` of a trial that does not exist. With `create_trial(example
#' = TRUE)` you get a copy of it together with the finished documents of that trial.
#'
#' @param design `"parallel"`, `"crossover"`, `"within_person"`, `"dose_escalation"`, `"single_arm"`,
#'   `"adaptive"`, `"dose_selection"`, `"factorial"`, `"bioequivalence"`,
#'   `"equivalence"` for the parallel trial with `comparison = "equivalence"`,
#'   `"diagnostic"` for the study of the accuracy of two rapid tests, or `"withdrawal"`
#'   for the randomised withdrawal after an open run-in.
#' @return A file path.
#' @export
#' @examples
#' study <- read_study(example_study("crossover"))
#' study$title
example_study <- function(design = c("parallel", "crossover", "within_person", "dose_escalation", "single_arm", "adaptive",
                                     "dose_selection", "factorial", "bioequivalence", "equivalence", "diagnostic", "external_control",
                                     "withdrawal")) {
  design <- match.arg(design)
  pkg_file("examples", design, "study.yml")
}

#' @export
print.trial_study <- function(x, ...) {
  writeLines(strwrap(paste0("<trial> ", x$id %||% "[no id]", ": ", x$title %||% "[no title]"), exdent = 2))
  cat("  design:    ", x$design %||% "?", if (interim_type(x) != "none") paste0(", ", sub("_", " ", interim_type(x))),
      if (is_factorial(x)) ", 2 x 2 factorial",
      if (is_withdrawal(x)) ", randomised withdrawal after an open run-in",
      " (", x$product_type %||% "drug", ")\n", sep = "")
  cat(if (is_single(x)) "  cohorts:   " else "  arms:      ", paste(arm_labels(x), collapse = ", "), "\n", sep = "")
  for (doc in names(x$documents)) {
    info <- document_info(doc, x)
    cat(sprintf("  %-10s version %s, %s, %s\n", paste0(doc, ":"),
                info$version, info$date, info$status))
  }
  invisible(x)
}

# Version, date, status and title of one document, as printed
document_info <- function(document, study = current_study()) {
  d <- study$documents[[document]] %||% list()
  device <- identical(study$product_type, "device")
  title <- switch(document,
    protocol = if (device) "Clinical Investigation Plan" else "Clinical Trial Protocol",
    sap = "Statistical Analysis Plan",
    report = "Statistical Report",
    document
  )
  list(
    title = d$title %||% title,
    version = d$version %||% "[version]",
    date = format_date(d$date %||% "[date]"),
    status = d$status %||% "Draft",
    history = d$history %||% list()
  )
}

# "2026-01-15" becomes "15 Jan 2026" whatever the locale; other text is kept
format_date <- function(x) {
  x <- as.character(x)
  iso <- grepl("^\\d{4}-\\d{2}-\\d{2}$", x)
  if (any(iso)) {
    p <- strsplit(x[iso], "-", fixed = TRUE)
    x[iso] <- vapply(p, function(d) {
      paste(as.integer(d[3]), month.abb[as.integer(d[2])], d[1])
    }, "")
  }
  x
}

arm_ids <- function(study = current_study()) {
  vapply(study$arms, function(a) as.character(a$id %||% a$label %||% "[arm]"), "")
}

# Without a control the entries under `arms:` are cohorts with one treatment
is_single <- function(study) identical(study$design, "single_arm")
# Two treatments at the same time on two body sites (or eyes, or lesions) of each participant
is_within_person <- function(study) identical(study$design, "within_person")
# One or two index tests against a reference standard in one group of participants
is_diagnostic <- function(study) identical(study$design, "diagnostic")
# Its two sites (sites: in study.yml, first and second) and the two allocations (sequences:):
# the first allocation has the first arm on the first site, the second the second arm
within_allocations <- function(study) {
  arms <- arm_labels(study)[1:2]
  sites <- as.character(unlist(study$sites))
  if (length(sites) != 2 || any(is_placeholder(sites))) sites <- c("Left", "Right")
  labels <- as.character(unlist(study$sequences))
  if (length(labels) != 2 || any(is_placeholder(labels))) {
    labels <- c(paste0(arms[1], " ", tolower(sites[1]), ", ", arms[2], " ", tolower(sites[2])),
                paste0(arms[2], " ", tolower(sites[1]), ", ", arms[1], " ", tolower(sites[2])))
  }
  list(sites = sites, label = labels, first = arms, second = rev(arms))
}

# Kind of the primary endpoint. Files from before version 0.2 have no entry for it.
endpoint_types <- list(parallel = c("continuous", "binary", "time_to_event"), crossover = "continuous", within_person = "continuous",
                       single_arm = c("tumour_response", "binary"), diagnostic = "accuracy")
primary_type <- function(study) {
  if (is_bioequivalence(study)) return("none")
  if (is_external_control(study)) {
    x <- tolower(study$primary_endpoint %||% study$sample_size$type %||% "")
    return(if (x %in% external_endpoints) x else "binary")
  }
  known <- endpoint_types[[study$design %||% "parallel"]]
  type <- tolower(study$primary_endpoint %||% "")
  if (type %in% known) return(type)
  size <- tolower(study$sample_size$type %||% "")
  if (size == "performance_goal") "binary" else if (size %in% known) size else known[1] %||% "none"
}

# A single-arm trial with a tumour response has cohorts with two stages and graded
# events; one with a success rate is compared with a performance goal
is_tumour <- function(study) is_single(study) && primary_type(study) == "tumour_response"

# Cohorts with the same treatment are also shown together. One arm is its own total.
has_total <- function(study) is_single(study) && length(study$arms) > 1

# Words for the entry into the trial, and the flag of ADaM for it
entry <- function(study = current_study()) {
  if (is_single(study) || is_cluster(study) || is_diagnostic(study)) {
    list(yes = "Enrolled", no = "Not enrolled", text = "enrolled", flag = "ENRLFL")
  } else {
    list(yes = "Randomised", no = "Not randomised", text = "randomised", flag = "RANDFL")
  }
}

#' @rdname arm_labels
#' @export
control_arm <- function(study = current_study()) {
  # No arm has an empty label
  if (is_single(study) || is_diagnostic(study)) return("")
  if (!length(study$arms)) return("[control]")
  flag <- vapply(study$arms, function(a) isTRUE(a$control), NA)
  arm_labels(study)[if (any(flag)) which(flag)[1] else length(flag)]
}

objectives_of <- function(study, type = NULL) {
  obj <- study$objectives %||% list()
  if (is.null(type)) return(obj)
  Filter(function(o) identical(tolower(o$type %||% ""), type), obj)
}

#' Check a study file
#'
#' Looks for what goes wrong between documents: a version number that differs
#' from the last line of the version history, a primary objective without an
#' estimand, two arms with one label, an analysis plan finalised after the
#' database lock. A note reminds of what needs a decision, such as several
#' comparisons with the control.
#'
#' If only some of the documents are in the folder of the study file, the version
#' history of the others is not looked at. A plan names the version and date of
#' its protocol, whose history is kept elsewhere.
#'
#' @param study A study, or the path to a `study.yml`.
#' @return A data frame of class `trial_check` with the columns `level`
#'   (`"error"` or `"note"`), `where` and `message`; no rows if nothing was
#'   found.
#' @export
#' @examples
#' check_study(example_study())
check_study <- function(study = current_study()) {
  if (is.character(study)) study <- read_study(study)
  found <- list()
  add <- function(level, where, ...) {
    found[[length(found) + 1]] <<- data.frame(
      level = level, where = where, message = paste0(...)
    )
  }

  for (f in c("id", "title", "design")) {
    if (is_blank(study[[f]])) add("error", f, "is empty")
  }
  designs <- c("parallel", "crossover", "within_person", "dose_escalation", "single_arm", "diagnostic")
  if (!is_blank(study$design) && !study$design %in% designs) {
    add("error", "design", "is '", study$design, "'; use ", paste(designs, collapse = ", "))
  }
  if (!(study$product_type %||% "drug") %in% c("drug", "device")) {
    add("error", "product_type", "is '", study$product_type, "'; use drug or device")
  }
  if (is_blank(study$sponsor$name)) add("error", "sponsor: name", "is empty")
  kinds <- if (is_external_control(study)) external_endpoints else endpoint_types[[study$design %||% "parallel"]]
  if (!is_blank(study$primary_endpoint) && !is.null(kinds) && !study$primary_endpoint %in% kinds) {
    add("error", "primary_endpoint", "is '", study$primary_endpoint, "'; for this design use ", paste(kinds, collapse = " or "))
  }
  if (!is_blank(study$comparison) && !study$comparison %in% c("superiority", "noninferiority", "equivalence")) {
    add("error", "comparison", "is '", study$comparison, "'; use superiority, noninferiority or equivalence")
  }
  if (is_within_person(study)) {
    if (length(study$arms) != 2) add("error", "arms", "a within-person trial has two treatments, one for each of the two sites")
    if (is_cluster(study) || !is.null(study$interim) || is_equivalence(study)) {
      add("error", "design", "within_person is written for two sites of each participant and a test of superiority or ",
          "non-inferiority, without clusters or an interim analysis")
    }
    # read_study() gives numbers as text
    r <- study$sample_size$correlation
    if (!is_blank(r) && !is_placeholder(r)) {
      v <- suppressWarnings(as.numeric(r))
      if (length(v) != 1 || is.na(v) || v <= -1 || v >= 1) {
        add("error", "sample_size: correlation", "is the correlation between the two sites of a participant, between -1 and 1")
      }
    }
  }
  if (is_diagnostic(study)) {
    tests <- index_tests(study)
    if (!nrow(tests) || nrow(tests) > 2) {
      add("error", "index_tests", "a diagnostic accuracy study has one or two index tests, each with an id and a label")
    } else if (any(!nzchar(tests$id)) || anyDuplicated(tests$id)) {
      add("error", "index_tests", "each index test needs its own id")
    }
    for (f in c("target_condition", "reference_standard")) if (is_blank(study[[f]])) add("error", f, "is empty")
    if (is_cluster(study) || !is.null(study$interim) || is_noninferiority(study) || is_equivalence(study)) {
      add("error", "design", "a diagnostic accuracy study is written without clusters, an interim analysis or a comparison ",
          "of non-inferiority or equivalence")
    }
  }
  if (!is.null(study$interim)) {
    it <- tryCatch(interim_design(study), error = function(e) e)
    if (inherits(it, "error")) {
      add("error", "interim", conditionMessage(it))
    } else if (identical(it$type, "dose_selection")) {
      if (!identical(study$design %||% "parallel", "parallel") || length(study$arms) < 3 || is_noninferiority(study) || is_equivalence(study) ||
          is_cluster(study) || !identical(primary_type(study), "continuous")) {
        add("error", "interim", "the selection of a dose is written for two or more doses and one control in parallel groups, ",
            "a test of superiority and a continuous endpoint")
      }
    } else if (!is.null(it)) {
      if (!identical(study$design %||% "parallel", "parallel") || length(study$arms) != 2 || is_noninferiority(study) || is_equivalence(study) ||
          is_cluster(study) || !primary_type(study) %in% c("continuous", "binary")) {
        add("error", "interim", "is written for two arms in parallel groups, a test of superiority and a continuous or binary endpoint")
      }
      if (identical(it$type, "adaptive") && !anyNA(c(it$conditional_power, it$promising, it$max_increase))) {
        if (it$conditional_power <= 0 || it$conditional_power >= 1) add("error", "interim", "conditional_power is a probability between 0 and 1")
        if (it$promising < 0 || it$promising >= it$conditional_power) add("error", "interim", "promising is at least 0 and below conditional_power")
        if (it$max_increase < 1) add("error", "interim", "max_increase is 1 or more: the second stage is not made smaller")
      }
    }
  }
  if (is_factorial(study)) {
    for (p in factorial_problems(study)) add("error", "factors", p)
    if (!identical(study$design %||% "parallel", "parallel") || is_noninferiority(study) || is_equivalence(study) || is_cluster(study) ||
        !is.null(study$interim) || !identical(primary_type(study), "continuous")) {
      add("error", "factors", "a factorial trial is written for parallel groups, a test of superiority and a continuous ",
          "endpoint, without an interim analysis")
    }
  }
  if (is_withdrawal(study)) for (p in withdrawal_problems(study)) add("error", "run_in", p)
  if (is_external_control(study)) {
    for (p in external_problems(study)) add("error", "external_control", p)
    placeholders <- attr(external_covariates(study), "placeholders")
    if (length(placeholders)) {
      add("note", "external_control: covariates", paste0("left out of simulated data and weights until its id and type are filled in: ",
                                                         paste(placeholders, collapse = ", ")))
    }
  }
  if (is_equivalence(study) && (!identical(study$design %||% "parallel", "parallel") || length(study$arms) != 2 ||
                                is_cluster(study) || !primary_type(study) %in% c("continuous", "binary"))) {
    add("error", "comparison", "equivalence is written for two arms in parallel groups with a continuous or binary ",
        "endpoint, without clusters")
  }
  files <- documents_beside(study)
  fields <- fields_of(files)
  for (f in c("design_text", "centres", "duration")) {
    if (is_blank(study[[f]]) && (is.null(fields) || f %in% fields)) add("note", f, "is empty, which leaves a gap in the text")
  }

  # Arms
  if (!length(study$arms)) {
    add("error", "arms", "no arm is defined")
  } else {
    dup <- unique(arm_labels(study)[duplicated(arm_labels(study))])
    if (length(dup)) add("error", "arms", "label used twice: ", paste(dup, collapse = ", "))
    dup <- unique(arm_ids(study)[duplicated(arm_ids(study))])
    if (length(dup)) add("error", "arms", "id used twice: ", paste(dup, collapse = ", "))
    if (is_diagnostic(study)) {
      if (length(study$arms) != 1 || isTRUE(study$arms[[1]]$control)) {
        add("error", "arms", "a diagnostic accuracy study has one group of participants and no control")
      }
    } else if (is_single(study)) {
      if (any(vapply(study$arms, function(a) isTRUE(a$control), NA))) {
        add("error", "arms", "a single-arm trial has no control; the entries are its cohorts")
      }
      if (length(study$arms) > 1) {
        add("note", "arms", length(study$arms), " cohorts: state how multiplicity is handled")
      }
    } else if (length(study$arms) > 2 && !identical(study$design, "dose_escalation") && interim_type(study) != "dose_selection" &&
               !is_factorial(study)) {
      # The closed test of a design that selects a dose handles the multiplicity, and a
      # factorial trial compares each treatment with its control at the margins
      add("note", "arms", length(study$arms) - 1,
          " comparisons with the control: state how multiplicity is handled")
    }
  }

  # Objectives and estimands
  primary <- objectives_of(study, "primary")
  if (!length(primary)) add("error", "objectives", "no primary objective")
  # A factorial trial has one primary objective for each of its two treatments
  if (length(primary) > 1 && !(is_factorial(study) && length(primary) == 2)) {
    add("note", "objectives", length(primary),
        " primary objectives: state how multiplicity is handled")
  }
  for (i in seq_along(study$objectives)) {
    o <- study$objectives[[i]]
    where <- paste0("objectives, item ", i)
    if (is_blank(o$objective)) add("error", where, "has no objective text")
    if (is_blank(o$endpoint)) add("error", where, "has no endpoint")
    # An estimand is the effect of a treatment (ICH E9(R1)): neither a dose escalation nor a
    # study of diagnostic accuracy has one
    if (identical(tolower(o$type %||% ""), "primary") && !identical(study$design, "dose_escalation") &&
        !is_diagnostic(study)) {
      if (is.null(o$estimand)) {
        add("error", where, "is primary and has no estimand (ICH E9(R1))")
      }
    }
    if (!is.null(o$estimand)) {
      for (a in c("population", "treatment", "variable", "summary")) {
        if (is_blank(o$estimand[[a]])) add("error", where, "estimand lacks '", a, "'")
      }
      if (!length(o$estimand$intercurrent_events)) {
        add("error", where, "estimand names no intercurrent event")
      }
      for (e in o$estimand$intercurrent_events) {
        s <- tolower(e$strategy %||% "")
        if (!is_placeholder(s) && !s %in% ice_strategies) {
          add("error", where, "strategy '", e$strategy %||% "", "' is not one of the five in ICH E9(R1): ",
              paste(ice_strategies, collapse = ", "))
        }
      }
    }
  }

  # Versions
  for (doc in names(study$documents)) {
    d <- study$documents[[doc]]
    where <- paste0("documents: ", doc)
    if (is_blank(d$version)) add("error", where, "has no version")
    if (is_blank(d$date)) add("error", where, "has no date")
    if (!is_blank(d$date) && !is_placeholder(d$date) && !is_iso_date(d$date)) {
      add("error", where, "date '", d$date, "' is not a date written as YYYY-MM-DD")
    }
    if (length(files) && !doc %in% names(files)) next
    h <- d$history
    if (!length(h)) {
      add("note", where, "has no version history")
      next
    }
    last <- h[[length(h)]]
    if (!identical(as.character(last$version), as.character(d$version))) {
      add("error", where, "version is ", d$version, " but the history ends with ",
          last$version %||% "no version")
    }
    if (!identical(as.character(last$date), as.character(d$date))) {
      add("error", where, "date is ", d$date, " but the history ends with ",
          last$date %||% "no date")
    }
    v <- vapply(h, function(z) as.character(z$version %||% ""), "")
    if (anyDuplicated(v)) add("error", where, "history lists a version twice: ",
                              paste(unique(v[duplicated(v)]), collapse = ", "))
    dates <- vapply(h, function(z) as.character(z$date %||% ""), "")
    if (all(vapply(dates, is_iso_date, NA)) && is.unsorted(as.Date(dates))) {
      add("error", where, "history dates are not in order")
    }
  }
  lock <- study$milestones$database_lock
  sap <- study$documents$sap
  if (is_iso_date(lock) && is_iso_date(sap$date) && as.Date(sap$date) > as.Date(lock)) {
    add("error", "documents: sap", "date ", sap$date, " is after the database lock on ", lock)
  }

  # Sample size
  size <- tolower(study$sample_size$type %||% "none")
  fits <- switch(size, two_stage = "tumour_response", performance_goal = "binary", none = NULL, size)
  if (!is.null(fits) && !is_blank(study$primary_endpoint) && study$primary_endpoint %in% kinds && fits != study$primary_endpoint) {
    add("error", "sample_size", "type is ", size, ", but the primary endpoint is ", study$primary_endpoint)
  }
  if (!is_blank(study$sample_size$margin) && !is_noninferiority(study) && !is_equivalence(study)) {
    add("error", "sample_size", "a margin is given, but the comparison is neither noninferiority nor equivalence")
  }
  n <- tryCatch(sample_size(study), error = function(e) e)
  if (inherits(n, "error")) {
    add("error", "sample_size", conditionMessage(n))
  } else {
    if (n$type == "none" && is_blank(study$sample_size$planned)) {
      add("error", "sample_size", "planned is empty, and type none calculates no number")
    }
    if (isTRUE(n$planned < n$randomised)) {
      add("error", "sample_size", n$planned, " participants are planned but the assumptions need ",
          n$randomised)
    }
    # A design typed into the file has to keep the error rates stated there
    if (!is.null(n$stages) && isTRUE(n$stages$type1 > n$alpha + 1e-9)) {
      add("error", "sample_size", "the stages have a type I error of ", fmt_num(100 * n$stages$type1, 1),
          "%, more than alpha")
    }
    if (!is.null(n$stages) && isTRUE(n$stages$power < n$power - 1e-9)) {
      add("error", "sample_size", "the stages have a power of ", fmt_num(100 * n$stages$power, 1),
          "%, less than stated")
    }
  }

  left <- placeholders_in_study(study, fields)
  if (length(left)) {
    add("note", "all fields", length(left), " still hold a [placeholder]; check_placeholders() lists them")
  }

  out <- if (length(found)) do.call(rbind, found) else {
    data.frame(level = character(), where = character(), message = character())
  }
  out <- out[order(match(out$level, c("error", "note"))), , drop = FALSE]
  rownames(out) <- NULL
  structure(out, class = c("trial_check", "data.frame"), title = study$id %||% "study")
}

is_iso_date <- function(x) {
  if (is_blank(x) || !grepl("^\\d{4}-\\d{2}-\\d{2}$", as.character(x)[1])) return(FALSE)
  !is.na(tryCatch(as.Date(as.character(x)[1], format = "%Y-%m-%d"), error = function(e) NA))
}

# The five strategies of ICH E9(R1), A.3.2
ice_strategies <- c(
  "treatment policy", "hypothetical", "composite variable",
  "while on treatment", "principal stratum"
)

#' @export
print.trial_check <- function(x, ...) {
  if (!nrow(x)) {
    cat("No problems found in ", attr(x, "title"), ".\n", sep = "")
    return(invisible(x))
  }
  cat(sum(x$level == "error"), " error(s), ", sum(x$level == "note"), " note(s) in ",
      attr(x, "title"), "\n", sep = "")
  cat(sprintf("  %-5s  %s: %s\n", x$level, x$where, x$message), sep = "")
  invisible(x)
}
