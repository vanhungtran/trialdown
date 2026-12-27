# The master templates hold blocks that apply to some trials only:
#
#   <!-- if: design == "crossover" -->
#   ...
#   <!-- end -->
#
# (in YAML, CSV and R code: "# if: ..." and "# end"). The blocks are resolved
# once, when a document is created, so the file the user edits is plain text.

template_options <- function(design = "parallel", product = "drug", pk = FALSE,
                             multicentre = !cluster, report = "tables", endpoint = NULL,
                             comparison = "superiority", cluster = FALSE, interim = "none", factorial = FALSE,
                             bioequivalence = FALSE, withdrawal = FALSE, external_control = FALSE) {
  if (design == "external_control") { design <- "single_arm"; external_control <- TRUE }
  # The endpoints of a bioequivalence study are pharmacokinetic parameters
  if (bioequivalence) {
    if (!is.null(endpoint) && !identical(endpoint, "none")) {
      stop2("A bioequivalence study has pharmacokinetic parameters as endpoints; leave endpoint out.")
    }
    endpoint <- "none"
    pk <- TRUE
  }
  # The primary endpoint of a randomised withdrawal is usually the time to relapse
  endpoint <- endpoint %||% if (external_control) "binary" else if (withdrawal) "time_to_event" else usual_endpoint(design, product)
  check_options(design, product, multicentre, endpoint, comparison, cluster, interim, factorial, bioequivalence, withdrawal, external_control)
  if (design == "diagnostic" && pk) stop2("A study of diagnostic accuracy has no pharmacokinetic sections; use pk = FALSE.")
  tumour <- endpoint == "tumour_response"
  list(design = design, product = product, pk = pk, multicentre = multicentre, report = report, endpoint = endpoint,
       comparison = comparison, noninferiority = comparison == "noninferiority", equivalence = comparison == "equivalence",
       cluster = cluster,
       comparative = design %in% c("parallel", "crossover", "within_person") && !bioequivalence, tumour = tumour, goal = design == "single_arm" && !tumour && !external_control,
       interim = interim, bounds = interim %in% c("group_sequential", "adaptive"), selection = interim == "dose_selection",
       factorial = factorial, bioequivalence = bioequivalence, diagnostic = design == "diagnostic", withdrawal = withdrawal, external_control = external_control)
}

# A group sequential, adaptive or dose-selection trial is a parallel trial with an interim analysis:
# study.yml has design: parallel and a section interim:. A factorial trial is a parallel trial
# with a section factors: (see factorial.R), a bioequivalence study a cross-over with a section
# bioequivalence: (see be.R), a randomised withdrawal a parallel trial with a section run_in:
# (see withdrawal.R)
interim_designs <- c("group_sequential", "adaptive", "dose_selection")
interim_type <- function(study) {
  type <- tolower(study$interim$type %||% "none")
  if (type %in% interim_designs) type else "none"
}

# The name of a design as the user gives it: a parallel trial with an interim analysis
# is "group_sequential", "adaptive" or "dose_selection"
design_name <- function(study) {
  if (is_external_control(study)) return("external_control")
  if (is_bioequivalence(study)) return("bioequivalence")
  if (is_factorial(study)) return("factorial")
  if (is_withdrawal(study)) return("withdrawal")
  type <- interim_type(study)
  if (type == "none") study$design %||% "parallel" else type
}

# The folder of the finished example of a design
example_name <- function(options) {
  if (isTRUE(options$external_control)) return("external_control")
  if (isTRUE(options$bioequivalence)) return("bioequivalence")
  if (isTRUE(options$factorial)) return("factorial")
  if (isTRUE(options$withdrawal)) return("withdrawal")
  if (isTRUE(options$equivalence)) return("equivalence")
  if (is.null(options$interim) || identical(options$interim, "none")) options$design else options$interim
}

usual_endpoint <- function(design, product = "drug") {
  if (design == "single_arm" && product == "device") "binary" else endpoint_types[[design]][1] %||% "none"
}

# The kinds of trial for which the templates have text
check_options <- function(design, product, multicentre, endpoint, comparison, cluster, interim = "none", factorial = FALSE,
                          bioequivalence = FALSE, withdrawal = FALSE, external_control = FALSE) {
  if (external_control && design != "single_arm") stop2("An external-control study starts from design = \"single_arm\".")
  if (external_control && !(endpoint %in% c("continuous", "binary", "time_to_event"))) {
    stop2("External-control text is written for continuous, binary or time_to_event endpoints.")
  }
  if (external_control && (product != "drug" || comparison != "superiority" || cluster || interim != "none" || factorial || bioequivalence || withdrawal)) {
    stop2("The text on an external-control study is written for a drug, one treatment cohort and no randomisation, clusters or interim analysis.")
  }
  if (bioequivalence && (design != "crossover" || comparison != "superiority" || cluster || interim != "none" ||
                         factorial || product != "drug")) {
    stop2("The text on bioequivalence is written for a single dose of a drug in a 2 x 2 cross-over, without an interim analysis.")
  }
  if (design == "diagnostic" && (product != "device" || comparison != "superiority" || cluster || interim != "none" ||
                                 factorial || bioequivalence)) {
    stop2("The text on diagnostic accuracy is written for one or two index tests that are devices (product = \"device\"), ",
          "in one group of participants, without a comparison of arms, clusters or an interim analysis.")
  }
  if (factorial && (design != "parallel" || endpoint != "continuous" || comparison != "superiority" || cluster ||
                    interim != "none" || product != "drug")) {
    stop2("The text on factorial trials is written for a drug in parallel groups, a test of superiority and ",
          "endpoint = \"continuous\", without an interim analysis.")
  }
  if (withdrawal && (design != "parallel" || !endpoint %in% c("time_to_event", "binary") || comparison != "superiority" ||
                     cluster || interim != "none" || factorial || product != "drug")) {
    stop2("The text on randomised withdrawal is written for a drug in two parallel groups after an open run-in, a test of ",
          "superiority and endpoint = \"time_to_event\" or \"binary\", without clusters or an interim analysis.")
  }
  known <- if (bioequivalence) "none" else endpoint_types[[design]] %||% "none"
  if (!external_control && !endpoint %in% known) {
    stop2("The templates for design = \"", design, "\" ", if (identical(known, "none")) "have no primary endpoint of efficacy, so leave endpoint out." else
      paste0("have text for endpoint = ", paste0("\"", known, "\"", collapse = " or "), ", not for \"", endpoint, "\"."))
  }
  if (endpoint == "tumour_response" && product == "device") {
    stop2("The text on a tumour response is written for a drug. For a device use endpoint = \"binary\".")
  }
  if (comparison == "noninferiority" && !design %in% c("parallel", "crossover", "within_person")) {
    stop2("Non-inferiority needs a control group: use design = \"parallel\", \"crossover\" or \"within_person\".")
  }
  if (comparison == "equivalence" && (design != "parallel" || endpoint != "continuous" || cluster)) {
    stop2("The text on equivalence is written for two arms in parallel groups with endpoint = \"continuous\", ",
          "without clusters.")
  }
  if (cluster && (design != "parallel" || endpoint == "time_to_event")) {
    stop2("The text on randomised clusters is written for design = \"parallel\" with endpoint = \"continuous\" or \"binary\".")
  }
  if (cluster && multicentre) {
    stop2("With cluster = TRUE the clusters take the place of the centres; use multicentre = FALSE.")
  }
  if (interim == "dose_selection" && (design != "parallel" || endpoint != "continuous" || comparison != "superiority" ||
                                      cluster || product != "drug")) {
    stop2("The text on the selection of a dose is written for a drug in parallel groups, a test of superiority and ",
          "endpoint = \"continuous\".")
  }
  if (interim != "none" && (design != "parallel" || !endpoint %in% c("continuous", "binary") ||
                            comparison != "superiority" || cluster)) {
    stop2("The text on interim analyses is written for two arms in parallel groups, a test of superiority and ",
          "endpoint = \"continuous\" or \"binary\".")
  }
}

# The analysis plan of a trial with a tumour response has a master of its own, because
# its text differs throughout, and so has each document of a study of diagnostic accuracy
master_file <- function(document, options) {
  if (isTRUE(options$diagnostic)) return(paste0(document, "-diagnostic.Rmd"))
  if (document == "sap" && options$tumour) "sap-single_arm.Rmd" else paste0(document, ".Rmd")
}

resolve_template <- function(lines, options = template_options()) {
  start <- "^\\s*(<!--|#)\\s*if:\\s*(.+?)\\s*(-->)?\\s*$"
  end <- "^\\s*(<!--|#)\\s*end\\s*(-->)?\\s*$"
  opens <- grepl(start, lines, perl = TRUE)
  marks <- which(opens | grepl(end, lines, perl = TRUE))
  value <- vapply(unique(sub(start, "\\2", lines[opens], perl = TRUE)), function(cond) {
    v <- eval(parse(text = cond), options, baseenv())
    if (!is.logical(v) || length(v) != 1 || is.na(v)) stop2("Template condition is not TRUE or FALSE: ", cond)
    v
  }, NA)
  keep <- rep(TRUE, length(lines))
  stack <- logical()
  for (m in seq_along(marks)) {
    i <- marks[m]
    if (opens[i]) {
      stack <- c(stack, value[[sub(start, "\\2", lines[i], perl = TRUE)]])
    } else {
      if (!length(stack)) stop2("Template line ", i, " ends a block that was not opened.")
      stack <- stack[-length(stack)]
    }
    # The lines up to the next mark
    keep[i:c(marks, length(lines) + 1)[m + 1]] <- all(stack)
    keep[i] <- FALSE
  }
  keep <- keep[seq_along(lines)]
  if (length(stack)) stop2("Template has ", length(stack), " block(s) without an end.")
  out <- lines[keep]
  # A removed block leaves two blank lines behind; keep one
  blank <- !nzchar(trimws(out))
  out[!(blank & c(FALSE, head(blank, -1)))]
}

#' Create the files of a trial
#'
#' Makes a folder with `study.yml`, `schedule.csv`, `references.bib`, one R Markdown
#' file per document and a project file for RStudio. The files are yours to edit from
#' then on.
#'
#' There are two ways to start:
#' * **A template** (the default) has the headings and the standard text for the design
#'   and the product, instructions to the writer, code for the tables and figures, and
#'   `[placeholders]` for what only you know.
#' * **A finished example** (`example = TRUE`) is a complete document of an invented
#'   trial, with its text, statistical methods, simulated data, tables, figures and
#'   references. Read it to see where a template leads, or change it into your own.
#'
#' @param path Folder to create. It may exist, but files in it are not
#'   overwritten.
#' @param design `"parallel"`, `"crossover"`, `"within_person"` (two treatments at the
#'   same time on two body sites of each participant, such as the left and the right
#'   side; also called split-body or split-face), `"dose_escalation"` (single and
#'   multiple ascending doses), `"single_arm"` (one treatment without a control),
#'   `"group_sequential"` (two arms in parallel groups with interim analyses that can stop
#'   the trial), `"adaptive"` (two arms in parallel groups with one interim analysis
#'   that can also enlarge the second stage) or `"dose_selection"` (several doses against
#'   one control; the interim analysis selects one dose for the second stage). These
#'   three are parallel trials with an `interim:` section in `study.yml`; see
#'   [interim_design()] and [selection_test()]. `"factorial"` is a 2 x 2 factorial trial
#'   of two treatments, each against its own control, in four parallel arms, with a
#'   `factors:` section in `study.yml`; see [factorial_effects()]. `"bioequivalence"` is a
#'   single-dose 2 x 2 cross-over of a test and a reference product, compared by average
#'   bioequivalence of pharmacokinetic parameters, with a `bioequivalence:` section in
#'   `study.yml`; see [be_anova()]. `"diagnostic"` is a study of the accuracy of one or
#'   two index tests against a reference standard in one group of participants, with
#'   `index_tests:`, `target_condition:` and `reference_standard:` in `study.yml`; see
#'   [accuracy()] and [tlf_accuracy()]. `"withdrawal"` is a randomised withdrawal: all
#'   participants take the test product open label in a run-in, and those who meet the
#'   criterion for randomisation are randomised to continue it or to switch to placebo; a
#'   parallel trial with a `run_in:` section in `study.yml`, for a drug, with the time to
#'   relapse (the default) or a relapse by a fixed time as primary endpoint.
#' @param product `"drug"` or `"device"`. A device changes the safety
#'   definitions, the identifiers and the title of the protocol. The text on diagnostic
#'   accuracy is written for index tests that are devices, so there the default is
#'   `"device"`.
#' @param documents Which documents to create.
#' @param report `"tables"` for a report of tables, listings and figures, or
#'   `"csr"` for a full clinical study report in the order of ICH E3. Default: a
#'   template of the first kind, or a finished example of the second.
#' @param pk Include pharmacokinetic sections? Default: only for dose
#'   escalation.
#' @param multicentre Include the text on several centres?
#' @param style Colours: `"navy"`, `"teal"` or `"grey"`.
#' @param example Create the finished example of the design instead of a template?
#'   There is one trial for each design, with the defaults of all other arguments.
#' @param endpoint Kind of the primary endpoint: `"continuous"`, or for a parallel design
#'   also `"binary"` or `"time_to_event"`. For a single arm `"tumour_response"` (cohorts
#'   with two stages; the default for a drug) or `"binary"` (a success rate that is
#'   compared with a performance goal; the default for a device). For a diagnostic study
#'   `"accuracy"` (sensitivity and specificity against the reference standard).
#' @param comparison `"superiority"` or, in a trial with a control, `"noninferiority"`, or
#'   `"equivalence"` for two arms in parallel groups with a continuous endpoint.
#' @param cluster Are groups of participants randomised, such as practices or schools?
#'   For a parallel design with a continuous or binary endpoint.
#' @return The folder, invisibly.
#' @seealso [render_trial()] for the next step.
#' @export
#' @examples
#' old <- setwd(tempdir())
#'
#' # A template to fill in
#' create_trial("my-trial", design = "crossover")
#' list.files("my-trial")
#'
#' # A non-inferiority trial with the time to an event as primary endpoint
#' create_trial("my-other-trial", design = "parallel", endpoint = "time_to_event",
#'              comparison = "noninferiority", documents = "sap")
#'
#' # A trial with an interim analysis that can stop it or enlarge its second stage
#' create_trial("my-adaptive-trial", design = "adaptive", documents = "sap")
#'
#' # The finished documents of an invented trial
#' create_trial("example-trial", design = "crossover", example = TRUE)
#' check_placeholders("example-trial")
#' setwd(old)
create_trial <- function(path,
                         design = c("parallel", "crossover", "within_person", "dose_escalation", "single_arm", "external_control",
                                    "group_sequential", "adaptive", "dose_selection", "factorial", "bioequivalence",
                                    "diagnostic", "withdrawal"),
                         product = c("drug", "device"),
                         documents = c("protocol", "sap", "report"),
                         report = if (example) "csr" else "tables",
                         pk = design == "dose_escalation",
                         multicentre = design %in% c("parallel", "single_arm", "external_control", "diagnostic") && !cluster,
                         style = c("navy", "teal", "grey"),
                         example = FALSE,
                         endpoint = NULL,
                         comparison = c("superiority", "noninferiority", "equivalence"),
                         cluster = FALSE) {
  design <- match.arg(design)
  external_control <- design == "external_control"
  interim <- if (design %in% interim_designs) design else "none"
  factorial <- design == "factorial"
  withdrawal <- design == "withdrawal"
  if (interim != "none" || factorial || withdrawal) design <- "parallel"
  if (external_control) design <- "single_arm"
  bioequivalence <- design == "bioequivalence"
  if (bioequivalence) {
    design <- "crossover"
    pk <- TRUE
  }
  # The index tests of a diagnostic study are devices
  product <- if (missing(product) && design == "diagnostic") "device" else match.arg(product)
  report <- match.arg(report, c("tables", "csr"))
  style <- match.arg(style)
  documents <- match.arg(documents, several.ok = TRUE)
  comparison <- match.arg(comparison)
  if (!is.null(endpoint)) endpoint <- match.arg(endpoint, unique(unlist(endpoint_types)))
  opts <- template_options(design, product, pk, multicentre, report, endpoint, comparison, cluster, interim, factorial,
                           bioequivalence, withdrawal, external_control)
  if (example) check_example(opts)

  new <- trial_files(documents, opts, example)
  new[["study.yml"]] <- sub("^style: .*$", paste("style:", style), new[["study.yml"]])
  exists <- names(new)[file.exists(file.path(path, names(new)))]
  if (length(exists)) {
    stop2("Not overwriting ", paste(exists, collapse = ", "), " in '", path, "'.")
  }
  dir.create(path, showWarnings = FALSE, recursive = TRUE)
  for (f in names(new)) write_lines(new[[f]], file.path(path, f))
  files <- c(names(new), add_project_file(path))

  message("Created ", path, if (example) ", the finished example of an invented trial", ":\n",
          paste0("  ", format(files), "  ", purpose_of(files), collapse = "\n"), "\nNext: ",
          if (example) "read the files and change what you like. " else paste0(
            "fill in study.yml and the text. check_placeholders(\"", path, "\") lists what is open.\n"),
          "render_trial(\"", path, "\") writes the Word ", if (length(documents) > 1) "files." else "file.")
  invisible(path)
}

purpose_of <- function(files) {
  known <- c("study.yml" = "facts that the documents share, typed once", "schedule.csv" = "schedule of assessments",
             "references.bib" = "references", "simulate-data.R" = "simulated data of the report",
             "statistics.R" = "functions for the statistical methods of the report",
             "protocol.Rmd" = "text of the protocol", "sap.Rmd" = "text and table shells of the analysis plan",
             "report.Rmd" = "text, tables and figures of the report")
  out <- unname(known[files])
  out[grepl("\\.Rproj$", files)] <- "opens the folder in RStudio"
  out
}

# The new files of a trial with their lines: templates, or the finished example
trial_files <- function(documents, options, example = FALSE) {
  files <- c("study.yml", "schedule.csv", "references.bib", if (example && "report" %in% documents) example_code(example_name(options)))
  source <- if (example) function(f) pkg_file("examples", example_name(options), f) else function(f) pkg_file("templates", f)
  out <- lapply(setNames(files, files), function(f) resolve_template(read_lines(source(f)), options))
  for (doc in documents) out[[paste0(doc, ".Rmd")]] <- document_lines(doc, options, example)
  if (example && options$report == "tables") {
    # The title of a full report, such as Clinical Study Report or Clinical Performance Study Report
    out[["study.yml"]] <- sub("^(\\s+)title: Clinical [A-Za-z ]*Report\\s*$", "\\1title: Statistical Report", out[["study.yml"]])
  }
  out
}

# The R files of a finished example: simulated data and, where the report needs them,
# functions for its statistical methods
example_code <- function(design) list.files(pkg_file("examples", design), "\\.R$")

document_lines <- function(document, options, example = FALSE) {
  file <- if (example) pkg_file("examples", example_name(options), paste0(document, ".Rmd")) else
    pkg_file("templates", master_file(document, options))
  lines <- resolve_template(read_lines(file), options)
  if (options$product == "device") lines <- device_wording(lines)
  lines
}

# There is one finished trial for each design, and no text for another product or
# with other sections
check_example <- function(options) {
  design <- options$design
  if (options$product == "device" && !isTRUE(options$diagnostic)) {
    stop2("The only device example is that of design = \"diagnostic\"; use example = FALSE for the template.")
  }
  if (identical(options$interim, "group_sequential")) {
    stop2("The finished example with an interim analysis is that of design = \"adaptive\"; without the change of the ",
          "sample size it is a group sequential trial. Use example = FALSE for the template of a group sequential trial.")
  }
  if (!nzchar(system.file("examples", example_name(options), package = "trialdown"))) {
    stop2("There is no finished example of design = \"", example_name(options), "\" yet; use example = FALSE for the template.")
  }
  own <- template_options(design, product = options$product,
                          pk = design == "dose_escalation" || isTRUE(options$bioequivalence),
                          multicentre = design %in% c("parallel", "single_arm", "diagnostic"), interim = options$interim %||% "none",
                          factorial = isTRUE(options$factorial), bioequivalence = isTRUE(options$bioequivalence),
                          withdrawal = isTRUE(options$withdrawal),
                          external_control = isTRUE(options$external_control),
                          comparison = if (isTRUE(options$equivalence)) "equivalence" else "superiority")
  for (k in c("pk", "endpoint", "comparison", "cluster", "multicentre")) {
    if (!identical(options[[k]], own[[k]])) {
      stop2("The finished example of this design has ", k, " = ", own[[k]], "; use example = FALSE for a template with ",
            k, " = ", options[[k]], ".")
    }
  }
}

# With a project file RStudio opens the folder as a project, and the working
# directory is the folder of the trial
add_project_file <- function(path) {
  if (length(list.files(path, "\\.Rproj$"))) return(NULL)
  file <- paste0(basename(normalizePath(path)), ".Rproj")
  write_lines(c("Version: 1.0", "", "RestoreWorkspace: No", "SaveWorkspace: No", "AlwaysSaveHistory: No", "",
                "EnableCodeIndexing: Yes", "UseSpacesForTab: Yes", "NumSpacesForTab: 2", "Encoding: UTF-8", "",
                "RnwWeave: knitr", "LaTeX: pdfLaTeX", "", "AutoAppendNewline: Yes"), file.path(path, file))
  file
}

add_document <- function(document, path, options, example = FALSE) {
  file <- file.path(path, paste0(document, ".Rmd"))
  if (file.exists(file)) stop2("Not overwriting '", file, "'.")
  write_lines(document_lines(document, options, example), file)
  if (example && document == "report") {
    for (f in example_code(example_name(options))) {
      if (!file.exists(file.path(path, f))) write_lines(read_lines(pkg_file("examples", example_name(options), f)), file.path(path, f))
    }
  }
  file
}

# A device is used, not dosed. The names are the words of the templates.
device_words <- c(
  "first dose" = "first use",
  "before the dose of the period" = "before the use in the period",
  "after that dose" = "after that use",
  "after the dose" = "after use",
  "before the dose" = "before use",
  "number of doses taken" = "number of uses",
  "number of doses" = "number of uses",
  "exposed, highest dose, main" = "exposed, main",
  "the design, the dose and the comparator" = "the design, the use and the comparator",
  "the design and the dose" = "the design and the use",
  "[Reasons for the dose and the regimen.]" = "[Reasons for the frequency and the duration of use.]",
  "## Description and dose" = "## Description and use",
  "[Rules for changing the dose or interrupting treatment.]" = "[Rules for changing or interrupting the use.]",
  "[Selection and timing of doses.]" = "[Timing of use.]",
  "with attention to dose, deaths" = "with attention to deaths"
)

# The files of one R Markdown template in inst/rmarkdown/templates
skeleton_files <- function(document) {
  read <- function(f) resolve_template(read_lines(pkg_file("templates", f)))
  files <- c("study.yml", "references.bib", if (document == "protocol" || document == "sap") "schedule.csv")
  out <- lapply(setNames(files, files), read)
  c(list(skeleton.Rmd = read(paste0(document, ".Rmd"))), out)
}

device_wording <- function(lines) {
  for (w in names(device_words)) lines <- gsub(w, device_words[[w]], lines, fixed = TRUE)
  lines
}

#' Create or add one document
#'
#' Writes `protocol.Rmd`, `sap.Rmd` or `report.Rmd` into a folder. In a new folder the
#' other files of a trial are created with it, as by [create_trial()], so
#' `use_sap("ABC-123")` is the start for an analysis plan whose protocol is written
#' elsewhere. In the folder of a trial, design and product are taken from its
#' `study.yml`.
#'
#' @param path Folder of the trial.
#' @param design Design of a new trial, see [create_trial()]. Default: that of the
#'   `study.yml` in the folder, or `"parallel"`.
#' @param example Create the finished example of the design instead of a template?
#' @param report `"tables"` or `"csr"`, see [create_trial()].
#' @param ... Other arguments of [create_trial()], for example `endpoint`, `comparison`
#'   or `pk`. In the folder of a trial they are taken from its `study.yml`, apart from
#'   `pk` and `multicentre`.
#' @return The path of the new file, invisibly.
#' @seealso `vignette("analysis-plan")` for the way to a finished plan.
#' @export
#' @examples
#' old <- setwd(tempdir())
#'
#' # A template to fill in
#' use_sap("my-study", design = "parallel")
#' list.files("my-study")
#'
#' # A finished plan of an invented trial
#' use_sap("example-study", design = "parallel", example = TRUE)
#' check_placeholders("example-study")
#' setwd(old)
use_protocol <- function(path = ".", design = NULL, example = FALSE, ...) {
  use_document("protocol", path, design, example, ...)
}

#' @rdname use_protocol
#' @export
use_sap <- function(path = ".", design = NULL, example = FALSE, ...) {
  use_document("sap", path, design, example, ...)
}

#' @rdname use_protocol
#' @export
use_report <- function(path = ".", report = if (example) "csr" else "tables",
                       design = NULL, example = FALSE, ...) {
  use_document("report", path, design, example, report = match.arg(report, c("tables", "csr")), ...)
}

use_document <- function(document, path, design = NULL, example = FALSE, report = NULL,
                         pk = NULL, multicentre = NULL, endpoint = NULL, comparison = NULL, cluster = NULL, ...) {
  if (!file.exists(file.path(path, "study.yml"))) {
    args <- list(path = path, documents = document, design = design, report = report, pk = pk,
                 multicentre = multicentre, example = example, endpoint = endpoint, comparison = comparison,
                 cluster = cluster, ...)
    do.call(create_trial, args[!vapply(args, is.null, NA)])
    return(invisible(file.path(path, paste0(document, ".Rmd"))))
  }
  study <- read_study(file.path(path, "study.yml"))
  own <- study$design %||% "parallel"
  has <- list(design = design_name(study), endpoint = primary_type(study), cluster = is_cluster(study),
              comparison = if (is_noninferiority(study)) "noninferiority" else if (is_equivalence(study)) "equivalence" else "superiority")
  asked <- list(design = design, endpoint = endpoint, cluster = cluster, comparison = comparison)
  for (k in names(asked)) if (!is.null(asked[[k]]) && !identical(asked[[k]], has[[k]])) {
    stop2("The study.yml in '", path, "' has ", k, " = ", has[[k]], ". For a trial with ", k, " = ", asked[[k]], " give a new folder.")
  }
  options <- template_options(
    design = own,
    product = study$product_type %||% "drug",
    pk = pk %||% (own == "dose_escalation" || is_bioequivalence(study)),
    multicentre = multicentre %||% (own %in% c("parallel", "single_arm", "diagnostic") && !has$cluster),
    report = report %||% "tables",
    endpoint = if (is_bioequivalence(study)) NULL else has$endpoint, comparison = has$comparison, cluster = has$cluster,
    interim = interim_type(study), factorial = is_factorial(study), bioequivalence = is_bioequivalence(study),
    withdrawal = is_withdrawal(study), external_control = is_external_control(study)
  )
  if (example) {
    check_example(options)
    if (!identical(study$id, yaml::read_yaml(example_study(example_name(options)))$id)) {
      stop2("'", path, "' holds the trial ", study$id, ". A finished example has a study.yml of its own, so give a new folder.")
    }
  }
  file <- add_document(document, path, options, example)
  message("Created ", file)
  if (document == "report" && options$report == "csr" && identical(study$documents$report$title, "Statistical Report")) {
    message("Change the title of the report in study.yml, for example to \"Clinical Study Report\".")
  }
  invisible(file)
}
