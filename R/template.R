# The master templates hold blocks that apply to some trials only:
#
#   <!-- if: design == "crossover" -->
#   ...
#   <!-- end -->
#
# (in YAML, CSV and R code: "# if: ..." and "# end"). The blocks are resolved
# once, when a document is created, so the file the user edits is plain text.

template_options <- function(design = "parallel", product = "drug", pk = FALSE,
                             multicentre = TRUE, report = "tables") {
  if (design == "single_arm" && product == "device") {
    stop2("The templates for a single-arm trial are written for a drug with a tumour response as endpoint, not for a device.")
  }
  list(design = design, product = product, pk = pk, multicentre = multicentre,
       report = report, comparative = design %in% c("parallel", "crossover"))
}

# A design has a master of its own where the text differs throughout
master_file <- function(document, design) {
  own <- paste0(document, "-", design, ".Rmd")
  if (own %in% list.files(pkg_file("templates"))) own else paste0(document, ".Rmd")
}

resolve_template <- function(lines, options = template_options()) {
  start <- "^\\s*(<!--|#)\\s*if:\\s*(.+?)\\s*(-->)?\\s*$"
  end <- "^\\s*(<!--|#)\\s*end\\s*(-->)?\\s*$"
  keep <- logical(length(lines))
  stack <- logical()
  for (i in seq_along(lines)) {
    if (grepl(start, lines[i], perl = TRUE)) {
      cond <- sub(start, "\\2", lines[i], perl = TRUE)
      value <- eval(parse(text = cond), options, baseenv())
      if (!is.logical(value) || length(value) != 1 || is.na(value)) {
        stop2("Template condition is not TRUE or FALSE: ", cond)
      }
      stack <- c(stack, value)
    } else if (grepl(end, lines[i], perl = TRUE)) {
      if (!length(stack)) stop2("Template line ", i, " ends a block that was not opened.")
      stack <- stack[-length(stack)]
    } else {
      keep[i] <- all(stack)
    }
  }
  if (length(stack)) stop2("Template has ", length(stack), " block(s) without an end.")
  out <- lines[keep]
  # A removed block leaves two blank lines behind; keep one
  blank <- !nzchar(trimws(out))
  out[!(blank & c(FALSE, head(blank, -1)))]
}

#' Create the files of a trial
#'
#' Makes a folder with `study.yml`, `schedule.csv`, `references.bib` and one R
#' Markdown file per document. The text is chosen for the design and the
#' product, and is yours to edit from then on.
#'
#' @param path Folder to create. It may exist, but files in it are not
#'   overwritten.
#' @param design `"parallel"`, `"crossover"`, `"dose_escalation"` (single and
#'   multiple ascending doses) or `"single_arm"` (one treatment without a control,
#'   in one or more cohorts, each with two stages and a tumour response as primary
#'   endpoint; for drugs only).
#' @param product `"drug"` or `"device"`. A device changes the safety
#'   definitions, the identifiers and the title of the protocol.
#' @param documents Which documents to create.
#' @param report `"tables"` for a report of tables, listings and figures, or
#'   `"csr"` for a full clinical study report in the order of ICH E3.
#' @param pk Include pharmacokinetic sections? Default: only for dose
#'   escalation.
#' @param multicentre Include the text on several centres?
#' @param style Colours: `"navy"`, `"teal"` or `"grey"`.
#' @param example Fill `study.yml` with an invented trial, to see complete
#'   documents before writing your own?
#' @return The folder, invisibly.
#' @seealso [render_trial()] for the next step.
#' @export
#' @examples
#' old <- setwd(tempdir())
#' create_trial("my-trial", design = "crossover")
#' list.files("my-trial")
#' setwd(old)
create_trial <- function(path,
                         design = c("parallel", "crossover", "dose_escalation", "single_arm"),
                         product = c("drug", "device"),
                         documents = c("protocol", "sap", "report"),
                         report = c("tables", "csr"),
                         pk = design == "dose_escalation",
                         multicentre = design %in% c("parallel", "single_arm"),
                         style = c("navy", "teal", "grey"),
                         example = FALSE) {
  design <- match.arg(design)
  product <- match.arg(product)
  report <- match.arg(report)
  style <- match.arg(style)
  documents <- match.arg(documents, several.ok = TRUE)
  opts <- template_options(design, product, pk, multicentre, report)

  files <- c("study.yml", "schedule.csv", "references.bib", paste0(documents, ".Rmd"))
  exists <- files[file.exists(file.path(path, files))]
  if (length(exists)) {
    stop2("Not overwriting ", paste(exists, collapse = ", "), " in '", path, "'.")
  }
  dir.create(path, showWarnings = FALSE, recursive = TRUE)

  if (example) {
    if (product == "device") stop2("There is no device example; use example = FALSE.")
    yml <- read_lines(example_study(design))
    if (report == "csr") yml <- sub("title: Statistical Report", "title: Clinical Study Report", yml, fixed = TRUE)
  } else {
    yml <- resolve_template(read_lines(pkg_file("templates", "study.yml")), opts)
  }
  yml <- sub("^style: .*$", paste("style:", style), yml)
  write_lines(yml, file.path(path, "study.yml"))
  write_lines(resolve_template(read_lines(pkg_file("templates", "schedule.csv")), opts),
              file.path(path, "schedule.csv"))
  write_lines(resolve_template(read_lines(pkg_file("templates", "references.bib")), opts),
              file.path(path, "references.bib"))
  for (doc in documents) add_document(doc, path, opts)

  message("Created ", path, ":\n  ", paste(files, collapse = "\n  "),
          "\nNext: fill in study.yml and the text. check_placeholders(\"", path, "\") lists what is open,\n",
          "render_trial(\"", path, "\") writes the Word ", if (length(documents) > 1) "files." else "file.")
  invisible(path)
}

add_document <- function(document, path, options) {
  file <- file.path(path, paste0(document, ".Rmd"))
  if (file.exists(file)) stop2("Not overwriting '", file, "'.")
  dir.create(path, showWarnings = FALSE, recursive = TRUE)
  lines <- resolve_template(read_lines(pkg_file("templates", master_file(document, options$design))), options)
  if (options$product == "device") lines <- device_wording(lines)
  write_lines(lines, file)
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

#' Add one document to a trial folder
#'
#' Writes `protocol.Rmd`, `sap.Rmd` or `report.Rmd` into a folder. If it holds a
#' `study.yml`, design and product are taken from it. Otherwise the folder and its
#' files are created with [create_trial()], so `use_sap("ABC-123")` is the start for
#' an analysis plan whose protocol is written elsewhere.
#'
#' @param path Folder of the trial.
#' @param report `"csr"` or `"tables"`, see [create_trial()].
#' @param ... Other arguments of [create_trial()], for example `pk`. `design`,
#'   `product` and `example` are used when the folder has no `study.yml`.
#' @return The path of the new file, invisibly.
#' @seealso `vignette("analysis-plan")` for the way to a finished plan.
#' @export
#' @examples
#' old <- setwd(tempdir())
#' use_sap("sap-only", design = "parallel")
#' list.files("sap-only")
#' setwd(old)
use_protocol <- function(path = ".", ...) use_document("protocol", path, ...)

#' @rdname use_protocol
#' @export
use_sap <- function(path = ".", ...) use_document("sap", path, ...)

#' @rdname use_protocol
#' @export
use_report <- function(path = ".", report = c("tables", "csr"), ...) {
  use_document("report", path, report = match.arg(report), ...)
}

use_document <- function(document, path, report = "tables", pk = NULL,
                         multicentre = NULL, ...) {
  if (!file.exists(file.path(path, "study.yml"))) {
    args <- list(path = path, documents = document, report = report, ...)
    if (!is.null(pk)) args$pk <- pk
    if (!is.null(multicentre)) args$multicentre <- multicentre
    do.call(create_trial, args)
    return(invisible(file.path(path, paste0(document, ".Rmd"))))
  }
  study <- read_study(file.path(path, "study.yml"))
  design <- study$design %||% "parallel"
  file <- add_document(document, path, template_options(
    design = design,
    product = study$product_type %||% "drug",
    pk = pk %||% identical(design, "dose_escalation"),
    multicentre = multicentre %||% (design %in% c("parallel", "single_arm")),
    report = report
  ))
  message("Created ", file)
  if (document == "report" && report == "csr" && identical(study$documents$report$title, "Statistical Report")) {
    message("Change the title of the report in study.yml, for example to \"Clinical Study Report\".")
  }
  invisible(file)
}
