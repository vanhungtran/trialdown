#' trialdown: Word templates for protocols, analysis plans and reports
#'
#' One folder per trial, one `study.yml` in it, and one R Markdown file per
#' document. Start with [create_trial()], fill in `study.yml`, then render with
#' [render_trial()]. The guides lead through the documents:
#' `vignette("protocol")`, `vignette("analysis-plan")` and `vignette("report")`.
#'
#' @section Functions by step:
#' * Start: [create_trial()], [use_protocol()], [use_sap()], [use_report()]
#' * Metadata: [read_study()], [check_study()], [current_study()]
#' * Render: [trial_docx()], [trial_setup()], [render_trial()]
#' * Front matter: [cover_page()], [signature_page()], [version_history()],
#'   [contacts_table()], [abbreviation_table()], [synopsis_table()]
#' * Design: [objectives_table()], [estimand_table()], [arms_table()],
#'   [schedule_table()], [analysis_sets_table()], [sample_size()], [fig_schema()]
#' * Two stages of a single-arm trial: [two_stage()], [two_stage_rate()],
#'   [stage_numbers()], [stages_table()]
#' * Data of the report: [read_trial_data()], [check_trial_data()],
#'   [example_trial_data()]
#' * Tables, listings and figures: the `tlf_` and `fig_` functions
#' * Checks: [check_placeholders()], [check_abbreviations()]
#'
#' @keywords internal
"_PACKAGE"

#' @importFrom stats aggregate ave median model.matrix na.omit predict qt quantile
#'   reorder rnorm sd setNames
#' @importFrom utils head modifyList read.csv tail
#' @importFrom ggplot2 .data
NULL

# Session state: the study in use, the document being rendered, and whether
# the numbers in it are simulated.
the <- new.env(parent = emptyenv())
the$study <- NULL
the$document <- NULL
the$simulated <- FALSE

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

stop2 <- function(...) stop(..., call. = FALSE)

is_blank <- function(x) {
  is.null(x) || length(x) == 0 || all(is.na(x)) || all(!nzchar(trimws(as.character(x))))
}

is_placeholder <- function(x) {
  !is_blank(x) && any(grepl("\\[[^]]+\\]", as.character(x)))
}

pkg_file <- function(...) {
  system.file(..., package = "trialdown", mustWork = TRUE)
}

write_lines <- function(x, file) {
  # First the text, which may be read from the same file: opening empties it
  force(x)
  con <- file(file, open = "wb")
  on.exit(close(con))
  writeLines(enc2utf8(x), con, sep = "\n", useBytes = TRUE)
}

read_lines <- function(file) {
  readLines(file, warn = FALSE, encoding = "UTF-8")
}
