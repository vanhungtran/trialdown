#' Abbreviations used in a document
#'
#' `abbreviation_table()` reads the R Markdown file being rendered, picks out the
#' abbreviations in its text, and explains them from the entries under
#' `abbreviations:` in `study.yml` and, after those, from the dictionary of the
#' package. The list therefore follows the text. `check_abbreviations()` reports
#' what is still missing: terms without an explanation.
#'
#' Terms of `study.yml` and of the dictionary are found as they are written there
#' (AE, Cmax, AUC0-inf). Other words count as abbreviations if they start with a
#' capital letter and hold a second one or a digit (HbA1c, IgE). Code chunks,
#' guidance blocks and `[placeholders]` are ignored.
#'
#' Some abbreviations have more than one meaning, for example HR, MI, PT and RR.
#' If the dictionary holds another meaning than your text, state yours under
#' `abbreviations:` in `study.yml`.
#'
#' @param file The R Markdown file; default: the one being rendered.
#' @param study The study to use. `check_abbreviations()` takes the `study.yml` in
#'   the folder of the file, if there is one.
#' @param extra Terms to list although they are not in the text, for example
#'   because they appear in a table only.
#' @return `abbreviation_table()` returns a flextable, `check_abbreviations()` a
#'   character vector of terms without an explanation, and
#'   `abbreviation_dictionary()` a data frame.
#' @export
#' @examples
#' head(abbreviation_dictionary())
abbreviation_table <- function(file = NULL, study = current_study(), extra = NULL) {
  file <- file %||% knitr::current_input(dir = TRUE)
  known <- known_abbreviations(study)
  terms <- if (is.null(file)) known$term else terms_in_file(file, study)
  terms <- unique(c(terms, extra, abbreviations_in_tables(study)))
  x <- known[known$term %in% terms, , drop = FALSE]
  x <- x[order(tolower(x$term)), , drop = FALSE]
  if (!nrow(x)) x <- data.frame(term = "[Term]", meaning = "[Meaning]")
  names(x) <- c("Abbreviation", "Meaning")
  trial_ft(x, "grid", widths = c(1.3, 5.2))
}

#' @rdname abbreviation_table
#' @export
check_abbreviations <- function(file, study = NULL) {
  yml <- file.path(dirname(file), "study.yml")
  study <- study %||% if (file.exists(yml)) read_study(yml) else current_study()
  setdiff(terms_in_file(file, study), c(known_abbreviations(study)$term, ignored_terms(study)))
}

#' @rdname abbreviation_table
#' @export
abbreviation_dictionary <- function() {
  read.csv(pkg_file("templates", "abbreviations.csv"), colClasses = "character", encoding = "UTF-8")
}

known_abbreviations <- function(study) {
  own <- unlist(study$abbreviations)
  base <- abbreviation_dictionary()
  if (!is.null(own)) {
    base <- rbind(data.frame(term = names(own), meaning = unname(own)), base)
  }
  base[!duplicated(base$term), , drop = FALSE]
}

# Capitals that are not abbreviations: identifiers and labels of this study,
# numerals, names, and guidelines such as E6(R3)
ignored_terms <- function(study) {
  words <- unlist(strsplit(unlist(c(study$id, study$short_title, arm_labels(study), arm_ids(study))), "[^A-Za-z0-9]+"))
  unique(c(words, "II", "III", "IV", "VI", "VII", "VIII", "IX", "R", "NA", "OK", "XX", "Q1", "Q3",
           "SAS", "EudraVigilance", "ClinicalTrials", "McNemar", paste0("E", 1:22), paste0("R", 1:3)))
}

terms_in_file <- function(file, study) terms_in(document_text(file, study), study)

terms_in <- function(x, study) {
  x <- paste(unlist(x), collapse = "\n")
  # Known terms first, the longest before its parts: AUC0-inf before AUC
  known <- known_abbreviations(study)$term
  found <- character()
  for (k in known[order(-nchar(known))]) {
    pattern <- paste0("(?<![A-Za-z0-9])\\Q", k, "\\Es?(?![A-Za-z0-9])")
    if (!grepl(pattern, x, perl = TRUE)) next
    found <- c(found, k)
    x <- gsub(pattern, " ", x, perl = TRUE)
  }
  m <- unlist(regmatches(x, gregexpr("\\b[A-Z][A-Za-z0-9]*[A-Z0-9][A-Za-z0-9]*\\b", x)))
  m <- m[grepl("[A-Z].*[A-Z]|^[A-Z][a-z]*[0-9]", m)]
  # Plurals: ABCs
  sort(unique(c(found, sub("^([A-Z0-9]{2,})s$", "\\1", m))))
}

# Terms the block functions print into tables, which the text scan cannot see
abbreviations_in_tables <- function(study) {
  x <- unlist(unclass(study)[c("design_text", "objectives", "analysis_sets", "statistics",
                               "inclusion", "exclusion", "duration", "schedule_notes")])
  terms_in(x, study)
}

# Without <!-- comments -->, also those over several lines; the number of lines stays
drop_comments <- function(x) {
  x <- gsub("<!--.*?-->", "", x, perl = TRUE)
  from <- grep("<!--", x, fixed = TRUE)
  for (i in from) {
    to <- grep("-->", x, fixed = TRUE)
    to <- to[to > i][1]
    if (is.na(to)) next
    x[i] <- sub("<!--.*$", "", x[i])
    x[to] <- sub("^.*?-->", "", x[to], perl = TRUE)
    x[setdiff(seq(i, to), c(i, to))] <- ""
  }
  x
}

# The prose of an R Markdown file: no YAML header, code, comments, guidance
# blocks, links or placeholders. Inline values are filled in from the study.
document_text <- function(file, study = NULL, keep_placeholders = FALSE) {
  x <- read_lines(file)
  if (length(x) && grepl("^---\\s*$", x[1])) {
    end <- which(grepl("^---\\s*$", x))[2]
    if (!is.na(end)) x[seq_len(end)] <- ""
  }
  fence <- cumsum(grepl("^\\s*```", x))
  code <- fence %% 2 == 1 | grepl("^\\s*```", x)
  x[code] <- ""
  inside <- FALSE
  for (i in seq_along(x)) {
    if (grepl("^:::+\\s*\\{?\\.?guidance", x[i])) inside <- TRUE
    if (inside) {
      if (grepl("^:::+\\s*$", x[i])) inside <- FALSE
      x[i] <- ""
    }
  }
  x <- drop_comments(x)
  x <- gsub("`r [^`]*`", "", x)
  x <- gsub("`[^`]*`", "", x)
  x <- gsub("\\[([^]]*)\\]\\([^)]*\\)", "\\1", x)
  x <- gsub("\\[([^]]*)\\]\\{[^}]*\\}", "\\1", x)
  x <- gsub("\\{[^}]*\\}", "", x)
  x <- gsub("https?://\\S+", "", x)
  if (keep_placeholders) return(x)
  gsub("\\\\@ref\\([^)]*\\)|\\[[^]]*\\]", "", x)
}
