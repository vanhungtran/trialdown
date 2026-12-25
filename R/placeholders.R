# [Text to fill in]. It may run over the end of a line, but not over an empty
# line. A citation [@key] and a footnote [^1] are not meant.
bracket_pattern <- "\\[(?![@^])(?:[^\\[\\]\n]|\n(?!\\s*\n))*\\]"

# Nor are a reference number [12] and an interval [1.2, 3.4]. The filter for the
# text in inst/lua has the same rule.
to_fill_in <- function(x) {
  s <- "[\\s\u00a0]*"
  number <- paste0("[<>\u2264\u2265]?", s, "[+\u2212-]?", s, "(?:\\d*\\.?\\d+|\u221e)", s, "%?")
  range <- paste0("\\d+", s, "[\u2013-]", s, "\\d+")
  part <- paste0("(?:", range, "|", number, ")")
  numbers <- paste0("^\\[", s, "(?:\\d+|", range, "|", part, "(?:", s, "(?:[,;]|to)", s, part, ")+)", s, "\\]$")
  !grepl(numbers, x, perl = TRUE) & !grepl("^\\[\\s*\\]$", x)
}

has_placeholder <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  vapply(regmatches(x, gregexpr(bracket_pattern, x, perl = TRUE)), function(m) any(to_fill_in(m)), NA)
}

# Open fields of the study file, all of them or those that some documents print
placeholders_in_study <- function(study, fields = NULL) {
  x <- unlist(unclass(study))
  x <- x[has_placeholder(x)]
  if (is.null(fields)) x else x[is_field(names(x), fields)]
}

# Fields of study.yml that the functions of a document print. `own` stands for
# the entry of the document under `documents:`.
printed_by <- list(
  cover_page = c("short_title", "phase", "indication", "registry", "design_text", "sponsor"),
  signature_page = "own.signatures",
  version_history = "own.history",
  contacts_table = "contacts",
  synopsis_table = c("phase", "indication", "centres", "planned_period", "design_text", "objectives", "inclusion",
                     "exclusion", "arms", "duration", "sample_size", "statistics"),
  objectives_table = "objectives",
  estimand_table = "objectives",
  arms_table = "arms",
  analysis_sets_table = "analysis_sets",
  schedule_table = "schedule_notes",
  sample_size_text = "sample_size",
  stage_numbers = "sample_size",
  stages_table = "sample_size",
  fig_schema = c("schema", "sequences", "washout")
)

# The fields that a document prints, from the code in it. A plan needs neither
# the contacts nor the version history of the protocol, and a finished one is not
# to be reported as unfinished because of them.
fields_printed <- function(x, kind) {
  code <- code_in(x)
  words <- function(pattern) unique(unlist(regmatches(code, gregexpr(pattern, code, perl = TRUE))))
  calls <- words("[A-Za-z_][A-Za-z0-9_.]*(?=\\()")
  fields <- c(unlist(printed_by[intersect(names(printed_by), calls)]), words("(?<=\\bstudy\\$)[A-Za-z_]+"))
  # Of the arms, code and tables show the labels
  fields[fields == "arms" & !any(c("arms_table", "synopsis_table") %in% calls)] <- "arms.label"
  if (any(grepl("^(tlf|fig)_", calls))) fields <- c(fields, "arms.label", "sequences")
  if ("eligibility_list" %in% calls) {
    which <- words("(?<=eligibility_list\\([\"'])[a-z]+")
    fields <- c(fields, if (length(which)) which else "inclusion")
  }
  cited <- words("(?<=document_version\\([\"'])[a-z]+")
  if (!is.na(kind)) {
    fields <- c(sub("^own", paste0("documents.", kind), fields), "id", "title", "sponsor.name",
                paste0("documents.", kind, c(".title", ".version", ".date", ".status")))
    if ("cover_page" %in% calls) cited <- c(cited, switch(kind, sap = "protocol", report = c("protocol", "sap")))
  }
  unique(c(fields, if (length(cited)) paste0("documents.", rep(cited, each = 2), c(".version", ".date"))))
}

# Is this name of unlist(study) one of the fields, or a part of one?
is_field <- function(name, fields) {
  # The items of a list of texts are numbered: inclusion1, inclusion2
  name <- sub("^([A-Za-z_]+?)[0-9]+$", "\\1", name, perl = TRUE)
  vapply(name, function(n) any(n == fields | startsWith(n, paste0(fields, "."))), NA, USE.NAMES = FALSE)
}

# The R code of a document: its chunks with their options, and `r ...` in the text
code_in <- function(x) {
  fence <- grepl("^\\s*```", x)
  inside <- cumsum(fence) %% 2 == 1
  chunk <- x[inside]
  c(chunk[!grepl("^\\s*#", chunk)], unlist(regmatches(x[!inside], gregexpr("(?<=`r )[^`]*", x[!inside], perl = TRUE))))
}

# Is a file the protocol, the plan or the report? Its header says so, or its name
kind_of <- function(file, x = read_lines(file)) {
  header <- grep("^\\s+document:\\s*(protocol|sap|report)\\s*$", head(x, 40), value = TRUE)
  kind <- if (length(header)) sub("^\\s+document:\\s*([a-z]+)\\s*$", "\\1", header[1]) else sub("\\.Rmd$", "", basename(file))
  if (kind %in% c("protocol", "sap", "report")) kind else NA_character_
}

# The documents beside a study file, by their kind
documents_beside <- function(study) {
  file <- attr(study, "file")
  if (is.null(file)) return(character())
  rmd <- list.files(dirname(file), "\\.Rmd$", full.names = TRUE)
  names(rmd) <- vapply(rmd, kind_of, "")
  rmd[!is.na(names(rmd))]
}

# Fields that these documents print; NULL, for all fields, if there is none
fields_of <- function(files) {
  if (!length(files)) return(NULL)
  unique(unlist(lapply(files, function(f) {
    x <- read_lines(f)
    fields_printed(x, kind_of(f, x))
  })))
}

# The line of study.yml on which each open field stands. unlist() keeps the order
# of the file, so each search starts where the last one ended.
lines_of_fields <- function(values, x) {
  x[grepl("^\\s*#", x)] <- ""
  text <- paste(x, collapse = "\n")
  begin <- cumsum(c(1, nchar(x) + 1))
  from <- 1
  line <- rep(NA_integer_, length(values))
  for (i in seq_along(values)) {
    first <- regmatches(values[i], regexpr(bracket_pattern, values[i], perl = TRUE))
    # In the file the text may run over the end of a line
    words <- strsplit(trimws(first), "\\s+")[[1]]
    hit <- regexpr(paste0("\\Q", words, "\\E", collapse = "\\s+"), substring(text, from), perl = TRUE)
    if (hit < 0) next
    line[i] <- findInterval(from + hit - 1, begin)
    from <- from + hit + attr(hit, "match.length") - 1
  }
  line
}

# Placeholders in lines of text, with the line on which each begins
placeholders_in <- function(x) {
  none <- data.frame(line = integer(), text = character())
  if (!length(x)) return(none)
  text <- paste(x, collapse = "\n")
  at <- gregexpr(bracket_pattern, text, perl = TRUE)
  m <- regmatches(text, at)[[1]]
  if (!length(m)) return(none)
  begin <- cumsum(c(1, nchar(x) + 1))
  out <- data.frame(line = findInterval(as.integer(at[[1]]), begin), text = gsub("\\s*\n\\s*", " ", m))
  out[to_fill_in(out$text), , drop = FALSE]
}

# Placeholders in the R code of a document: in strings, such as notes and tables
# typed as text, in the options of a chunk and in its #| lines
placeholders_in_code <- function(x) {
  fence <- grep("^\\s*```", x)
  found <- lapply(seq_len(length(fence) %/% 2), function(k) {
    open <- fence[2 * k - 1]
    if (!grepl("^\\s*```+\\s*\\{r", x[open])) return(NULL)
    code <- x[seq_len(fence[2 * k] - open - 1) + open]
    strings <- rbind(quoted(x[open], open), strings_of(code, open))
    note <- grep("^\\s*#\\|", code)
    strings <- rbind(strings, data.frame(line = note + open, text = code[note]))
    do.call(rbind, lapply(seq_len(nrow(strings)), function(i) {
      p <- placeholders_in(strsplit(strings$text[i], "\n", fixed = TRUE)[[1]])
      p$line <- p$line + strings$line[i] - 1L
      p
    }))
  })
  out <- do.call(rbind, found)
  if (is.null(out)) return(NULL)
  # A class of characters in a pattern, such as [A-Z] or [:space:]
  out[grepl("[[:alnum:]]", out$text) & !grepl("^\\[(:|[A-Za-z0-9]-[A-Za-z0-9])", out$text), , drop = FALSE]
}

# The strings of a piece of code that starts after a line
strings_of <- function(code, after = 0L) {
  d <- tryCatch(utils::getParseData(parse(text = code, keep.source = TRUE), includeText = TRUE),
                error = function(e) NULL)
  if (is.null(d)) {
    # Code that R cannot read, line by line
    return(do.call(rbind, Map(quoted, code, seq_along(code) + after, USE.NAMES = FALSE)))
  }
  s <- d[d$token == "STR_CONST", ]
  data.frame(line = s$line1 + after, text = utils::getParseText(d, s$id))
}

quoted <- function(x, line) {
  m <- regmatches(x, gregexpr("\"(?:[^\"\\\\]|\\\\.)*\"|'(?:[^'\\\\]|\\\\.)*'", x, perl = TRUE))[[1]]
  data.frame(line = rep(line, length(m)), text = m)
}

#' Find text that is still to be filled in
#'
#' Lists every `[placeholder]` of a document: in the text, in the strings of its
#' R code, in the schedule it prints and in the fields of `study.yml` that it
#' prints. A plan, for example, needs neither the contacts nor the version of the
#' report. The guidance to the writer is left out, and so are citations, footnotes,
#' reference numbers such as `[12]` and intervals such as `[1.2, 3.4]`.
#'
#' Brackets inside brackets are not looked into, so write a citation behind the
#' placeholder: `[Method.] [@key]`, not `[Method [@key].]`.
#'
#' @param file An R Markdown file, or a folder made by [create_trial()] for all
#'   documents in it.
#' @param study The study to use. Default: the `study.yml` in the same folder.
#' @return A data frame with `file`, `line` and `text`, in the order of the files.
#'   For an entry of `study.yml` the text begins with the name of the field.
#' @export
#' @examples
#' old <- setwd(tempdir())
#' create_trial("placeholders")
#' left <- check_placeholders("placeholders")
#' head(left)
#'
#' # How many in each file
#' table(left$file)
#' setwd(old)
check_placeholders <- function(file = ".", study = NULL) {
  if (dir.exists(file)) {
    dir <- file
    rmd <- list.files(dir, "\\.Rmd$", full.names = TRUE)
  } else {
    if (!file.exists(file)) stop2("No file '", file, "'.")
    dir <- dirname(file)
    rmd <- file
  }
  lines <- lapply(rmd, read_lines)
  # In a block without its end the text would be missed
  Map(check_blocks, rmd, lines)
  found <- Map(function(f, x) {
    p <- rbind(placeholders_in(document_text(f, keep_placeholders = TRUE)), placeholders_in_code(x))
    p <- p[order(p$line), ]
    data.frame(file = rep(basename(f), nrow(p)), line = p$line, text = p$text)
  }, rmd, lines)

  schedule <- file.path(dir, "schedule.csv")
  if (file.exists(schedule) && any(grepl("schedule_table(", unlist(lines), fixed = TRUE))) {
    p <- placeholders_in(read_lines(schedule))
    found <- c(found, list(data.frame(file = rep("schedule.csv", nrow(p)), line = p$line, text = p$text)))
  }

  yml <- file.path(dir, "study.yml")
  if (is.null(study) && file.exists(yml)) study <- read_study(yml)
  if (!is.null(study)) {
    p <- placeholders_in_study(study)
    line <- if (file.exists(yml)) lines_of_fields(p, read_lines(yml)) else rep(NA_integer_, length(p))
    fields <- fields_of(rmd)
    own <- if (is.null(fields)) rep(TRUE, length(p)) else is_field(names(p), fields)
    # First the study file, which is filled in first
    found <- c(list(data.frame(file = rep("study.yml", sum(own)), line = line[own],
                               text = if (any(own)) paste0(names(p), ": ", p)[own] else character())), found)
  }
  out <- do.call(rbind, unname(found))
  out <- out %||% data.frame(file = character(), line = integer(), text = character())
  rownames(out) <- NULL
  structure(out, class = c("trial_placeholders", "data.frame"), all = nrow(out))
}

#' @export
print.trial_placeholders <- function(x, ...) {
  if (!all(c("file", "line", "text") %in% names(x))) return(NextMethod())
  # A part of the list, as from head(), says nothing about the number that is left
  if (identical(attr(x, "all"), nrow(x))) cat(if (nrow(x)) nrow(x) else "No", " placeholder(s) left\n", sep = "")
  room <- max(30, getOption("width") - 9)
  text <- gsub("\\s+", " ", x$text)
  long <- nchar(text) > room
  text[long] <- paste0(substr(text[long], 1, room - 3), "...")
  for (f in unique(x$file)) {
    i <- x$file == f
    cat(f, "\n", sprintf("%6s  %s\n", ifelse(is.na(x$line[i]), "", x$line[i]), text[i]), sep = "")
  }
  invisible(x)
}
