# Front matter and design blocks. A block is a list of markdown strings and
# flextables that prints as one piece in a document.

trial_blocks <- function(...) {
  structure(Filter(Negate(is.null), list(...)), class = "trial_blocks")
}

styled <- function(text, style) {
  paste0("\n\n::: {custom-style=\"", style, "\"}\n", text, "\n:::\n\n")
}

#' @exportS3Method knitr::knit_print
knit_print.trial_blocks <- function(x, ...) {
  parts <- vapply(x, function(el) {
    if (inherits(el, "flextable")) {
      paste0("\n\n", paste(knitr::knit_print(el), collapse = "\n"), "\n\n")
    } else {
      as.character(el)
    }
  }, "")
  knitr::asis_output(paste(parts, collapse = "\n"))
}

#' @export
print.trial_blocks <- function(x, ...) {
  for (el in x) {
    if (inherits(el, "flextable")) {
      print(as.data.frame(el$body$dataset), row.names = FALSE, right = FALSE)
    } else {
      cat(el)
    }
  }
  invisible(x)
}

form <- function(label, value, widths = c(1.9, 4.6), ...) {
  value <- vapply(value, function(v) if (is_blank(v)) "" else paste(v, collapse = "\n"), "")
  keep <- nzchar(value)
  trial_ft(data.frame(label = label[keep], value = value[keep]),
           type = "form", widths = widths, ...)
}

bullets <- function(x) if (is_blank(x)) NULL else paste0("\u2022 ", unlist(x), collapse = "\n")

numbered <- function(x) {
  x <- unlist(x)
  if (is_blank(x)) NULL else paste0(seq_along(x), ". ", x, collapse = "\n")
}

capitalise <- function(x) {
  if (is.null(x)) NULL else sub("^([a-z])", "\\U\\1", x, perl = TRUE)
}

registry_lines <- function(study) {
  r <- unlist(study$registry)
  if (is.null(r)) NULL else paste0(names(r), ": ", r)
}

current_document <- function(document) {
  document <- document %||% the$document
  if (is.null(document)) stop2("Say which document: \"protocol\", \"sap\" or \"report\".")
  document
}

#' Cover page, confidentiality note and signatures
#'
#' The first pages of a document, filled from `study.yml`.
#'
#' @param document `"protocol"`, `"sap"` or `"report"`; default: the document
#'   being rendered.
#' @param study The study to use.
#' @return `cover_page()` and `signature_page()` return a block that prints in an
#'   R Markdown document; `confidentiality_note()` returns a flextable.
#' @export
#' @examples
#' study <- read_study(example_study())
#' cover_page("sap")
#' signature_page("sap")
cover_page <- function(document = NULL, study = current_study()) {
  document <- current_document(document)
  info <- document_info(document, study)
  device <- identical(study$product_type, "device")
  rows <- list(
    "Study number" = study$id,
    "Registration" = registry_lines(study),
    "Short title" = study$short_title,
    "Phase" = if (!device) study$phase,
    "Indication" = study$indication,
    "Design" = study$design_text,
    "Sponsor" = c(study$sponsor$name, study$sponsor$address),
    "Protocol" = if (document != "protocol") {
      p <- document_info("protocol", study)
      paste0("Version ", p$version, ", ", p$date)
    },
    "Analysis plan" = if (document == "report") {
      p <- document_info("sap", study)
      paste0("Version ", p$version, ", ", p$date)
    },
    "Version and date" = paste0(info$version, ", ", info$date),
    "Status" = info$status
  )
  trial_blocks(
    styled(study$id %||% "[STUDY-ID]", "Cover Kicker"),
    styled(info$title, "Cover Title"),
    styled(study$title %||% "[Full title]", "Cover Subtitle"),
    form(names(rows), rows),
    styled("&nbsp;", "Table Note"),
    confidentiality_note(study)
  )
}

#' @rdname cover_page
#' @export
confidentiality_note <- function(study = current_study()) {
  text <- study$confidentiality %||% paste0(
    "Confidential. This document belongs to ", study$sponsor$name %||% "[Sponsor]",
    ". It may be used for this trial only, and may be shown to others only as far as ",
    "the trial, an ethics committee, an authority or the law requires."
  )
  pal <- trial_palette()
  x <- trial_ft(data.frame(text = text), type = "form", widths = 1, size = 9.5)
  x <- flextable::bold(x, bold = FALSE)
  x <- flextable::bg(x, bg = "#FFFFFF")
  x <- flextable::border_outer(x, border = officer::fp_border(color = pal$main, width = 1))
  flextable::padding(x, padding = 7, part = "body")
}

#' @rdname cover_page
#' @export
signature_page <- function(document = NULL, study = current_study()) {
  document <- current_document(document)
  people <- study$documents[[document]]$signatures %||%
    list(list(role = "[Role]", name = "[Name]"))
  tables <- lapply(people, function(p) {
    trial_ft(
      data.frame(
        a = c(p$role %||% "[Role]", "Signature"),
        b = c(paste(c(p$name %||% "[Name]", p$organisation), collapse = ", "), ""),
        c = c("", "Date"),
        d = c("", "")
      ),
      type = "form", widths = c(1.5, 2.9, 0.7, 1.4)
    )
  })
  pal <- trial_palette()
  tables <- lapply(tables, function(x) {
    x <- flextable::merge_at(x, i = 1, j = 2:4)
    x <- flextable::bg(x, i = 2, j = 3, bg = pal$label)
    x <- flextable::bold(x, i = 2, j = 3)
    x <- flextable::color(x, i = 2, j = 3, color = pal$dark)
    x <- flextable::height(x, i = 2, height = 0.55)
    x <- flextable::hrule(x, i = 2, rule = "atleast")
    flextable::keep_with_next(x, i = 1, value = TRUE, part = "body")
  })
  spaced <- list()
  for (x in tables) spaced <- c(spaced, list(x, styled("&nbsp;", "Table Note")))
  do.call(trial_blocks, spaced)
}

#' Contacts and version history
#'
#' `contacts_table()` prints the people listed under `contacts` in `study.yml`,
#' `version_history()` the versions of a document with their dates and changes.
#'
#' @inheritParams cover_page
#' @return A flextable.
#' @export
#' @examples
#' study <- read_study(example_study())
#' contacts_table()
#' version_history("sap")
contacts_table <- function(study = current_study()) {
  people <- study$contacts %||% list(list(role = "[Role]", name = "[Name]"))
  value <- lapply(people, function(p) {
    c(p$name, p$organisation, p$address,
      if (!is_blank(p$phone)) paste("Phone:", p$phone),
      if (!is_blank(p$email)) paste("E-mail:", p$email))
  })
  form(vapply(people, function(p) p$role %||% "[Role]", ""), value)
}

#' @rdname contacts_table
#' @export
version_history <- function(document = NULL, study = current_study()) {
  document <- current_document(document)
  h <- document_info(document, study)$history
  if (!length(h)) h <- list(list(version = "[version]", date = "[date]", author = "[Author]", changes = "[Changes]"))
  x <- data.frame(
    Version = vapply(h, function(z) as.character(z$version %||% ""), ""),
    Date = vapply(h, function(z) format_date(z$date %||% ""), ""),
    Author = vapply(h, function(z) paste(z$author %||% "", collapse = ", "), ""),
    Changes = vapply(h, function(z) paste(unlist(z$changes %||% ""), collapse = "\n"), "")
  )
  trial_ft(x, "grid", widths = c(0.7, 1, 1.4, 3.4))
}

#' Protocol synopsis
#'
#' One table with the main facts of the trial, for the protocol and the full
#' study report.
#'
#' @inheritParams cover_page
#' @return A flextable.
#' @export
#' @examples
#' study <- read_study(example_study())
#' synopsis_table()
synopsis_table <- function(study = current_study()) {
  obj <- function(type, field) {
    x <- objectives_of(study, type)
    if (length(x)) bullets(vapply(x, function(o) o[[field]] %||% "[text]", ""))
  }
  n <- tryCatch(sample_size_text(study), error = function(e) "[sample size]")
  given <- function(a) paste(c(a$product, a$dose, a$route), collapse = ", ")
  line <- function(a, text) paste0(a$label %||% "[arm]", if (nzchar(text)) paste0(": ", text))
  single <- is_single(study)
  treatments <- if (single) unique(vapply(study$arms, given, "")) else vapply(study$arms, function(a) line(a, given(a)), "")
  rows <- list(
    "Title" = study$title,
    "Study number" = study$id,
    "Sponsor" = study$sponsor$name,
    "Phase" = if (!identical(study$product_type, "device")) study$phase,
    "Indication" = study$indication,
    "Centres" = study$centres,
    "Planned period" = study$planned_period,
    "Design" = study$design_text,
    "Primary objective" = obj("primary", "objective"),
    "Primary endpoint" = obj("primary", "endpoint"),
    "Secondary objectives" = obj("secondary", "objective"),
    "Secondary endpoints" = obj("secondary", "endpoint"),
    "Main inclusion criteria" = numbered(study$inclusion),
    "Main exclusion criteria" = numbered(study$exclusion),
    "Cohorts" = if (single) bullets(vapply(study$arms, function(a) line(a, a$population %||% ""), "")),
    "Treatment" = if (single && length(treatments) == 1) treatments,
    "Treatments" = if (!single || length(treatments) > 1) bullets(treatments),
    "Duration per participant" = capitalise(study$duration),
    "Number of participants" = n,
    "Statistical methods" = study$statistics
  )
  x <- form(names(rows), rows, widths = c(1.7, 4.8), size = 9.5)
  x
}

#' Eligibility criteria as a numbered list
#'
#' The criteria are kept in `study.yml`, so the synopsis and the body of the
#' protocol print the same list.
#'
#' @param which `"inclusion"` or `"exclusion"`.
#' @inheritParams cover_page
#' @return Markdown text.
#' @export
#' @examples
#' study <- read_study(example_study())
#' cat(eligibility_list("inclusion"))
eligibility_list <- function(which = c("inclusion", "exclusion"), study = current_study()) {
  which <- match.arg(which)
  x <- unlist(study[[which]])
  if (is_blank(x)) x <- "[Criterion]"
  knitr::asis_output(paste0("\n\n", paste0(seq_along(x), ". ", x, collapse = "\n"), "\n\n"))
}

#' Arms, objectives, estimands, analysis sets and schedule
#'
#' Tables that describe the design. They read `study.yml`; the schedule of
#' assessments reads `schedule.csv`, which can be edited in a spreadsheet
#' program (comma or semicolon separated). A line break within a cell of the
#' heading is kept. In the schedule, a row with a name
#' and no other entry becomes a heading.
#'
#' In a single-arm trial the entries under `arms:` are the cohorts, and
#' `arms_table()` prints their `population:` next to the treatment they share.
#'
#' A schedule with up to about eight columns fits a portrait page. A wider one, or any
#' other wide table, gets a landscape page between two lines in the R Markdown file, each
#' in a paragraph of its own:
#'
#' ```
#' <!---BLOCK_LANDSCAPE_START--->
#'
#' (the chunk with schedule_table("schedule.csv"))
#'
#' <!---BLOCK_LANDSCAPE_STOP--->
#' ```
#'
#' @inheritParams cover_page
#' @param which Number of the objective whose estimand is shown, among the
#'   objectives that have one.
#' @param file Path to the schedule.
#' @param orientation `"portrait"` or `"landscape"`: the page on which the schedule stands.
#' @return A flextable.
#' @export
#' @examples
#' study <- read_study(example_study())
#' arms_table()
#' objectives_table()
#' estimand_table()
#' analysis_sets_table()
arms_table <- function(study = current_study()) {
  arms <- study$arms %||% list(list(label = "[arm]"))
  col <- function(f) vapply(arms, function(a) as.character(a[[f]] %||% ""), "")
  if (is_single(study)) {
    x <- data.frame(Cohort = arm_labels(study), Participants = col("population"),
                    Treatment = vapply(arms, function(a) paste(c(a$product, a$dose, a$route), collapse = "\n"), ""))
    return(flextable::merge_v(trial_ft(x, "grid", widths = c(1.4, 3, 2.1)), j = "Treatment"))
  }
  x <- data.frame(Arm = arm_labels(study), Product = col("product"), Dose = col("dose"), Route = col("route"))
  widths <- c(1.3, 1.7, 2.5, 1)
  names(x)[3] <- if (identical(study$product_type, "device")) "Use" else "Dose and regimen"
  filled <- vapply(x, function(v) any(nzchar(v)), NA)
  x <- x[filled]
  widths <- widths[filled]
  trial_ft(x, "grid", widths = widths)
}

#' @rdname arms_table
#' @export
objectives_table <- function(study = current_study()) {
  types <- c("primary", "secondary", "exploratory", "safety")
  obj <- study$objectives %||% list(list(type = "primary"))
  type <- vapply(obj, function(o) tolower(o$type %||% "primary"), "")
  obj <- obj[order(match(type, types))]
  type <- sort(factor(type, levels = unique(c(types, type))))
  x <- data.frame(
    Type = tools::toTitleCase(as.character(type)),
    Objective = vapply(obj, function(o) o$objective %||% "[Objective]", ""),
    Endpoint = vapply(obj, function(o) o$endpoint %||% "[Endpoint]", "")
  )
  ft <- trial_ft(x, "grid", widths = c(1, 2.75, 2.75))
  ft <- flextable::merge_v(ft, j = "Type")
  flextable::bold(ft, j = "Type")
}

#' @rdname arms_table
#' @export
estimand_table <- function(which = 1, study = current_study()) {
  with <- Filter(function(o) !is.null(o$estimand), study$objectives %||% list())
  if (length(with) < which) {
    o <- list(objective = "[Objective]", estimand = list())
  } else {
    o <- with[[which]]
  }
  e <- o$estimand
  ice <- vapply(e$intercurrent_events %||% list(list()), function(z) {
    paste0(z$event %||% "[Intercurrent event]", ": ", z$strategy %||% "[strategy]",
           if (!is_blank(z$detail)) paste0(". ", z$detail))
  }, "")
  x <- form(
    c("Objective", "Population", "Treatment condition", "Variable (endpoint)",
      "Intercurrent events and strategies", "Population-level summary"),
    list(o$objective %||% "[Objective]", e$population %||% "[Population]",
         e$treatment %||% "[Treatment condition]", e$variable %||% o$endpoint %||% "[Endpoint]",
         bullets(ice), e$summary %||% "[Summary measure]"),
    widths = c(1.8, 4.7)
  )
  # The attributes are read together, so they stay on one page
  flextable::keep_with_next(x, i = 1:5, value = TRUE, part = "body")
}

#' @rdname arms_table
#' @export
analysis_sets_table <- function(study = current_study()) {
  sets <- study$analysis_sets %||% list(list(name = "[Set]", definition = "[Definition]", use = "[Use]"))
  col <- function(f) vapply(sets, function(s) as.character(s[[f]] %||% ""), "")
  x <- data.frame(`Analysis set` = col("name"), Definition = col("definition"),
                  `Used for` = col("use"), check.names = FALSE)
  flextable::bold(trial_ft(x, "grid", widths = c(1.4, 3.3, 1.8)), j = 1)
}

#' @rdname arms_table
#' @export
schedule_table <- function(file = "schedule.csv", study = current_study(),
                           orientation = "landscape") {
  if (!file.exists(file)) stop2("No schedule at '", file, "'.")
  lines <- read_lines(file)
  lines <- sub("^\ufeff", "", lines)
  lines <- lines[nzchar(trimws(lines))]
  semicolon <- lengths(regmatches(lines[1], gregexpr(";", lines[1]))) >
    lengths(regmatches(lines[1], gregexpr(",", lines[1])))
  x <- read.csv(text = lines, sep = if (semicolon) ";" else ",", check.names = FALSE,
                colClasses = "character", na.strings = character())
  x[] <- lapply(x, function(v) ifelse(is.na(v), "", trimws(v)))
  heads <- which(apply(x[-1], 1, function(r) all(!nzchar(r))))
  # A column holds the longest word of its (bold) header; the first column gives
  # up the room for it
  total <- page_width(orientation)
  word <- vapply(names(x)[-1], longest_word, 0, size = 8.5)
  columns <- pmax(total / (2.9 + length(word)), 0.16 + 1.05 * word)
  ft <- trial_ft(x, "grid", widths = c(max(1.8, total - sum(columns)), columns), orientation = orientation,
                 size = 8.5)
  ft <- flextable::align(ft, j = seq_len(ncol(x))[-1], align = "center", part = "all")
  if (length(heads)) {
    pal <- trial_palette()
    ft <- flextable::merge_h_range(ft, i = heads, j1 = 1, j2 = ncol(x))
    ft <- flextable::bold(ft, i = heads)
    ft <- flextable::bg(ft, i = heads, bg = pal$label)
  }
  notes <- unlist(study$schedule_notes)
  if (!is_blank(notes)) ft <- add_notes(ft, notes)
  ft
}

add_notes <- function(ft, notes) {
  for (n in notes) ft <- flextable::add_footer_lines(ft, values = n)
  ft <- flextable::font(ft, fontname = trial_font(), part = "footer")
  ft <- flextable::fontsize(ft, size = 8, part = "footer")
  ft <- flextable::color(ft, color = "#374151", part = "footer")
  ft <- flextable::padding(ft, padding.top = 1, padding.bottom = 0,
                           padding.left = 2, padding.right = 2, part = "footer")
  ft <- flextable::align(ft, align = "left", part = "footer")
  # The notes stay on the page of the last row
  last <- flextable::nrow_part(ft, "body")
  if (last > 0) ft <- flextable::keep_with_next(ft, i = last, value = TRUE, part = "body")
  k <- flextable::nrow_part(ft, "footer")
  if (k > 1) ft <- flextable::keep_with_next(ft, i = seq_len(k - 1), value = TRUE, part = "footer")
  highlight_placeholders(ft)
}

#' Table from plain text
#'
#' For tables that are text, not data: one line per row, columns separated by
#' `|`, headings in the first line. The table gets the look, the number and the
#' caption of the other tables of the document.
#'
#' @param text The table as one character string.
#' @param widths Relative column widths.
#' @param orientation `"portrait"` or `"landscape"`.
#' @return A flextable.
#' @export
#' @examples
#' text_table("
#'   Situation | Rule
#'   Partial start date | Counts as treatment-emergent
#' ", widths = c(1, 2))
text_table <- function(text, widths = NULL, orientation = "portrait") {
  lines <- trimws(unlist(strsplit(text, "\n", fixed = TRUE)))
  lines <- lines[nzchar(lines)]
  cells <- lapply(strsplit(paste0(lines, " "), "|", fixed = TRUE), trimws)
  n <- lengths(cells)
  if (length(unique(n)) > 1) {
    bad <- which(n != n[1])[1]
    stop2("Row ", bad, " has ", n[bad], " column(s), the heading has ", n[1], ": ", lines[bad])
  }
  x <- as.data.frame(do.call(rbind, cells[-1]))
  names(x) <- paste0("c", seq_along(x))
  ft <- flextable::flextable(x)
  ft <- flextable::set_header_labels(ft, values = setNames(as.list(cells[[1]]), names(x)))
  trial_ft(ft, "grid", widths = widths, orientation = orientation)
}

#' Version of a document in words
#'
#' For running text: "version 1.0 of 16 Nov 2026".
#'
#' @inheritParams cover_page
#' @return A character string.
#' @export
#' @examples
#' read_study(example_study())
#' document_version("protocol")
document_version <- function(document, study = current_study()) {
  info <- document_info(document, study)
  paste("version", info$version, "of", info$date)
}
