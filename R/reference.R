# The Word file that each document starts from: styles, numbers of the headings,
# header, footer and page. It is the file in inst/docx in the colours, the font and
# on the paper of study.yml, or the user's own file. The {{tokens}} in its header
# and footer are filled in for each render.

reference_docx <- function(document, study = current_study()) {
  dir <- tempfile("trialdown-reference-")
  out <- tempfile("trialdown-reference-", fileext = ".docx")
  on.exit(unlink(dir, recursive = TRUE))
  own <- word_template(study)
  if (is.null(own)) unpack_reference(study, dir) else unpack_template(own, dir)

  info <- document_info(document, study)
  tokens <- c(
    id = study$id %||% "[STUDY-ID]",
    document = info$title,
    sponsor = study$sponsor$name %||% "[Sponsor]",
    version = info$version,
    date = info$date,
    status = info$status,
    page_mark = page_mark(study)
  )
  for (part in list.files(file.path(dir, "word"), "^(header|footer)[0-9]*\\.xml$", full.names = TRUE)) {
    x <- xml2::read_xml(part)
    fill_tokens(x, tokens)
    xml2::write_xml(x, part, options = "as_xml")
  }
  officer::pack_folder(dir, out)
  out
}

xml_escape <- function(x) {
  x <- gsub("&", "&amp;", as.character(x), fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}

# The short mark on each page: `page_mark:` in study.yml. An entry without text
# leaves it out.
page_mark <- function(study) {
  if (!"page_mark" %in% names(study)) return("Confidential")
  if (is_blank(study$page_mark)) "" else as.character(study$page_mark)[1]
}

# A file that study.yml names, looked for from the folder of study.yml
file_of_study <- function(key, study, types) {
  name <- study[[key]]
  if (is_blank(name)) return(NULL)
  name <- as.character(name)[1]
  file <- name
  if (!grepl("^([A-Za-z]:|/|~|\\\\)", name)) file <- file.path(dirname(attr(study, "file") %||% "study.yml"), name)
  if (!file.exists(file)) {
    stop2(key, ": ", name, " in study.yml: there is no such file. Put it next to study.yml, or leave the entry empty.")
  }
  if (!tolower(tools::file_ext(file)) %in% types) {
    stop2(key, ": ", name, " in study.yml: only ", paste0(".", types, collapse = ", "), " can be used.")
  }
  normalizePath(file, winslash = "/")
}

word_template <- function(study) file_of_study("word_template", study, c("docx", "dotx"))

# One part of a Word file
word_part <- function(file, part) {
  con <- unz(file, part, "rb")
  on.exit(close(con))
  xml2::read_xml(con)
}

# Change a part of an unpacked Word file as text
edit_part <- function(dir, part, edit) {
  file <- file.path(dir, part)
  write_lines(edit(paste(read_lines(file), collapse = "\n")), file)
}

# The file of the package as the study wants it. It is written in the colours of
# navy, in Calibri and on A4.
unpack_reference <- function(study, dir) {
  officer::unpack_folder(pkg_file("docx", "reference.docx"), dir)
  from <- trial_palette("navy")
  to <- page_theme(study)$palette %||% trial_palette(study$style %||% "navy")
  font <- gsub("\"", "&quot;", xml_escape(trial_font(study)), fixed = TRUE)
  parts <- c("styles.xml", "header1.xml", "footer1.xml", "theme/theme1.xml")
  for (part in file.path("word", parts)) {
    edit_part(dir, part, function(x) {
      for (k in names(from)) x <- gsub(sub("#", "", from[[k]]), paste0("__trial_", k, "__"), x, fixed = TRUE)
      for (k in names(from)) x <- gsub(paste0("__trial_", k, "__"), sub("#", "", to[[k]]), x, fixed = TRUE)
      gsub("\"Calibri\"", paste0("\"", font, "\""), x, fixed = TRUE)
    })
  }
  if (trial_paper(study) == "letter") {
    edit_part(dir, "word/document.xml", function(x) {
      x <- sub("<w:pgSz [^>]*/>", "<w:pgSz w:w=\"12240\" w:h=\"15840\"/>", x)
      gsub("(<w:pgMar .*?)w:top=\"\\d+\" w:right=\"\\d+\" w:bottom=\"\\d+\" w:left=\"\\d+\"",
           "\\1w:top=\"1440\" w:right=\"1440\" w:bottom=\"1300\" w:left=\"1440\"", x, perl = TRUE)
    })
  }
  if (!is.null(page_theme(study))) apply_page_theme(dir, page_theme(study))
  invisible(dir)
}

# Styles that a Word template must have, because they carry the look of the document.
# Those for plain text, notes and the lists of contents are added if they are missing.
needed_styles <- c(
  "heading 1", "heading 2", "heading 3", "Heading 1 Unnumbered", "Heading 2 Unnumbered", "Appendix Heading",
  "TOC Heading", "Table Caption", "Image Caption", "Cover Kicker", "Cover Title", "Cover Subtitle", "Guidance",
  "Placeholder"
)
added_styles <- c(
  "Body Text", "First Paragraph", "Compact", "Block Text", "caption", "Figure", "Captioned Figure", "Table Note",
  "Cover Logo", "Cover Note", "TOC Heading 2", "toc 1", "toc 2", "toc 3", "table of figures", "Bibliography",
  "footnote text", "header", "footer", "Verbatim Char", "footnote reference", "Hyperlink"
)

# The user's own Word file. Word names a style in the language of the program
# ("berschrift1") but keeps its English name inside, so the styles are found by name
# and get the identifiers that the documents use.
unpack_template <- function(own, dir) {
  tryCatch(
    suppressWarnings(officer::unpack_folder(own, dir)),
    error = function(e) NULL
  )
  part <- function(name) file.path(dir, "word", name)
  if (!file.exists(part("styles.xml"))) {
    stop2("'", own, "' cannot be read as a Word file. Open it in Word and save it as a Word document (.docx).")
  }
  edit_part(dir, "[Content_Types].xml", function(x) gsub("template.main+xml", "document.main+xml", x, fixed = TRUE))

  ours <- word_part(pkg_file("docx", "reference.docx"), "word/styles.xml")
  theirs <- xml2::read_xml(part("styles.xml"))
  names_in <- function(x) tolower(xml2::xml_attr(find_one(find_all(x, "/w:styles/w:style"), "w:name"), "val"))
  ids_in <- function(x) xml2::xml_attr(find_all(x, "/w:styles/w:style"), "styleId")

  lost <- needed_styles[!tolower(needed_styles) %in% names_in(theirs)]
  if (length(lost)) {
    stop2("The Word file '", basename(own), "' lacks styles that the documents need: ",
          paste0("\"", lost, "\"", collapse = ", "), ". use_word_template() makes a file that has them all: change its ",
          "look to yours, or copy the missing styles from it in Word (Home > Styles > Manage Styles > Import/Export).")
  }

  # One identifier for each name: that of the package
  known <- setNames(ids_in(ours), names_in(ours))
  old <- ids_in(theirs)
  new <- known[names_in(theirs)]
  taken <- is.na(new) & old %in% known
  new[taken] <- paste0(old[taken], "-own")
  new <- setNames(ifelse(is.na(new), old, new), old)
  if (any(new != old)) {
    xml2::xml_set_attr(find_all(theirs, "/w:styles/w:style"), "w:styleId", unname(new), ns = NS)
    relabel(theirs, new)
    for (f in list.files(part(""), "^(document|numbering|footnotes|endnotes|header[0-9]*|footer[0-9]*)\\.xml$")) {
      x <- xml2::read_xml(part(f))
      relabel(x, new)
      xml2::write_xml(x, part(f), options = "as_xml")
    }
  }
  # Without the colours of the package
  for (i in which(names_in(ours) %in% setdiff(tolower(added_styles), names_in(theirs)))) {
    style <- find_all(ours, "/w:styles/w:style")[[i]]
    xml2::xml_remove(find_all(style, "w:rPr/w:color"))
    xml2::xml_add_child(xml2::xml_root(theirs), style)
  }
  # Widths that still are those of the package follow the margins of the file
  width <- round(own_width(own)$portrait * 1440)
  tabs <- find_all(theirs, "//w:pPr/w:tabs/w:tab[@w:val = 'right' and @w:pos = '9350']")
  xml2::xml_set_attr(tabs, "w:pos", width - 10, ns = NS)
  xml2::xml_set_attr(find_all(theirs, "//w:pPr/w:framePr[@w:w = '9360']"), "w:w", width, ns = NS)
  xml2::write_xml(theirs, part("styles.xml"), options = "as_xml")

  numbering <- if (file.exists(part("numbering.xml"))) xml2::read_xml(part("numbering.xml"))
  numbered <- c(Heading1 = "heading 1", Heading2 = "heading 2", Heading3 = "heading 3", AppendixHeading = "Appendix Heading")
  lost <- numbered[!names(numbered) %in% names(heading_scheme(theirs, numbering))]
  if (length(lost)) {
    stop2("In the Word file '", basename(own), "' the style ", paste0("\"", lost, "\"", collapse = ", "),
          " has no automatic number, and the references to sections need it. In Word, link a multilevel list to the ",
          "headings (Home > Multilevel List > Define New Multilevel List > More > Link level to style).")
  }
  invisible(dir)
}

# Give the uses of styles their new identifiers
relabel <- function(x, new) {
  uses <- find_all(x, paste0("//w:", c("pStyle", "rStyle", "tblStyle", "basedOn", "next", "link", "styleLink", "numStyleLink"),
                             collapse = " | "))
  value <- xml2::xml_attr(uses, "val")
  hit <- value %in% names(new)
  if (any(hit)) xml2::xml_set_attr(uses[hit], "w:val", unname(new[value[hit]]), ns = NS)
}

# Fill in the {{tokens}} of a header or footer
fill_tokens <- function(x, tokens) {
  for (p in as.list(find_all(x, "//w:p[not(ancestor::w:p)]"))) {
    # A mark that is left out takes the line next to it along
    if (!nzchar(tokens[["page_mark"]])) {
      replace_text(p, "\\{\\{ *page_mark *\\}\\}\\s*\\|\\s*|\\s*\\|\\s*\\{\\{ *page_mark *\\}\\}", function(found) "")
    }
    replace_text(p, "\\{\\{[^{}]*\\}\\}", function(found) {
      key <- trimws(gsub("[{}]", "", found))
      if (!key %in% names(tokens)) {
        stop2("Unknown ", found, " in the header or footer of the Word template. Known are ",
              paste0("{{", names(tokens), "}}", collapse = ", "), ".")
      }
      tokens[[key]]
    })
  }
}

# Replace each match of a pattern in the text of a paragraph. Word may have split it
# into several runs, so the new text goes to the run in which the match begins.
replace_text <- function(p, pattern, value) {
  nodes <- find_all(p, ".//w:t")
  text <- xml2::xml_text(nodes)
  whole <- paste(text, collapse = "")
  at <- gregexpr(pattern, whole, perl = TRUE)[[1]]
  if (at[1] < 0) return(invisible())
  end <- cumsum(nchar(text))
  start <- end - nchar(text) + 1
  for (k in rev(seq_along(at))) {
    from <- at[k]
    to <- from + attr(at, "match.length")[k] - 1
    i <- which(end >= from)[1]
    j <- which(end >= to)[1]
    rest <- substring(text[j], to - start[j] + 2)
    if (j > i) text[(i + 1):j] <- c(rep("", j - i - 1), rest)
    text[i] <- paste0(substring(text[i], 1, from - start[i]), value(substring(whole, from, to)), if (i == j) rest)
  }
  xml2::xml_set_text(nodes, text)
  xml2::xml_set_attr(nodes, "xml:space", "preserve")
}

#' Own Word styles, header, footer and margins
#'
#' The documents start from a Word file with the styles, the header, the footer and the
#' page. `use_word_template()` puts a copy of this file, in the `style:`, the `font:` and
#' on the `paper:` of the trial, into the folder of the trial. There it can be changed in
#' Word like any other file, for example to follow the house style of a sponsor.
#'
#' After the call:
#' 1. Open `word-template.docx` in Word. Its text shows each style; the text itself is
#'    not printed.
#' 2. Change the styles (Home > Styles, right click > Modify), the header, the footer and
#'    the margins, and save. Text such as `{{id}}` in the header and footer is filled in
#'    from `study.yml` for each document. Known are `{{id}}`, `{{document}}`,
#'    `{{sponsor}}`, `{{version}}`, `{{date}}`, `{{status}}` and `{{page_mark}}`. The first
#'    page, the cover, has a header and footer of its own, which are empty.
#' 3. Write `word_template: word-template.docx` into `study.yml`.
#'
#' From then on the colours and fonts of the text come from the Word file. Tables and
#' figures still follow `style:` and `font:` in `study.yml`, and all tables take the text
#' width of the Word file; `paper:` is not used.
#'
#' A file of your own, for example the template of a company, can be used in the same way
#' if it has the styles that the documents need. If some are missing, [render_trial()]
#' names them.
#'
#' @param path Folder of the trial, with `study.yml`.
#' @return The path of the Word file, invisibly. A file that exists is not overwritten.
#' @seealso [trial_docx()] for all settings of the look.
#' @export
#' @examples
#' dir <- file.path(tempdir(), "word-template")
#' create_trial(dir, design = "parallel")
#' use_word_template(dir)
use_word_template <- function(path = ".") {
  study <- read_study(file.path(path, "study.yml"))
  file <- file.path(path, "word-template.docx")
  if (file.exists(file)) stop2("'", file, "' exists already and is not overwritten. Rename it to get a new one.")
  dir <- tempfile("trialdown-template-")
  on.exit(unlink(dir, recursive = TRUE))
  unpack_reference(study, dir)
  officer::pack_folder(dir, file)
  message(
    "Written: ", file, "\n",
    "  1. Open it in Word, change styles, header, footer and margins, and save it.\n",
    "  2. Put this line into study.yml:\n",
    "       word_template: word-template.docx\n",
    "  {{id}}, {{document}} and the like in header and footer are filled in for each document."
  )
  invisible(file)
}
