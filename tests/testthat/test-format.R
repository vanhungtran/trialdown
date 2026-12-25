# The study file of an example with further lines, in a folder of its own
study_with <- function(..., design = "parallel", env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  new <- c(...)
  x <- read_lines(example_study(design))
  x <- x[!grepl(paste0("^(", paste(sub(":.*$", "", new), collapse = "|"), "):"), x)]
  write_lines(append(x, new, 2), file.path(dir, "study.yml"))
  read_study(file.path(dir, "study.yml"))
}
folder <- function(study) dirname(attr(study, "file"))
parts_of <- function(docx, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  utils::unzip(docx, exdir = dir)
  file.path(dir, "word")
}
xml_of <- function(dir, part) xml2::read_xml(file.path(dir, part))
raw_text <- function(dir, part) paste(read_lines(file.path(dir, part)), collapse = "\n")
heads_of <- function(dir, kind) w_text(w_find(xml_of(dir, paste0(kind, "1.xml")), "//w:p[.//w:t]"))
picture <- function(file, width, height, device = grDevices::png) {
  device(file, width = width, height = height)
  graphics::par(mar = c(0, 0, 0, 0))
  graphics::plot.new()
  grDevices::dev.off()
  file
}

test_that("colours, font and paper of study.yml are those of the Word file", {
  old <- parts_of(reference_docx("sap", study_with()))
  size <- function(dir) unlist(xml2::xml_attrs(w_find(xml_of(dir, "document.xml"), "//w:pgSz"))[[1]][c("w", "h")])
  expect_equal(unname(size(old)), c("11906", "16838"))
  expect_match(raw_text(old, "styles.xml"), "1A4A78")
  expect_match(raw_text(old, "styles.xml"), "w:ascii=\"Calibri\"")

  study <- study_with("style: teal", "font: \"Times New Roman\"", "paper: letter")
  new <- parts_of(reference_docx("sap", study))
  expect_equal(unname(size(new)), c("12240", "15840"))
  margins <- xml2::xml_attrs(w_find(xml_of(new, "document.xml"), "//w:pgMar"))[[1]]
  expect_equal(unname(margins[c("left", "right", "top")]), c("1440", "1440", "1440"))
  for (part in c("styles.xml", "theme/theme1.xml")) {
    expect_match(raw_text(new, part), "\"Times New Roman\"")
    expect_no_match(raw_text(new, part), "\"Calibri\"")
  }
  expect_no_match(raw_text(new, "styles.xml"), "1A4A78")
  expect_match(raw_text(new, "header1.xml"), "1A7F8E")
  expect_equal(c(page_width("portrait", study), page_width("landscape", study)), c(6.5, 9.2))
  expect_error(reference_docx("sap", study_with("paper: legal")), "Unknown paper 'legal'")
})

test_that("header and footer show the facts of the document and the mark", {
  dir <- parts_of(reference_docx("sap", study_with()))
  expect_equal(heads_of(dir, "header"), c("DEMO-01 | Statistical Analysis Plan", "Example Pharma"))
  foot <- heads_of(dir, "footer")
  expect_match(foot[1], "^Version 1.0 \\| .* \\| Final \\(invented example\\)$")
  expect_equal(foot[2], "Confidential | Page 1 of 1")
  mark <- function(...) heads_of(parts_of(reference_docx("sap", study_with(...))), "footer")[2]
  expect_equal(mark("page_mark: \"Draft & secret\""), "Draft & secret | Page 1 of 1")
  expect_equal(mark("page_mark: \"\""), "Page 1 of 1")
  expect_equal(mark("page_mark:"), "Page 1 of 1")
})

test_that("a token is found although Word has split it", {
  runs <- function(...) paste0("<w:r><w:t>", c(...), "</w:t></w:r>", collapse = "")
  head <- function(...) xml2::read_xml(paste0("<w:hdr xmlns:w=\"", w_ns, "\"><w:p>", ..., "</w:p></w:hdr>"))
  tokens <- c(id = "X & Y", version = "1.0", page_mark = "")
  x <- head(runs("No. {", "{i", "", "d}} of {{ version", "}}", " and {{id}}{{version}}."))
  fill_tokens(x, tokens)
  expect_equal(w_text(w_find(x, "//w:p")), "No. X & Y of 1.0 and X & Y1.0.")
  # The value stands in the run in which the token began
  expect_equal(xml2::xml_text(w_find(x, "//w:t"))[1:4], c("No. X & Y", "", "", " of 1.0"))
  # The mark that is left out takes one line along
  for (k in list(c("{{page_mark}} | Page 1", "Page 1"), c("Page 1 | {{page_mark}}", "Page 1"), c("a | {{page_mark}} | b", "a | b"))) {
    x <- head(runs(k[1]))
    fill_tokens(x, tokens)
    expect_equal(w_text(w_find(x, "//w:p")), k[2])
  }
  expect_error(fill_tokens(head(runs("{{sponser}}")), tokens), "Unknown {{sponser}}.*Known are {{id}}, {{version}}", fixed = FALSE, perl = TRUE)
})

test_that("use_word_template() writes a file once and tells how to use it", {
  study <- study_with("style: grey", "font: Arial", "paper: letter")
  dir <- folder(study)
  before <- read_lines(file.path(dir, "study.yml"))
  said <- capture_messages(file <- use_word_template(dir))
  expect_equal(basename(file), "word-template.docx")
  expect_match(said, "word_template: word-template.docx", all = FALSE)
  expect_identical(read_lines(file.path(dir, "study.yml")), before)
  own <- parts_of(file)
  expect_match(raw_text(own, "styles.xml"), "\"Arial\"")
  expect_match(raw_text(own, "document.xml"), "w:w=\"12240\"")
  expect_match(paste(heads_of(own, "header"), collapse = " "), "{{id}} | {{document}}", fixed = TRUE)
  expect_error(use_word_template(dir), "exists already and is not overwritten")
  expect_error(use_word_template(withr::local_tempdir()), "No study file")
})

# The template of the package as a company would have changed it
own_template <- function(study, name = "house.docx", styles = identity, all = identity, document = identity) {
  dir <- withr::local_tempdir()
  unpack_reference(study, dir)
  for (part in file.path("word", c("styles.xml", "numbering.xml", "header1.xml", "footer1.xml"))) edit_part(dir, part, all)
  edit_part(dir, "word/styles.xml", styles)
  edit_part(dir, "word/document.xml", document)
  officer::pack_folder(dir, file.path(folder(study), name))
}
drop_style <- function(x, name) gsub(paste0("(?s)<w:style (?:(?!</w:style>).)*<w:name w:val=\"", name, "\"/>.*?</w:style>"), "", x, perl = TRUE)

test_that("the styles of an own Word file are found by their names", {
  study <- study_with("word_template: house.docx")
  # As a German Word names them, with a style of another name in the way, and other margins
  own_template(study, all = function(x) {
    x <- gsub("\"Normal\"", "\"Standard\"", x, fixed = TRUE)
    x <- gsub("\"Heading1\"", "\"berschrift1\"", x, fixed = TRUE)
    x <- gsub("\"BodyText\"", "\"Textkrper\"", x, fixed = TRUE)
    sub("</w:styles>", "<w:style w:type=\"paragraph\" w:styleId=\"BodyText\"><w:name w:val=\"House text\"/></w:style></w:styles>", x)
  }, styles = function(x) gsub("w:name w:val=\"Standard\"", "w:name w:val=\"Normal\"", x, fixed = TRUE),
  document = function(x) sub("w:left=\"1273\"", "w:left=\"1993\"", x))
  dir <- withr::local_tempdir()
  unpack_template(file.path(folder(study), "house.docx"), dir)
  styles <- xml_of(file.path(dir, "word"), "styles.xml")
  id <- function(name) w_attr(w_find(styles, paste0("//w:style[w:name/@w:val = '", name, "']")), "styleId")
  expect_equal(c(id("heading 1"), id("Normal"), id("Body Text"), id("House text")), c("Heading1", "Normal", "BodyText", "BodyText-own"))
  expect_equal(anyDuplicated(w_attr(w_find(styles, "//w:style"), "styleId")), 0)
  based <- w_attr(w_find(styles, "//w:basedOn"), "val")
  expect_identical(setdiff(based, w_attr(w_find(styles, "//w:style"), "styleId")), character())
  numbering <- xml_of(file.path(dir, "word"), "numbering.xml")
  expect_true("Heading1" %in% w_attr(w_find(numbering, "//w:pStyle"), "val"))
  expect_named(heading_scheme(styles, numbering), c("Heading1", "Heading2", "Heading3", "Heading4", "AppendixHeading"))
  # The text is half an inch narrower, and so are the lists of contents
  expect_equal(page_width("portrait", study), 6)
  expect_equal(page_width("landscape", study), (16838 - 1273 - 1993) / 1440)
  expect_equal(unique(w_attr(w_find(styles, "//w:style[w:name/@w:val = 'toc 1']//w:tab[@w:val = 'right']"), "pos")), "8630")
})

test_that("an own Word file that does not fit is refused in plain words", {
  study <- study_with("word_template: house.docx")
  expect_error(reference_docx("sap", study), "word_template: house.docx in study.yml: there is no such file")
  own_template(study, styles = function(x) drop_style(drop_style(x, "Guidance"), "Cover Title"))
  expect_error(reference_docx("sap", study), "'house.docx' lacks styles.*\"Cover Title\", \"Guidance\". use_word_template\\(\\)")
  # Styles for plain text are added, without colours of the package
  own_template(study, styles = function(x) drop_style(drop_style(x, "Table Note"), "toc 2"))
  dir <- parts_of(reference_docx("sap", study))
  added <- w_find(xml_of(dir, "styles.xml"), "//w:style[w:name/@w:val = 'Table Note' or w:name/@w:val = 'toc 2']")
  expect_length(added, 2)
  expect_length(w_find(added, ".//w:color"), 0)
  own_template(study, styles = function(x) {
    sub("(?s)(<w:name w:val=\"heading 2\"/>.*?)<w:numPr>.*?</w:numPr>", "\\1", x, perl = TRUE)
  })
  expect_error(reference_docx("sap", study), "style \"heading 2\" has no automatic number")
  write_lines("text", file.path(folder(study), "house.docx"))
  expect_error(reference_docx("sap", study), "cannot be read as a Word file")
  expect_error(reference_docx("sap", study_with("word_template: study.yml")), "only .docx, .dotx can be used")
})

test_that("headings are counted as the Word file says", {
  level <- function(k, format, text, style, start = 1, more = "") {
    paste0("<w:lvl w:ilvl=\"", k, "\"><w:start w:val=\"", start, "\"/><w:numFmt w:val=\"", format, "\"/><w:pStyle w:val=\"", style,
           "\"/>", more, "<w:lvlText w:val=\"", text, "\"/></w:lvl>")
  }
  numbering <- xml2::read_xml(paste0(
    "<w:numbering xmlns:w=\"", w_ns, "\"><w:abstractNum w:abstractNumId=\"7\">",
    level(0, "upperRoman", "%1.", "Heading1", 3, "<w:suff w:val=\"space\"/>"), level(1, "lowerLetter", "%1.%2)", "Heading2"),
    level(2, "decimal", "%1.%2.%3", "Heading3", 1, "<w:isLgl/>"),
    "</w:abstractNum><w:num w:numId=\"2\"><w:abstractNumId w:val=\"7\"/></w:num></w:numbering>"))
  style <- function(id, inner = "<w:numPr><w:numId w:val=\"2\"/></w:numPr>", based = "") {
    paste0("<w:style w:styleId=\"", id, "\">", based, "<w:pPr>", inner, "</w:pPr></w:style>")
  }
  styles <- xml2::read_xml(paste0(
    "<w:styles xmlns:w=\"", w_ns, "\">", style("Heading1"), style("Base"),
    style("Heading2", "", "<w:basedOn w:val=\"Base\"/>"), style("Heading3"), style("Heading4", ""), "</w:styles>"))
  para <- function(style) paste0("<w:p><w:pPr><w:pStyle w:val=\"", style, "\"/></w:pPr><w:r><w:t>x</w:t></w:r></w:p>")
  doc <- function(...) xml2::read_xml(paste0("<w:document xmlns:w=\"", w_ns, "\"><w:body>", ..., "</w:body></w:document>"))
  scheme <- heading_scheme(styles, numbering)
  expect_named(scheme, c("Heading1", "Heading2", "Heading3"))
  body <- doc(para("Heading1"), para("Heading2"), para("Heading2"), para("Heading3"), para("Heading4"), para("Heading1"), para("Heading2"))
  h <- heading_table(body, scheme)
  expect_equal(h$label, c("III.", "III.a)", "III.b)", "3.2.1", "", "IV.", "IV.a)"))
  expect_equal(h$number, c("III", "III.a)", "III.b)", "3.2.1", "", "IV", "IV.a)"))
  expect_equal(h$behind[1:2], c("space", "tab"))

  # A heading that is not printed is counted, in the text and in the Word file
  hidden <- "<w:bookmarkStart w:id=\"0\" w:name=\"trialdown_hidden\"/><w:bookmarkEnd w:id=\"0\"/>"
  body <- doc(hidden, para("Heading1"), para("Heading2"))
  scheme <- skip_hidden(body, scheme)
  expect_equal(heading_table(body, scheme)$number, c("IV", "IV.a)"))
  expect_equal(w_attr(w_find(numbering, "//w:lvl[1]/w:start"), "val"), "4")
  expect_length(w_find(body, "//w:bookmarkStart[@w:name = 'trialdown_hidden'] | //w:bookmarkEnd[@w:id = '0']"), 0)
  expect_warning(skip_hidden(doc(para("Heading1"), hidden, para("Heading1")), scheme), "only if it stands before the first")
})

test_that("only a cover goes without header and footer", {
  section <- "<w:p><w:pPr><w:sectPr><w:pgSz w:w=\"11906\" w:h=\"16838\"/><w:cols/></w:sectPr></w:pPr></w:p>"
  final <- paste0("<w:sectPr><w:headerReference w:type=\"default\"/><w:pgSz w:w=\"12240\" w:h=\"15840\"/>",
                  "<w:pgMar w:left=\"1440\" w:right=\"1440\"/><w:pgNumType w:start=\"1\"/><w:cols/><w:titlePg/><w:docGrid/></w:sectPr>")
  text <- function(style) paste0("<w:p><w:pPr><w:pStyle w:val=\"", style, "\"/></w:pPr><w:r><w:t>x</w:t></w:r></w:p>")
  doc <- function(...) xml2::read_xml(paste0("<w:document xmlns:w=\"", w_ns, "\"><w:body>", ..., final, "</w:body></w:document>"))
  sections <- function(x) lapply(as.list(w_find(x, "//w:sectPr")), function(s) xml2::xml_name(xml2::xml_children(s)))

  x <- doc(text("CoverTitle"), section, text("Heading1"), sub("/><w:cols", " w:orient=\"landscape\"/><w:cols", section), text("Heading1"))
  tidy_sections(x, 9.2)
  s <- sections(x)
  expect_equal(s[[1]], c("headerReference", "type", "pgSz", "pgMar", "pgNumType", "cols", "titlePg"))
  expect_equal(s[[2]], c("headerReference", "type", "pgSz", "pgMar", "cols"))
  expect_equal(s[[3]], c("headerReference", "pgSz", "pgMar", "cols", "docGrid"))
  # All pages on the paper of the document, the turned one with its own margins
  expect_equal(w_attr(w_find(x, "//w:pgSz"), "w"), c("12240", "15840", "12240"))
  expect_equal(w_attr(w_find(x, "//w:pgMar"), "left"), c("1440", "1296", "1440"))
  # On top of a page there is no space above a heading
  expect_equal(w_attr(w_find(x, "//w:p[w:pPr/w:pStyle/@w:val = 'Heading1']/w:pPr/w:spacing"), "before"), c("0", "0"))

  x <- doc(text("Heading1"))
  tidy_sections(x)
  expect_false("titlePg" %in% sections(x)[[1]])
})

test_that("the cover shows the logo and the text on confidentiality of study.yml", {
  text <- function(study) paste(unlist(Filter(is.character, unclass(cover_page("sap", study)))), collapse = "\n")
  standard <- study_with()
  standard$confidentiality <- NULL
  expect_match(text(standard), "Cover Note.*Confidential. This document belongs to Example Pharma")
  expect_no_match(text(study_with()), "Cover Logo")
  expect_match(text(study_with("confidentiality: \"House text.\"")), "\"Cover Note\"}\nHouse text.\n:::")
  expect_no_match(text(study_with("confidentiality: \"\"")), "Cover Note")
  expect_s3_class(confidentiality_note(study_with()), "flextable")

  study <- study_with("logo: \"my logo.png\"")
  expect_error(cover_page("sap", study), "logo: my logo.png in study.yml: there is no such file. Put it next to study.yml")
  picture(file.path(folder(study), "my logo.png"), 1000, 200)
  expect_match(text(study), "\"Cover Logo\"}\n[![Logo](<", fixed = TRUE)
  expect_match(text(study), "/my logo.png>){width=2.4in height=0.48in}]{}", fixed = TRUE)
  study <- study_with("logo: mark.jpg")
  picture(file.path(folder(study), "mark.jpg"), 300, 400, grDevices::jpeg)
  expect_match(text(study), "{width=0.68in height=0.9in}", fixed = TRUE)
  write_lines("no picture", file.path(folder(study), "mark.jpg"))
  expect_error(cover_page("sap", study), "logo: mark.jpg in study.yml cannot be read as a png or jpg picture")
  expect_error(cover_page("sap", study_with("logo: study.yml")), "only .png, .jpg, .jpeg can be used")
})

test_that("a document follows all settings, and Word gets sections and numbers that fit", {
  can_render()
  study <- study_with("style: teal", "font: Arial", "paper: letter", "logo: logo.png", "page_mark: Internal")
  dir <- folder(study)
  picture(file.path(dir, "logo.png"), 800, 200)
  chunk <- function(label, code) c(paste0("```{r ", label, "}"), code, "```", "")
  write_lines(c(
    "---", "output:", "  trialdown::trial_docx:", "    document: report", "---", "",
    chunk("setup, include = FALSE", "study <- trialdown::trial_setup(\"study.yml\", \"report\")"),
    "# Title page {.hidden}", "", chunk("cover", "cover_page()"), "\\newpage", "",
    "# Synopsis", "", "See section \\@ref(results) and Table \\@ref(tab:tbl-wide).", "",
    "# Table of contents", "", "<!---BLOCK_TOC--->", "", "## Tables {.unnumbered .unlisted}", "", "<!---BLOCK_TOC{seq_id: 'tab'}--->", "",
    "# Results", "", "<!---BLOCK_LANDSCAPE_START--->", "",
    chunk("wide, tab.id=\"tbl-wide\", tab.cap=\"A wide table\"", "trial_ft(data.frame(a = 1:2, b = 3:4), orientation = \"landscape\")"),
    "<!---BLOCK_LANDSCAPE_STOP--->", "", "## Second", "", "Text.", "", "# Forms {.appendix}", "", "Text."
  ), file.path(dir, "report.Rmd"))
  expect_no_warning(suppressMessages(file <- render_trial(dir)))
  x <- read_word(file)
  # Numbers: the title page is section 1
  entries <- w_text(w_find(x$body, "//w:p[w:pPr/w:pStyle[starts-with(@w:val, 'TOC') and not(starts-with(@w:val, 'TOCH'))]]"))
  expect_equal(entries, c("2Synopsis", "3Table of contents", "4Results", "4.1Second", "Appendix 1. Forms"))
  expect_match(w_text(w_find(x$body, "//w:p[contains(., 'See section')]")), "See section 4 and Table 1.", fixed = TRUE)
  expect_equal(w_text(w_find(x$body, "//w:p[w:pPr/w:pStyle/@w:val = 'TOCHeading2']")), "Tables")
  numbering <- xml_of(parts_of(file), "numbering.xml")
  expect_equal(w_attr(w_find(numbering, "//w:lvl[w:pStyle/@w:val = 'Heading1']/w:start"), "val"), "2")
  # The end of a list of contents is hidden only in front of a new page; else the
  # heading behind it would lose its number
  expect_length(w_find(x$body, "//w:p[w:pPr/w:rPr/w:vanish]"), 0)
  # Sections
  s <- w_find(x$body, "//w:sectPr")
  expect_equal(w_attr(w_find(x$body, "//w:sectPr/w:pgSz"), "w"), c("12240", "15840", "12240"))
  expect_equal(lengths(lapply(as.list(s), function(k) w_find(k, "w:titlePg"))), c(1, 0, 0))
  expect_equal(lengths(lapply(as.list(s), function(k) w_find(k, "w:headerReference"))), c(1, 1, 1))
  text_width <- function(k) {
    m <- xml2::xml_attrs(w_find(k, "w:pgMar"))[[1]]
    (as.numeric(w_attr(w_find(k, "w:pgSz"), "w")) - as.numeric(m[["left"]]) - as.numeric(m[["right"]])) / 1440
  }
  expect_equal(vapply(as.list(s), text_width, 0), c(6.5, 9.2, 6.5))
  # Font, colours, mark and logo
  fonts <- unique(unlist(xml2::xml_attrs(w_find(x$styles, "//w:rFonts"))))
  expect_true("Arial" %in% fonts)
  expect_false("Calibri" %in% c(fonts, unlist(xml2::xml_attrs(w_find(x$body, "//w:rFonts")))))
  expect_match(paste(unlist(lapply(x$heads, function(h) w_text(w_find(h, "//w:p")))), collapse = " "), "Internal | Page", fixed = TRUE)
  size <- xml2::xml_attrs(xml2::xml_find_first(x$body, "//*[local-name() = 'extent']"))
  expect_equal(as.numeric(size[c("cx", "cy")]) / 914400, c(2.4, 0.6), tolerance = 0.01)
  expect_length(w_find(x$body, "//w:p[w:pPr/w:pStyle/@w:val = 'ImageCaption']"), 0)
})

test_that("a document made with an own Word file keeps its styles, header and footer", {
  can_render()
  study <- study_with("word_template: house.docx", "font: Arial")
  dir <- folder(study)
  own_template(study, styles = function(x) gsub("\"Arial\"", "\"Georgia\"", x, fixed = TRUE))
  write_lines(c("---", "output:", "  trialdown::trial_docx:", "    document: sap", "---", "",
                "```{r setup, include = FALSE}", "study <- trialdown::trial_setup(\"study.yml\", \"sap\")", "```", "",
                "# Methods", "", "- Text", "- [to fill in]", "", "```{r t}", "arms_table()", "```"), file.path(dir, "sap.Rmd"))
  suppressMessages(file <- render_trial(dir))
  x <- read_word(file)
  # Text in the font of the Word file, tables in that of study.yml
  expect_true("Georgia" %in% unlist(xml2::xml_attrs(w_find(x$styles, "//w:rFonts"))))
  expect_setequal(unlist(xml2::xml_attrs(w_find(x$body, "//w:tbl//w:rFonts"))), "Arial")
  heads <- paste(unlist(lapply(x$heads, function(h) w_text(w_find(h, "//w:p")))), collapse = " ")
  expect_match(heads, "DEMO-01 | Statistical Analysis Plan", fixed = TRUE)
  expect_no_match(heads, "{{", fixed = TRUE)
  used <- unique(xml2::xml_attr(w_find(x$body, "//w:pStyle | //w:rStyle"), "val"))
  expect_identical(setdiff(used, w_attr(w_find(x$styles, "//w:style"), "styleId")), character())
})
