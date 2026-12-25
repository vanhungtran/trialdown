word_xml <- function(...) {
  xml2::read_xml(paste0("<w:document xmlns:w=\"", w_ns, "\"><w:body>", ..., "</w:body></w:document>"))
}
para <- function(text = NULL, style = NULL, extra = "") {
  paste0("<w:p><w:pPr>", if (!is.null(style)) paste0("<w:pStyle w:val=\"", style, "\"/>"), extra, "</w:pPr>",
         if (!is.null(text)) paste0("<w:r><w:t>", text, "</w:t></w:r>"), "</w:p>")
}
page_break <- "<w:p><w:r><w:br w:type=\"page\"/></w:r></w:p>"
order_of <- function(p) xml2::xml_name(xml2::xml_children(w_find(p, "w:pPr")))

test_that("a page break becomes a property of the next paragraph", {
  doc <- word_xml(para("a"), page_break, "<w:bookmarkStart w:id=\"1\" w:name=\"x\"/>", para("b", "Heading1", "<w:jc w:val=\"left\"/>"),
                  page_break, "<w:tbl/>")
  tidy_breaks(doc)
  b <- w_find(doc, "//w:p[w:r/w:t = 'b']")
  expect_equal(order_of(b), c("pStyle", "pageBreakBefore", "jc"))
  # In front of a table the break stays, since a table has no such property
  expect_length(w_find(doc, "//w:br"), 1)
})

test_that("a landscape block keeps header, footer and margins and leaves no empty page", {
  land <- "<w:p><w:pPr><w:sectPr><w:pgSz w:w=\"16838\" w:h=\"11906\" w:orient=\"landscape\"/></w:sectPr></w:pPr></w:p>"
  port <- "<w:p><w:pPr><w:sectPr><w:pgSz w:w=\"11906\" w:h=\"16838\"/></w:sectPr></w:pPr></w:p>"
  final <- paste0("<w:sectPr><w:headerReference w:type=\"default\"/><w:footerReference w:type=\"default\"/>",
                  "<w:pgSz w:w=\"11906\" w:h=\"16838\"/><w:pgMar w:top=\"1\"/></w:sectPr>")
  middle <- word_xml(para("a"), port, para("wide"), land, para("b"), final)
  tidy_sections(middle)
  s <- w_find(middle, "//w:sectPr")
  expect_length(s, 3)
  for (k in as.list(s)[1:2]) {
    expect_equal(xml2::xml_name(xml2::xml_children(k)), c("headerReference", "footerReference", "type", "pgSz", "pgMar"))
  }
  expect_equal(w_attr(w_find(s[[2]], "w:pgSz"), "orient"), "landscape")

  end <- word_xml(para("a"), port, para("wide"), land, final)
  tidy_sections(end)
  s <- w_find(end, "//w:sectPr")
  expect_length(s, 2)
  expect_equal(w_attr(w_find(s[[2]], "w:pgSz"), "orient"), "landscape")
})

test_that("headings are numbered as Word does it", {
  doc <- word_xml(para("Signatures", "Heading1Unnumbered"), para("One", "Heading1"), para("A", "Heading2"),
                  para("B", "Heading2"), para("b", "Heading3"), para("Two", "Heading1"), para("C", "Heading2"),
                  para("Forms", "AppendixHeading"), para("Lists", "AppendixHeading"))
  h <- heading_table(doc)
  expect_equal(h$number, c("", "1", "1.1", "1.2", "1.2.1", "2", "2.1", "Appendix 1", "Appendix 2"))
  expect_equal(h$level, c(1, 1, 2, 2, 3, 1, 2, 1, 1))
  # Each gets a bookmark of its own for the contents
  expect_length(unique(h$anchor), 9)
  expect_equal(w_attr(w_find(doc, "//w:bookmarkStart"), "name"), h$anchor)
})

test_that("text keeps a distance from the table or list above it", {
  item <- "<w:numPr><w:ilvl w:val=\"0\"/><w:numId w:val=\"1\"/></w:numPr>"
  doc <- word_xml("<w:tbl/>", para("after table", "BodyText"), para("next", "BodyText"),
                  para("lead", "BodyText"), para("item 1", NULL, item), para("item 2", NULL, item), para("after list", "BodyText"),
                  "<w:tbl/>", para("Caption", "TableCaption"))
  space_before_text(doc)
  keep_with_list(doc)
  space <- function(text) w_attr(w_find(doc, paste0("//w:p[w:r/w:t = '", text, "']/w:pPr/w:spacing")), "before")
  expect_equal(space("after table"), "180")
  expect_equal(space("after list"), "120")
  expect_length(space("next"), 0)
  expect_length(space("item 2"), 0)
  expect_length(space("Caption"), 0)
  expect_equal(order_of(w_find(doc, "//w:p[w:r/w:t = 'lead']")), c("pStyle", "keepNext"))
})

field <- function(code, style = "") {
  paste0("<w:r>", style, "<w:fldChar w:fldCharType=\"begin\" w:dirty=\"true\"/></w:r>",
         "<w:r>", style, "<w:instrText xml:space=\"preserve\"> ", code, " </w:instrText></w:r>",
         "<w:r>", style, "<w:fldChar w:fldCharType=\"end\" w:dirty=\"true\"/></w:r>")
}

test_that("references are filled in, and lost ones are reported", {
  caption <- function(id, name, kind = "tab") {
    paste0("<w:p><w:pPr><w:pStyle w:val=\"TableCaption\"/></w:pPr><w:r><w:t>Table </w:t></w:r><w:bookmarkStart w:id=\"", id, "\" w:name=\"", name, "\"/>",
           field(paste("SEQ", kind, "\\* Arabic")), "<w:bookmarkEnd w:id=\"", id, "\"/><w:r><w:t>. Text</w:t></w:r></w:p>")
  }
  shade <- "<w:rPr><w:rStyle w:val=\"Placeholder\"/></w:rPr>"
  text <- function(target, style = "") paste0("<w:p>", field(paste("REF", target, "\\h"), style), "</w:p>")
  doc <- word_xml(caption(1, "one"), caption(2, "fig-a", "fig"), caption(3, "two"), text("two"), text("fig-a", shade))
  expect_no_warning(fill_fields(doc))
  r <- w_find(doc, "//w:r[w:instrText]")
  expect_equal(vapply(as.list(r), field_value, ""), c("1", "1", "2", "2", "1"))
  expect_length(w_find(doc, "//w:fldChar[@w:dirty]"), 0)
  code <- xml2::xml_text(w_find(doc, "//w:instrText"))
  # Only the shaded one takes the format of its code
  expect_equal(grepl("CHARFORMAT", code), c(FALSE, FALSE, FALSE, FALSE, TRUE))

  lost <- word_xml(caption(1, "one"), text("nowhere"))
  expect_warning(fill_fields(lost), "without a numbered target: nowhere")
  expect_equal(field_value(w_find(lost, "//w:r[w:instrText]")[[2]]), "[missing reference]")
})

test_that("render_trial() lists the warnings of the code by chunk", {
  can_render()
  dir <- withr::local_tempdir()
  suppressMessages(create_trial(dir, documents = "sap"))
  fill_study(dir)
  chunk <- function(label, code) c(paste0("```{r ", label, "}"), code, "```", "")
  render_with <- function(...) {
    write_lines(c("---", "output:", "  trialdown::trial_docx:", "    document: sap", "---", "",
                  chunk("setup, include = FALSE", "trialdown::trial_setup(\"study.yml\", \"sap\")"), ...), file.path(dir, "sap.Rmd"))
    paste(capture_messages(render_trial(dir)), collapse = "")
  }
  # The same warning twice, another one, and one in the text
  said <- render_with(chunk("model", c("for (i in 1:2) warning(\"did not\\n  converge\")", "x <- as.numeric(\"a\")")),
                      "Text `r as.numeric(\"b\") + 1`.")
  expect_match(said, "3 warning(s) from the code of sap.Rmd, by chunk:\n    model: did not converge\n    model: NAs introduced", fixed = TRUE)
  expect_no_match(said, " more")
  expect_match(render_with(chunk("many", "for (i in 1:12) warning(\"No. \", i)")), "12 warning.*many: No. 10\n    and 2 more\n")
  expect_no_match(render_with(chunk("none", "x <- 1")), "warning")
})

test_that("a figure gets the height it needs, unless the chunk gives one", {
  study <- read_study(example_study())
  options <- list(label = "x", eval = TRUE, code = "fig_schema(study)", fig.height = structure(3.8, auto = TRUE))
  height <- function(...) as.numeric(fit_height(modifyList(options, list(...)))$fig.height)
  assign("study", study, knitr::knit_global())
  withr::defer(rm("study", envir = knitr::knit_global()))
  expect_equal(height(), fig_height(fig_schema(study)))
  expect_equal(height(code = "x <- 1; plot(1)"), 3.8)
  expect_equal(height(code = "fig_schema(nothing)"), 3.8)
  expect_equal(height(eval = FALSE), 3.8)
  options$fig.height <- 2
  expect_equal(height(), 2)
  # The random numbers of the document stay the same
  options$fig.height <- structure(3.8, auto = TRUE)
  set.seed(1)
  before <- .Random.seed
  height(code = "x <- rnorm(3); fig_schema(study)")
  expect_identical(.Random.seed, before)
  devices <- grDevices::dev.list()
  height(code = "print(fig_schema(study))")
  expect_identical(grDevices::dev.list(), devices)
})

test_that("a list in the cell of a table gets hanging lines", {
  text <- function(x) paste0("<w:r><w:rPr/><w:t xml:space=\"preserve\">", x, "</w:t></w:r>")
  cell <- function(...) {
    paste0("<w:tc><w:p><w:pPr><w:spacing w:after=\"60\" w:before=\"60\"/><w:ind w:left=\"100\" w:right=\"100\" w:firstLine=\"0\"/></w:pPr>",
           paste(text(c(...)), collapse = "<w:r><w:br/></w:r>"), "</w:p></w:tc>")
  }
  doc <- word_xml("<w:tbl><w:tr>", cell("\u2022 First", "\u2022 Second", "\u2022 Third"), cell("1. One &amp; more", "2. Two"),
                  cell("1. One", "no list"), cell("Plain"), "</w:tr></w:tbl>")
  hang_lists(doc)
  cells <- as.list(w_find(doc, "//w:tc"))
  expect_equal(lengths(lapply(cells, function(k) w_find(k, "w:p"))), c(3, 2, 1, 1))
  p <- w_find(cells[[1]], "w:p")
  expect_equal(w_text(p), c("\u2022First", "\u2022Second", "\u2022Third"))
  expect_length(w_find(cells[[1]], ".//w:tab"), 3)
  ind <- w_find(p, "w:pPr/w:ind")
  expect_equal(unique(w_attr(ind, "left")), "280")
  expect_equal(unique(w_attr(ind, "hanging")), "180")
  expect_equal(unique(w_attr(ind, "right")), "100")
  # Space above the first and below the last line only
  space <- w_find(p, "w:pPr/w:spacing")
  expect_equal(w_attr(space, "before"), c("60", "20", "20"))
  expect_equal(w_attr(space, "after"), c("0", "0", "60"))
  expect_equal(w_text(w_find(cells[[2]], "w:p"))[1], "1.One & more")
})
