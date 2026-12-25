# Builds inst/docx/reference.docx: the Word styles, heading numbering, header
# and footer that every document of the package starts from, and the file that
# use_word_template() hands out.
#
# The styles are written out here instead of being taken from an existing Word
# file, so no theme font can override a font set below. The {{tokens}} in the
# header and footer are replaced from study.yml each time a document is
# rendered, and so are the colours, the font and the paper (see R/reference.R).
#
# Run from the package root: Rscript data-raw/make-reference.R

library(officer)

font <- "Calibri"
main <- "1A4A78"
dark <- "16324F"
line <- "D9E4F0"
label <- "E8EFF6"
accent <- "A66B00"

w_ns <- paste0(
  'xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main" ',
  'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
)

fonts_xml <- sprintf(
  '<w:rFonts w:ascii="%1$s" w:hAnsi="%1$s" w:eastAsia="%1$s" w:cs="%1$s"/>', font
)

# Order of the children matters in WordprocessingML: rPr is
# rFonts, b, i, color, sz, highlight, u, shd, vertAlign.
rpr <- function(size = NULL, bold = NULL, italic = NULL, color = NULL,
                fonts = NULL, highlight = NULL, underline = FALSE,
                shade = NULL, vert = NULL) {
  flag <- function(tag, x) {
    if (is.null(x)) "" else if (x) sprintf("<w:%1$s/><w:%1$sCs/>", tag) else
      sprintf('<w:%1$s w:val="0"/><w:%1$sCs w:val="0"/>', tag)
  }
  out <- paste0(
    if (is.null(fonts)) "" else fonts,
    flag("b", bold), flag("i", italic),
    if (is.null(color)) "" else sprintf('<w:color w:val="%s"/>', color),
    if (is.null(size)) "" else
      sprintf('<w:sz w:val="%1$d"/><w:szCs w:val="%1$d"/>', as.integer(size * 2)),
    if (is.null(highlight)) "" else sprintf('<w:highlight w:val="%s"/>', highlight),
    if (underline) '<w:u w:val="single"/>' else "",
    if (is.null(shade)) "" else
      sprintf('<w:shd w:val="clear" w:color="auto" w:fill="%s"/>', shade),
    if (is.null(vert)) "" else sprintf('<w:vertAlign w:val="%s"/>', vert)
  )
  if (nzchar(out)) paste0("<w:rPr>", out, "</w:rPr>") else ""
}

# pPr order: keepNext, keepLines, pageBreakBefore, framePr, numPr, pBdr, shd, tabs,
# spacing, ind, contextualSpacing, jc, outlineLvl.
ppr <- function(before = NULL, after = NULL, line_rule = NULL, keep_next = FALSE,
                keep_lines = FALSE, frame = "", num = NULL, border = "", shade = NULL,
                tabs = "", left = NULL, right = NULL, hanging = NULL,
                contextual = FALSE, align = NULL, outline = NULL) {
  sp <- c(
    if (!is.null(before)) sprintf('w:before="%d"', as.integer(before * 20)),
    if (!is.null(after)) sprintf('w:after="%d"', as.integer(after * 20)),
    if (!is.null(line_rule)) sprintf('w:line="%d" w:lineRule="auto"', as.integer(line_rule * 240))
  )
  ind <- c(
    if (!is.null(left)) sprintf('w:left="%d"', as.integer(left)),
    if (!is.null(right)) sprintf('w:right="%d"', as.integer(right)),
    if (!is.null(hanging)) sprintf('w:hanging="%d"', as.integer(hanging))
  )
  out <- paste0(
    if (is.na(keep_next)) '<w:keepNext w:val="0"/>' else if (keep_next) "<w:keepNext/>" else "",
    if (keep_lines) "<w:keepLines/>" else "",
    frame,
    if (is.null(num)) "" else sprintf(
      '<w:numPr>%s<w:numId w:val="%d"/></w:numPr>',
      if (num[2] > 0) sprintf('<w:ilvl w:val="%d"/>', num[2]) else "", num[1]
    ),
    if (nzchar(border)) paste0("<w:pBdr>", border, "</w:pBdr>") else "",
    if (is.null(shade)) "" else
      sprintf('<w:shd w:val="clear" w:color="auto" w:fill="%s"/>', shade),
    if (nzchar(tabs)) paste0("<w:tabs>", tabs, "</w:tabs>") else "",
    if (length(sp)) paste0("<w:spacing ", paste(sp, collapse = " "), "/>") else "",
    if (length(ind)) paste0("<w:ind ", paste(ind, collapse = " "), "/>") else "",
    if (contextual) "<w:contextualSpacing/>" else "",
    if (is.null(align)) "" else sprintf('<w:jc w:val="%s"/>', align),
    if (is.null(outline)) "" else sprintf('<w:outlineLvl w:val="%d"/>', outline)
  )
  if (nzchar(out)) paste0("<w:pPr>", out, "</w:pPr>") else ""
}

# Styles that Word has under the same name. If one of them were marked as custom, Word
# would rename it when somebody saves the file: "Body Text1".
built_in <- paste0(
  "^(heading|toc|caption|header|footer|Normal|Title|Subtitle|footnote|Hyperlink|table of|",
  "Body Text|Block Text|Bibliography|Date)|^TOC Heading$"
)

style <- function(type, id, name, based = NULL, nxt = NULL, link = NULL,
                  p = "", r = "", default = FALSE, quick = TRUE, priority = NULL,
                  extra = "") {
  paste0(
    sprintf('<w:style w:type="%s"%s%s w:styleId="%s">', type,
            if (default) ' w:default="1"' else "",
            if (!default && !grepl(built_in, name)) ' w:customStyle="1"' else "",
            id),
    sprintf('<w:name w:val="%s"/>', name),
    if (is.null(based)) "" else sprintf('<w:basedOn w:val="%s"/>', based),
    if (is.null(nxt)) "" else sprintf('<w:next w:val="%s"/>', nxt),
    if (is.null(link)) "" else sprintf('<w:link w:val="%s"/>', link),
    if (is.null(priority)) "" else sprintf('<w:uiPriority w:val="%d"/>', priority),
    if (quick) "<w:qFormat/>" else "",
    p, r, extra, "</w:style>"
  )
}
para <- function(...) style("paragraph", ...)
char <- function(...) style("character", ...)

# An entry of the contents: number, text, page. A long one goes on under its text and
# ends before the page numbers.
toc_entry <- function(number, text, ...) {
  tab <- '<w:tab w:val="left" w:pos="%d"/><w:tab w:val="right" w:leader="dot" w:pos="9350"/>'
  ppr(line_rule = 1, tabs = sprintf(tab, text), left = text, right = 500, hanging = text - number, ...)
}

styles <- c(
  # Defaults
  para("Normal", "Normal", default = TRUE,
       p = ppr(after = 6, line_rule = 1.1), r = rpr(size = 10.5)),
  char("DefaultParagraphFont", "Default Paragraph Font", default = TRUE, quick = FALSE, priority = 1),
  style("numbering", "NoList", "No List", default = TRUE, quick = FALSE, priority = 99),
  style("table", "TableNormal", "Normal Table", default = TRUE, quick = FALSE, priority = 99,
        extra = paste0('<w:tblPr><w:tblInd w:w="0" w:type="dxa"/><w:tblCellMar>',
                       '<w:top w:w="0" w:type="dxa"/><w:left w:w="108" w:type="dxa"/>',
                       '<w:bottom w:w="0" w:type="dxa"/><w:right w:w="108" w:type="dxa"/>',
                       '</w:tblCellMar></w:tblPr>')),

  # Body text, under the names pandoc writes
  para("BodyText", "Body Text", "Normal", p = ppr(before = 0, after = 7)),
  para("FirstParagraph", "First Paragraph", "BodyText", "BodyText"),
  para("Compact", "Compact", "BodyText", p = ppr(before = 0, after = 2)),
  para("BlockText", "Block Text", "BodyText", p = ppr(left = 400, right = 400)),
  para("DefinitionTerm", "Definition Term", "Normal", "Definition",
       p = ppr(after = 0, keep_next = TRUE), r = rpr(bold = TRUE)),
  para("Definition", "Definition", "Normal", p = ppr(left = 340)),
  para("Bibliography", "Bibliography", "Normal", p = ppr(after = 4, left = 400, hanging = 400)),
  para("FootnoteText", "footnote text", "Normal", p = ppr(after = 0, line_rule = 1), r = rpr(size = 9)),
  para("SourceCode", "Source Code", "Normal",
       p = ppr(before = 2, after = 6, line_rule = 1, shade = "F6F8FA"),
       r = rpr(size = 8.5, fonts = '<w:rFonts w:ascii="Consolas" w:hAnsi="Consolas" w:cs="Consolas"/>')),

  # Title block, for documents that set a YAML title
  para("Title", "Title", "Normal", "BodyText",
       p = ppr(before = 12, after = 6, keep_next = TRUE), r = rpr(size = 22, bold = TRUE, color = dark)),
  para("Subtitle", "Subtitle", "Title", "BodyText", r = rpr(size = 14, bold = FALSE, color = main)),
  para("Author", "Author", "Normal", "BodyText"),
  para("Date", "Date", "Normal", "BodyText"),
  para("Abstract", "Abstract", "Normal", "BodyText"),
  para("AbstractTitle", "Abstract Title", "Normal", "Abstract", r = rpr(bold = TRUE)),

  # Numbered headings
  para("Heading1", "heading 1", "Normal", "BodyText", priority = 9,
       p = ppr(before = 20, after = 8, keep_next = TRUE, keep_lines = TRUE, num = c(10, 0), outline = 0),
       r = rpr(size = 16, bold = TRUE, color = dark)),
  para("Heading2", "heading 2", "Normal", "BodyText", priority = 9,
       p = ppr(before = 14, after = 5, keep_next = TRUE, keep_lines = TRUE, num = c(10, 1), outline = 1),
       r = rpr(size = 13, bold = TRUE, color = main)),
  para("Heading3", "heading 3", "Normal", "BodyText", priority = 9,
       p = ppr(before = 11, after = 4, keep_next = TRUE, keep_lines = TRUE, num = c(10, 2), outline = 2),
       r = rpr(size = 11.5, bold = TRUE, color = main)),
  para("Heading4", "heading 4", "Normal", "BodyText", priority = 9,
       p = ppr(before = 9, after = 3, keep_next = TRUE, keep_lines = TRUE, num = c(10, 3), outline = 3),
       r = rpr(size = 10.5, bold = TRUE, color = dark)),
  para("Heading5", "heading 5", "Normal", "BodyText", priority = 9,
       p = ppr(before = 8, after = 2, keep_next = TRUE, keep_lines = TRUE, outline = 4),
       r = rpr(size = 10.5, bold = TRUE, italic = TRUE, color = dark)),

  # Headings outside the numbering: contents, signatures, synopsis, appendices
  para("Heading1Unnumbered", "Heading 1 Unnumbered", "Normal", "BodyText",
       p = ppr(before = 20, after = 8, keep_next = TRUE, keep_lines = TRUE, outline = 0),
       r = rpr(size = 16, bold = TRUE, color = dark)),
  para("Heading2Unnumbered", "Heading 2 Unnumbered", "Normal", "BodyText",
       p = ppr(before = 14, after = 5, keep_next = TRUE, keep_lines = TRUE, outline = 1),
       r = rpr(size = 13, bold = TRUE, color = main)),
  para("AppendixHeading", "Appendix Heading", "Normal", "BodyText",
       p = ppr(before = 20, after = 8, keep_next = TRUE, keep_lines = TRUE, num = c(11, 0), outline = 0),
       r = rpr(size = 16, bold = TRUE, color = dark)),
  # The same without a place in the contents list: "Contents", "Tables", "Figures"
  para("TOCHeading", "TOC Heading", "Normal", "BodyText",
       p = ppr(before = 20, after = 8, keep_next = TRUE, keep_lines = TRUE), r = rpr(size = 16, bold = TRUE, color = dark)),
  para("TOCHeading2", "TOC Heading 2", "Normal", "BodyText",
       p = ppr(before = 14, after = 5, keep_next = TRUE, keep_lines = TRUE), r = rpr(size = 13, bold = TRUE, color = main)),

  # Contents lists
  para("TOC1", "toc 1", "Normal", "Normal", quick = FALSE, priority = 39,
       p = toc_entry(0L, 480L, before = 4, after = 2), r = rpr(bold = TRUE)),
  para("TOC2", "toc 2", "Normal", "Normal", quick = FALSE, priority = 39, p = toc_entry(240L, 1000L, after = 1)),
  para("TOC3", "toc 3", "Normal", "Normal", quick = FALSE, priority = 39, p = toc_entry(480L, 1500L, after = 1)),
  para("TableofFigures", "table of figures", "Normal", "Normal", quick = FALSE, priority = 99,
       p = ppr(after = 2, line_rule = 1, tabs = '<w:tab w:val="right" w:leader="dot" w:pos="9350"/>',
               left = 400, right = 500, hanging = 400)),

  # Tables and figures
  para("Caption", "caption", "Normal", "BodyText", priority = 35,
       p = ppr(before = 10, after = 4, keep_next = TRUE, keep_lines = TRUE, line_rule = 1),
       r = rpr(size = 10, bold = TRUE, color = dark)),
  para("TableCaption", "Table Caption", "Caption"),
  # NA switches off the "keep with next" that the style inherits: the caption of
  # a figure stands below it
  para("ImageCaption", "Image Caption", "Caption",
       p = ppr(before = 4, after = 12, line_rule = 1, keep_next = NA)),
  para("Figure", "Figure", "Normal", p = ppr(before = 8, after = 2, keep_next = TRUE, align = "center")),
  para("CaptionedFigure", "Captioned Figure", "Figure"),
  para("TableNote", "Table Note", "Normal", p = ppr(before = 2, after = 10, line_rule = 1), r = rpr(size = 9)),

  # Cover page. The note on confidentiality is a frame at the foot of the page.
  para("CoverLogo", "Cover Logo", "Normal", "CoverKicker", p = ppr(after = 0, line_rule = 1)),
  para("CoverKicker", "Cover Kicker", "Normal", "CoverTitle",
       p = ppr(before = 84, after = 4), r = rpr(size = 13, bold = TRUE, color = accent)),
  para("CoverTitle", "Cover Title", "Normal", "CoverSubtitle",
       p = ppr(before = 0, after = 8, line_rule = 1), r = rpr(size = 28, bold = TRUE, color = dark)),
  para("CoverSubtitle", "Cover Subtitle", "Normal", "BodyText",
       p = ppr(before = 0, after = 26, line_rule = 1.1), r = rpr(size = 14, color = main)),
  para("CoverNote", "Cover Note", "Normal",
       p = ppr(before = 0, after = 0, line_rule = 1.05,
               frame = paste0('<w:framePr w:w="9360" w:wrap="around" w:vAnchor="margin" w:hAnchor="margin" ',
                              'w:xAlign="left" w:yAlign="bottom"/>'),
               border = sprintf('<w:top w:val="single" w:sz="8" w:space="6" w:color="%s"/>', main)),
       r = rpr(size = 9, color = "374151")),

  # Instructions to the writer; removed when guidance is switched off
  para("Guidance", "Guidance", "Normal",
       p = ppr(before = 2, after = 6, line_rule = 1.05, left = 160,
               border = sprintf('<w:left w:val="single" w:sz="18" w:space="8" w:color="%s"/>', accent),
               shade = "FBF7EF"),
       r = rpr(size = 9.5, italic = TRUE, color = "5C4A1E")),

  # Header and footer
  para("Header", "header", "Normal", quick = FALSE, priority = 99,
       p = ppr(after = 0, line_rule = 1), r = rpr(size = 9, color = dark)),
  para("Footer", "footer", "Normal", quick = FALSE, priority = 99,
       p = ppr(after = 0, line_rule = 1), r = rpr(size = 9, color = dark)),

  # Character styles
  # Word ignores a highlight inside a style, so placeholders are shaded
  char("Placeholder", "Placeholder", "DefaultParagraphFont", r = rpr(shade = "FFF59D")),
  char("VerbatimChar", "Verbatim Char", "DefaultParagraphFont",
       r = rpr(size = 9, fonts = '<w:rFonts w:ascii="Consolas" w:hAnsi="Consolas" w:cs="Consolas"/>')),
  char("FootnoteReference", "footnote reference", "DefaultParagraphFont", quick = FALSE,
       r = rpr(vert = "superscript")),
  char("Hyperlink", "Hyperlink", "DefaultParagraphFont", quick = FALSE, priority = 99,
       r = rpr(color = main, underline = TRUE)),

  # Table style for plain markdown tables
  style("table", "Table", "Table", "TableNormal",
        p = ppr(before = 2, after = 2, line_rule = 1), r = rpr(size = 9.5),
        extra = paste0(
          "<w:tblPr><w:tblStyleRowBandSize w:val=\"1\"/><w:tblBorders>",
          sprintf('<w:top w:val="single" w:sz="8" w:space="0" w:color="%s"/>', dark),
          sprintf('<w:bottom w:val="single" w:sz="8" w:space="0" w:color="%s"/>', dark),
          sprintf('<w:insideH w:val="single" w:sz="4" w:space="0" w:color="%s"/>', line),
          "</w:tblBorders></w:tblPr>",
          '<w:tblStylePr w:type="firstRow"><w:rPr><w:b/><w:bCs/></w:rPr><w:tcPr><w:tcBorders>',
          sprintf('<w:bottom w:val="single" w:sz="6" w:space="0" w:color="%s"/>', dark),
          "</w:tcBorders>",
          sprintf('<w:shd w:val="clear" w:color="auto" w:fill="%s"/>', label),
          "</w:tcPr></w:tblStylePr>"
        ))
)

styles_xml <- paste0(
  '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>\n<w:styles ', w_ns, ">",
  "<w:docDefaults><w:rPrDefault><w:rPr>", fonts_xml,
  '<w:sz w:val="21"/><w:szCs w:val="21"/><w:lang w:val="en-GB" w:eastAsia="en-US" w:bidi="ar-SA"/>',
  "</w:rPr></w:rPrDefault><w:pPrDefault/></w:docDefaults>",
  paste(styles, collapse = "\n"), "</w:styles>"
)

# Heading numbers 1, 1.1, 1.1.1, 1.1.1.1 and "Appendix 1", tied to the styles.
# pandoc keeps abstractNum ids below 990 and num ids below 1000.
level <- function(i, text, pstyle = NULL, left, hanging, fmt = "decimal", suff = "tab") {
  paste0(
    sprintf('<w:lvl w:ilvl="%d"><w:start w:val="1"/><w:numFmt w:val="%s"/>', i, fmt),
    if (is.null(pstyle)) "" else sprintf('<w:pStyle w:val="%s"/>', pstyle),
    sprintf('<w:suff w:val="%s"/>', suff),
    sprintf('<w:lvlText w:val="%s"/><w:lvlJc w:val="left"/>', text),
    sprintf('<w:pPr><w:ind w:left="%d" w:hanging="%d"/></w:pPr></w:lvl>', left, hanging)
  )
}
numbering_xml <- paste0(
  '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>\n<w:numbering ', w_ns, ">",
  '<w:abstractNum w:abstractNumId="10"><w:multiLevelType w:val="multilevel"/>',
  level(0, "%1", "Heading1", 510, 510),
  level(1, "%1.%2", "Heading2", 680, 680),
  level(2, "%1.%2.%3", "Heading3", 794, 794),
  level(3, "%1.%2.%3.%4", "Heading4", 964, 964),
  "</w:abstractNum>",
  '<w:abstractNum w:abstractNumId="11"><w:multiLevelType w:val="multilevel"/>',
  level(0, "Appendix %1.", "AppendixHeading", 0, 0, suff = "space"),
  "</w:abstractNum>",
  '<w:num w:numId="10"><w:abstractNumId w:val="10"/></w:num>',
  '<w:num w:numId="11"><w:abstractNumId w:val="11"/></w:num>',
  "</w:numbering>"
)

# Header and footer: a table of two cells at 100% width, so the same part fits
# portrait and landscape pages.
run <- function(text, bold = FALSE) {
  sprintf('<w:r>%s<w:t xml:space="preserve">%s</w:t></w:r>', if (bold) "<w:rPr><w:b/></w:rPr>" else "", text)
}
field <- function(code) {
  paste0('<w:r><w:fldChar w:fldCharType="begin"/></w:r>',
         sprintf('<w:r><w:instrText xml:space="preserve"> %s </w:instrText></w:r>', code),
         '<w:r><w:fldChar w:fldCharType="separate"/></w:r><w:r><w:t>1</w:t></w:r>',
         '<w:r><w:fldChar w:fldCharType="end"/></w:r>')
}
cell <- function(content, pct, align, pstyle) {
  sprintf(paste0('<w:tc><w:tcPr><w:tcW w:w="%d" w:type="pct"/></w:tcPr>',
                 '<w:p><w:pPr><w:pStyle w:val="%s"/><w:jc w:val="%s"/></w:pPr>%s</w:p></w:tc>'),
          pct * 50L, pstyle, align, content)
}
bar <- function(root, pstyle, left, right, pct, border) {
  paste0(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>\n<w:', root, " ", w_ns, ">",
    '<w:tbl><w:tblPr><w:tblW w:w="5000" w:type="pct"/><w:tblBorders>',
    sprintf('<w:%s w:val="single" w:sz="8" w:space="0" w:color="%s"/>', border, main),
    '</w:tblBorders><w:tblLayout w:type="fixed"/><w:tblCellMar>',
    '<w:top w:w="40" w:type="dxa"/><w:left w:w="0" w:type="dxa"/>',
    '<w:bottom w:w="40" w:type="dxa"/><w:right w:w="0" w:type="dxa"/></w:tblCellMar></w:tblPr>',
    sprintf('<w:tblGrid><w:gridCol w:w="%.0f"/><w:gridCol w:w="%.0f"/></w:tblGrid><w:tr>', 93.6 * pct, 93.6 * (100 - pct)),
    cell(left, pct, "left", pstyle), cell(right, 100L - pct, "right", pstyle), "</w:tr></w:tbl>",
    sprintf('<w:p><w:pPr><w:pStyle w:val="%s"/></w:pPr></w:p></w:%s>', pstyle, root)
  )
}
header_xml <- bar("hdr", "Header", left = paste0(run("{{id}}", TRUE), run(" | {{document}}")),
                  right = run("{{sponsor}}"), pct = 60L, border = "bottom")
footer_xml <- bar("ftr", "Footer", left = run("Version {{version}} | {{date}} | {{status}}"),
                  right = paste0(run("{{page_mark}} | Page "), field("PAGE"), run(" of "), field("NUMPAGES")),
                  pct = 62L, border = "top")

write_utf8 <- function(x, file) {
  con <- file(file, open = "wb")
  on.exit(close(con))
  writeBin(charToRaw(enc2utf8(x)), con)
}

blank <- tempfile(fileext = ".docx")
dir <- tempfile("reference")
print(read_docx(), target = blank)
unpack_folder(blank, dir)

# Runs that Word adds itself, such as the tabs of a contents list, take the
# theme font
theme <- file.path(dir, "word", "theme", "theme1.xml")
x <- paste(readLines(theme, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
x <- gsub("(<a:(major|minor)Font>\\s*<a:latin typeface=\")[^\"]*", paste0("\\1", font), x)
stopifnot(lengths(regmatches(x, gregexpr(paste0("<a:latin typeface=\"", font), x))) == 2)
write_utf8(x, theme)

write_utf8(styles_xml, file.path(dir, "word", "styles.xml"))
write_utf8(numbering_xml, file.path(dir, "word", "numbering.xml"))
write_utf8(header_xml, file.path(dir, "word", "header1.xml"))
write_utf8(footer_xml, file.path(dir, "word", "footer1.xml"))

rels <- file.path(dir, "word", "_rels", "document.xml.rels")
x <- paste(readLines(rels, warn = FALSE), collapse = "\n")
rel_type <- "http://schemas.openxmlformats.org/officeDocument/2006/relationships/"
x <- sub("</Relationships>", paste0(
  sprintf('<Relationship Id="rId21" Type="%sheader" Target="header1.xml"/>', rel_type),
  sprintf('<Relationship Id="rId22" Type="%sfooter" Target="footer1.xml"/>', rel_type),
  "</Relationships>"), x, fixed = TRUE)
write_utf8(x, rels)

types <- file.path(dir, "[Content_Types].xml")
x <- paste(readLines(types, warn = FALSE), collapse = "\n")
ct <- "application/vnd.openxmlformats-officedocument.wordprocessingml."
x <- sub("</Types>", paste0(
  sprintf('<Override PartName="/word/header1.xml" ContentType="%sheader+xml"/>', ct),
  sprintf('<Override PartName="/word/footer1.xml" ContentType="%sfooter+xml"/>', ct),
  "</Types>"), x, fixed = TRUE)
write_utf8(x, types)

# One header and footer for all pages: officer's file mentions separate ones for
# even pages, and the switch would survive with its value lost
settings <- file.path(dir, "word", "settings.xml")
x <- paste(readLines(settings, warn = FALSE), collapse = "\n")
x <- gsub("<w:evenAndOddHeaders[^>]*/>|<w:decimalSymbol[^>]*/>|<w:listSeparator[^>]*/>", "", x)
write_utf8(x, settings)

# The text of the file is not printed. It shows the styles to those who change them.
text <- function(x, style = NULL) {
  sprintf('<w:r>%s<w:t xml:space="preserve">%s</w:t></w:r>',
          if (is.null(style)) "" else sprintf('<w:rPr><w:rStyle w:val="%s"/></w:rPr>', style), x)
}
line_of <- function(style, ..., extra = "") {
  sprintf('<w:p><w:pPr><w:pStyle w:val="%s"/>%s</w:pPr>%s</w:p>', style, extra, paste0(...))
}
entry <- function(style, number, x) {
  tab <- "<w:r><w:tab/></w:r>"
  line_of(style, if (nzchar(number)) paste0(text(number), tab), text(x), tab, text("1"))
}
table_row <- function(cells) {
  cells <- vapply(cells, function(k) line_of("Compact", text(k)), "")
  paste0("<w:tr>", paste0('<w:tc><w:tcPr><w:tcW w:w="4680" w:type="dxa"/></w:tcPr>', cells, "</w:tc>", collapse = ""), "</w:tr>")
}
sample <- c(
  line_of("CoverKicker", text("Cover Kicker: study number")),
  line_of("CoverTitle", text("Cover Title: document")),
  line_of("CoverSubtitle", text("Cover Subtitle: title of the trial")),
  line_of("BodyText", text(paste(
    "This file holds the look of the Word documents: the styles, the header and footer, and the size and margins of",
    "the page. Its text shows the styles and is never printed."))),
  line_of("BodyText", text(paste(
    "To change a style, click on its line below, open the list of styles in Word, point to the marked one and choose",
    "Modify. Keep the names of the styles."))),
  line_of("BodyText", text(paste(
    "The words in double braces in the header and footer are filled in from study.yml: id, document, sponsor, version,",
    "date, status and page_mark. Move, format or delete them as you like. The cover page has a header and footer of its",
    "own, which are empty."))),
  line_of("CoverNote", text("Cover Note: the text on confidentiality, in a frame at the foot of the cover page.")),
  line_of("Heading1", text("Heading 1"), extra = "<w:pageBreakBefore/>"),
  line_of("Heading2", text("Heading 2")),
  line_of("Heading3", text("Heading 3")),
  line_of("Heading4", text("Heading 4")),
  line_of("FirstParagraph", text("First Paragraph: the one below a heading, a table or a figure.")),
  line_of("BodyText", text("Body Text: the paragraphs that follow, with a "), text("[Placeholder]", "Placeholder"),
          text(" and a "), text("Hyperlink", "Hyperlink"), text(".")),
  line_of("Guidance", text("Guidance: a note to the writer, left out of the finished document.")),
  line_of("Heading1Unnumbered", text("Heading 1 Unnumbered")),
  line_of("Heading2Unnumbered", text("Heading 2 Unnumbered")),
  line_of("AppendixHeading", text("Appendix Heading")),
  line_of("TableCaption", text("Table Caption")),
  '<w:tbl><w:tblPr><w:tblStyle w:val="Table"/><w:tblW w:w="9360" w:type="dxa"/><w:tblLook w:val="0020"/></w:tblPr>',
  '<w:tblGrid><w:gridCol w:w="4680"/><w:gridCol w:w="4680"/></w:tblGrid>',
  table_row(c("Style Table", "A table written in Markdown")),
  table_row(c("All other tables", "Colours and font as in study.yml")), "</w:tbl>",
  line_of("TableNote", text("Table Note")),
  line_of("Figure", text("Figure: the line that holds a picture")),
  line_of("ImageCaption", text("Image Caption")),
  line_of("Bibliography", text(paste("Bibliography: an entry of the list of references. A long entry goes on below its",
                                     "first words, as this one does when it reaches the end of the line."))),
  line_of("TOCHeading", text("TOC Heading")),
  line_of("TOCHeading2", text("TOC Heading 2")),
  entry("TOC1", "1", "TOC 1"), entry("TOC2", "1.1", "TOC 2"), entry("TOC3", "1.1.1", "TOC 3"),
  entry("TableofFigures", "", "Table of Figures: an entry of the lists of tables and figures")
)

# A4 with a 6.5 inch text width. The first page, the cover, has no header and footer.
doc <- file.path(dir, "word", "document.xml")
x <- paste(readLines(doc, warn = FALSE), collapse = "\n")
x <- sub("<w:sectPr.*</w:sectPr>", paste0(
  paste(sample, collapse = ""),
  "<w:sectPr>",
  '<w:headerReference w:type="default" r:id="rId21"/>',
  '<w:footerReference w:type="default" r:id="rId22"/>',
  '<w:pgSz w:w="11906" w:h="16838"/>',
  '<w:pgMar w:top="1588" w:right="1273" w:bottom="1304" w:left="1273" ',
  'w:header="680" w:footer="567" w:gutter="0"/><w:cols w:space="708"/><w:titlePg/></w:sectPr>'), x)
write_utf8(x, doc)

out <- file.path("inst", "docx", "reference.docx")
dir.create(dirname(out), showWarnings = FALSE, recursive = TRUE)
pack_folder(dir, normalizePath(out, mustWork = FALSE))
cat("written:", out, file.size(out), "bytes\n")

# The styles must read back
s <- styles_info(read_docx(out))
stopifnot(all(c("heading 1", "Table Caption", "Guidance", "Appendix Heading", "Cover Note") %in% s$style_name))
