# Work on the finished Word file. Table numbers, section numbers and the lists of
# contents are Word fields, which stay empty until Word updates them. It does not
# do so in Protected View or in a preview, so the values are written into the
# file here; only the page numbers of the lists are left to Word.

W <- "http://schemas.openxmlformats.org/wordprocessingml/2006/main"

wml <- function(x) {
  xml2::read_xml(sub("^<([A-Za-z:]+)", paste0("<\\1 xmlns:w=\"", W, "\""), x))
}

# With the namespace given, xml2 need not collect it from the whole document at
# every call
NS <- structure(c(w = W), class = "xml_namespace")
find_all <- function(x, path) xml2::xml_find_all(x, path, ns = NS)
find_one <- function(x, path) xml2::xml_find_first(x, path, ns = NS)
found <- function(x) !inherits(x, "xml_missing")

# Parts of the body that are not mere bookmarks
not_bookmark <- "not(self::w:bookmarkStart or self::w:bookmarkEnd)"

style_of <- function(p) {
  s <- xml2::xml_attr(find_one(p, "w:pPr/w:pStyle"), "val")
  ifelse(is.na(s), "", s)
}

text_of <- function(p) {
  paste(xml2::xml_text(find_all(p, ".//w:t")), collapse = "")
}

properties_of <- function(p) {
  ppr <- find_one(p, "w:pPr")
  if (!found(ppr)) {
    xml2::xml_add_child(p, wml("<w:pPr/>"), .where = 0)
    ppr <- find_one(p, "w:pPr")
  }
  ppr
}

# Add an element to the paragraph properties behind those that must precede it
add_property <- function(p, element, after) {
  ppr <- properties_of(p)
  before <- find_all(ppr, paste0("w:", after, collapse = "|"))
  if (length(before)) {
    xml2::xml_add_sibling(before[[length(before)]], wml(element), .where = "after")
  } else {
    xml2::xml_add_child(ppr, wml(element), .where = 0)
  }
}

# A page break in a paragraph of its own gives a blank page when the page before
# is full. Make it a property of the paragraph that follows.
tidy_breaks <- function(doc) {
  breaks <- find_all(doc, paste0(
    "/w:document/w:body/w:p[count(w:r) = 1 and not(w:r/*[not(self::w:br or self::w:rPr)]) and ",
    "w:r/w:br[@w:type = 'page']]"
  ))
  for (b in as.list(breaks)) {
    following <- find_one(b, paste0("following-sibling::*[", not_bookmark, "][1]"))
    if (!identical(xml2::xml_name(following), "p")) next
    add_property(following, "<w:pageBreakBefore/>", c("pStyle", "keepNext", "keepLines"))
    xml2::xml_remove(b)
  }
}

# officedown closes a landscape block with a section of its own. Give each
# section the margins, header and footer of the document and start it on the next
# page. A landscape block at the very end leaves an empty page behind it.
tidy_sections <- function(doc) {
  body <- find_one(doc, "/w:document/w:body")
  final <- find_one(body, "w:sectPr")
  inner <- find_all(body, "w:p/w:pPr/w:sectPr")
  if (!length(inner)) return(invisible())
  for (s in as.list(inner)) {
    size <- find_one(s, "w:pgSz")
    columns <- find_one(s, "w:cols")
    parts <- c(
      as.list(find_all(final, "w:headerReference|w:footerReference")),
      list(wml("<w:type w:val=\"nextPage\"/>"), size,
           find_one(final, "w:pgMar"), columns)
    )
    parts <- Filter(found, parts)
    old <- xml2::xml_children(s)
    for (x in parts) xml2::xml_add_child(s, x)
    xml2::xml_remove(old)
    # The paragraph that carries the section must not need a page of its own
    p <- xml2::xml_parent(xml2::xml_parent(s))
    if (!length(find_all(p, "w:r"))) tiny(p)
  }
  last <- find_one(body, paste0("*[", not_bookmark, " and not(self::w:sectPr)][last()]"))
  closing <- find_one(last, "self::w:p[not(w:r)]/w:pPr/w:sectPr")
  if (found(closing)) {
    xml2::xml_replace(find_one(final, "w:pgSz"), find_one(closing, "w:pgSz"))
    xml2::xml_remove(closing)
  }
  invisible()
}

tiny <- function(p) {
  xml2::xml_remove(find_all(p, "w:pPr/w:spacing"))
  add_property(p, "<w:spacing w:before=\"0\" w:after=\"0\" w:line=\"20\" w:lineRule=\"exact\"/>",
               c("pStyle", "keepNext", "keepLines", "pageBreakBefore", "numPr", "pBdr", "shd", "tabs"))
}

# Text that follows a table or a list directly would touch it
space_before_text <- function(doc) {
  space <- function(behind, twips) {
    after <- find_all(doc, paste0(
      "/w:document/w:body/", behind, "/following-sibling::*[", not_bookmark,
      "][1][self::w:p][w:r][not(w:pPr/w:numPr)]"
    ))
    for (p in as.list(after)) {
      if (!style_of(p) %in% c("", "BodyText", "FirstParagraph", "Compact", "Guidance")) next
      if (length(find_all(p, "w:pPr/w:spacing"))) next
      add_property(p, sprintf("<w:spacing w:before=\"%d\"/>", twips),
                   c("pStyle", "keepNext", "keepLines", "pageBreakBefore", "numPr", "pBdr", "shd", "tabs"))
    }
  }
  space("w:tbl", 180L)
  space("w:p[w:pPr/w:numPr]", 120L)
}

# The line that introduces a list stays on the page where the list begins
keep_with_list <- function(doc) {
  lead <- find_all(doc, paste0(
    "/w:document/w:body/w:p[w:r][not(w:pPr/w:numPr)][following-sibling::*[", not_bookmark,
    "][1][self::w:p/w:pPr/w:numPr]]"
  ))
  for (p in as.list(lead)) {
    if (!style_of(p) %in% c("BodyText", "FirstParagraph")) next
    if (!length(find_all(p, "w:pPr/w:keepNext"))) add_property(p, "<w:keepNext/>", "pStyle")
  }
}

# Headings with their numbers, as the numbering of the reference document
# gives them
heading_table <- function(doc) {
  p <- find_all(doc, "/w:document/w:body/w:p[w:pPr/w:pStyle]")
  style <- style_of(p)
  level <- c(Heading1 = 1, Heading2 = 2, Heading3 = 3, Heading4 = 4, Heading1Unnumbered = 1,
             Heading2Unnumbered = 2, AppendixHeading = 1)[style]
  keep <- !is.na(level)
  p <- p[keep]
  style <- style[keep]
  level <- unname(level[keep])
  count <- integer(4)
  appendix <- 0
  number <- character(length(p))
  for (i in seq_along(p)) {
    if (style[i] == "AppendixHeading") {
      appendix <- appendix + 1
      number[i] <- paste("Appendix", appendix)
    } else if (!grepl("Unnumbered$", style[i])) {
      count[level[i]] <- count[level[i]] + 1
      if (level[i] < 4) count[(level[i] + 1):4] <- 0
      number[i] <- paste(count[seq_len(level[i])], collapse = ".")
    }
  }
  # The bookmark is in the heading or, for a whole section, in front of it
  bookmark <- vapply(as.list(p), function(x) {
    b <- xml2::xml_attr(find_one(x, "w:bookmarkStart"), "name")
    if (is.na(b)) {
      b <- xml2::xml_attr(find_one(x, "preceding-sibling::*[1][self::w:bookmarkStart]"), "name")
    }
    b
  }, "")
  data.frame(bookmark = bookmark, level = level, number = number,
             text = vapply(as.list(p), text_of, ""), appendix = style == "AppendixHeading",
             anchor = mark_entries(p, 1000))
}

# When Word renews a list of contents, it deletes the bookmarks that the old
# entries lead to. The entries therefore get bookmarks of their own, under the
# names that Word uses, and those of the references stay out of it.
mark_entries <- function(paragraphs, offset) {
  id <- offset + seq_along(paragraphs)
  name <- sprintf("_Toc%09d", 170000000L + id)
  for (i in seq_along(paragraphs)) {
    p <- paragraphs[[i]]
    properties_of(p)
    first <- find_one(p, "w:pPr")
    xml2::xml_add_sibling(first, wml(sprintf("<w:bookmarkStart w:id=\"%d\" w:name=\"%s\"/>", id[i], name[i])),
                          .where = "after")
    xml2::xml_add_child(p, wml(sprintf("<w:bookmarkEnd w:id=\"%d\"/>", id[i])))
  }
  name
}

field_runs <- function(doc, type) {
  find_all(doc, paste0("//w:r[w:instrText[starts-with(normalize-space(.), '", type, " ')]]"))
}

# Write the value of a field between its code and its end
set_field <- function(run, value) {
  rpr <- find_one(run, "w:rPr")
  text <- wml(paste0("<w:r><w:t xml:space=\"preserve\">", xml_escape(value), "</w:t></w:r>"))
  if (found(rpr)) xml2::xml_add_child(text, rpr, .where = 0)
  xml2::xml_add_sibling(run, text, .where = "after")
  xml2::xml_add_sibling(run, wml("<w:r><w:fldChar w:fldCharType=\"separate\"/></w:r>"), .where = "after")
  # Nothing is left to update
  for (x in list(find_one(run, "w:instrText"),
                 find_one(run, "preceding-sibling::w:r[w:fldChar][1]/w:fldChar"),
                 find_one(run, "following-sibling::w:r[w:fldChar[@w:fldCharType = 'end']][1]/w:fldChar"))) {
    if (found(x)) xml2::xml_set_attr(x, "w:dirty", NULL, ns = NS)
  }
}

fill_fields <- function(doc) {
  headings <- heading_table(doc)
  numbers <- setNames(headings$number, headings$bookmark)

  # Captions
  runs <- field_runs(doc, "SEQ")
  code <- trimws(xml2::xml_text(find_one(runs, "w:instrText")))
  kind <- sub("^SEQ\\s+(\\S+).*$", "\\1", code)
  value <- ave(seq_along(kind), kind, FUN = seq_along)
  captions <- data.frame(kind = kind, text = character(length(kind)), anchor = character(length(kind)))
  for (i in seq_along(runs)) {
    set_field(runs[[i]], value[i])
    b <- xml2::xml_attr(find_one(runs[[i]], "preceding-sibling::w:bookmarkStart[1]"), "name")
    if (!is.na(b)) numbers[[b]] <- as.character(value[i])
    captions$text[i] <- text_of(find_one(runs[[i]], "ancestor::w:p[1]"))
  }
  captions$anchor <- mark_entries(lapply(as.list(runs), find_one, "ancestor::w:p[1]"), 5000)

  # References
  runs <- field_runs(doc, "REF")
  target <- sub("^REF\\s+(\\S+).*$", "\\1", trimws(xml2::xml_text(find_one(runs, "w:instrText"))))
  lost <- unique(target[is.na(match(target, names(numbers))) | !nzchar(numbers[match(target, names(numbers))])])
  if (length(lost)) {
    warning("Cross-reference without a numbered target: ", paste(lost, collapse = ", "), call. = FALSE)
  }
  for (i in seq_along(runs)) {
    set_field(runs[[i]], if (target[i] %in% lost) "[missing reference]" else numbers[[target[i]]])
    # A number inside a placeholder keeps its shade when Word updates the field
    if (found(find_one(runs[[i]], "w:rPr/w:rStyle[@w:val = 'Placeholder']"))) {
      code <- find_one(runs[[i]], "w:instrText")
      xml2::xml_set_text(code, paste0(" ", trimws(xml2::xml_text(code)), " \\* CHARFORMAT "))
    }
  }

  # Lists of contents
  for (run in as.list(field_runs(doc, "TOC"))) {
    code <- xml2::xml_text(find_one(run, "w:instrText"))
    if (grepl("\\\\c ", code)) {
      k <- captions$kind == sub("^.*\\\\c\\s+\"([^\"]+)\".*$", "\\1", code)
      entries <- data.frame(style = rep("TableofFigures", sum(k)), number = rep("", sum(k)),
                            text = captions$text[k], anchor = captions$anchor[k])
    } else {
      h <- headings[headings$level <= 3, ]
      entries <- data.frame(
        style = paste0("TOC", h$level), number = ifelse(h$appendix, "", h$number),
        text = paste0(ifelse(h$appendix, paste0(h$number, ". "), ""), h$text), anchor = h$anchor
      )
    }
    fill_contents(run, entries)
  }
}

fill_contents <- function(run, entries) {
  if (!nrow(entries)) entries <- data.frame(style = "TableofFigures", number = "", text = "None.", anchor = NA)
  first <- xml2::xml_parent(run)
  end <- find_one(run, "following-sibling::w:r[w:fldChar[@w:fldCharType = 'end']][1]")
  entry <- function(e) {
    text <- paste0(
      if (nzchar(e$number)) paste0("<w:r><w:t>", e$number, "</w:t></w:r><w:r><w:tab/></w:r>"),
      "<w:r><w:t xml:space=\"preserve\">", xml_escape(e$text), "</w:t></w:r>"
    )
    if (!is.na(e$anchor)) text <- paste0("<w:hyperlink w:anchor=\"", e$anchor, "\">", text, "</w:hyperlink>")
    wml(paste0("<w:p><w:pPr><w:pStyle w:val=\"", e$style, "\"/></w:pPr>", text, "</w:p>"))
  }
  # The field begins in the first entry and ends in a paragraph of its own. Word
  # keeps that paragraph when it renews the list, so it must take no space.
  xml2::xml_remove(find_all(first, "w:pPr"))
  xml2::xml_add_child(first, wml(paste0("<w:pPr><w:pStyle w:val=\"", entries$style[1], "\"/></w:pPr>")), .where = 0)
  at <- first
  for (i in seq_len(nrow(entries))[-1]) {
    xml2::xml_add_sibling(at, entry(entries[i, ]), .where = "after")
    at <- find_one(at, "following-sibling::w:p[1]")
  }
  xml2::xml_add_sibling(at, wml("<w:p/>"), .where = "after")
  at <- find_one(at, "following-sibling::w:p[1]")
  tiny(at)
  # Its mark is hidden: a list that fills the page to the last line would
  # otherwise push it, and with it an empty page, onto the next one
  xml2::xml_add_child(properties_of(at), wml("<w:rPr><w:vanish/></w:rPr>"))
  xml2::xml_add_child(at, end)
  xml2::xml_remove(end)
  for (x in rev(as.list(xml2::xml_children(entry(entries[1, ]))[-1]))) {
    xml2::xml_add_sibling(run, x, .where = "after")
  }
  xml2::xml_add_sibling(run, wml("<w:r><w:fldChar w:fldCharType=\"separate\"/></w:r>"), .where = "after")
}
