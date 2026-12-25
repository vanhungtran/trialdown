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
# section the paper, margins, header and footer of the document and start it on the
# next page. A landscape block at the very end leaves an empty page behind it.
# width: text width of a landscape page in inches
tidy_sections <- function(doc, width = NULL) {
  body <- find_one(doc, "/w:document/w:body")
  final <- find_one(body, "w:sectPr")
  first_page(body, final)
  inner <- find_all(body, "w:p/w:pPr/w:sectPr")
  if (!length(inner)) return(invisible())
  paper <- range(as.numeric(xml2::xml_attrs(find_one(final, "w:pgSz"))[c("w", "h")]))
  for (s in as.list(inner)) {
    # officedown knows A4 only
    size <- find_one(s, "w:pgSz")
    turned <- identical(xml2::xml_attr(size, "orient"), "landscape")
    if (!anyNA(paper)) {
      xml2::xml_set_attr(size, "w:w", paper[if (turned) 2 else 1], ns = NS)
      xml2::xml_set_attr(size, "w:h", paper[if (turned) 1 else 2], ns = NS)
    }
    columns <- find_one(s, "w:cols")
    parts <- c(
      as.list(find_all(final, "w:headerReference|w:footerReference")),
      list(wml("<w:type w:val=\"nextPage\"/>"), size,
           find_one(final, "w:pgMar"), find_one(s, "w:pgNumType"), columns, find_one(s, "w:titlePg"))
    )
    parts <- Filter(found, parts)
    old <- xml2::xml_children(s)
    for (x in parts) xml2::xml_add_child(s, x)
    xml2::xml_remove(old)
    # The paragraph that carries the section must not need a page of its own
    p <- xml2::xml_parent(xml2::xml_parent(s))
    if (!length(find_all(p, "w:r"))) tiny(p)
    # On top of a page Word leaves out the space above a paragraph, but not here
    top <- find_one(p, paste0("following-sibling::*[", not_bookmark, "][1][self::w:p][w:r][not(w:pPr/w:spacing)]"))
    if (found(top)) add_property(top, "<w:spacing w:before=\"0\"/>", before_spacing)
  }
  last <- find_one(body, paste0("*[", not_bookmark, " and not(self::w:sectPr)][last()]"))
  closing <- find_one(last, "self::w:p[not(w:r)]/w:pPr/w:sectPr")
  if (found(closing)) {
    xml2::xml_replace(find_one(final, "w:pgSz"), find_one(closing, "w:pgSz"))
    xml2::xml_remove(closing)
  }
  if (!is.null(width)) {
    for (s in as.list(find_all(body, ".//w:sectPr[w:pgSz/@w:orient = 'landscape']"))) turn_margins(s, width)
  }
  invisible()
}

# The cover has a header and footer of its own, if the Word file that the document
# started from says so for the first page. Word reads this, and the number of the
# first page, from the first section.
first_page <- function(body, final) {
  first <- find_one(body, "w:p/w:pPr/w:sectPr")
  if (!found(first)) first <- final
  title <- find_one(final, "w:titlePg")
  if (found(title) && !length(find_all(body, "w:p[w:pPr/w:pStyle/@w:val = 'CoverTitle']"))) xml2::xml_remove(title)
  if (identical(first, final)) return(invisible())
  for (x in list(find_one(final, "w:pgNumType"), find_one(final, "w:titlePg"))) {
    if (!found(x)) next
    xml2::xml_add_child(first, x)
    xml2::xml_remove(x)
  }
}

# Set the side margins of a landscape page, so that the tables fill the text width
turn_margins <- function(s, width) {
  margins <- find_one(s, "w:pgMar")
  old <- as.numeric(xml2::xml_attrs(margins)[c("left", "right")])
  more <- as.numeric(xml2::xml_attr(find_one(s, "w:pgSz"), "w")) - sum(old) - width * 1440
  if (is.na(more) || abs(more) < 20) return(invisible())
  xml2::xml_set_attr(margins, "w:left", round(old[1] + more / 2), ns = NS)
  xml2::xml_set_attr(margins, "w:right", round(old[2] + more / 2), ns = NS)
}

# Properties of a paragraph that stand before its spacing
before_spacing <- c("pStyle", "keepNext", "keepLines", "pageBreakBefore", "framePr", "widowControl", "numPr", "pBdr",
                    "shd", "tabs")

tiny <- function(p) {
  xml2::xml_remove(find_all(p, "w:pPr/w:spacing"))
  add_property(p, "<w:spacing w:before=\"0\" w:after=\"0\" w:line=\"20\" w:lineRule=\"exact\"/>", before_spacing)
}

# Text that follows a table or a list directly would touch it
space_before_text <- function(doc) {
  space <- function(behind, twips) {
    after <- find_all(doc, paste0(
      "/w:document/w:body/", behind, "/following-sibling::*[", not_bookmark,
      " and not(w:pPr/w:pStyle/@w:val = 'CoverNote')][1][self::w:p][w:r][not(w:pPr/w:numPr)]"
    ))
    for (p in as.list(after)) {
      if (!style_of(p) %in% c("", "BodyText", "FirstParagraph", "Compact", "Guidance")) next
      if (length(find_all(p, "w:pPr/w:spacing"))) next
      add_property(p, sprintf("<w:spacing w:before=\"%d\"/>", twips), before_spacing)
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

# A list in the cell of a flextable: each item becomes a paragraph of its own, whose
# further lines stand under the first word
hang_lists <- function(doc) {
  cells <- find_all(doc, paste0("//w:tc/w:p[w:pPr[w:spacing and w:ind]]",
                                "[w:r[w:t][1]/w:t[starts-with(., '\u2022 ') or starts-with(., '1. ')]]"))
  mark <- "^(\u2022|[0-9]+\\.) +"
  for (p in as.list(cells)) {
    runs <- find_all(p, "w:r")
    is_break <- vapply(as.list(runs), function(r) found(find_one(r, "w:br")), NA)
    item <- cumsum(is_break) + 1
    text <- vapply(split(as.list(runs), item), function(r) paste(xml2::xml_text(r), collapse = ""), "")
    if (!all(grepl(mark, text))) next
    n <- length(text)
    hang <- if (startsWith(text[[1]], "\u2022")) 180 else if (n < 10) 230 else 300
    for (k in rev(seq_len(n))) {
      xml2::xml_add_sibling(p, p, .where = "after")
      new <- find_one(p, "following-sibling::w:p[1]")
      xml2::xml_remove(find_all(new, "w:r")[item != k | is_break])
      first <- find_one(new, "w:r/w:t")
      line <- xml2::xml_text(first)
      xml2::xml_set_text(first, sub("^(\\S+) .*$", "\\1", line))
      xml2::xml_add_sibling(first, wml(paste0("<w:t xml:space=\"preserve\">", xml_escape(sub(mark, "", line)), "</w:t>")),
                            .where = "after")
      xml2::xml_add_sibling(first, wml("<w:tab/>"), .where = "after")
      ind <- find_one(new, "w:pPr/w:ind")
      xml2::xml_set_attr(ind, "w:left", as.numeric(xml2::xml_attr(ind, "left")) + hang, ns = NS)
      xml2::xml_set_attr(ind, "w:hanging", hang, ns = NS)
      for (a in c("w:firstLine", "w:firstLineChars")) xml2::xml_set_attr(ind, a, NULL, ns = NS)
      space <- find_one(new, "w:pPr/w:spacing")
      if (k > 1) xml2::xml_set_attr(space, "w:before", 20, ns = NS)
      if (k < n) xml2::xml_set_attr(space, "w:after", 0, ns = NS)
    }
    xml2::xml_remove(p)
  }
}

# The automatic numbers of the headings, as styles.xml and numbering.xml give them: for
# each style its list, its level, and start, format and text of all levels of the list.
# Without arguments those of the package.
heading_level <- c(Heading1 = 1, Heading2 = 2, Heading3 = 3, Heading4 = 4, Heading1Unnumbered = 1,
                   Heading2Unnumbered = 2, AppendixHeading = 1)
heading_scheme <- function(styles = package_part("styles.xml"), numbering = package_part("numbering.xml")) {
  out <- list()
  if (is.null(styles) || is.null(numbering)) return(out)
  val <- function(x, path) xml2::xml_attr(find_one(x, path), "val")
  first_of <- function(...) Find(Negate(is.na), list(...))
  by <- function(what, attribute, value) sprintf("/w:%s[@w:%s = '%s']", what, attribute, value)
  for (style in names(heading_level)) {
    # The style itself, or the one that it is based on
    s <- find_one(styles, paste0("/w:styles", by("style", "styleId", style)))
    num <- val(s, "w:pPr/w:numPr/w:numId")
    while (is.na(num) && !is.na(val(s, "w:basedOn"))) {
      s <- find_one(styles, paste0("/w:styles", by("style", "styleId", val(s, "w:basedOn"))))
      num <- val(s, "w:pPr/w:numPr/w:numId")
    }
    n <- find_one(numbering, paste0("/w:numbering", by("num", "numId", num)))
    a <- find_one(numbering, paste0("/w:numbering", by("abstractNum", "abstractNumId", val(n, "w:abstractNumId"))))
    if (found(find_one(a, "w:numStyleLink"))) {
      a <- find_one(numbering, sprintf("/w:numbering/w:abstractNum[w:styleLink/@w:val = '%s']", val(a, "w:numStyleLink")))
    }
    if (!found(a)) next
    level <- first_of(xml2::xml_attr(find_one(a, sprintf("w:lvl[w:pStyle/@w:val = '%s']", style)), "ilvl"),
                      val(s, "w:pPr/w:numPr/w:ilvl"), "0")
    levels <- lapply(0:as.integer(level), function(k) {
      own <- find_one(n, paste0("w:lvlOverride[@w:ilvl = '", k, "']"))
      l <- find_one(own, "w:lvl")
      if (!found(l)) l <- find_one(a, paste0("w:lvl[@w:ilvl = '", k, "']"))
      start <- find_one(own, "w:startOverride")
      if (!found(start)) start <- find_one(l, "w:start")
      list(node = start, start = as.integer(first_of(xml2::xml_attr(start, "val"), "0")),
           format = first_of(val(l, "w:numFmt"), "decimal"), text = first_of(val(l, "w:lvlText"), ""),
           plain = found(find_one(l, "w:isLgl")), behind = first_of(val(l, "w:suff"), "tab"))
    })
    out[[style]] <- list(list = xml2::xml_attr(a, "abstractNumId"), levels = levels)
  }
  out
}

package_part <- function(name) word_part(pkg_file("docx", "reference.docx"), paste0("word/", name))

# 3 as 3, iii, C and so on
count_as <- function(n, format) {
  roman <- function(n) as.character(utils::as.roman(n))
  letter <- function(n) strrep(LETTERS[(n - 1) %% 26 + 1], (n - 1) %/% 26 + 1)
  if (n < 1 && format != "none") return(as.character(n))
  switch(format, upperRoman = roman(n), lowerRoman = tolower(roman(n)), upperLetter = letter(n),
         lowerLetter = tolower(letter(n)), decimalZero = sprintf("%02d", n), none = "", as.character(n))
}

# `# Title page {.hidden}` is counted but not printed. The filter in inst/lua leaves a
# bookmark in its place, and the first heading with a number starts after it.
skip_hidden <- function(doc, scheme) {
  mark <- "w:bookmarkStart[@w:name = 'trialdown_hidden']"
  marks <- find_all(doc, paste0("/w:document/w:body/", mark))
  if (!length(marks)) return(invisible(scheme))
  printed <- "preceding-sibling::w:p[w:pPr/w:pStyle/@w:val = 'Heading1']"
  late <- vapply(as.list(marks), function(m) found(find_one(m, printed)), NA)
  if (any(late)) {
    warning("A heading with {.hidden} keeps its number only if it stands before the first numbered heading.", call. = FALSE)
  }
  first <- scheme$Heading1$levels[[1]]
  if (!is.null(first) && found(first$node)) {
    scheme <- lapply(scheme, function(s) {
      if (s$list == scheme$Heading1$list) s$levels[[1]]$start <- first$start + sum(!late)
      s
    })
    xml2::xml_set_attr(first$node, "w:val", first$start + sum(!late), ns = NS)
  }
  xml2::xml_remove(find_all(doc, paste0("/w:document/w:body/w:bookmarkEnd[preceding-sibling::*[1][self::", mark, "]]")))
  xml2::xml_remove(marks)
  invisible(scheme)
}

# Headings with their numbers, as Word counts them
heading_table <- function(doc, scheme = heading_scheme()) {
  p <- find_all(doc, "/w:document/w:body/w:p[w:pPr/w:pStyle]")
  style <- style_of(p)
  keep <- style %in% names(heading_level)
  p <- p[keep]
  style <- style[keep]
  count <- list()
  label <- behind <- character(length(p))
  for (i in seq_along(p)) {
    s <- scheme[[style[i]]]
    if (is.null(s)) next
    k <- length(s$levels)
    # NA: no heading of this level yet
    now <- count[[s$list]] %||% rep(NA_integer_, 9)
    now[k] <- if (is.na(now[k])) s$levels[[k]]$start else now[k] + 1L
    now[-seq_len(k)] <- NA
    count[[s$list]] <- now
    own <- s$levels[[k]]
    label[i] <- own$text
    for (j in seq_len(k)) {
      n <- if (is.na(now[j])) s$levels[[j]]$start - 1L else now[j]
      n <- count_as(n, if (own$plain) "decimal" else s$levels[[j]]$format)
      label[i] <- gsub(paste0("%", j), n, label[i], fixed = TRUE)
    }
    behind[i] <- own$behind
  }
  # The bookmark is in the heading or, for a whole section, in front of it
  bookmark <- vapply(as.list(p), function(x) {
    b <- xml2::xml_attr(find_one(x, "w:bookmarkStart"), "name")
    if (is.na(b)) {
      b <- xml2::xml_attr(find_one(x, "preceding-sibling::*[1][self::w:bookmarkStart]"), "name")
    }
    b
  }, "")
  # A reference shows the number without the point at its end
  data.frame(bookmark = bookmark, level = unname(heading_level[style]), number = sub("[. ]+$", "", label),
             label = label, behind = behind, text = vapply(as.list(p), text_of, ""), anchor = mark_entries(p, 1000))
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

fill_fields <- function(doc, scheme = heading_scheme()) {
  headings <- heading_table(doc, scheme)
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
      tab <- h$behind == "tab"
      entries <- data.frame(
        style = paste0("TOC", h$level), number = ifelse(tab, h$label, ""),
        text = paste0(ifelse(tab, "", h$label), ifelse(h$behind == "space", " ", ""), h$text), anchor = h$anchor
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
  # In front of a new page its mark is hidden: a list that fills the page to the last
  # line would otherwise push it, and with it an empty page, onto the next one. In front
  # of anything else it is kept, because Word joins a paragraph without a mark to the
  # next one, and a heading would lose its number.
  new_page <- find_one(at, paste0("following-sibling::*[", not_bookmark, "][1][self::w:p[w:pPr/w:pageBreakBefore or ",
                                  "w:r/w:br/@w:type = 'page']]"))
  if (found(new_page)) xml2::xml_add_child(properties_of(at), wml("<w:rPr><w:vanish/></w:rPr>"))
  xml2::xml_add_child(at, end)
  xml2::xml_remove(end)
  for (x in rev(as.list(xml2::xml_children(entry(entries[1, ]))[-1]))) {
    xml2::xml_add_sibling(run, x, .where = "after")
  }
  xml2::xml_add_sibling(run, wml("<w:r><w:fldChar w:fldCharType=\"separate\"/></w:r>"), .where = "after")
}
