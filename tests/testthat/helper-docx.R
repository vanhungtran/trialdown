# Word files are read from their XML, never through Word or the package itself
w_ns <- c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
w_find <- function(x, path) xml2::xml_find_all(x, path, w_ns)
w_attr <- function(x, name) xml2::xml_attr(x, paste0("w:", name), w_ns)
w_text <- function(p) vapply(as.list(p), function(k) paste(xml2::xml_text(w_find(k, ".//w:t")), collapse = ""), "")

read_word <- function(file) {
  dir <- withr::local_tempdir()
  utils::unzip(file, exdir = dir)
  part <- function(name) {
    f <- file.path(dir, "word", name)
    if (file.exists(f)) xml2::read_xml(f)
  }
  heads <- list.files(file.path(dir, "word"), "^(header|footer)[0-9]+\\.xml$")
  list(body = part("document.xml"), styles = part("styles.xml"), numbering = part("numbering.xml"),
       heads = lapply(setNames(heads, heads), part),
       core = readLines(file.path(dir, "docProps", "core.xml"), warn = FALSE, encoding = "UTF-8"))
}

can_render <- function() {
  testthat::skip_on_cran()
  testthat::skip_if_not(rmarkdown::pandoc_available("2.19"), "pandoc 2.19 or later")
}

# A template with the study file of the finished example of its design, so that every
# table has labels and numbers
# example: the finished example whose study file is used, by default that of the design
fill_study <- function(dir, example = NULL) {
  file <- file.path(dir, "study.yml")
  old <- yaml::read_yaml(file)
  x <- read_lines(example_study(if (is.null(example)) old$design else example))
  x <- sub("^style: .*$", paste("style:", old$style), x)
  title <- paste("title:", old$documents$report$title)
  write_lines(sub("title: (Statistical|Clinical Study) Report", title, x), file)
}

# filled: use the study file of the finished example
# edit: function that changes the content of the new study.yml
render_new <- function(..., filled = FALSE, guidance = TRUE, edit = NULL, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  suppressMessages(create_trial(dir, ...))
  if (filled) fill_study(dir)
  if (!is.null(edit)) {
    file <- file.path(dir, "study.yml")
    yaml::write_yaml(edit(yaml::read_yaml(file)), file)
  }
  # A missing reference is a warning
  testthat::expect_no_warning(said <- testthat::capture_messages(files <- render_trial(dir, guidance = guidance)))
  testthat::expect_no_match(said, "from the code")
  docs <- setNames(lapply(files, read_word), sub("^.*_(Protocol|SAP|Report)_.*$", "\\1", basename(files)))
  for (doc in names(docs)) {
    expect_listed(docs[[doc]]$body, check_placeholders(file.path(dir, paste0(tolower(doc), ".Rmd"))))
  }
  structure(docs, messages = said, study = read_study(file.path(dir, "study.yml")))
}

# What Word shows in brackets is on the list of check_placeholders(), and what is
# on the list is in Word. Compared by letters, since references become numbers.
# Numbers that are calculated from study.yml are open as long as its fields are.
calculated <- c("[number]", "[numbers of responses]", "[percentage]", "[rate]", "[limits]", "[p-value]", "[Met or not met]",
                "[The two-stage design is still open: fill in sample_size in study.yml.]")
expect_listed <- function(body, left) {
  letters_of <- function(x) gsub("[^a-z]", "", tolower(gsub("\\\\@ref\\([^)]*\\)", "", x)))
  text <- w_text(w_find(body, "//w:p"))
  shown <- unlist(regmatches(text, gregexpr("\\[[^][@]*[^][@0-9 ][^][@]*\\]", text)))
  own <- left$text[left$file != "study.yml"]
  yml <- left$text[left$file == "study.yml"]
  fields <- paste(letters_of(yml), collapse = " ")
  found <- letters_of(shown) %in% letters_of(c(own, calculated)) | vapply(letters_of(shown), grepl, NA, x = fields, fixed = TRUE)
  testthat::expect_identical(unique(shown[!found]), character(), info = "shown in Word, not listed")
  testthat::expect_identical(own[!letters_of(own) %in% letters_of(shown)], character(), info = "listed, not shown in Word")
  # Of study.yml only the fields that this document prints are listed. The texts of
  # the figure of the design are in a picture, and assumptions are used for numbers.
  yml <- yml[!grepl("^(schema|washout|sequences[0-9]*|sample_size)\\b", yml)]
  inner <- as.character(unlist(regmatches(yml, gregexpr("\\[[^][]*\\]", yml))))
  testthat::expect_identical(inner[!letters_of(inner) %in% letters_of(shown) & grepl("[A-Za-z]", inner)], character(),
                             info = "field listed, not shown in Word")
}

# Fill in an empty plan by the steps of vignette("analysis-plan"). The text in the
# brackets is taken as right; dates and numbers get a value.
finish_plan <- function(dir) {
  file <- file.path(dir, "study.yml")
  values <- c("YYYY-MM-DD" = "2027-03-01", "0000-000000-00-00" = "2027-500000-00-00", strategy = "hypothetical")
  numbers <- c(delta = "2", sd = "4", power = "0.90", dropout = "10%", p0 = "0.10", p1 = "0.30", criterion = "optimal", planned = "32")
  fill <- function(x, value) sub("\\[([^][]*)\\]", gsub("\\", "\\\\", value, fixed = TRUE), x)
  left <- check_placeholders(dir)
  for (f in unique(left$file)) {
    x <- read_lines(file.path(dir, f))
    for (i in which(left$file == f)) {
      line <- left$line[i]
      inner <- sub("^.*?\\[(.*)\\].*$", "\\1", left$text[i], perl = TRUE)
      key <- sub("^sample_size\\.([a-z0-9]+): .*$", "\\1", left$text[i])
      x[line] <- if (f == "study.yml") {
        fill(x[line], if (key %in% names(numbers)) numbers[[key]] else if (inner %in% names(values)) values[[inner]] else inner)
      } else sub(paste0("[", inner, "]"), inner, x[line], fixed = TRUE)
    }
    write_lines(x, file.path(dir, f))
  }
  # Version 1.0, final
  x <- read_lines(file)
  from <- grep("^  sap:", x)
  own <- seq_along(x) > from & seq_along(x) < grep("^  report:", x)
  x[own] <- sub("version: \"0.1\"", "version: \"1.0\"", x[own], fixed = TRUE)
  x[own] <- sub("status: Draft", "status: Final", x[own], fixed = TRUE)
  write_lines(x, file)
}

expect_finished_plan <- function(design, ..., env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  suppressMessages(use_sap(dir, design = design, ...))
  testthat::expect_gt(nrow(check_placeholders(dir)), 50)
  finish_plan(dir)
  testthat::expect_identical(check_placeholders(dir)$text, character(), info = design)
  found <- check_study(file.path(dir, "study.yml"))
  testthat::expect_identical(found$message[found$level == "error"], character(), info = design)
  # The other fields of study.yml are still open, and nobody is told so
  testthat::expect_false(any(grepl("placeholder", found$message)))
  testthat::expect_true(any(grepl("[Name]", read_lines(file.path(dir, "study.yml")), fixed = TRUE)))

  testthat::expect_no_warning(said <- testthat::capture_messages(file <- render_trial(dir, guidance = FALSE)))
  testthat::expect_no_match(said, "from the code")
  testthat::expect_match(said, "No placeholder left", all = FALSE)
  testthat::expect_identical(basename(file), "STUDY-ID_SAP_v1.0.docx")
  doc <- read_word(file)
  text <- expect_sound_word(doc)
  testthat::expect_no_match(text, "\\[[^]]*[A-Za-z][^]]*\\]")
  testthat::expect_length(w_find(doc$body, "//w:p[w:pPr/w:pStyle/@w:val = 'Guidance'] | //w:r[w:rPr/w:rStyle/@w:val = 'Placeholder']"), 0)
  heads <- paste(unlist(lapply(doc$heads, function(h) w_text(w_find(h, "//w:p")))), collapse = " ")
  for (k in c("STUDY-ID", "1.0", "1 Mar 2027", "Final")) testthat::expect_match(heads, k, fixed = TRUE)
  # From the first section to the last
  for (k in c("Introduction", "Determination of sample size", "Safety analyses", "Changes to the protocol or to this plan")) {
    testthat::expect_match(text, k, fixed = TRUE)
  }
  invisible(doc)
}

# Value that is stored for a field: the text between its separator and its end
field_value <- function(run) {
  after <- as.list(w_find(run, "following-sibling::w:r"))
  value <- ""
  inside <- FALSE
  for (r in after) {
    type <- w_attr(w_find(r, "w:fldChar"), "fldCharType")
    if (identical(type, "separate")) inside <- TRUE else if (identical(type, "end")) break else
      if (inside) value <- paste0(value, w_text(list(r)))
  }
  value
}

expect_sound_word <- function(doc) {
  body <- doc$body
  code <- function(type) w_find(body, paste0("//w:r[w:instrText[starts-with(normalize-space(.), '", type, " ')]]"))
  instr <- function(runs) trimws(vapply(as.list(runs), function(r) xml2::xml_text(w_find(r, "w:instrText"))[1], ""))

  # Captions count from 1, tables and figures apart
  seq <- code("SEQ")
  kind <- sub("^SEQ\\s+(\\S+).*$", "\\1", instr(seq))
  value <- vapply(as.list(seq), field_value, "")
  testthat::expect_gt(length(seq), 0)
  testthat::expect_equal(value, as.character(ave(seq_along(kind), kind, FUN = seq_along)))

  # A reference shows the number of the caption or heading it leads to
  starts <- w_find(body, "//w:bookmarkStart")
  names <- w_attr(starts, "name")
  testthat::expect_identical(names[duplicated(names)], character())
  caption <- list()
  for (r in as.list(seq)) {
    b <- w_attr(w_find(r, "preceding-sibling::w:bookmarkStart[1]"), "name")
    if (length(b) && !is.na(b)) caption[[b]] <- field_value(r)
  }
  heads <- heading_numbers(doc)
  ref <- code("REF")
  testthat::expect_gt(length(ref), 0)
  for (r in as.list(ref)) {
    target <- sub("^REF\\s+(\\S+).*$", "\\1", instr(list(r)))
    want <- if (target %in% names(caption)) caption[[target]] else heads[[target]]
    testthat::expect_identical(field_value(r), want, info = target)
  }

  # Every entry of a list of contents leads to a bookmark and repeats its text
  links <- w_find(body, "//w:hyperlink[@w:anchor]")
  anchor <- w_attr(links, "anchor")
  testthat::expect_gt(length(links), 10)
  testthat::expect_identical(setdiff(anchor, names), character())
  for (i in which(startsWith(anchor, "_Toc"))) {
    at <- w_find(body, paste0("//w:p[w:bookmarkStart[@w:name = '", anchor[i], "']]"))
    entry <- sub("^[0-9.]+(?=\\D)", "", w_text(links[i]), perl = TRUE)
    entry <- sub("^Appendix [0-9]+\\. ", "", entry)
    testthat::expect_length(at, 1)
    testthat::expect_true(endsWith(w_text(at), entry), info = entry)
  }

  # No page break in a paragraph of its own, no empty page at the end
  alone <- w_find(body, "//w:body/w:p[w:r/w:br[@w:type = 'page']][not(.//w:t)]")
  testthat::expect_length(alone, 0)
  last <- w_find(body, "//w:body/*[last() - 1]")
  testthat::expect_length(w_find(last, "self::w:p[not(w:r)]/w:pPr/w:sectPr"), 0)

  # Every section has the header, the footer and the margins of the document
  sections <- w_find(body, "//w:sectPr")
  for (s in as.list(sections)) {
    testthat::expect_length(w_find(s, "w:headerReference"), 1)
    testthat::expect_length(w_find(s, "w:footerReference"), 1)
    testthat::expect_length(w_find(s, "w:pgMar"), 1)
  }

  # Nothing is left of the marks used on the way
  text <- paste(w_text(w_find(body, "//w:p")), collapse = "\n")
  for (h in doc$heads) text <- paste(text, paste(w_text(w_find(h, "//w:p")), collapse = "\n"))
  testthat::expect_no_match(text, "\\{\\{|\\}\\}|@ref|\\\\newpage|BLOCK_|custom-style|<!--|`r |Error|\\bNA\\b|missing reference")

  # Every [text to fill in] is marked, in the text by a style and in a table by a
  # colour. The guidance on references shows how a citation is written: [@key].
  for (p in as.list(w_find(body, "//w:p[contains(., '[')]"))) {
    runs <- as.list(w_find(p, ".//w:r[w:t]"))
    words <- w_text(runs)
    marked <- vapply(runs, function(r) length(w_find(
      r, "w:rPr[w:rStyle/@w:val = 'Placeholder' or w:highlight or w:shd/@w:fill = 'FFF59D']")) > 0, NA)
    line <- paste(words, collapse = "")
    at <- gregexpr("\\[[^][@]*[^][@0-9 ][^][@]*\\]", line)[[1]]
    marked <- rep(marked, nchar(words))
    for (i in seq_along(at)[at > 0]) {
      place <- seq(at[i], length.out = attr(at, "match.length")[i])
      testthat::expect_true(all(marked[place]), info = substr(line, at[i], max(place)))
    }
  }

  # Every style that is used is defined
  used <- unique(xml2::xml_attr(w_find(body, "//w:pStyle | //w:rStyle"), "val"))
  known <- w_attr(w_find(doc$styles, "//w:style"), "styleId")
  testthat::expect_identical(setdiff(used, known), character())
  invisible(text)
}

# Numbers of the headings by the name of their bookmark, counted from the styles. A heading
# in front of the first one that is counted but not printed raises the number of the first.
heading_numbers <- function(doc) {
  body <- doc$body
  out <- list()
  id <- w_attr(w_find(doc$styles, "//w:style[@w:styleId = 'Heading1']/w:pPr/w:numPr/w:numId"), "val")
  list_id <- w_attr(w_find(doc$numbering, paste0("//w:num[@w:numId = '", id, "']/w:abstractNumId")), "val")
  start <- w_attr(w_find(doc$numbering, paste0("//w:abstractNum[@w:abstractNumId = '", list_id, "']/w:lvl[@w:ilvl = '0']/w:start")), "val")
  count <- c(as.integer(start) - 1L, 0L, 0L, 0L)
  appendix <- 0
  for (p in as.list(w_find(body, "//w:body/w:p[w:pPr/w:pStyle]"))) {
    style <- xml2::xml_attr(w_find(p, "w:pPr/w:pStyle"), "val")
    if (style == "AppendixHeading") {
      appendix <- appendix + 1
      number <- paste("Appendix", appendix)
    } else if (grepl("^Heading[1-4]$", style)) {
      l <- as.integer(sub("Heading", "", style))
      count[l] <- count[l] + 1
      count[seq_along(count) > l] <- 0
      number <- paste(count[seq_len(l)], collapse = ".")
    } else next
    marks <- c(w_attr(w_find(p, "w:bookmarkStart"), "name"),
               w_attr(w_find(p, "preceding-sibling::*[1][self::w:bookmarkStart]"), "name"))
    for (b in marks[!startsWith(marks, "_Toc")]) out[[b]] <- number
  }
  out
}

# Words of a comparison between arms, which a single-arm trial does not have
single_arm_words <- "[Rr]andomisation list|[Cc]ontrol group (is|was)|per arm|[Vv]ehicle|[Pp]lacebo|[Uu]nblinded"

# The finished example of a design: nothing is open, nothing is without an explanation,
# and the numbers and references are right
# ... goes to create_trial(), for example comparison = "equivalence"
expect_finished_example <- function(design, documents = c("protocol", "sap", "report"), report = "csr", env = parent.frame(), ...) {
  dir <- withr::local_tempdir(.local_envir = env)
  suppressMessages(create_trial(dir, design, documents = documents, report = report, example = TRUE, ...))
  info <- paste(design, report, ...)
  testthat::expect_identical(check_placeholders(dir)$text, character(), info = info)
  testthat::expect_identical(check_study(file.path(dir, "study.yml"))$message, character(), info = info)

  # Without the header or an argument that asks for it, no guidance is there to print
  testthat::expect_no_warning(said <- testthat::capture_messages(files <- render_trial(dir)))
  testthat::expect_no_match(said, "from the code")
  testthat::expect_no_match(said, "Without an explanation")
  testthat::expect_identical(sum(grepl("No placeholder left", said)), length(documents), info = info)

  study <- read_study(file.path(dir, "study.yml"))
  docs <- setNames(lapply(files, read_word), documents)
  for (doc in documents) {
    x <- docs[[doc]]
    here <- paste(info, doc)
    text <- expect_sound_word(x)
    testthat::expect_no_match(text, "\\[[^]]*[A-Za-z][^]]*\\]", info = here)
    # A citation without an entry in references.bib is printed as (key?)
    testthat::expect_no_match(text, "[A-Za-z0-9]\\?[);]", info = here)
    testthat::expect_length(w_find(x$body, "//w:p[w:pPr/w:pStyle/@w:val = 'Guidance'] | //w:r[w:rPr/w:rStyle/@w:val = 'Placeholder']"), 0)
    # Shells of tables have xx, the report has numbers
    if (doc == "report") testthat::expect_no_match(text, "\\bxx(\\.x+)?\\b", info = here)
    heads <- paste(unlist(lapply(x$heads, function(h) w_text(w_find(h, "//w:p")))), collapse = " ")
    own <- document_info(doc, study)
    for (k in c(study$id, own$version, own$date, own$status)) testthat::expect_match(heads, k, fixed = TRUE, info = here)
    testthat::expect_match(own$status, "invented example", info = here)
    # Tables, figures and references
    caption <- w_text(w_find(x$body, "//w:p[w:pPr/w:pStyle[@w:val = 'TableCaption' or @w:val = 'ImageCaption']]"))
    testthat::expect_gt(sum(startsWith(caption, "Table ")), 5, label = paste("tables in", here))
    testthat::expect_gt(sum(startsWith(caption, "Figure ")), 0, label = paste("figures in", here))
    # A report of tables cites only the methods it reports; the other documents have a full list
    refs <- length(w_find(x$body, "//w:p[w:pPr/w:pStyle/@w:val = 'Bibliography']"))
    testthat::expect_gt(refs, if (doc == "report" && report == "tables") 0 else 3, label = paste("reference entries in", here))
  }
  invisible(docs)
}
