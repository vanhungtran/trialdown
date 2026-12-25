# An explicit theme file belongs to a project. Older projects keep their defaults.
read_page_theme <- function(file) {
  if (identical(file, "clinical_teal")) file <- pkg_file("themes", "clinical_teal.yml")
  if (!is.character(file) || length(file) != 1L || !file.exists(file)) {
    stop2("Expected clinical_teal or the path to a theme YAML file.")
  }
  t <- yaml::read_yaml(file, eval.expr = FALSE)
  fields <- c("paper", "margins", "font", "body_size", "line_spacing", "space_after",
              "heading_sizes", "heading_colour", "palette", "table_size", "table_padding",
              "figure_dpi", "arm_colours")
  exact <- function(x, keys, name) {
    if (!is.list(x) || !setequal(names(x), keys) || length(x) != length(keys))
      stop2("In ", file, ", ", name, " needs these keys: ", paste(keys, collapse = ", "), ".")
  }
  exact(t, fields, "the theme")
  exact(t$margins, c("top", "right", "bottom", "left", "header", "footer"), "margins")
  exact(t$palette, names(trial_palette("teal")), "palette")
  if (!is.character(t$font) || length(t$font) != 1L || !nzchar(trimws(t$font))) stop2("Invalid theme font.")
  number <- function(x, name, low, high) {
    if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x < low || x > high)
      stop2("Invalid ", name, " in ", file, ". Expected a number from ", low, " to ", high, ".")
  }
  for (k in c("body_size", "table_size")) number(t[[k]], k, 6, 32)
  number(t$line_spacing, "line_spacing", 0.8, 3)
  number(t$space_after, "space_after", 0, 72)
  number(t$table_padding, "table_padding", 0, 24)
  number(t$figure_dpi, "figure_dpi", 72, 1200)
  if (length(t$heading_sizes) != 3L) stop2("Supply three heading_sizes.")
  for (v in t$heading_sizes) number(v, "heading size", 6, 48)
  if (!is.list(t$arm_colours) || (length(t$arm_colours) && is.null(names(t$arm_colours))))
    stop2("Use treatment IDs as keys in arm_colours.")
  for (v in c(t$palette, t$arm_colours, list(t$heading_colour))) {
    if (!is.character(v) || length(v) != 1L || !grepl("^#[[:xdigit:]]{6}$", v))
      stop2("Use quoted six-digit hex colours in ", file, ".")
  }
  m <- t$margins
  for (k in names(m)) number(m[[k]], k, 0, 100)
  if (!is.character(t$paper) || length(t$paper) != 1 || !tolower(t$paper) %in% c("a4", "letter"))
    stop2("Use A4 or letter for paper.")
  t$page_mm <- if (tolower(t$paper) == "a4") c(210, 297) else c(215.9, 279.4)
  if (m$header >= m$top || m$footer >= m$bottom ||
      min(t$page_mm) - max(m$left + m$right, m$top + m$bottom) < 80)
    stop2("Invalid margins. Leave room for the header, footer and at least 80 mm of text.")
  t
}

themed_study <- function(study, file) {
  if (!is_blank(study$word_template)) stop2("Choose either theme or word_template in study.yml.")
  t <- read_page_theme(file)
  study$paper <- t$paper
  study$font <- t$font
  attr(study, "page_theme") <- t
  study
}

page_theme <- function(study = the$study) attr(study, "page_theme", exact = TRUE)

# Word measures page dimensions in twentieths of a point and font sizes in half points.
apply_page_theme <- function(dir, t) {
  part <- function(name) file.path(dir, "word", paste0(name, ".xml"))
  set <- function(node, key, value) {
    xml2::xml_set_attr(node, paste0("w:", key), as.character(value), ns = NS)
  }
  doc <- xml2::read_xml(part("document"))
  margins <- find_one(doc, "//w:sectPr/w:pgMar")
  for (k in names(t$margins)) set(margins, k, round(t$margins[[k]] * 1440 / 25.4))
  xml2::write_xml(doc, part("document"), options = "as_xml")
  styles <- xml2::read_xml(part("styles"))
  style <- function(id) find_one(styles, paste0("//w:style[@w:styleId='", id, "']"))
  resize <- function(id, size) {
    set(find_all(style(id), "w:rPr/w:sz | w:rPr/w:szCs"), "val", round(2 * size))
  }
  resize("Normal", t$body_size)
  set(find_one(style("Normal"), "w:pPr/w:spacing"), "line", round(t$line_spacing * 240))
  set(find_one(style("BodyText"), "w:pPr/w:spacing"), "after", round(t$space_after * 20))
  ids <- c("Heading1", "Heading2", "Heading3", "Heading1Unnumbered", "Heading2Unnumbered", "AppendixHeading")
  for (i in seq_along(ids)) {
    resize(ids[i], t$heading_sizes[[c(1, 2, 3, 1, 2, 1)[i]]])
    set(find_one(style(ids[i]), "w:rPr/w:color"), "val", substring(t$heading_colour, 2))
  }
  width <- round((t$page_mm[1] - t$margins$left - t$margins$right) * 1440 / 25.4)
  set(find_all(styles, "//w:tab[@w:pos='9350']"), "pos", width - 10)
  set(find_all(styles, "//w:framePr[@w:w='9360']"), "w", width)
  xml2::write_xml(styles, part("styles"), options = "as_xml")
}

#' Render a standalone R Markdown report without study metadata
#'
#' Use the clinical teal page layout or pass a complete theme file from
#' [use_allergy_report()]. For an existing institutional document supply
#' only \code{reference_docx}. Its original Word styles are retained.
#' No trial front matter, study checks or analysis setup is inserted.
#' @param theme The built-in \code{"clinical_teal"} or a YAML file.
#' @param reference_docx Optional Word reference for officedown.
#' @param ... Other options for [officedown::rdocx_document()].
#' @return An R Markdown output format.
#' @export
report_document <- function(theme = "clinical_teal", reference_docx = NULL, ...) {
  if (!is.null(reference_docx)) {
    if (!missing(theme)) stop2("Choose either theme or reference_docx.")
    return(officedown::rdocx_document(reference_docx = reference_docx, ...))
  }
  s <- themed_study(list(), theme)
  dir <- tempfile("standalone-")
  on.exit(unlink(dir, recursive = TRUE))
  unpack_reference(s, dir)
  # No study or version fields on standalone pages.
  for (f in list.files(file.path(dir, "word"), "^(header|footer)[0-9]+\\.xml$", full.names = TRUE)) {
    x <- xml2::read_xml(f)
    xml2::xml_remove(xml2::xml_children(xml2::xml_root(x)))
    xml2::xml_add_child(xml2::xml_root(x), wml("<w:p/>"))
    xml2::write_xml(x, f, options = "as_xml")
  }
  ref <- tempfile(fileext = ".docx")
  officer::pack_folder(dir, ref)
  fmt <- officedown::rdocx_document(reference_docx = ref, ...)
  fmt$knitr$opts_chunk <- utils::modifyList(fmt$knitr$opts_chunk %||% list(),
    list(fig.width = page_width(study = s), dpi = page_theme(s)$figure_dpi))
  # Officedown otherwise creates A4 sections even when the theme uses Letter.
  finish <- fmt$post_processor
  fmt$post_processor <- function(metadata, input_file, output_file, clean, verbose) {
    out <- finish(metadata, input_file, output_file, clean, verbose)
    stage <- tempfile("standalone-sections-")
    on.exit(unlink(stage, recursive = TRUE))
    officer::unpack_folder(out, stage)
    body <- file.path(stage, "word", "document.xml")
    doc <- xml2::read_xml(body)
    tidy_sections(doc, page_width("landscape", s))
    xml2::write_xml(doc, body, options = "as_xml")
    officer::pack_folder(stage, out)
    out
  }
  fmt
}
