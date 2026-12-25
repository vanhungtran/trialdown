#' Colours of a trial document
#'
#' `style:` in `study.yml` selects the palette. Headings, table headers, header
#' and footer lines and figures all follow it.
#'
#' @param style `"navy"`, `"teal"` or `"grey"`; default: the style of the
#'   current study.
#' @return A named list of hex colours: `main` (table headers, headings 2 and
#'   3), `dark` (heading 1, labels), `line`, `label` (label cells), `zebra` and
#'   `accent`.
#' @export
#' @examples
#' trial_palette("teal")
trial_palette <- function(style = NULL) {
  if (is.null(style) && !is.null(page_theme())) return(page_theme()$palette)
  style <- style %||% the$study$style %||% "navy"
  palettes <- list(
    navy = list(main = "#1A4A78", dark = "#16324F", line = "#D9E4F0",
                label = "#E8EFF6", zebra = "#F4F8FB", accent = "#A66B00"),
    teal = list(main = "#1A7F8E", dark = "#0F4A54", line = "#D3E5E8",
                label = "#E3F0F2", zebra = "#F5FAFB", accent = "#B4540A"),
    grey = list(main = "#4A4A4A", dark = "#222222", line = "#DCDCDC",
                label = "#EDEDED", zebra = "#F8F8F8", accent = "#7A5C00")
  )
  if (!style %in% names(palettes)) {
    stop2("Unknown style '", style, "'; use ", paste(names(palettes), collapse = ", "), ".")
  }
  palettes[[style]]
}

# Font of the text, the tables and the figures: `font:` in study.yml
trial_font <- function(study = the$study) {
  if (is_blank(study$font)) "Calibri" else as.character(study$font)[1]
}

# `paper:` in study.yml: A4, or the letter format of North America
trial_paper <- function(study = the$study) {
  if (is_blank(study$paper)) return("a4")
  paper <- tolower(as.character(study$paper)[1])
  if (!paper %in% c("a4", "letter")) stop2("Unknown paper '", study$paper, "' in study.yml; use A4 or letter.")
  paper
}

# Text width in inches of the pages set up by data-raw/make-reference.R, or of the
# user's own Word file. Letter paper is wider and shorter than A4: the margins take up
# the difference, except on a landscape page.
page_width <- function(orientation = "portrait", study = the$study) {
  if (!orientation %in% c("portrait", "landscape")) stop2("orientation is 'portrait' or 'landscape'.")
  own <- word_template(study)
  if (!is.null(own)) return(own_width(own)[[orientation]])
  t <- page_theme(study)
  if (!is.null(t)) {
    mm <- t$page_mm[if (orientation == "portrait") 1 else 2]
    return((mm - t$margins$left - t$margins$right) / 25.4)
  }
  if (orientation == "portrait") 6.5 else if (trial_paper(study) == "letter") 9.2 else 9.9
}

# The same for a Word file, which is read again only after it was changed
own_width <- function(file) {
  key <- paste(file, file.mtime(file))
  if (!identical(the$page$key, key)) {
    page <- find_one(word_part(file, "word/document.xml"), "/w:document/w:body/w:sectPr")
    size <- as.numeric(xml2::xml_attrs(find_one(page, "w:pgSz"))[c("w", "h")])
    margins <- as.numeric(xml2::xml_attrs(find_one(page, "w:pgMar"))[c("left", "right")])
    text <- (range(size) - sum(margins)) / 1440
    the$page <- if (anyNA(text)) list(key = key, portrait = 6.5, landscape = 9.9) else
      list(key = key, portrait = text[1], landscape = text[2])
  }
  the$page
}

#' Format a table for a trial document
#'
#' Turns a data frame or flextable into a Word table of the page width, with
#' repeated header rows, rows that do not break across pages, and
#' `[placeholders]` highlighted.
#'
#' @param x A data frame or a [flextable::flextable()].
#' @param type `"grid"` for a coloured header and banded rows, `"form"` for a
#'   label column without header (cover page, synopsis, contacts), `"output"`
#'   for the plain style with three rules used for study results.
#' @param widths Relative column widths. They are scaled to the page.
#' @param orientation `"portrait"` or `"landscape"`.
#' @param size Font size in points.
#' @return A flextable.
#' @export
#' @examples
#' trial_ft(data.frame(Visit = 1:2, Day = c("1", "8")), widths = c(1, 3))
trial_ft <- function(x, type = c("grid", "form", "output"), widths = NULL,
                     orientation = "portrait", size = NULL) {
  type <- match.arg(type)
  pal <- trial_palette()
  if (!inherits(x, "flextable")) x <- flextable::flextable(as.data.frame(x))
  size <- size %||% page_theme()$table_size %||% switch(type, grid = 9.5, form = 10, output = 9)
  n_row <- flextable::nrow_part(x, "body")
  n_col <- length(x$col_keys)
  rule <- function(color, width) officer::fp_border(color = color, width = width)

  x <- flextable::border_remove(x)
  x <- flextable::font(x, fontname = trial_font(), part = "all")
  x <- flextable::fontsize(x, size = size, part = "all")
  x <- flextable::color(x, color = "#1F2937", part = "all")
  x <- flextable::valign(x, valign = if (type == "output") "center" else "top", part = "body")
  x <- flextable::padding(x, padding.top = 3, padding.bottom = 3,
                          padding.left = 5, padding.right = 5, part = "all")
  x <- flextable::line_spacing(x, space = 1, part = "all")
  x <- flextable::align(x, align = "left", part = "all")

  if (type == "form") {
    x <- flextable::delete_part(x, part = "header")
    x <- flextable::bg(x, j = 1, bg = pal$label, part = "body")
    x <- flextable::bold(x, j = 1, part = "body")
    x <- flextable::color(x, j = 1, color = pal$dark, part = "body")
    x <- flextable::hline(x, border = rule(pal$line, 0.75), part = "body")
    x <- flextable::hline_top(x, border = rule(pal$main, 1.25), part = "body")
    x <- flextable::hline_bottom(x, border = rule(pal$main, 1.25), part = "body")
  }
  if (type == "grid") {
    x <- flextable::bg(x, bg = pal$main, part = "header")
    x <- flextable::color(x, color = "#FFFFFF", part = "header")
    x <- flextable::bold(x, part = "header")
    x <- flextable::valign(x, valign = "center", part = "header")
    if (n_row > 1) {
      x <- flextable::bg(x, i = seq(2, n_row, by = 2), bg = pal$zebra, part = "body")
    }
    if (n_row > 0) {
      x <- flextable::hline(x, border = rule(pal$line, 0.75), part = "body")
      x <- flextable::hline_bottom(x, border = rule(pal$main, 1.25), part = "body")
    }
  }
  if (type == "output") {
    x <- flextable::bold(x, part = "header")
    x <- flextable::valign(x, valign = "bottom", part = "header")
    x <- flextable::hline_top(x, border = rule(pal$dark, 1.25), part = "header")
    x <- flextable::hline_bottom(x, border = rule(pal$dark, 0.75), part = "header")
    x <- flextable::hline_bottom(x, border = rule(pal$dark, 1.25), part = "body")
    x <- flextable::padding(x, padding.top = 1.5, padding.bottom = 1.5, part = "body")
  }

  pad <- page_theme()$table_padding
  if (!is.null(pad)) x <- flextable::padding(x, padding.top = pad, padding.bottom = pad, part = "all")
  widths <- widths %||% rep(1, n_col)
  if (length(widths) != n_col) stop2("widths needs ", n_col, " values, not ", length(widths), ".")
  x <- flextable::width(x, width = widths / sum(widths) * page_width(orientation))
  x <- flextable::set_table_properties(
    x, layout = "fixed", align = "left",
    opts_word = list(split = FALSE, keep_with_next = FALSE, repeat_headers = TRUE)
  )
  x <- highlight_placeholders(x)
  # A short table stays on one page; a long one breaks neither after its first
  # nor before its last row
  if (type != "form" && n_row > 1) {
    i <- if (n_row <= 14) seq_len(n_row - 1) else c(1, n_row - 1)
    x <- flextable::keep_with_next(x, i = i, value = TRUE, part = "body")
  }
  if (type != "form" && flextable::nrow_part(x, "header") > 0) {
    x <- flextable::keep_with_next(x, value = TRUE, part = "header")
  }
  x
}

highlight_placeholders <- function(x) {
  # The printed text, since the labels of a header are not in its data set
  d <- flextable::information_data_chunk(x)
  d <- d[has_placeholder(d$txt), ]
  for (k in split(d, paste(d$.part, d$.col_id))) {
    at <- list(x, i = unique(k$.row_id), j = as.character(k$.col_id[1]), part = as.character(k$.part[1]))
    x <- do.call(flextable::highlight, c(at, color = "#FFF59D"))
    if (at$part == "header") {
      # White text of a dark header could not be read on yellow
      at[[1]] <- x
      x <- do.call(flextable::color, c(at, color = "#1F2937"))
    }
  }
  x
}
