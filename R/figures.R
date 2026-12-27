# Arm colours. The five hues were checked for lightness, chroma, contrast on
# white (all above 3:1) and separation under colour-vision deficiency (worst
# adjacent pair 11.7 in OKLab x 100, target 8). In a grey print some of them look
# the same, so shapes and line types repeat the coding. Doses are ordered and get
# one hue from light to dark (the lightest has a contrast of 3.1:1 on white, since
# it also draws thin lines), with placebo in orange.
arm_hues <- c("#1F66B0", "#E0691C", "#009681", "#7D52C9", "#C23B5E")
dose_hues <- c("#4F96E3", "#2B70C2", "#174C8C", "#0A2850")
arm_shapes <- c(21, 24, 22, 23, 25)
arm_lines <- c("solid", "42", "12", "6212", "82")

# One look for all figures. Text in points: axes, legends, labels and numbers as the
# text of the tables, notes and the text in boxes as the notes of the tables, and small
# marks. Lines in mm. side: free space at the left and at the right, in points.
look <- list(ink = "#1F2937", soft = "#374151", rule = "#6B7280", grid = "#E5E7EB",
             text = 9, note = 8, small = 7, data = 0.7, thin = 0.35, side = c(3, 6))

#' Colours and shapes of the arms
#'
#' An arm keeps its colour in every figure of a trial, also when another arm is
#' left out. A dose escalation uses one hue from light to dark for the doses and
#' a second hue for the control.
#'
#' @inheritParams cover_page
#' @return A named character vector of colours, or numeric vector of point
#'   shapes, with the arm labels as names.
#' @export
#' @examples
#' read_study(example_study())
#' arm_colours()
arm_colours <- function(study = current_study()) {
  arms <- arm_labels(study)
  if (is_external_control(study)) arms <- c(arms, unname(external_labels(study)["External"]))
  if (identical(study$design, "dose_escalation")) {
    control <- arms == control_arm(study)
    out <- character(length(arms))
    out[control] <- arm_hues[2]
    out[!control] <- grDevices::colorRampPalette(dose_hues)(sum(!control))
  } else {
    if (length(arms) > length(arm_hues)) {
      stop2("There are colours for ", length(arm_hues), " arms, and the trial has ",
            length(arms), ". Split the figure, or set colours yourself.")
    }
    out <- arm_hues[seq_along(arms)]
  }
  colours <- page_theme(study)$arm_colours
  matched <- intersect(arm_ids(study), names(colours))
  if (length(matched)) out[match(matched, arm_ids(study))] <- unlist(colours[matched])
  setNames(out, arms)
}

#' @rdname arm_colours
#' @export
arm_symbols <- function(study = current_study()) {
  arms <- arm_labels(study)
  if (is_external_control(study)) arms <- c(arms, unname(external_labels(study)["External"]))
  setNames(rep(arm_shapes, length.out = length(arms)), arms)
}

# Line types of the arms, the same in every figure with lines
arm_dashes <- function(study) {
  arms <- arm_labels(study)
  if (is_external_control(study)) arms <- c(arms, unname(external_labels(study)["External"]))
  setNames(rep(arm_lines, length.out = length(arms)), arms)
}

# The font of the figures: that of the text, or a free one with the same widths, if this
# computer has it. Else "", the standard font of the graphics device. A font set with
# ggplot2::update_geom_defaults("text", list(family = ...)) goes first.
figure_font <- function() {
  own <- ggplot2::GeomText$default_aes$family
  wanted <- if (is.character(own) && nzchar(own)) own else trial_font()
  twin <- c(Calibri = "Carlito", Cambria = "Caladea", Arial = "Liberation Sans", "Times New Roman" = "Liberation Serif")
  wanted <- c(wanted, unname(twin[names(twin) == wanted]))
  here <- tryCatch(systemfonts::system_fonts()$family, error = function(e) character())
  family <- wanted[tolower(wanted) %in% tolower(here)]
  if (!length(family)) return("")
  register_font(family[1])
  family[1]
}

# png() on Windows and pdf() draw only the fonts of their own lists. pdf() cannot embed an
# installed font, so there the name stands for Helvetica.
register_font <- function(family) {
  for (list_of in c("windowsFonts", "pdfFonts")) {
    fonts <- get0(list_of, asNamespace("grDevices"), mode = "function")
    if (is.null(fonts) || family %in% names(fonts())) next
    do.call(fonts, setNames(list(if (list_of == "windowsFonts") family else fonts("Helvetica")[[1]]), family))
  }
}

# Width of the figure in inches: that of the chunk while a document is rendered
figure_width <- function() {
  w <- if (isTRUE(getOption("knitr.in.progress"))) knitr::opts_current$get("fig.width")
  if (is.numeric(w) && length(w)) w[1] else 6.4
}

# The highest figure that leaves room for its caption: a figure that is wider than the text
# of an upright page stands on a landscape page
most_height <- function() if (figure_width() > 7) 5.4 else 8.2

# Width of texts in inches; of several lines the longest counts. The devices round each
# letter to whole pixels, which makes text up to 4% wider than the font says.
text_width <- function(x, size = look$text, bold = FALSE) {
  lines <- strsplit(as.character(x), "\n", fixed = TRUE)
  flat <- as.character(unlist(lines))
  if (!length(flat)) return(numeric(length(lines)))
  w <- tryCatch(
    systemfonts::string_width(flat, figure_font(), weight = if (bold) "bold" else "normal", size = size, res = 1000) / 1000,
    error = function(e) 0.6 * nchar(flat) * size / 72
  )
  of <- factor(rep(seq_along(lines), lengths(lines)), seq_along(lines))
  vapply(split(1.04 * w, of), function(v) max(0, v), 0, USE.NAMES = FALSE)
}

# Break texts into lines of at most width inches. even: lines of about the same length.
# hang: stands before the second and later lines of a text.
wrap <- function(x, width, size = look$note, bold = FALSE, even = FALSE, hang = "") {
  space <- text_width("a a", size, bold) - text_width("aa", size, bold)
  under <- text_width(hang, size, bold)
  one <- function(line) {
    words <- keep_numbers(strsplit(trimws(line), "[ \t]+")[[1]])
    if (!length(words)) return("")
    parts <- lapply(words, cut_word, width - under, size, bold)
    first <- unlist(lapply(parts, function(p) seq_along(p) == 1))
    word <- unlist(parts)
    w <- text_width(word, size, bold)
    row <- line_breaks(w, ifelse(first, space, 0), width, under)
    if (even) for (share in seq(0.95, 0.4, -0.05)) {
      tighter <- line_breaks(w, ifelse(first, space, 0), share * width, under)
      if (max(tighter) > max(row)) break
      row <- tighter
    }
    lines <- vapply(split(paste0(ifelse(first, " ", ""), word), row), paste, "", collapse = "")
    paste(sub("^ ", "", lines), collapse = paste0("\n", hang))
  }
  vapply(strsplit(as.character(x), "\n", fixed = TRUE),
         function(lines) paste(vapply(lines, one, ""), collapse = "\n"), "", USE.NAMES = FALSE)
}

# A number stays on the line of the word after it, as in 100 mg or 12 weeks
keep_numbers <- function(words) {
  out <- character(0)
  i <- 1L
  while (i <= length(words)) {
    join <- i < length(words) && grepl("^[0-9]+([.,][0-9]+)?$", words[i])
    out <- c(out, if (join) paste(words[i], words[i + 1]) else words[i])
    i <- i + if (join) 2L else 1L
  }
  out
}

# The line on which each word stands. gap: space before a word within a line; under: space
# before the second and later lines.
line_breaks <- function(w, gap, width, under = 0) {
  row <- integer(length(w))
  n <- 1L
  at <- start <- 0
  for (i in seq_along(w)) {
    if (at > start && at + gap[i] + w[i] > width) {
      n <- n + 1L
      at <- start <- under
    }
    at <- at + (if (at > start) gap[i] else 0) + w[i]
    row[i] <- n
  }
  row
}

# A word that is longer than the line is cut after a hyphen or slash, or anywhere
cut_word <- function(word, width, size, bold) {
  if (text_width(word, size, bold) <= width) return(word)
  parts <- regmatches(word, gregexpr("[^-/]+[-/]*|[-/]+", word))[[1]]
  unlist(lapply(parts, function(p) {
    letters <- strsplit(p, "", fixed = TRUE)[[1]]
    row <- line_breaks(text_width(letters, size, bold), rep(0, length(letters)), width)
    vapply(split(letters, row), paste, "", collapse = "")
  }), use.names = FALSE)
}

lines_of <- function(x) lengths(strsplit(x, "\n", fixed = TRUE))

#' ggplot2 theme for trial documents
#'
#' White ground, thin horizontal grid lines, legend above the plot, notes below it.
#' The text has the font of the document (`font:` in `study.yml`, Calibri if nothing
#' is set). A computer without this font takes its standard font.
#'
#' @section Change the look of a figure:
#' Every `fig_` function returns a ggplot. Add to it what should be different:
#' `+ labs()` for titles, axis titles and the note (`caption`), `+ theme()` for text,
#' lines and legend, `+ scale_colour_manual()` and the other scales for colours and axes.
#' ggplot2 then says that a scale is replaced, which is what you want. Another font for
#' all figures goes into `font:` in `study.yml`; only text and labels inside the plots
#' take the font set with `ggplot2::update_geom_defaults("text", list(family = "Arial"))`,
#' and the theme follows it. To change all figures of a document, write a function that
#' adds your changes and call it around each figure.
#'
#' Notes, labels and legends are broken into lines for the font and for the width of the
#' chunk (`fig.width`, 6.4 inches in the templates). After a change to a larger text give
#' the chunk a `fig.height` of its own.
#'
#' @param base_size Text size in points. Axes, legend and labels have 0.9 of it, notes 0.8.
#' @param base_family Font; the default is the font of the document, if it is installed.
#' @return A ggplot2 theme.
#' @export
#' @examples
#' library(ggplot2)
#' ggplot(mtcars, aes(wt, mpg)) + geom_point() + theme_trial()
#'
#' # Change a figure of the package
#' read_study(example_study())
#' fig_profile() +
#'   labs(y = "Mean change in the EASI") +
#'   scale_colour_manual(values = c("black", "grey50")) +
#'   scale_fill_manual(values = c("black", "grey50")) +
#'   theme(legend.position = "bottom", panel.grid.major.y = element_blank())
theme_trial <- function(base_size = 10, base_family = figure_font()) {
  size <- function(points) ggplot2::rel(points / 10)
  pt <- function(x) ggplot2::unit(x, "pt")
  ggplot2::theme_minimal(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = look$ink),
      axis.text = ggplot2::element_text(colour = look$soft, size = size(look$text)),
      axis.title = ggplot2::element_text(size = size(look$text)),
      axis.title.x = ggplot2::element_text(margin = ggplot2::margin(t = 4)),
      axis.title.y = ggplot2::element_text(margin = ggplot2::margin(r = 5)),
      axis.line.x = ggplot2::element_line(colour = look$rule, linewidth = look$thin),
      axis.ticks.x = ggplot2::element_line(colour = look$rule, linewidth = look$thin),
      axis.ticks.length = pt(2.5),
      panel.grid.major.y = ggplot2::element_line(colour = look$grid, linewidth = look$thin),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      panel.spacing.x = pt(16),
      strip.text = ggplot2::element_text(face = "bold", hjust = 0, size = size(look$text),
                                         margin = ggplot2::margin(4, 0, 4, 0)),
      strip.clip = "off",
      plot.title = ggplot2::element_text(face = "bold", size = size(10), margin = ggplot2::margin(b = 5)),
      plot.title.position = "plot",
      plot.subtitle = ggplot2::element_text(colour = look$soft, size = size(look$text), margin = ggplot2::margin(b = 5)),
      plot.caption = ggplot2::element_text(colour = look$soft, size = size(look$note), hjust = 0, lineheight = 1,
                                           margin = ggplot2::margin(t = 6)),
      plot.caption.position = "plot",
      legend.position = "top",
      legend.justification = "left",
      legend.location = "plot",
      legend.title = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(size = size(look$text)),
      legend.margin = ggplot2::margin(0, 0, 0, 0),
      legend.box.spacing = pt(6),
      legend.key.height = pt(12),
      legend.key.spacing.x = pt(10),
      legend.key.spacing.y = pt(2),
      plot.margin = ggplot2::margin(4, look$side[2], 4, look$side[1])
    )
}

scale_arms <- function(study, arms) {
  list(
    ggplot2::scale_colour_manual(values = arm_colours(study)[arms], drop = FALSE),
    ggplot2::scale_fill_manual(values = arm_colours(study)[arms], drop = FALSE),
    ggplot2::scale_shape_manual(values = arm_symbols(study)[arms], drop = FALSE),
    ggplot2::scale_linetype_manual(values = arm_dashes(study)[arms], drop = FALSE)
  )
}

# What a reader has to know about the numbers: invented for a shell, or
# simulated by example_trial_data()
data_note <- function(shell = FALSE, drawn = TRUE) {
  if (shell) paste0("Shell: ", if (drawn) "the values drawn are invented, ", "XX stands for a number.") else
    if (isTRUE(the$simulated)) "Simulated data." else NULL
}

# Labels of an axis with numbers, with a true minus as in the tables. A shell prints XX,
# apart from the reference line. A logarithmic axis has 0.1 and 10, not 0.1 and 10.0.
axis_numbers <- function(shell = FALSE, keep = 0, log = FALSE) {
  function(b) {
    each <- log || shell
    text <- if (each) vapply(b, format, "", trim = TRUE, scientific = FALSE) else format(b, trim = TRUE)
    if (shell) text[!b %in% keep] <- "XX"
    ifelse(is.na(b), "", minus(text))
  }
}

# How a number with so many decimals looks in a shell
xx <- function(digits) paste0("XX", if (digits > 0) paste0(".", strrep("X", digits)))

# Ticks for times: the planned times if their labels have room, else steps such as 6, 12
# or 24. inches: length of the axis.
time_ticks <- function(times, inches) {
  t <- sort(unique(times))
  if (length(t) < 3) return(t)
  w <- text_width(axis_numbers(log = TRUE)(t)) + 0.08
  apart <- diff(t) / diff(range(t)) * inches
  if (all(apart >= (head(w, -1) + tail(w, -1)) / 2)) return(t)
  by <- time_step(diff(range(t)), max(3, floor(inches / 0.42)))
  # The axis begins a little before the first time, often at 0
  seq(ceiling((min(t) - 0.05 * diff(range(t))) / by) * by, max(t), by)
}

time_step <- function(longest, most = 9) {
  steps <- c(0.1, 0.25, 0.5, 1, 2, 3, 6, 12, 24, 60, 120, 240, 360, 600, 1200, 2400, 6000)
  steps <- steps[steps >= 1 | longest < 2]
  c(steps[longest / steps <= most], ceiling(longest / most))[1]
}

# A legend above the plot in as many rows as it needs. key: width of a key in points.
legend_rows <- function(labels, key) {
  w <- text_width(labels) + (key + 5.5) / 72
  room <- figure_width() - sum(look$side) / 72
  for (rows in seq_along(w)) {
    across <- ceiling(length(w) / rows)
    columns <- tapply(w, (seq_along(w) - 1) %% across, max)
    if (sum(columns) + (across - 1) * 10 / 72 <= room) break
  }
  rows
}
legend_in <- function(rows, scales) {
  guide <- ggplot2::guide_legend(nrow = rows, byrow = TRUE)
  do.call(ggplot2::guides, setNames(rep(list(guide), length(scales)), scales))
}

# Text at a place of the plot, moved by dx and dy points. So it keeps its distance to an
# axis or to the edge of a panel at any size of the figure and on any device. With arrow
# each text gets an arrow on the side where it ends.
GeomPlaced <- ggplot2::ggproto("GeomPlaced", ggplot2::GeomText,
  default_aes = ggplot2::aes(colour = look$ink, size = look$text / ggplot2::.pt, angle = 0, hjust = 0, vjust = 0,
                             alpha = NA, family = "", fontface = 1, lineheight = 0.9, dx = 0, dy = 0),
  extra_params = c("na.rm", "arrow"),
  draw_panel = function(data, panel_params, coord, na.rm = FALSE, arrow = FALSE) {
    pt <- function(x) grid::unit(x, "pt")
    data <- coord$transform(data, panel_params)
    x <- grid::unit(as.numeric(data$x), "native") + pt(data$dx)
    y <- grid::unit(as.numeric(data$y), "native") + pt(data$dy)
    points <- data$size * ggplot2::.pt
    text <- grid::textGrob(data$label, x, y, hjust = data$hjust, vjust = data$vjust,
                           gp = grid::gpar(col = data$colour, fontsize = points, fontfamily = data$family,
                                           fontface = data$fontface, lineheight = data$lineheight))
    if (!arrow) return(text)
    away <- ifelse(data$hjust > 0.5, -1, 1)
    end <- 72 * text_width(data$label, points[1]) + 8
    level <- y - pt(0.33 * points)
    grid::grobTree(text, grid::segmentsGrob(x + pt(away * end), level, x + pt(away * (end + 13)), level,
                                            arrow = grid::arrow(length = pt(4), type = "closed"),
                                            gp = grid::gpar(col = data$colour, fill = data$colour)))
  }
)
place_text <- function(data, mapping, ...) {
  ggplot2::layer(geom = GeomPlaced, stat = "identity", position = "identity", data = data, mapping = mapping,
                 inherit.aes = FALSE, show.legend = FALSE, params = list(family = figure_font(), ...))
}

# Numbers under the axis, one row per arm, with the names of the arms beside them.
# d: columns at, arm and text; labels: lines of the labels at the axis; ticks: labels of
# the vertical axis. Returns layers, and their height in points.
rows_below <- function(d, head, xlab, ylab, ticks, labels = 1) {
  line <- 0.9 * 1.2 * look$text
  high <- function(title, gap) if (is.null(title)) 0 else gap + line * lines_of(title)
  under <- high(xlab, 4)
  beside <- high(ylab, 5)
  names <- strsplit(wrap(levels(d$arm), 1.7, look$text), "\n", fixed = TRUE)
  top <- 4.5 + line * labels + under + 9 + 0.7 * look$text
  base <- top + 13.5 + cumsum(c(0, 11 * lengths(names) + 2))
  side <- data.frame(at = I(rep(0, 1 + sum(lengths(names)))), text = c(head, unlist(names)),
                     down = c(top, unlist(Map(function(b, n) b + 11 * (seq_len(n) - 1), base[seq_along(names)], lengths(names)))))
  d$down <- base[as.integer(d$arm)]
  text <- function(data, ...) place_text(data, ggplot2::aes(x = .data$at, y = -Inf, label = .data$text, dy = -.data$down), ...)
  # The room is a margin of the axis text. The titles of the axes stand in it and add
  # nothing, so that a figure without them is not cut.
  depth <- base[length(base)] - top + 9
  down <- depth + under
  wide <- max(beside, 72 * (max(text_width(side$text)) - max(text_width(ticks)) / 1.04))
  list(
    layers = list(
      text(side, hjust = 1, dx = -5),
      text(d, hjust = 0.5),
      ggplot2::theme(
        axis.text.x.bottom = ggplot2::element_text(margin = ggplot2::margin(t = 2, b = down)),
        axis.title.x = ggplot2::element_text(margin = ggplot2::margin(t = 4 - down, b = down - under)),
        axis.text.y.left = ggplot2::element_text(margin = ggplot2::margin(r = 5, l = wide)),
        axis.title.y = ggplot2::element_text(margin = ggplot2::margin(r = 5 - wide, l = wide - beside))
      )
    ),
    depth = depth
  )
}

# Last step of each figure: the notes, the mark of a shell and the height that suits it.
# panels: height of all panels in inches. The rest counts what stands above and below
# them: rows of the legend, titles of panels, lines of the labels at the axis and of its
# title, and other parts in points. numbers: "drawn", "printed" as in the flow, or "none"
# as in the design of the trial, which has no data.
finish <- function(p, notes, shell, panels, legend = 0, strips = 0, labels = 1, xlab = 1, other = 0, numbers = "drawn") {
  if (numbers != "none") notes <- c(notes, data_note(shell, numbers == "drawn"))
  caption <- if (length(notes)) paste(wrap(notes, figure_width() - sum(look$side) / 72), collapse = "\n")
  p <- p + ggplot2::labs(caption = caption)
  if (shell) p <- p + shell_mark()
  line <- 1.08 * look$text
  points <- 8 + (if (shell) 14 else 0) + (if (legend > 0) 14 * legend + 4 else 0) + strips * (line + 7) +
    (if (labels > 0) 4 + line * labels else 0) + (if (xlab > 0) 4 + line * xlab else 0) + other +
    (if (length(notes)) 4 + 1.2 * look$note * lines_of(caption) else 0)
  attr(p, "fig_height") <- min(panels + points / 72, most_height())
  p
}

shell_mark <- function() {
  list(ggplot2::labs(title = "SHELL"),
       ggplot2::theme(plot.title = ggplot2::element_text(colour = trial_palette()$accent, face = "bold", size = look$text,
                                                         family = figure_font(), hjust = 0, margin = ggplot2::margin(b = 5))))
}

#' Mean profile over time by arm
#'
#' Means with error bars per visit or time point. Without data it draws the
#' shell for the analysis plan and says so in the figure.
#'
#' @param data Data frame with one row per participant and time point, or `NULL`
#'   for the shell.
#' @param value,time,arm Names of the columns with the value, the time point and
#'   the treatment. A numeric `time` gives a continuous axis; a factor or
#'   character gives one step per level.
#' @param error `"sd"`, `"se"` or `"ci"` (95% confidence interval of the mean), or `"none"`,
#'   for example if clusters were randomised: a standard error or an interval that ignores
#'   the clusters is too small.
#' @param percent Are the values 0 and 1, for no and yes? The figure then shows percentages,
#'   and `error = "ci"` gives exact confidence intervals (Clopper and Pearson).
#' @param xlab,ylab Axis titles.
#' @param zero Draw a line at zero? Useful for change from baseline.
#' @param visits Time points drawn in the shell.
#' @param increase Should the shell show an increase, for an endpoint that rises
#'   when the treatment works? By default it does for percentages, and in a non-inferiority
#'   trial whose margin says that a high value is good.
#' @param higher_better Should the shell show the treated arms above the control?
#'   It follows `increase` unless stated. With `increase = TRUE` and
#'   `higher_better = FALSE` the values rise in all arms and most in the control,
#'   as symptoms do in a challenge trial.
#' @param n Print the number of participants with a value under each time point, one row
#'   per arm?
#' @inheritParams cover_page
#' @return A ggplot. [fig_height()] gives the height that suits it.
#' @export
#' @examples
#' read_study(example_study())
#' fig_profile(ylab = "Change from baseline")
#' fig_profile(ylab = "Change from baseline", n = TRUE)
fig_profile <- function(data = NULL, value = "CHG", time = "AVISIT", arm = "TRTP",
                        error = c("ci", "se", "sd", "none"), xlab = "Visit", ylab = "Mean",
                        zero = TRUE, visits = c("Baseline", "Visit 2", "Visit 3", "Visit 4", "Visit 5"),
                        increase = percent || (is_noninferiority(study) && high_is_good(study)),
                        higher_better = increase, n = FALSE, percent = FALSE,
                        study = current_study()) {
  error <- match.arg(error)
  shell <- is.null(data)
  arms <- arm_labels(study)
  if (shell) {
    s <- expand.grid(time = factor(visits, unique(visits)), arm = factor(arms, arms))
    k <- as.integer(s$time) - 1
    # The control changes least, or most if the change is unwanted
    control <- control_arm(study)
    place <- match(as.character(s$arm), c(setdiff(arms, control), control))
    rank <- if (increase == higher_better) length(arms) - place else place - 1
    s$mean <- (if (increase) 1 else -1) * (1 + 0.6 * rank) * (1 - exp(-0.6 * k))
    half <- if (error == "none") 0 else ifelse(k == 0, 0, 0.28)
    s$low <- s$mean - half
    s$high <- s$mean + half
    s$n <- "XX"
  } else {
    need(data, c(value, time, arm))
    d <- data.frame(value = data[[value]], time = data[[time]], arm = as_arm(data[[arm]], study))
    d <- d[!is.na(d$value) & !is.na(d$arm), ]
    if (percent && !all(d$value %in% 0:1)) stop2("With percent = TRUE the values in ", value, " are 0 (no) and 1 (yes).")
    s <- aggregate(value ~ time + arm, d, function(v) {
      m <- length(v)
      if (percent && error == "ci") return(100 * c(mean(v), stats::binom.test(sum(v), m)$conf.int, m / 100))
      if (percent) v <- 100 * v
      half <- if (m > 1) switch(error, none = 0, sd = sd(v), se = sd(v) / sqrt(m), ci = qt(0.975, m - 1) * sd(v) / sqrt(m)) else 0
      c(mean(v), mean(v) - half, mean(v) + half, m)
    })
    s <- data.frame(s[c("time", "arm")], mean = s$value[, 1], low = s$value[, 2], high = s$value[, 3],
                    n = as.character(round(s$value[, 4])))
    if (is.character(s$time)) s$time <- factor(s$time, unique(as.character(data[[time]])))
  }
  arms <- arms[arms %in% as.character(s$arm)]
  s$arm <- factor(as.character(s$arm), arms)
  numeric_time <- is.numeric(s$time)
  # Neighbours stand side by side, so that error bars do not cover each other
  dodge <- ggplot2::position_dodge(width = length(arms) * if (numeric_time) diff(range(s$time)) / 90 else 0.11)
  bars <- switch(error, ci = if (percent) "Error bars: exact 95% confidence interval." else "Error bars: 95% confidence interval of the mean.",
                 se = "Error bars: standard error of the mean.", sd = "Error bars: standard deviation.")
  if (!is.null(ylab)) ylab <- wrap(ylab, 2.6, look$text, even = TRUE)
  inches <- figure_width() - 0.75
  ticks <- if (numeric_time) time_ticks(s$time, inches)
  visit <- function(x) wrap(x, inches / nlevels(s$time) - 0.08, look$text)
  labels <- if (numeric_time) 1 else max(lines_of(visit(levels(droplevels(s$time)))))
  rows <- if (length(arms) > 1) legend_rows(arms, 26) else 0

  p <- ggplot2::ggplot(s, ggplot2::aes(.data$time, .data$mean, colour = .data$arm, fill = .data$arm,
                                       shape = .data$arm, linetype = .data$arm, group = .data$arm))
  if (zero) p <- p + ggplot2::geom_hline(yintercept = 0, colour = look$rule, linewidth = look$thin)
  p <- p +
    ggplot2::geom_linerange(ggplot2::aes(ymin = .data$low, ymax = .data$high),
                            position = dodge, linewidth = 0.5, linetype = "solid", show.legend = FALSE) +
    ggplot2::geom_line(position = dodge, linewidth = look$data) +
    ggplot2::geom_point(position = dodge, size = 2.6, colour = "white", stroke = 0.7) +
    ggplot2::scale_y_continuous(labels = axis_numbers(shell)) +
    (if (numeric_time) ggplot2::scale_x_continuous(breaks = ticks, labels = axis_numbers(log = TRUE)) else
      ggplot2::scale_x_discrete(labels = visit)) +
    scale_arms(study, arms) +
    ggplot2::labs(x = xlab, y = ylab) +
    theme_trial() +
    ggplot2::theme(legend.key.width = ggplot2::unit(26, "pt")) +
    legend_in(max(1, rows), c("colour", "fill", "shape", "linetype"))
  if (length(arms) == 1) p <- p + ggplot2::theme(legend.position = "none")
  below <- NULL
  if (n) {
    k <- data.frame(at = s$time, arm = s$arm, text = s$n)
    if (numeric_time) k <- k[k$at %in% ticks, ]
    # The names of the arms stand beside the numbers of the vertical axis, so ask the plot for them
    numbers <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y$get_labels()
    below <- rows_below(k, "Participants", xlab, ylab, c("", numbers), labels)
    p <- p + below$layers + ggplot2::coord_cartesian(clip = "off")
  }
  finish(p, bars, shell, 2.35, legend = rows, labels = labels, xlab = length(xlab), other = below$depth %||% 0)
}

#' Profiles of single participants
#'
#' One thin line per participant, one panel per arm. With `log = TRUE` the
#' vertical axis is logarithmic, as for concentrations after a dose; zero and
#' negative values are then left out. The thick line is a mean per time point and
#' needs planned times; with the actual times use `centre = "none"`.
#'
#' @inheritParams fig_profile
#' @param id Name of the column that identifies the participant.
#' @param log Logarithmic vertical axis?
#' @param centre Add the `"mean"`, the geometric mean (`"geomean"`) or nothing
#'   (`"none"`)?
#' @param shell_times Time points drawn in the shell.
#' @return A ggplot. [fig_height()] gives the height that suits it.
#' @export
#' @examples
#' read_study(example_study("dose_escalation"))
#' fig_individual(xlab = "Hours after dose", ylab = "Concentration")
fig_individual <- function(data = NULL, value = "AVAL", time = "ATPTN", arm = "TRTP",
                           id = "USUBJID", log = FALSE, centre = c("mean", "geomean", "none"),
                           xlab = "Time", ylab = "Value",
                           shell_times = c(0.5, 1, 2, 4, 6, 8, 12, 24), study = current_study()) {
  centre <- match.arg(centre)
  shell <- is.null(data)
  arms <- arm_labels(study)
  if (shell) {
    if (identical(study$design, "dose_escalation")) arms <- setdiff(arms, control_arm(study))
    d <- expand.grid(time = shell_times, k = 1:6, arm = factor(arms, arms))
    # The values rise with the order of the arms, and a control has the lowest. Participants
    # differ in exposure and in elimination, so that the lines fan out
    control <- intersect(control_arm(study), arms)
    size <- match(as.character(d$arm), c(control, setdiff(arms, control))) * exp(0.16 * (d$k - 3.5))
    ke <- 0.12 * exp(0.11 * ((5 * d$k) %% 7 - 3.5))
    d$value <- size * (exp(-ke * d$time) - exp(-1.1 * d$time))
    d$id <- paste(d$arm, d$k)
  } else {
    need(data, c(value, time, arm, id))
    d <- data.frame(value = data[[value]], time = data[[time]],
                    arm = as_arm(data[[arm]], study), id = data[[id]])
    d <- d[!is.na(d$value) & !is.na(d$arm), ]
    arms <- arms[arms %in% as.character(d$arm)]
    d$arm <- factor(as.character(d$arm), arms)
  }
  # The mean counts every value, also those that a logarithmic axis cannot show
  m <- NULL
  if (centre != "none") {
    f <- if (centre == "mean") mean else function(v) if (all(v > 0)) exp(mean(log(v))) else NA
    m <- aggregate(value ~ time + arm, d, f)
    m <- m[!is.na(m$value) & (!log | m$value > 0), ]
  }
  dropped <- 0
  if (log) {
    dropped <- if (shell) 0 else sum(d$value <= 0)
    d <- d[d$value > 0, ]
  }
  grid <- if (length(arms) <= 3) c(1, length(arms)) else ggplot2::wrap_dims(length(arms))
  inches <- (figure_width() - 0.7) / grid[2] - 0.22
  title <- function(x) wrap(x, inches + 0.1, look$text, bold = TRUE, even = TRUE)
  p <- ggplot2::ggplot(d, ggplot2::aes(.data$time, .data$value, group = .data$id)) +
    ggplot2::geom_line(ggplot2::aes(colour = .data$arm), linewidth = 0.4, alpha = 0.7, show.legend = FALSE)
  if (!is.null(m)) {
    p <- p +
      ggplot2::geom_line(data = m, ggplot2::aes(group = .data$arm), colour = look$ink, linewidth = 1)
  }
  note <- c(
    c(mean = "Thick line: arithmetic mean.", geomean = "Thick line: geometric mean, where all values are above zero.", none = "")[[centre]],
    if (dropped > 0) paste0(dropped, " value(s) at or below zero are not shown on the logarithmic axis.")
  )
  axis <- if (log) ggplot2::scale_y_log10 else ggplot2::scale_y_continuous
  high <- if (grid[1] == 1) 2.4 else 1.35 * grid[1]
  p <- p +
    ggplot2::facet_wrap(~arm, nrow = grid[1], ncol = grid[2], labeller = ggplot2::as_labeller(title)) +
    ggplot2::scale_colour_manual(values = arm_colours(study)[arms]) +
    ggplot2::scale_x_continuous(breaks = if (is.numeric(d$time)) time_ticks(d$time, inches) else ggplot2::waiver(),
                                labels = axis_numbers(log = TRUE)) +
    axis(labels = axis_numbers(shell, log = log)) +
    ggplot2::labs(x = xlab, y = if (!is.null(ylab)) wrap(ylab, high, look$text, even = TRUE)) +
    theme_trial() +
    ggplot2::theme(panel.spacing.y = ggplot2::unit(6, "pt"))
  strips <- max(lines_of(title(arms)))
  finish(p, note[nzchar(note)], shell, high, strips = grid[1], other = grid[1] * (strips - 1) * 9.7 + 6 * (grid[1] - 1))
}

#' Estimates with confidence intervals
#'
#' Forest plot of treatment differences or ratios, for example the primary
#' estimate next to its sensitivity analyses, or one row per subgroup. The
#' numbers are printed beside the plot.
#'
#' @param data Data frame with one row per estimate, or `NULL` for the shell.
#' @param label,estimate,lower,upper Names of the columns with the row label, the
#'   estimate and the limits of its confidence interval.
#' @param group Name of a column that puts the rows into groups, each with a heading:
#'   `"arm"` if several arms are compared with the control, or a column with the factor
#'   (sex, age) of each subgroup. With one value in the column there are no headings.
#' @param ratio Are the estimates ratios? The axis is then logarithmic with the
#'   reference line at 1 instead of 0.
#' @param margin Position of a second reference line, for example a margin of
#'   non-inferiority. A shell has an invented scale, so it shows on which side the margin
#'   lies. With `NA`, for a margin that is still open, only a shell has the line. Two
#'   values give two lines, for example the limits of equivalence `c(0.8, 1.25)`.
#' @param xlab Axis title.
#' @param favours Two texts for the left and the right of the reference line, printed
#'   under the axis, for example `c("Favours Product X", "Favours vehicle")`. The figure
#'   does not know which direction is better, so nothing is printed without them.
#' @param digits Decimal places of the printed numbers.
#' @param shell_labels Row labels of the shell: the planned analyses and
#'   subgroups. A named list of labels gives one group per name, for example one
#'   per dose.
#' @param increase Should the shell show differences above the reference line?
#' @param heads Heads of the column with the labels and of the column with the numbers,
#'   or `NULL`.
#' @param percent With `ratio = TRUE`: print the ratios in percent, beside the plot,
#'   on the axis and in the note on the dashed lines, as in a study of bioequivalence.
#' @inheritParams cover_page
#' @return A ggplot. [fig_height()] gives the height that suits it.
#' @export
#' @examples
#' est <- data.frame(label = c("Primary analysis", "Per-protocol set"),
#'                   estimate = c(-4.1, -4.4), lower = c(-6.3, -6.8), upper = c(-1.9, -2.0))
#' fig_forest(est, xlab = "Difference in EASI", favours = c("Favours Product X", "Favours vehicle"))
#' fig_forest(shell_labels = list("All participants" = "Primary analysis", Sex = c("Women", "Men")))
fig_forest <- function(data = NULL, label = "label", estimate = "estimate",
                       lower = "lower", upper = "upper", group = NULL, ratio = FALSE, margin = NULL,
                       xlab = "Difference between treatments (95% CI)", favours = NULL,
                       digits = 2,
                       shell_labels = c("Primary analysis", "Sensitivity analysis", "Per-protocol set",
                                        "Subgroup 1", "Subgroup 2"),
                       increase = FALSE, heads = c("Analysis", "Estimate (95% CI)"), percent = FALSE,
                       study = current_study()) {
  shell <- is.null(data)
  if (percent && !ratio) stop2("percent is for ratios: give ratio = TRUE as well.")
  scale <- if (percent) 100 else 1
  if (shell) {
    panel <- if (is.list(shell_labels)) rep(names(shell_labels), lengths(shell_labels))
    shell_labels <- unlist(shell_labels, use.names = FALSE)
    k <- length(shell_labels)
    d <- data.frame(label = shell_labels,
                    estimate = (if (increase) -1 else 1) * rep_len(c(-1, -0.95, -1.1, -0.8, -1.2), k),
                    half = rep_len(c(0.5, 0.52, 0.58, 0.8, 0.85), k))
    # Non-inferiority: no difference, and intervals that exclude the margin
    if (!is.null(margin)) {
      side <- if (length(margin) == 2) c(-1, 1) else if (is.na(margin)) (if (ratio) 1 else -1) else sign(margin - if (ratio) 1 else 0)
      d$estimate <- rep_len(c(0, -0.08, 0.06, 0.12, -0.15), k)
    }
    d$lower <- d$estimate - d$half
    d$upper <- d$estimate + d$half
    if (ratio) d[c("estimate", "lower", "upper")] <- exp(d[c("estimate", "lower", "upper")])
    d$text <- paste0(xx(digits), " (", xx(digits), " to ", xx(digits), ")")
    d$group <- if (is.null(panel)) "" else factor(panel, unique(panel))
    group <- if (is.null(panel)) NULL else "group"
  } else {
    need(data, c(label, estimate, lower, upper, group))
    d <- data.frame(label = as.character(data[[label]]), estimate = data[[estimate]],
                    lower = data[[lower]], upper = data[[upper]])
    d$group <- if (is.null(group)) "" else factor(data[[group]], unique(data[[group]]))
    # Two estimates on one line could not be told apart
    twice <- unique(d$label[duplicated(d[c("label", "group")])])
    if (length(twice)) {
      stop2("More than one estimate for ", paste(twice, collapse = ", "),
            ". Name the column that tells them apart as group, for example \"arm\".")
    }
    f <- function(v) fmt_num(scale * v, digits)
    d$text <- minus(paste0(f(d$estimate), " (", f(d$lower), " to ", f(d$upper), ")"))
  }
  if (!is.null(favours) && length(favours) != 2) stop2("favours needs two texts, for the left and for the right.")
  if (!is.null(heads) && length(heads) != 2) stop2("heads needs two texts, for the labels and for the numbers.")
  d$row <- factor(d$label, rev(unique(d$label)))
  groups <- if (is.null(group)) "" else unique(as.character(d$group))
  panels <- length(groups)
  ref <- if (ratio) 1 else 0
  lines_at <- function(m) if (percent) fmt_num(100 * m, digits) else minus(format(m))
  note <- if (!is.null(margin) && length(margin) == 2 && (shell || !anyNA(margin))) {
    paste0("Dashed lines: ", if (anyNA(margin)) "limits of equivalence" else paste(lines_at(margin), collapse = " and "), ".")
  } else if (!is.null(margin) && length(margin) == 1 && (shell || !is.na(margin))) {
    paste0("Dashed line: ", if (is.na(margin)) "margin of non-inferiority" else lines_at(margin), ".")
  }
  if (shell && !is.null(margin)) margin <- if (ratio) exp(1.3 * side) else 1.3 * side
  if (is.null(note)) margin <- NULL
  span <- range(c(d$lower, d$upper, ref, margin), na.rm = TRUE)

  # Many rows: smaller text rather than rows that run into each other
  size <- min(look$text, max(look$small, 72 * (most_height() - 1) / nrow(d) / 1.3))
  # The columns beside the plot: labels, broken if they are long, and numbers
  indent <- if (panels > 1) "\u00a0\u00a0" else ""
  named <- function(x) paste0(indent, wrap(x, 0.36 * figure_width(), size, hang = indent))
  left <- 72 * max(text_width(named(d$label), size), if (!is.null(heads)) text_width(heads[1], bold = TRUE)) + 8
  right <- 72 * max(text_width(d$text, size), if (!is.null(heads)) text_width(heads[2], bold = TRUE)) + 4
  heading <- if (panels > 1) wrap(groups, figure_width() - right / 72 - 0.2, look$text, bold = TRUE)

  # A label with several lines needs as much room as several rows
  lines <- max(lines_of(named(d$label)))
  pitch <- size * if (lines > 1) 1.08 * lines + 0.9 else 1.95
  p <- ggplot2::ggplot(d, ggplot2::aes(.data$estimate, .data$row)) +
    ggplot2::geom_vline(xintercept = ref, colour = look$rule, linewidth = 0.45) +
    (if (!is.null(margin)) ggplot2::geom_vline(xintercept = margin, colour = look$rule, linewidth = 0.45, linetype = "42")) +
    ggplot2::geom_linerange(ggplot2::aes(xmin = .data$lower, xmax = .data$upper),
                            colour = trial_palette()$main, linewidth = look$data) +
    ggplot2::geom_point(shape = 22, size = 2.6, fill = trial_palette()$main, colour = "white", stroke = 0.6) +
    place_text(d, ggplot2::aes(x = I(1), y = .data$row, label = .data$text), dx = 4, vjust = 0.5, size = size / ggplot2::.pt) +
    place_text(d, ggplot2::aes(x = I(0), y = .data$row, label = named(.data$label)), dx = -left, vjust = 0.5, size = size / ggplot2::.pt) +
    ggplot2::scale_y_discrete(labels = function(x) rep("\u00a0", length(x))) +
    (if (ratio) ggplot2::scale_x_log10(breaks = ratio_ticks,
                                       labels = function(b) axis_numbers(shell, scale * ref, log = TRUE)(scale * b)) else
      ggplot2::scale_x_continuous(labels = axis_numbers(shell, ref))) +
    ggplot2::coord_cartesian(xlim = span, clip = "off") +
    ggplot2::labs(x = xlab, y = NULL, subtitle = if (!is.null(heads)) "") +
    theme_trial() +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_line(colour = look$grid, linewidth = look$thin),
      panel.spacing.y = ggplot2::unit(0, "pt"),
      # Room for the labels and for the heads of the columns
      axis.text.y.left = ggplot2::element_text(size = 1, margin = ggplot2::margin(r = left)),
      axis.ticks.length.y = ggplot2::unit(0, "pt"),
      plot.subtitle = ggplot2::element_text(margin = ggplot2::margin(b = 5)),
      strip.text = ggplot2::element_text(margin = ggplot2::margin(5, 0, 3, 0)),
      plot.margin = ggplot2::margin(4, right + look$side[2] - 2, 4, look$side[1])
    )
  line <- 0.9 * 1.2 * look$text
  strip <- 0
  if (panels > 1) {
    p <- p + facet_rows(max(lines_of(heading))) +
      place_text(data.frame(group = factor(groups, groups), text = heading),
                 ggplot2::aes(x = I(0), y = I(1), label = .data$text), dx = -left, dy = 5, fontface = "bold")
    strip <- 8 + 0.9 * look$text + line * (max(lines_of(heading)) - 1)
  }
  if (!is.null(heads)) {
    first <- data.frame(group = d$group[match(groups[1], as.character(d$group))], x = I(0:1), dx = c(-left, 4), text = heads)
    p <- p + place_text(first, ggplot2::aes(x = .data$x, y = I(1), label = .data$text, dx = .data$dx),
                        dy = strip + 5, fontface = "bold")
  }
  under <- 0
  if (!is.null(favours)) {
    # Room on both sides of the reference line, over the columns beside the plot too
    place <- if (ratio) log(ref / span[1]) / log(span[2] / span[1]) else (ref - span[1]) / diff(span)
    inside <- figure_width() - (left + right) / 72 - 0.15
    sides <- c(wrap(favours[1], left / 72 + inside * place - 0.4, look$text, even = TRUE),
               wrap(favours[2], right / 72 + inside * (1 - place) - 0.4, look$text, even = TRUE))
    last <- data.frame(group = d$group[match(groups[panels], as.character(d$group))], x = ref, side = c(-1, 1), text = sides)
    p <- p + place_text(last, ggplot2::aes(x = .data$x, y = I(0), label = .data$text, dx = 6 * .data$side,
                                           hjust = (1 - .data$side) / 2), vjust = 1, dy = -(4.5 + line + 4), arrow = TRUE)
    under <- 4 + line * max(lines_of(sides))
    p <- p + ggplot2::theme(axis.title.x = ggplot2::element_text(margin = ggplot2::margin(t = 4 + under)))
  }
  finish(p, note, shell, (nrow(d) + 0.2 * panels) * pitch / 72,
         other = under + panels * strip + if (is.null(heads)) 0 else 13)
}

# Groups below each other, each as high as its rows ask for, with room for so many lines
# above each of them
facet_rows <- function(lines) {
  room <- paste(rep("\u00a0", lines), collapse = "\n")
  args <- list(facets = ~group, ncol = 1, scales = "free_y",
               labeller = ggplot2::as_labeller(function(x) rep(room, length(x))))
  if ("space" %in% names(formals(ggplot2::facet_wrap))) args$space <- "free_y"
  do.call(ggplot2::facet_wrap, args)
}

# Ticks of a ratio, always with 1
ratio_ticks <- function(limits) {
  sets <- list(10^(-3:3), c(0.05, 0.1, 0.2, 0.5, 1, 2, 5, 10, 20), c(0.25, 0.5, 0.7, 1, 1.4, 2, 4),
               c(0.2, 0.3, 0.4, 0.5, 0.7, 1, 1.4, 2, 3, 4, 5),
               c(0.5, 0.6, 0.7, 0.8, 0.9, 1, 1.1, 1.25, 1.5, 1.75, 2), seq(0.8, 1.2, 0.05))
  inside <- lapply(sets, function(s) s[s >= limits[1] & s <= limits[2]])
  enough <- which(lengths(inside) >= 4)
  inside[[if (length(enough)) enough[1] else length(sets)]]
}

#' Values of single participants by arm, with a box
#'
#' For pharmacokinetic parameters by dose, or any other single value per
#' participant.
#'
#' @inheritParams fig_individual
#' @param value,arm Names of the columns with the value and the treatment.
#' @param panel Name of a column that splits the figure into panels, for example
#'   `"PARAM"`, or `NULL`.
#' @return A ggplot. [fig_height()] gives the height that suits it.
#' @export
#' @examples
#' read_study(example_study("dose_escalation"))
#' fig_box(ylab = "Cmax (ng/mL)", log = TRUE)
fig_box <- function(data = NULL, value = "AVAL", arm = "TRTP", panel = NULL, log = FALSE,
                    xlab = NULL, ylab = "Value", study = current_study()) {
  shell <- is.null(data)
  arms <- arm_labels(study)
  if (shell) {
    if (identical(study$design, "dose_escalation")) arms <- setdiff(arms, control_arm(study))
    d <- expand.grid(k = 1:8, arm = factor(arms, arms))
    d$value <- 10 * 2.2^as.integer(d$arm) * exp(0.09 * (d$k - 4.5))
    panel <- NULL
  } else {
    need(data, c(value, arm, panel))
    d <- data.frame(value = data[[value]], arm = as_arm(data[[arm]], study))
    if (!is.null(panel)) d$panel <- data[[panel]]
    d <- d[!is.na(d$value) & !is.na(d$arm), ]
    arms <- arms[arms %in% as.character(d$arm)]
    d$arm <- factor(as.character(d$arm), arms)
  }
  grid <- if (is.null(panel)) c(1, 1) else ggplot2::wrap_dims(length(unique(d$panel)))
  inches <- (figure_width() - 0.3) / grid[2] - 0.45
  title <- function(x) wrap(x, inches + 0.1, look$text, bold = TRUE, even = TRUE)
  named <- function(x) wrap(x, inches / length(arms) - 0.06, look$text)
  high <- if (grid[1] == 1) 2.2 else 1.5 * grid[1]
  axis <- if (log) ggplot2::scale_y_log10 else ggplot2::scale_y_continuous
  p <- ggplot2::ggplot(d, ggplot2::aes(.data$arm, .data$value)) +
    ggplot2::geom_boxplot(width = 0.5, outlier.shape = NA, colour = look$rule,
                          fill = "white", linewidth = 0.4) +
    ggplot2::geom_point(ggplot2::aes(fill = .data$arm), shape = 21, colour = "white", size = 2.2,
                        stroke = 0.5, show.legend = FALSE,
                        position = ggplot2::position_jitter(width = 0.12, height = 0, seed = 1)) +
    ggplot2::scale_fill_manual(values = arm_colours(study)[arms]) +
    # Long labels are broken, so that neighbours do not run into each other
    ggplot2::scale_x_discrete(labels = named) +
    axis(labels = axis_numbers(shell, log = log)) +
    ggplot2::labs(x = xlab, y = if (!is.null(ylab)) wrap(ylab, high, look$text, even = TRUE)) +
    theme_trial()
  strips <- 0
  if (!is.null(panel)) {
    p <- p + ggplot2::facet_wrap(~panel, scales = "free_y", labeller = ggplot2::as_labeller(title))
    strips <- max(lines_of(title(as.character(unique(d$panel)))))
  }
  note <- "Box: quartiles and median. Whiskers: most distant value within 1.5 interquartile ranges. Points: participants."
  finish(p, note, shell, high, strips = if (strips) grid[1] else 0, labels = max(lines_of(named(arms))),
         xlab = !is.null(xlab), other = if (strips) grid[1] * (strips - 1) * 9.7 + 5.5 * (grid[1] - 1) else 0)
}

#' Checks of a linear model
#'
#' Residuals against fitted values and against normal quantiles, side by side.
#'
#' @param fit A model with [stats::residuals()] and [stats::fitted()], for
#'   example from [stats::lm()] or [nlme::lme()]. For a mixed model these are the
#'   residuals within participants.
#' @return A ggplot. [fig_height()] gives the height that suits it.
#' @export
#' @examples
#' fig_residuals(lm(mpg ~ wt, data = mtcars))
fig_residuals <- function(fit) {
  r <- as.numeric(stats::residuals(fit))
  f <- as.numeric(stats::fitted(fit))
  ok <- is.finite(r) & is.finite(f)
  r <- r[ok]
  f <- f[ok]
  panels <- c("Residuals against fitted values", "Residuals against normal quantiles")
  z <- stats::qnorm(stats::ppoints(length(r)))[rank(r, ties.method = "first")]
  d <- data.frame(panel = factor(rep(panels, each = length(r)), panels), x = c(f, z), y = c(r, r))
  # The line through the quartiles, as in stats::qqline()
  slope <- diff(stats::quantile(r, c(0.25, 0.75))) / diff(stats::qnorm(c(0.25, 0.75)))
  line <- data.frame(panel = factor(panels, panels), slope = c(0, slope),
                     intercept = c(0, stats::quantile(r, 0.25) - slope * stats::qnorm(0.25)))
  p <- ggplot2::ggplot(d, ggplot2::aes(.data$x, .data$y)) +
    ggplot2::geom_abline(data = line, ggplot2::aes(slope = .data$slope, intercept = .data$intercept),
                         colour = look$rule, linewidth = 0.45) +
    ggplot2::geom_point(shape = 21, size = 1.9, stroke = 0.3, colour = "white",
                        fill = trial_palette()$main, alpha = 0.75) +
    # The names of the panels stand under them, as titles of the two axes
    ggplot2::facet_wrap(~panel, scales = "free_x", strip.position = "bottom",
                        labeller = ggplot2::as_labeller(setNames(c("Fitted value", "Normal quantile"), panels))) +
    ggplot2::scale_x_continuous(labels = axis_numbers()) +
    ggplot2::scale_y_continuous(labels = axis_numbers()) +
    ggplot2::labs(x = NULL, y = "Residual") +
    theme_trial() +
    ggplot2::theme(strip.placement = "outside",
                   strip.text = ggplot2::element_text(face = "plain", hjust = 0.5, margin = ggplot2::margin(2, 0, 0, 0)))
  finish(p, NULL, FALSE, 2.1, strips = 1, xlab = 0)
}
