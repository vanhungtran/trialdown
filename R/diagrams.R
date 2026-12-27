# Box-and-arrow figures. Coordinates are inches: x runs from 0 to diagram_width(), and
# the height follows from the boxes.

diagram_side <- c(3, 4)
diagram_width <- function() figure_width() - sum(diagram_side) / 72

# Height of a line of text in a box
line_height <- function() 1.2 * look$note / 72

# boxes, arrows: rows of box() and line(). text: heads above the boxes. phases: names at
# the left edge, with ymin and ymax.
diagram <- function(boxes, arrows, text = NULL, phases = NULL, notes = NULL, shell = FALSE, numbers = "none") {
  segments <- function(data, ...) {
    ggplot2::geom_segment(data = data, ggplot2::aes(x = .data$x, y = .data$y, xend = .data$xend, yend = .data$yend),
                          colour = look$rule, linewidth = look$thin, ...)
  }
  words <- function(data, ...) {
    ggplot2::geom_text(data = data, ggplot2::aes(x = .data$x, y = .data$y, label = .data$label, hjust = .data$hjust), ...,
                       size = look$note / ggplot2::.pt, lineheight = 1, colour = look$ink, family = figure_font())
  }
  # The head of a box in bold above its text, both together in the middle of the box
  rows <- cbind(head = text_rows(boxes$head), label = text_rows(boxes$label))
  middle <- (boxes$ymin + boxes$ymax) / 2
  part <- function(name, y) {
    data.frame(box = seq_along(y), x = boxes$tx, y = y, label = boxes[[name]], hjust = boxes$hjust)[rows[, name] > 0, ]
  }
  p <- ggplot2::ggplot() +
    segments(arrows[!arrows$head, ]) +
    segments(arrows[arrows$head, ], arrow = ggplot2::arrow(length = ggplot2::unit(0.07, "in"), type = "closed")) +
    ggplot2::geom_rect(
      data = boxes,
      ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax, ymin = .data$ymin, ymax = .data$ymax,
                   fill = .data$fill, colour = .data$border), linewidth = look$thin
    ) +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_colour_identity()
  bands <- boxes[!is.na(boxes$band), ]
  if (nrow(bands)) {
    p <- p + ggplot2::geom_rect(
      data = bands,
      ggplot2::aes(xmin = .data$xmin, xmax = .data$xmin + 0.06, ymin = .data$ymin, ymax = .data$ymax,
                   fill = .data$band)
    )
  }
  label <- part("label", middle - rows[, "head"] * line_height() / 2)
  head <- part("head", middle + rows[, "label"] * line_height() / 2)
  if (nrow(label)) p <- p + words(label)
  if (nrow(head)) p <- p + words(head, fontface = "bold")
  edge <- range(boxes$ymin, boxes$ymax)
  if (!is.null(text)) {
    text$hjust <- 0.5
    for (face in unique(text$face)) p <- p + words(text[text$face == face, ], fontface = face)
    edge <- range(edge, text$y + text_rows(text$label) * line_height() / 2)
  }
  if (!is.null(phases)) {
    p <- p +
      ggplot2::geom_rect(data = phases, ggplot2::aes(xmin = 0, xmax = 0.24, ymin = .data$ymin, ymax = .data$ymax),
                         fill = trial_palette()$label) +
      ggplot2::geom_text(data = phases, ggplot2::aes(x = 0.12, y = (.data$ymin + .data$ymax) / 2, label = .data$label),
                         angle = 90, size = look$note / ggplot2::.pt, fontface = "bold", colour = trial_palette()$dark,
                         family = figure_font())
  }
  p <- p +
    ggplot2::coord_cartesian(xlim = c(0, diagram_width()), ylim = edge + c(-0.02, 0.02), expand = FALSE, clip = "off") +
    ggplot2::theme_void(base_size = 10, base_family = figure_font()) +
    ggplot2::theme(
      plot.caption = ggplot2::element_text(colour = look$soft, size = look$note, hjust = 0, lineheight = 1,
                                           margin = ggplot2::margin(t = 6)),
      plot.margin = ggplot2::margin(4, diagram_side[2], 4, diagram_side[1])
    )
  finish(p, notes, shell, diff(edge) + 0.04, labels = 0, xlab = 0, numbers = numbers)
}

text_rows <- function(x) ifelse(is.na(x) | !nzchar(x), 0, lines_of(x))

#' Height that suits a figure
#'
#' The figures of this package grow with their content: the number of arms, periods, rows
#' and participants, and the lines of their notes and legends. `fig_height()` gives their
#' height for the chunk option `fig.height`, so that text stays inside the boxes and rows
#' do not run into each other. In a document of a trial it is used without being asked for;
#' see [trial_setup()].
#'
#' The height is made for the width of the chunk (`fig.width`, 6.4 inches in the templates)
#' and for the font of the document as far as this computer has it.
#'
#' @param plot Figure made by a `fig_` function of this package, for example [fig_flow()],
#'   [fig_forest()] or [fig_survival()].
#' @return Height in inches, at most 8.2, which fills a page, or 5.4 for a chunk that is wider
#'   than 7 inches, which fills a landscape page.
#' @export
#' @examples
#' read_study(example_study("crossover"))
#' fig_height(fig_schema())
#' fig_height(fig_flow())
fig_height <- function(plot) {
  h <- attr(plot, "fig_height")
  if (is.null(h)) stop2("fig_height() takes figures of the fig_ functions of this package. For another plot give the height yourself.")
  round(h, 2)
}

# head: text in bold above the label
box <- function(xmin, xmax, ymid, h, label = "", head = NA_character_, fill = "#FFFFFF", border = look$rule,
                band = NA_character_, left = FALSE) {
  data.frame(xmin = xmin, xmax = xmax, ymin = ymid - h / 2, ymax = ymid + h / 2, label = label, head = head,
             fill = fill, border = border, band = band,
             tx = if (left) xmin + 0.13 else (xmin + xmax) / 2 + ifelse(is.na(band), 0, 0.03),
             hjust = if (left) 0 else 0.5)
}

line <- function(x, y, xend, yend, head = TRUE) {
  data.frame(x = x, y = y, xend = xend, yend = yend, head = head)
}

tint <- function(colour, amount = 0.88) {
  m <- grDevices::col2rgb(colour)
  grDevices::rgb(t(m + (255 - m) * amount), maxColorValue = 255)
}

# Text for a box of this width, in lines of about the same length
fit <- function(x, width, bold = FALSE) wrap(x, width - 0.2, look$note, bold, even = TRUE)

# Height of boxes with these heads and texts
box_height <- function(head, label, least = 0.42) max(least, 0.2 + line_height() * max(text_rows(head) + text_rows(label)))

# A box for an arm: a tint of its colour, and a band in the colour itself
arm_box <- function(xmin, xmax, ymid, h, label, head, colour) {
  box(xmin, xmax, ymid, h, label, head, fill = tint(colour), border = tint(colour, 0.35), band = colour)
}

# Screening at the left or follow-up at the right, beside all the arms
side_box <- function(study, key, title, xmin, xmax, y) {
  detail <- study$schema[[key]]
  label <- if (is_blank(detail)) "" else fit(detail, xmax - xmin)
  head <- fit(title, xmax - xmin, TRUE)
  box(xmin, xmax, mean(range(y)), box_height(head, label, max(0.5, diff(range(y)) * 0.6 + 0.3)), label, head)
}

random_box <- function(xmin, xmax, y) {
  box(xmin, xmax, mean(range(y)), 0.34, head = "R", fill = trial_palette()$label, border = trial_palette()$main)
}

# Lines that split from one point to the rows y, or join them. at: the x values of the
# start, of the upright line and of the end
split_lines <- function(at, y) {
  mid <- mean(range(y))
  rbind(line(at[1], mid, at[2], mid, FALSE),
        if (length(y) > 1) line(at[2], min(y), at[2], max(y), FALSE),
        line(at[2], y, at[3], y))
}
join_lines <- function(at, y) {
  mid <- mean(range(y))
  rbind(line(at[1], y, at[2], y, FALSE),
        if (length(y) > 1) line(at[2], min(y), at[2], max(y), FALSE),
        line(at[2], mid, at[3], mid))
}

# Rows of k boxes of height h, the first at the top
row_centres <- function(k, h, gap = 0.16) h / 2 + (k - seq_len(k)) * (h + gap)

# A head above the boxes
head_text <- function(x, label, y, h, face = "bold") {
  data.frame(x = x, y = max(y) + h / 2 + 0.08 + text_rows(label) * line_height() / 2, label = label, face = face)
}

treatment_head <- function(study) {
  detail <- study$schema$treatment
  first <- if (is_withdrawal(study)) "Randomised period" else "Treatment"
  paste(c(first, if (!is_blank(detail)) detail), collapse = ", ")
}

#' Design of the trial as a figure
#'
#' Draws the schema that ICH M11 asks for in section 1.2: the arms of a parallel
#' design, the sequences and periods of a cross-over design, the two allocations of
#' the treatments to the two sites of a within-person design, the steps of a dose
#' escalation, or the cohorts and stages of a single-arm trial. Labels come from
#' `arms:`, `sequences:`, `sites:`, `washout:` and `schema:` in `study.yml`, the numbers of
#' the stages from `sample_size:`.
#'
#' In `sequences:` the arms are separated by "then", as in
#' `"Product Y then Placebo"`; arm labels or arm ids can be used.
#'
#' @inheritParams cover_page
#' @return A ggplot. [fig_height()] gives the height that suits it.
#' @export
#' @examples
#' fig_schema(read_study(example_study("parallel")))
#' fig_schema(read_study(example_study("crossover")))
#' fig_schema(read_study(example_study("dose_escalation")))
#' fig_schema(read_study(example_study("single_arm")))
fig_schema <- function(study = current_study()) {
  if (is_external_control(study)) return(schema_external(study))
  switch(study$design %||% "parallel",
    crossover = schema_crossover(study),
    within_person = schema_within(study),
    dose_escalation = schema_escalation(study),
    single_arm = schema_single(study),
    diagnostic = schema_diagnostic(study),
    schema_parallel(study)
  )
}

# Trial and prespecified external-control cohorts.
schema_external <- function(study) {
  labels <- external_labels(study)
  x <- study$external_control
  n <- tryCatch(sample_size(study), error = function(e) NULL)
  trial_n <- if (!is.null(n) && !is.na(n$randomised)) n$randomised else "[number]"
  external_n <- if (!is.null(n) && !is.na(n$external_n)) n$external_n else "[number]"
  dose <- study$arms[[1]]$dose %||% "[dose and regimen]"
  treatment <- x$treatment %||% "[external-control treatment]"
  period <- x$period %||% x$source_period %||% "[period]"
  width <- diagram_width()
  left <- c(0.12, 1.42)
  middle <- c(1.92, 4.00)
  right <- c(4.62, width - 0.12)
  trial_head <- fit(labels["Trial"], diff(middle), TRUE)
  trial_label <- fit(paste(dose, paste0("n = ", trial_n), sep = "\n"), diff(middle))
  external_head <- fit(labels["External"], diff(middle), TRUE)
  external_label <- fit(paste(treatment, paste0("n = ", external_n), sep = "\n"), diff(middle))
  source_head <- fit("Trial screening", diff(left), TRUE)
  source_label <- fit(study$schema$screening %||% "[screening period]", diff(left))
  data_head <- fit("Data source", diff(left), TRUE)
  data_label <- fit(paste(x$source %||% "[data source]", period, sep = "\n"), diff(left))
  follow_head <- fit(paste(study$schema$follow_up %||% "Follow-up", "weighted comparison", sep = "\n"),
                      diff(right), TRUE)
  follow_label <- fit("Trial cohort versus external control", diff(right))
  h <- max(box_height(trial_head, trial_label), box_height(external_head, external_label),
            box_height(source_head, source_label), box_height(data_head, data_label))
  y <- row_centres(2, h, 0.28)
  follow_h <- box_height(follow_head, follow_label, diff(y) + h + 0.24)
  boxes <- rbind(
    box(left[1], left[2], y[1], h, source_label, source_head),
    box(left[1], left[2], y[2], h, data_label, data_head),
    arm_box(middle[1], middle[2], y[1], h, trial_label, trial_head, arm_colours(study)[[1]]),
    box(middle[1], middle[2], y[2], h, external_label, external_head,
        tint(arm_hues[2]), tint(arm_hues[2], 0.35)),
    box(right[1], right[2], mean(y), follow_h, follow_label, follow_head,
        tint(arm_hues[1]), tint(arm_hues[1], 0.35))
  )
  arrows <- rbind(line(left[2], y[1], middle[1], y[1]),
                  line(left[2], y[2], middle[1], y[2]),
                  join_lines(c(middle[2], (middle[2] + right[1]) / 2, right[1]), y))
  diagram(boxes, arrows,
          notes = "The external control is selected before outcomes are reviewed. Baseline covariates are harmonised at the same time zero and used for weighting.")
}# Enrolment, the index tests side by side, the reference standard and follow-up
schema_diagnostic <- function(study) {
  tests <- index_tests(study)
  labels <- if (nrow(tests)) tests$label else "[Index test]"
  k <- length(labels)
  e <- c(1.15, 1.35, 1.55, 3.05, 3.25, 3.45, 4.95, 5.15, 6.4) * diagram_width() / 6.4
  head <- fit(labels, e[4] - e[3], TRUE)
  h <- box_height(head, "", 0.42)
  y <- row_centres(k, h, 0.2)
  mid <- mean(range(y))
  ref_head <- fit("Reference standard", e[7] - e[6], TRUE)
  ref_label <- if (is_blank(study$reference_standard)) "" else fit(study$reference_standard, e[7] - e[6])
  boxes <- rbind(
    side_box(study, "screening", "Enrolment", 0, e[1], y),
    arm_box(e[3], e[4], y, h, "", head, arm_hues[seq_len(k)]),
    box(e[6], e[7], mid, box_height(ref_head, ref_label, max(0.5, diff(range(y)) * 0.6 + 0.3)), ref_label, ref_head),
    side_box(study, "follow_up", "Follow-up", e[8], e[9], y)
  )
  arrows <- rbind(split_lines(e[1:3], y), join_lines(e[4:6], y), line(e[7], mid, e[8], mid))
  note <- if (k > 1) "Each participant has all tests on the same day; the readers of each test do not know the other results." else
    "Each participant has the index test and the reference standard; the readers of each do not know the other result."
  diagram(boxes, arrows, notes = note)
}

schema_parallel <- function(study) {
  arms <- arm_labels(study)
  k <- length(arms)
  cols <- arm_colours(study)
  n <- tryCatch(sample_size(study), error = function(e) NULL)
  per_arm <- if (!is.null(n) && !is.na(n$planned)) n$planned / k else NA
  # Edges of screening, randomisation, the arms and follow-up; a randomised withdrawal has its
  # open run-in between screening and randomisation
  run <- is_withdrawal(study)
  e <- (if (run) c(0.9, 2.42, 2.72, 2.9, 3.1, 4.95, 5.12, 5.3, 6.4) else c(1.15, 1.5, 1.84, 2.05, 2.3, 4.9, 5.1, 5.3, 6.4)) *
    diagram_width() / 6.4
  wide <- e[6] - e[5]
  dose <- vapply(study$arms, function(a) as.character(a$dose %||% ""), "")
  size <- c(if (is_cluster(study) && isTRUE(n$clusters > 0)) paste(n$clusters, "clusters"),
            if (!is.na(per_arm) && per_arm == round(per_arm)) paste("n =", per_arm))
  label <- paste0(fit(dose, wide), if (length(size)) paste0("\n", paste(size, collapse = ", ")))
  label <- sub("^\n", "", label)
  head <- fit(arms, wide, TRUE)
  h <- box_height(head, label)
  y <- row_centres(k, h)
  boxes <- rbind(
    side_box(study, "screening", "Screening", 0, e[1], y),
    if (run) run_in_box(study, y),
    random_box(e[2], e[3], y),
    arm_box(e[5], e[6], y, h, label, head, unname(cols)),
    side_box(study, "follow_up", "Follow-up", e[8], e[9], y)
  )
  mid <- mean(range(y))
  arrows <- rbind(if (run) run_in_lines(e, mid) else line(e[1], mid, e[2], mid), split_lines(e[3:5], y), join_lines(e[6:8], y))
  text <- head_text(mean(e[5:6]), wrap(treatment_head(study), wide + 1, bold = TRUE), y, h)
  note <- if (is_cluster(study)) "R: randomisation of the clusters." else
    if (run) "R: randomisation of the participants who meet the criterion at the end of the run-in." else "R: randomisation."
  diagram(boxes, arrows, text, notes = note)
}

schema_crossover <- function(study) {
  arms <- arm_labels(study)
  ids <- arm_ids(study)
  cols <- arm_colours(study)
  seqs <- unlist(study$sequences) %||% paste(arms[1:2], collapse = " then ")
  steps <- lapply(strsplit(as.character(seqs), "\\s+then\\s+"), function(s) {
    s <- trimws(s)
    ifelse(s %in% ids, arms[match(s, ids)], s)
  })
  periods <- max(lengths(steps))
  k <- length(steps)
  # Edges of screening, randomisation, the periods and follow-up. More than two
  # periods need the room of the other boxes and of the word "Washout".
  few <- periods <= 2
  e <- (if (few) c(1.15, 1.5, 1.84, 2.05, 2.3, 5.1, 5.27, 5.45, 6.4) else
    c(0.9, 1.08, 1.38, 1.48, 1.66, 5.32, 5.41, 5.54, 6.4)) * diagram_width() / 6.4
  gap <- if (few) 0.6 else 0.22
  w <- (e[6] - e[5] - gap * (periods - 1)) / periods
  x0 <- e[5] + (seq_len(periods) - 1) * (w + gap)
  h <- box_height(fit(unlist(steps), w, TRUE), "", 0.36)
  y <- row_centres(k, h, 0.2)
  mid <- mean(range(y))
  boxes <- rbind(
    side_box(study, "screening", "Screening", 0, e[1], y),
    random_box(e[2], e[3], y),
    do.call(rbind, lapply(seq_len(k), function(i) {
      a <- steps[[i]]
      colour <- ifelse(a %in% arms, cols[match(a, arms)], look$rule)
      p <- seq_along(a)
      arm_box(x0[p], x0[p] + w, y[i], h, "", fit(a, w, TRUE), colour)
    })),
    side_box(study, "follow_up", "Follow-up", e[8], e[9], y)
  )
  arrows <- rbind(
    line(e[1], mid, e[2], mid),
    split_lines(e[3:5], y),
    do.call(rbind, lapply(seq_len(periods - 1), function(p) line(x0[p] + w, y, x0[p + 1], y))),
    join_lines(c(x0[periods] + w, e[7], e[8]), y)
  )
  text <- head_text(x0 + w / 2, paste("Period", seq_len(periods)), y, h)
  if (periods == 2) text <- rbind(text, head_text(x0[2] - gap / 2, "Washout", y, h, "plain"))
  diagram(boxes, arrows, text, notes = paste(c(
    "R: randomisation to a sequence.", if (!is_blank(study$washout)) paste0("Washout: ", study$washout, ".")
  ), collapse = " "))
}

# Two treatments at the same time, one on each site; the allocation is randomised
schema_within <- function(study) {
  alloc <- within_allocations(study)
  arms <- arm_labels(study)
  cols <- arm_colours(study)
  steps <- lapply(1:2, function(i) c(alloc$first[i], alloc$second[i]))
  e <- c(1.15, 1.5, 1.84, 2.05, 2.3, 5.1, 5.27, 5.45, 6.4) * diagram_width() / 6.4
  gap <- 0.12
  w <- (e[6] - e[5] - gap) / 2
  x0 <- e[5] + c(0, w + gap)
  h <- box_height(fit(arms, w, TRUE), "", 0.36)
  y <- row_centres(2, h, 0.2)
  mid <- mean(range(y))
  boxes <- rbind(
    side_box(study, "screening", "Screening", 0, e[1], y),
    random_box(e[2], e[3], y),
    do.call(rbind, lapply(1:2, function(i) {
      a <- steps[[i]]
      arm_box(x0, x0 + w, y[i], h, "", fit(a, w, TRUE), ifelse(a %in% arms, cols[match(a, arms)], look$rule))
    })),
    side_box(study, "follow_up", "Follow-up", e[8], e[9], y)
  )
  arrows <- rbind(line(e[1], mid, e[2], mid), split_lines(e[3:5], y), join_lines(c(x0[2] + w, e[7], e[8]), y))
  text <- head_text(x0 + w / 2, alloc$sites, y, h)
  diagram(boxes, arrows, text,
          notes = "R: randomisation of the treatments to the two sites. Both sites are treated at the same time.")
}

schema_escalation <- function(study) {
  control <- control_arm(study)
  arms <- setdiff(arm_labels(study), control)
  k <- length(arms)
  wide <- diagram_width()
  w <- min(1.4, wide / k * 0.78)
  gap <- if (k > 1) (wide - k * w) / (k - 1) else 0
  x0 <- (seq_len(k) - 1) * (w + gap)
  label <- fit(paste(arms, "or", in_text(control)), w)
  head <- paste("Cohort", seq_len(k))
  h <- box_height(head, label)
  y <- h / 2 + (seq_len(k) - 1) * min(h + 0.08, 3.2 / max(1, k - 1))
  boxes <- arm_box(x0, x0 + w, y, h, label, head, unname(arm_colours(study)[arms]))
  i <- seq_len(k - 1)
  half <- x0[i] + w + gap / 2
  arrows <- if (k > 1) {
    rbind(line(x0[i] + w, y[i], half, y[i], FALSE), line(half, y[i], half, y[i + 1], FALSE), line(half, y[i + 1], x0[i + 1], y[i + 1]))
  } else {
    line(0, 0, 0, 0, FALSE)
  }
  diagram(boxes, arrows, notes = "Each arrow is a safety review: the next dose is given only after it.")
}

# Cohorts below each other, with the decision after the first stage
schema_single <- function(study) {
  arms <- arm_labels(study)
  k <- length(arms)
  cols <- unname(arm_colours(study))
  n <- tryCatch(sample_size(study), error = function(e) NULL)
  two <- identical(n$type, "two_stage")
  d <- n$stages
  num <- function(x) if (is.null(d)) "[number]" else as.character(x)
  # Edges of screening, of the first and of the second stage, and of follow-up
  e <- (if (two) c(1, 1.14, 1.3, 3.05, 4.1, 5.05, 5.22, 5.4, 6.4) else c(1, 1.3, 1.6, NA, NA, 4.8, 5.1, 5.4, 6.4)) *
    diagram_width() / 6.4
  wide <- (if (two) e[4] else e[6]) - e[3]
  head <- fit(arms, wide, TRUE)
  each <- if (is.null(n)) NA else n$planned / k
  label <- if (two) paste("n =", num(d$n1)) else if (!is.na(each) && each == round(each)) paste("n =", each) else ""
  h <- box_height(head, label)
  y <- row_centres(k, h)
  boxes <- rbind(
    side_box(study, "screening", "Screening", 0, e[1], y),
    arm_box(e[3], e[3] + wide, y, h, label, head, cols),
    if (two) arm_box(e[5], e[6], y, h, paste("n =", num(d$n - d$n1)), NA_character_, cols),
    side_box(study, "follow_up", "Follow-up", e[8], e[9], y)
  )
  arrows <- rbind(split_lines(e[1:3], y), if (two) line(e[4], y, e[5], y), join_lines(e[6:8], y))
  text <- if (two) {
    rbind(head_text(c(mean(e[3:4]), mean(e[5:6])), c("Stage 1", "Stage 2"), y, h),
          head_text(mean(e[4:5]), paste0(num(d$r1 + 1), " or more\nresponses"), y, h, "plain"))
  } else {
    head_text(mean(e[c(3, 6)]), wrap(treatment_head(study), wide, bold = TRUE), y, h)
  }
  few <- if (!is.null(d) && d$r1 == 0) "Without a response" else paste("With", num(d$r1), "or fewer responses")
  diagram(boxes, arrows, text, notes = if (two) paste0(few, " recruitment ", if (k > 1) "into the cohort ",
                                                       "ends after stage 1; the participants are followed as planned."))
}

#' Participant flow
#'
#' The flow of participants through enrolment, allocation, follow-up and analysis, as
#' CONSORT 2025 asks for in items 22a and 22b: how many were assessed, randomised and
#' treated, how many did not receive the treatment or discontinued and why, and how many
#' are in each analysis set. Without data it shows the shell with `XX` for each
#' number. In a single-arm trial participants are enrolled, not randomised. If clusters
#' are randomised, their number is given for the allocation and for the first analysis set.
#'
#' @param adsl Data frame with one row per participant, or `NULL`.
#' @param arm Column with the arm (or the sequence, in a cross-over trial). It is
#'   missing for participants who were not randomised.
#' @param randomised,treated Columns with `"Y"` for participants who were
#'   randomised (in a single-arm trial: enrolled) or treated. The default for the
#'   first is `RANDFL`, or `ENRLFL` in a single-arm trial.
#' @param failure Column with the reason why a participant was not randomised.
#' @param discontinued Column with the reason for discontinuation; missing for
#'   participants who completed the trial.
#' @param sets Named character vector: columns that flag the analysis sets, with
#'   the labels to print as names.
#' @param cluster Column with the cluster of a participant, in a trial that randomises
#'   clusters.
#' @param results In a diagnostic accuracy study: the results, one row for each participant
#'   and index test with the columns `PARAMCD`, `AVALC` and `REFC` of `adeff` (see
#'   [example_trial_data()]). The diagram then has one column for each index test, as
#'   STARD 2015 asks for in item 19: the results of the test, the participants without a
#'   result of the reference standard and those in the 2 x 2 table.
#' @param run_in In a randomised withdrawal: the column with `"Y"` for the participants
#'   who started the open run-in, and the column with the reason why one of them was not
#'   randomised (by default `ENRLFL` and `RUNREAS`). The diagram then has a box for the
#'   run-in before randomisation.
#' @inheritParams cover_page
#' @return A ggplot. [fig_height()] gives the height that suits it.
#' @export
#' @examples
#' read_study(example_study())
#' fig_flow()
fig_flow <- function(adsl = NULL, arm = "TRT01P", randomised = entry(study)$flag, treated = "SAFFL",
                     failure = "SFREAS", discontinued = "DCSREAS",
                     sets = c("Full analysis set" = "FASFL", "Per-protocol set" = "PPROTFL",
                              "Safety set" = "SAFFL"),
                     cluster = if (is_cluster(study)) "CLUSTID", results = NULL,
                     run_in = if (is_withdrawal(study)) c("ENRLFL", "RUNREAS"), study = current_study()) {
  shell <- is.null(adsl)
  if (is_external_control(study)) return(flow_external(adsl, study, shell))
  # A diagnostic accuracy study: one column for each index test, from its results
  dx <- is_diagnostic(study)
  if (dx) {
    if (!shell && is.null(results)) stop2("A diagnostic accuracy study needs its results: fig_flow(adsl, results = adeff).")
    tests <- dx_columns(if (!shell) results, NULL, "PARAMCD", "PARAM", study)
    groups <- unname(tests)
    if (!shell) {
      need(adsl, randomised)
      flag <- adsl[[randomised]] %in% "Y"
    }
  } else if (shell) {
    groups <- if (identical(study$design, "crossover")) unlist(study$sequences) else
      if (is_within_person(study)) within_allocations(study)$label else NULL
    groups <- groups %||% arm_labels(study)
  } else {
    need(adsl, c(arm, randomised, cluster, run_in[1]))
    flag <- adsl[[randomised]] %in% "Y"
    found <- unique(as.character(adsl[[arm]][flag]))
    known <- c(arm_labels(study), unlist(study$sequences), if (is_within_person(study)) within_allocations(study)$label)
    groups <- c(intersect(known, found), setdiff(found, known))
  }
  k <- length(groups)
  # "(n = 12)" stays on one line, and what belongs to the line above is indented
  count <- function(text, n) paste0(text, " (n\u00a0=\u00a0", if (shell) "XX" else n, ")")
  below <- function(x) if (length(x)) paste0("\u00a0\u00a0\u00a0", x)
  reasons <- function(x) {
    if (shell) return(below(count(c("Reason 1", "Reason 2"))))
    t <- sort(table(as.character(x[!is.na(x) & nzchar(as.character(x))])), decreasing = TRUE)
    if (length(t)) below(count(names(t), as.integer(t)))
  }
  has <- function(col) !shell && col %in% names(adsl)
  yes <- function(rows, col) if (has(col)) sum(adsl[[col]][rows] %in% "Y") else "XX"

  # Edges: the phases at the left, then one column per arm
  wide <- diagram_width()
  lane <- 0.33
  gap <- if (k > 4) 0.07 else 0.12
  col_w <- (wide - lane - (k - 1) * gap) / k
  x0 <- lane + (seq_len(k) - 1) * (col_w + gap)
  centre <- (lane + wide) / 2
  as_label <- function(x, width) paste(wrap(x, width - 0.19, hang = "\u00a0\u00a0\u00a0"), collapse = "\n")

  top <- count("Assessed for eligibility", nrow(adsl))
  # A randomised withdrawal: those who did not start the open run-in, those who started it, and
  # those of them who were not randomised
  run <- length(run_in) > 0 && !dx
  first <- if (!shell) (if (run) !(adsl[[run_in[1]]] %in% "Y") else !flag)
  out <- as_label(c(count(if (run) "Did not start the run-in" else entry(study)$no, if (!shell) sum(first)),
                    if (shell || has(failure)) reasons(if (!shell) adsl[[failure]][first])), wide - centre - 0.45)
  later <- if (run) {
    left <- if (!shell) !first & !flag
    list(count("Started the open run-in", if (!shell) sum(!first)),
         as_label(c(count(entry(study)$no, if (!shell) sum(left)),
                    if (shell || has(run_in[2])) reasons(if (!shell) adsl[[run_in[2]]][left])), wide - centre - 0.45))
  }
  mid <- count(entry(study)$yes, if (!shell) sum(flag))
  per <- if (dx) flow_tests(results, tests, shell, count, below, if (!shell) sum(flag)) else lapply(groups, function(g) {
    rows <- if (!shell) flag & as.character(adsl[[arm]]) %in% g
    disc <- if (has(discontinued)) adsl[[discontinued]][rows]
    not_treated <- if (has(treated)) sum(rows) - yes(rows, treated) else 0
    clusters <- function(rows, label) if (!is.null(cluster)) count(label, if (!shell) length(unique(adsl[[cluster]][rows])))
    list(
      allocated = c(count(g, sum(rows)), clusters(rows, "Clusters"), count("Received treatment", yes(rows, treated)),
                    if (shell || not_treated > 0) count("Did not receive treatment", not_treated)),
      stopped = c(count("Discontinued", if (has(discontinued)) sum(!is.na(disc) & nzchar(as.character(disc))) else "XX"), reasons(disc)),
      analysed = c(count(names(sets), vapply(sets, function(s) as.character(yes(rows, s)), "")),
                   if (shell || has(sets[[1]])) clusters(if (!shell) rows & adsl[[sets[[1]]]] %in% "Y",
                                                         paste("Clusters in the", in_text(names(sets)[1]))))
    )
  })
  label <- lapply(c("allocated", "stopped", "analysed"), function(f) vapply(per, function(p) as_label(p[[f]], col_w), ""))

  # Heights of the six rows, with room for the name of the phase beside the last three
  phase <- if (dx) c("Enrolment", "Index tests", "Reference", "Analysis") else
    c("Enrolment", if (is_single(study)) "Treatment" else "Allocation", "Follow-up", "Analysis")
  centre_rows <- c(list(top, out), later, list(mid))
  m <- length(centre_rows)
  h <- c(rep(0.3, m), text_width(phase[2:4], look$note, bold = TRUE) + 0.1)
  h <- pmax(h, 0.15 + line_height() * vapply(c(centre_rows, label), function(x) max(lines_of(x)), 0))
  space <- c(rep(0.1, m - 1), 0.36, 0.22, 0.22)
  y <- rev(cumsum(rev(h)) + cumsum(c(0, rev(space)))) - h / 2

  tinted <- function(ymid, h, label) {
    box(centre - 1.25, centre + 1.25, ymid, h, label, fill = trial_palette()$label, border = trial_palette()$main)
  }
  cols <- if (dx) arm_hues[seq_along(groups)] else arm_colours_of(groups, study)
  row <- function(i, band = NA_character_) box(x0, x0 + col_w, y[m + i], h[m + i], label[[i]], band = band, left = TRUE)
  boxes <- rbind(tinted(y[1], h[1], top), box(centre + 0.45, wide, y[2], h[2], out, left = TRUE),
                 if (run) rbind(tinted(y[3], h[3], later[[1]]), box(centre + 0.45, wide, y[4], h[4], later[[2]], left = TRUE)),
                 tinted(y[m], h[m], mid), row(1, cols), row(2), row(3))
  xc <- x0 + col_w / 2
  split <- y[m + 1] + h[m + 1] / 2 + space[m] / 2
  down <- function(i) line(xc, y[i] - h[i] / 2, xc, y[i + 1] + h[i + 1] / 2)
  arrows <- rbind(
    line(centre, y[1] - h[1] / 2, centre, y[3] + h[3] / 2),
    line(centre, y[2], centre + 0.45, y[2]),
    if (run) rbind(line(centre, y[3] - h[3] / 2, centre, y[5] + h[5] / 2), line(centre, y[4], centre + 0.45, y[4])),
    line(centre, y[m] - h[m] / 2, centre, split, FALSE),
    line(min(xc, centre), split, max(xc, centre), split, FALSE),
    line(xc, split, xc, y[m + 1] + h[m + 1] / 2),
    down(m + 1), down(m + 2)
  )
  last <- m + 1:3
  phases <- data.frame(label = phase, ymin = y[c(m, last)] - h[c(m, last)] / 2, ymax = y[c(1, last)] + h[c(1, last)] / 2)
  diagram(boxes, arrows, phases = phases, shell = shell, numbers = "printed")
}

# The three boxes of each index test in the flow of a diagnostic accuracy study: enrolled
# participants without the test and the results of those with it, the participants without a
# result of the reference standard, and those in the 2 x 2 table
flow_tests <- function(results, tests, shell, count, below, enrolled) {
  lapply(names(tests), function(id) {
    z <- if (!shell) results[as.character(results$PARAMCD) == id, ]
    t <- if (!shell) dx_code(z$AVALC)
    r <- if (!shell) dx_code(z$REFC)
    n <- function(x) if (shell) NA else sum(x)
    known <- r %in% c("pos", "neg")
    table <- known & t %in% c("pos", "neg")
    list(allocated = c(tests[[id]],
                       below(count(c("Not done", "Positive", "Negative", "Indeterminate", "No result"),
                                   if (!shell) c(enrolled - length(t), sum(t %in% "pos"), sum(t %in% "neg"), sum(t %in% "ind"),
                                                 sum(is.na(t)))))),
         stopped = count("No result of the reference standard", n(!known)),
         analysed = c(count("In the 2 x 2 table", n(table)),
                      below(count(c("With the target condition", "Without the target condition"),
                                  if (!shell) c(sum(table & r == "pos"), sum(table & r == "neg"))))))
  })
}

arm_colours_of <- function(groups, study) {
  vapply(groups, function(g) if (g %in% arm_labels(study)) arm_colours(study)[[g]] else NA_character_, "", USE.NAMES = FALSE)
}

flow_external <- function(adsl, study, shell = is.null(adsl)) {
  if (!shell) need(adsl, c("USUBJID", "SOURCE"))
  present <- function(x) !shell && x %in% names(adsl)
  count_source <- function(source) if (shell) "XX" else sum(as.character(adsl$SOURCE) == source, na.rm = TRUE)
  count_flag <- function(source, flag) {
    if (shell || !present(flag)) return("XX")
    sum(as.character(adsl$SOURCE) == source & as.character(adsl[[flag]]) == "Y", na.rm = TRUE)
  }
  reasons <- function(source, column) {
    if (shell || !present(column)) return("Reason 1 (n = XX)\nReason 2 (n = XX)")
    rows <- as.character(adsl$SOURCE) == source
    values <- as.character(adsl[[column]][rows])
    values <- values[!is.na(values) & nzchar(values)]
    counts <- sort(table(values), decreasing = TRUE)
    if (!length(counts)) return("No reason recorded")
    paste(paste0(names(counts), " (n = ", as.integer(counts), ")"), collapse = "\n")
  }
  discontinued <- if (shell || !present("DCSREAS")) "XX" else {
    rows <- as.character(adsl$SOURCE) == "Trial" &
      (!present("ENRLFL") | as.character(adsl$ENRLFL) == "Y")
    sum(rows & !is.na(adsl$DCSREAS) & nzchar(as.character(adsl$DCSREAS)))
  }
  trial <- c(paste0("Assessed for eligibility (n = ", count_source("Trial"), ")"),
             paste0("Enrolled (n = ", count_flag("Trial", "ENRLFL"), ")"),
             paste0("Received treatment (n = ", count_flag("Trial", "SAFFL"), ")"),
             paste0("Discontinued (n = ", discontinued, ")"),
             paste0("Full analysis set (n = ", count_flag("Trial", "FASFL"), ")"),
             paste0("Safety set (n = ", count_flag("Trial", "SAFFL"), ")"))
  trial_not <- if (shell) "XX" else count_source("Trial") - count_flag("Trial", "ENRLFL")
  trial_exclusion <- paste0("n = ", trial_not, "\n", reasons("Trial", "SFREAS"))
  external <- c(paste0("Records in the source period (n = ", count_source("External"), ")"),
                paste0("Met the criteria (n = ", count_flag("External", "FASFL"), ")"),
                paste0("Full analysis set (n = ", count_flag("External", "FASFL"), ")"))
  external_not <- if (shell) "XX" else count_source("External") - count_flag("External", "FASFL")
  external_exclusion <- paste0("n = ", external_not, "\n", reasons("External", "EXCLREAS"))
  width <- diagram_width()
  gap <- 0.12
  side_width <- 1.15
  main_width <- (width - 0.4 - 2 * side_width - 3 * gap) / 2
  trial_main <- c(0.2, 0.2 + main_width)
  trial_side <- c(trial_main[2] + gap, trial_main[2] + gap + side_width)
  external_main <- c(trial_side[2] + gap, trial_side[2] + gap + main_width)
  external_side <- c(external_main[2] + gap, external_main[2] + gap + side_width)
  stack <- function(labels, xmin, xmax, top = 4.4) {
    hs <- vapply(labels, function(z) box_height(NA_character_, fit(z, xmax - xmin)), 0.42)
    y <- numeric(length(labels))
    current <- top
    for (i in seq_along(labels)) {
      y[i] <- current - hs[i] / 2
      current <- y[i] - hs[i] / 2 - 0.15
    }
    list(boxes = do.call(rbind, lapply(seq_along(labels), function(i) {
      box(xmin, xmax, y[i], hs[i], fit(labels[i], xmax - xmin))
    })), y = y, h = hs)
  }
  trial_stack <- stack(trial, trial_main[1], trial_main[2])
  external_stack <- stack(external, external_main[1], external_main[2])
  trial_exclusion_h <- box_height(fit("Not enrolled", side_width, TRUE), fit(trial_exclusion, side_width))
  external_exclusion_h <- box_height(fit("Excluded", side_width, TRUE), fit(external_exclusion, side_width))
  exclusion_trial <- box(trial_side[1], trial_side[2], trial_stack$y[1], trial_exclusion_h,
                         fit(trial_exclusion, side_width), fit("Not enrolled", side_width, TRUE))
  exclusion_external <- box(external_side[1], external_side[2], external_stack$y[1], external_exclusion_h,
                            fit(external_exclusion, side_width), fit("Excluded", side_width, TRUE))
  boxes <- rbind(trial_stack$boxes, exclusion_trial, external_stack$boxes, exclusion_external)
  arrows <- rbind(
    do.call(rbind, lapply(seq_len(length(trial) - 1), function(i) {
      line(mean(trial_main), trial_stack$y[i] - trial_stack$h[i] / 2,
           mean(trial_main), trial_stack$y[i + 1] + trial_stack$h[i + 1] / 2)
    })),
    do.call(rbind, lapply(seq_len(length(external) - 1), function(i) {
      line(mean(external_main), external_stack$y[i] - external_stack$h[i] / 2,
           mean(external_main), external_stack$y[i + 1] + external_stack$h[i + 1] / 2)
    })),
    line(trial_main[2], trial_stack$y[1], trial_side[1], trial_stack$y[1], FALSE),
    line(external_main[2], external_stack$y[1], external_side[1], external_stack$y[1], FALSE)
  )
  heads <- rbind(head_text(mean(trial_main), external_labels(study)["Trial"], max(trial_stack$y),
                           max(trial_stack$h)),
                 head_text(mean(external_main), external_labels(study)["External"], max(external_stack$y),
                           max(external_stack$h)))
  diagram(boxes, arrows, text = heads,
          notes = "The trial and external-control cohorts are selected before outcomes are reviewed. Baseline covariates are harmonised at time zero and used for weighting.",
          shell = shell, numbers = "printed")
}
