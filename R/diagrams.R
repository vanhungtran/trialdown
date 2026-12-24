# Box-and-arrow figures. Coordinates are inches on a 6.4 inch wide figure.

diagram <- function(boxes, arrows, text = NULL, size = 8, height = NULL, caption = NULL) {
  pt <- size / ggplot2::.pt
  p <- ggplot2::ggplot() +
    ggplot2::geom_segment(
      data = arrows[!arrows$head, ],
      ggplot2::aes(x = .data$x, y = .data$y, xend = .data$xend, yend = .data$yend),
      colour = "#6B7280", linewidth = 0.4
    ) +
    ggplot2::geom_segment(
      data = arrows[arrows$head, ],
      ggplot2::aes(x = .data$x, y = .data$y, xend = .data$xend, yend = .data$yend),
      colour = "#6B7280", linewidth = 0.4,
      arrow = ggplot2::arrow(length = ggplot2::unit(0.07, "in"), type = "closed")
    ) +
    ggplot2::geom_rect(
      data = boxes,
      ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax, ymin = .data$ymin, ymax = .data$ymax,
                   fill = .data$fill, colour = .data$border), linewidth = 0.4
    ) +
    ggplot2::geom_text(
      data = boxes,
      ggplot2::aes(x = .data$tx, y = (.data$ymin + .data$ymax) / 2, label = .data$label, hjust = .data$hjust),
      size = pt, lineheight = 1, colour = "#1F2937"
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
  if (!is.null(text)) {
    p <- p + ggplot2::geom_text(
      data = text,
      ggplot2::aes(x = .data$x, y = .data$y, label = .data$label, fontface = .data$face),
      size = pt, lineheight = 1, colour = "#1F2937"
    )
  }
  if (!is.null(caption)) caption <- wrap(caption, 115)
  p <- p +
    ggplot2::coord_cartesian(xlim = c(0, 6.4), ylim = height, expand = FALSE, clip = "off") +
    ggplot2::labs(caption = caption) +
    ggplot2::theme_void(base_size = 10) +
    ggplot2::theme(
      plot.caption = ggplot2::element_text(colour = "#4B5563", size = 8, hjust = 0,
                                           margin = ggplot2::margin(t = 5)),
      plot.margin = ggplot2::margin(4, 4, 4, 4)
    )
  # Margins of 8 points, a gap of 5, and the lines of the caption
  below <- if (is.null(caption)) 0 else 5 + 9.6 * lines_of(caption)
  attr(p, "fig_height") <- diff(height) + (8 + below) / 72
  p
}

#' Height that suits a figure
#'
#' The design, the participant flow, the forest plot and the figures of tumour
#' response and survival grow with the number of arms, periods, rows and
#' participants. `fig_height()` gives their height for the chunk
#' option `fig.height`, so that the text stays inside the boxes and rows do not
#' run into each other.
#'
#' @param plot Figure made by [fig_schema()], [fig_flow()], [fig_forest()],
#'   [fig_survival()], [fig_waterfall()] or [fig_swimmer()].
#' @return Height in inches for a figure 6.4 inches wide, at most 8.2.
#' @export
#' @examples
#' read_study(example_study("crossover"))
#' fig_height(fig_schema())
#' fig_height(fig_flow())
fig_height <- function(plot) {
  h <- attr(plot, "fig_height")
  if (is.null(h)) stop2("fig_height() takes figures of fig_schema(), fig_flow(), fig_forest(), fig_survival(), fig_waterfall() and fig_swimmer().")
  round(min(h, 8.2), 2)
}

box <- function(xmin, xmax, ymid, h, label, fill = "#FFFFFF", border = "#9CA3AF",
                band = NA_character_, left = FALSE) {
  data.frame(xmin = xmin, xmax = xmax, ymin = ymid - h / 2, ymax = ymid + h / 2, label = label,
             fill = fill, border = border, band = band,
             tx = if (left) xmin + 0.08 else (xmin + xmax) / 2 + ifelse(is.na(band), 0, 0.03),
             hjust = if (left) 0 else 0.5)
}

line <- function(x, y, xend, yend, head = TRUE) {
  data.frame(x = x, y = y, xend = xend, yend = yend, head = head)
}

# Lines of at most width characters; strwrap() makes them one shorter
wrap <- function(x, width) {
  vapply(x, function(s) paste(strwrap(s, width + 1), collapse = "\n"), "", USE.NAMES = FALSE)
}

# Characters that fit into a box of this width in inches
fits <- function(width, size = 8) floor((width - 0.12) * 72 / (size * 0.52))

lines_of <- function(x) lengths(strsplit(x, "\n", fixed = TRUE))

tint <- function(colour, amount = 0.88) {
  m <- grDevices::col2rgb(colour)
  grDevices::rgb(t(m + (255 - m) * amount), maxColorValue = 255)
}

#' Design of the trial as a figure
#'
#' Draws the schema that ICH M11 asks for in section 1.2: the arms of a parallel
#' design, the sequences and periods of a cross-over design, the steps of a dose
#' escalation, or the cohorts and stages of a single-arm trial. Labels come from
#' `arms:`, `sequences:`, `washout:` and `schema:` in `study.yml`, the numbers of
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
  switch(study$design %||% "parallel",
    crossover = schema_crossover(study),
    dose_escalation = schema_escalation(study),
    single_arm = schema_single(study),
    schema_parallel(study)
  )
}

schema_label <- function(study, key, title, width) {
  detail <- study$schema[[key]]
  paste(c(title, if (!is_blank(detail)) wrap(detail, fits(width))), collapse = "\n")
}

schema_parallel <- function(study) {
  arms <- arm_labels(study)
  k <- length(arms)
  cols <- arm_colours(study)
  n <- tryCatch(sample_size(study), error = function(e) NULL)
  per_arm <- if (!is.null(n) && !is.na(n$planned)) n$planned / k else NA
  dose <- vapply(study$arms, function(a) as.character(a$dose %||% ""), "")
  label <- paste0(wrap(arms, fits(2.6)), ifelse(nzchar(dose), paste0("\n", wrap(dose, fits(2.6))), ""),
                  if (!is.na(per_arm) && per_arm == round(per_arm)) paste0("\nn = ", per_arm) else "")
  h <- max(0.56, 0.2 + 0.12 * max(lines_of(label)))
  y <- 0.14 + h / 2 + (k - seq_len(k)) * (h + 0.16)
  mid <- mean(range(y))
  side <- max(0.6, diff(range(y)) * 0.6 + 0.3)
  boxes <- rbind(
    box(0, 1.15, mid, side, schema_label(study, "screening", "Screening", 1.15)),
    box(1.5, 1.86, mid, 0.36, "R", fill = trial_palette()$label, border = trial_palette()$main),
    do.call(rbind, lapply(seq_len(k), function(i) {
      box(2.3, 4.9, y[i], h, label[i], fill = tint(cols[[i]]), border = tint(cols[[i]], 0.6), band = cols[[i]])
    })),
    box(5.3, 6.4, mid, side, schema_label(study, "follow_up", "Follow-up", 1.1))
  )
  arrows <- rbind(
    line(1.15, mid, 1.5, mid),
    line(1.86, mid, 2.06, mid, FALSE),
    if (k > 1) line(2.06, min(y), 2.06, max(y), FALSE),
    line(rep(2.06, k), y, rep(2.3, k), y),
    line(rep(4.9, k), y, rep(5.08, k), y, FALSE),
    if (k > 1) line(5.08, min(y), 5.08, max(y), FALSE),
    line(5.08, mid, 5.3, mid)
  )
  top <- max(y) + h / 2 + 0.26
  detail <- study$schema$treatment
  text <- data.frame(x = 3.6, y = top - 0.08, face = "bold",
                     label = paste(c("Treatment", if (!is_blank(detail)) detail), collapse = ", "))
  diagram(boxes, arrows, text, height = c(0, top + 0.05), caption = "R: randomisation.")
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
  # Edges of screening, randomisation, periods and follow-up. More than two
  # periods need the room of the other boxes and of the word "Washout".
  few <- periods <= 2
  e <- if (few) c(1.15, 1.5, 1.86, 2.06, 2.3, 5.2, 5.32, 5.45) else
    c(0.9, 1.08, 1.38, 1.48, 1.66, 5.32, 5.41, 5.54)
  left <- e[5]
  right <- e[6]
  gap <- if (few) 0.5 else 0.22
  w <- (right - left - gap * (periods - 1)) / periods
  x0 <- left + (seq_len(periods) - 1) * (w + gap)
  h <- max(0.4, 0.16 + 0.12 * max(lines_of(wrap(unlist(steps), fits(w)))))
  y <- 0.17 + h / 2 + (k - seq_len(k)) * (h + 0.22)
  mid <- mean(range(y))
  side <- max(0.6, diff(range(y)) * 0.6 + 0.3)
  boxes <- rbind(
    box(0, e[1], mid, side, schema_label(study, "screening", "Screening", e[1])),
    box(e[2], e[3], mid, 0.36, "R", fill = trial_palette()$label, border = trial_palette()$main),
    do.call(rbind, lapply(seq_len(k), function(i) {
      do.call(rbind, lapply(seq_along(steps[[i]]), function(p) {
        a <- steps[[i]][p]
        col <- if (a %in% arms) cols[[a]] else "#6B7280"
        box(x0[p], x0[p] + w, y[i], h, wrap(a, fits(w)), fill = tint(col), border = tint(col, 0.6), band = col)
      }))
    })),
    box(e[8], 6.4, mid, side, schema_label(study, "follow_up", "Follow-up", 6.4 - e[8]))
  )
  arrows <- rbind(
    line(e[1], mid, e[2], mid),
    line(e[3], mid, e[4], mid, FALSE),
    if (k > 1) line(e[4], min(y), e[4], max(y), FALSE),
    line(rep(e[4], k), y, rep(left, k), y),
    do.call(rbind, lapply(seq_len(periods - 1), function(p) line(rep(x0[p] + w, k), y, rep(x0[p + 1], k), y))),
    line(rep(right, k), y, rep(e[7], k), y, FALSE),
    if (k > 1) line(e[7], min(y), e[7], max(y), FALSE),
    line(e[7], mid, e[8], mid)
  )
  top <- max(y) + h / 2 + 0.3
  text <- data.frame(x = x0 + w / 2, y = top - 0.1, label = paste("Period", seq_len(periods)), face = "bold")
  if (periods == 2) {
    text <- rbind(text, data.frame(x = x0[-1] - gap / 2, y = top - 0.1, label = "Washout", face = "plain"))
  }
  wash <- if (is_blank(study$washout)) NULL else paste0("Washout: ", study$washout, ".")
  diagram(boxes, arrows, text, height = c(0, top + 0.05),
          caption = paste(c("R: randomisation to a sequence.", wash), collapse = " "))
}

schema_escalation <- function(study) {
  control <- control_arm(study)
  arms <- setdiff(arm_labels(study), control)
  k <- length(arms)
  cols <- arm_colours(study)
  w <- min(1.35, 6.4 / k * 0.78)
  gap <- if (k > 1) (6.4 - k * w) / (k - 1) else 0
  x0 <- (seq_len(k) - 1) * (w + gap)
  control <- in_text(control)
  label <- paste0("Cohort ", seq_len(k), "\n", wrap(paste(arms, "or", control), fits(w)))
  h <- max(0.42, 0.18 + 0.12 * max(lines_of(label)))
  y <- 0.09 + h / 2 + (seq_len(k) - 1) * min(h + 0.08, 3.2 / max(1, k - 1))
  boxes <- do.call(rbind, lapply(seq_len(k), function(i) {
    box(x0[i], x0[i] + w, y[i], h, label[i],
        fill = tint(cols[[arms[i]]]), border = tint(cols[[arms[i]]], 0.6), band = cols[[arms[i]]])
  }))
  arrows <- if (k > 1) {
    i <- seq_len(k - 1)
    rbind(
      line(x0[i] + w, y[i], x0[i] + w + gap / 2, y[i], FALSE),
      line(x0[i] + w + gap / 2, y[i], x0[i] + w + gap / 2, y[i + 1], FALSE),
      line(x0[i] + w + gap / 2, y[i + 1], x0[i + 1], y[i + 1])
    )
  } else {
    line(0, 0, 0, 0, FALSE)
  }
  diagram(boxes, arrows, height = c(0, max(y) + h / 2 + 0.14),
          caption = "Each arrow is a safety review: the next dose is given only after it.")
}

# Cohorts below each other, with the decision after the first stage
schema_single <- function(study) {
  arms <- arm_labels(study)
  k <- length(arms)
  cols <- arm_colours(study)
  n <- tryCatch(sample_size(study), error = function(e) NULL)
  two <- identical(n$type, "two_stage")
  d <- n$stages
  num <- function(x) if (is.null(d)) "[number]" else as.character(x)
  # Edges of the first stage and of the second
  e <- if (two) c(1.3, 3.05, 4.1, 5.05) else c(1.6, 4.8)
  label <- wrap(arms, fits(e[2] - e[1]))
  if (two) label <- paste0(label, "\nn = ", num(d$n1))
  h <- max(0.46, 0.2 + 0.12 * max(lines_of(label)))
  y <- 0.14 + h / 2 + (k - seq_len(k)) * (h + 0.16)
  mid <- mean(range(y))
  side <- max(0.6, diff(range(y)) * 0.6 + 0.3)
  row <- function(from, to, text) {
    do.call(rbind, lapply(seq_len(k), function(i) {
      box(from, to, y[i], h, text[i], fill = tint(cols[[i]]), border = tint(cols[[i]], 0.6), band = cols[[i]])
    }))
  }
  right <- if (two) e[4] else e[2]
  boxes <- rbind(
    box(0, 1, mid, side, schema_label(study, "screening", "Screening", 1)),
    row(e[1], e[2], label),
    if (two) row(e[3], e[4], rep(paste0("n = ", num(d$n - d$n1)), k)),
    box(5.4, 6.4, mid, side, schema_label(study, "follow_up", "Follow-up", 1))
  )
  arrows <- rbind(
    line(1, mid, if (k > 1) 1.14 else e[1], mid, k == 1),
    if (k > 1) rbind(line(1.14, min(y), 1.14, max(y), FALSE), line(rep(1.14, k), y, rep(e[1], k), y)),
    if (two) line(rep(e[2], k), y, rep(e[3], k), y),
    line(rep(right, k), y, rep(5.2, k), y, FALSE),
    if (k > 1) line(5.2, min(y), 5.2, max(y), FALSE),
    line(5.2, mid, 5.4, mid)
  )
  top <- max(y) + h / 2 + if (two) 0.36 else 0.26
  text <- if (two) {
    data.frame(x = c(mean(e[1:2]), mean(e[2:3]), mean(e[3:4])), y = top - c(0.12, 0.15, 0.12),
               label = c("Stage 1", paste0(num(d$r1 + 1), " or more\nresponses"), "Stage 2"),
               face = c("bold", "plain", "bold"))
  } else {
    detail <- study$schema$treatment
    data.frame(x = mean(e), y = top - 0.08, face = "bold",
               label = paste(c("Treatment", if (!is_blank(detail)) detail), collapse = ", "))
  }
  few <- if (!is.null(d) && d$r1 == 0) "Without a response" else paste("With", num(d$r1), "or fewer responses")
  diagram(boxes, arrows, text, height = c(0, top + 0.05),
          caption = if (two) paste0(few, " recruitment ", if (k > 1) "into the cohort ", "ends after stage 1; ",
                                    "the participants are followed as planned."))
}

#' Participant flow
#'
#' The flow of participants from assessment to analysis, as CONSORT 2025 asks for
#' in items 22a and 22b. Without data it shows the layout with `XX` for each
#' number. In a single-arm trial participants are enrolled, not randomised.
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
                     study = current_study()) {
  shell <- is.null(adsl)
  if (shell) {
    groups <- if (identical(study$design, "crossover")) unlist(study$sequences) else NULL
    groups <- groups %||% arm_labels(study)
  } else {
    need(adsl, c(arm, randomised))
    flag <- adsl[[randomised]] %in% "Y"
    found <- unique(as.character(adsl[[arm]][flag]))
    known <- c(arm_labels(study), unlist(study$sequences))
    groups <- c(intersect(known, found), setdiff(found, known))
  }
  k <- length(groups)
  size <- if (k <= 3) 8 else if (k == 4) 7 else 6.3
  col_w <- 6.4 / k
  chars <- fits(col_w - 0.18, size)
  num <- function(x) if (shell) "XX" else as.character(x)
  reasons <- function(x) {
    if (shell) return(c("Reason 1 (n\u00a0=\u00a0XX)", "Reason 2 (n\u00a0=\u00a0XX)"))
    t <- sort(table(as.character(x[!is.na(x) & nzchar(as.character(x))])), decreasing = TRUE)
    if (length(t)) paste0(names(t), " (n\u00a0=\u00a0", as.integer(t), ")") else character()
  }
  has <- function(col) !shell && col %in% names(adsl)
  count_y <- function(rows, col) if (has(col)) sum(adsl[[col]][rows] %in% "Y") else "XX"

  top <- c(paste0("Assessed for eligibility (n\u00a0=\u00a0", num(if (!shell) nrow(adsl)), ")"))
  out <- c(paste0(entry(study)$no, " (n\u00a0=\u00a0", num(if (!shell) sum(!flag)), ")"),
           if (shell || has(failure)) reasons(if (!shell) adsl[[failure]][!flag]))
  mid <- paste0(entry(study)$yes, " (n\u00a0=\u00a0", num(if (!shell) sum(flag)), ")")

  per <- lapply(groups, function(g) {
    rows <- if (shell) NULL else flag & as.character(adsl[[arm]]) %in% g
    n <- num(sum(rows))
    disc <- if (has(discontinued)) adsl[[discontinued]][rows] else NULL
    n_disc <- if (shell) "XX" else sum(!is.na(disc) & nzchar(as.character(disc)))
    list(
      allocated = c(paste0(g, " (n\u00a0=\u00a0", n, ")"),
                    paste0("Received treatment (n\u00a0=\u00a0", count_y(rows, treated), ")")),
      stopped = c(paste0("Discontinued (n\u00a0=\u00a0", n_disc, ")"), reasons(disc)),
      analysed = paste0(names(sets), " (n\u00a0=\u00a0", vapply(sets, function(s) as.character(count_y(rows, s)), ""), ")")
    )
  })
  as_label <- function(x, width) paste(wrap(x, width), collapse = "\n")
  lab <- lapply(c("allocated", "stopped", "analysed"), function(f) {
    vapply(per, function(p) as_label(p[[f]], chars), "")
  })
  lh <- size * 1.28 / 72
  pad <- 0.17
  h_of <- function(v) max(lines_of(v)) * lh + pad
  out_label <- as_label(out, 46)
  hs <- c(lines_of(top) * lh + pad, lines_of(out_label) * lh + pad, lines_of(mid) * lh + pad,
          h_of(lab[[1]]), h_of(lab[[2]]), h_of(lab[[3]]))
  gap <- 0.24
  # y centres from the bottom row upwards
  y6 <- hs[6] / 2
  y5 <- y6 + hs[6] / 2 + gap + hs[5] / 2
  y4 <- y5 + hs[5] / 2 + gap + hs[4] / 2
  y3 <- y4 + hs[4] / 2 + gap + 0.08 + hs[3] / 2
  y2 <- y3 + hs[3] / 2 + 0.12 + hs[2] / 2
  y1 <- y2 + hs[2] / 2 + 0.12 + hs[1] / 2
  xc <- (seq_len(k) - 0.5) * col_w
  half <- col_w / 2 - 0.07
  cols <- vapply(groups, function(g) {
    if (g %in% arm_labels(study)) arm_colours(study)[[g]] else NA_character_
  }, "")
  row <- function(y, h, label, band = NA_character_) {
    do.call(rbind, lapply(seq_len(k), function(i) {
      box(xc[i] - half, xc[i] + half, y, h, label[i], left = TRUE,
          band = if (length(band) == 1) band else band[i])
    }))
  }
  boxes <- rbind(
    box(1.9, 4.5, y1, hs[1], top, fill = trial_palette()$label, border = trial_palette()$main),
    box(3.65, 6.4, y2, hs[2], out_label, left = TRUE),
    box(1.9, 4.5, y3, hs[3], mid, fill = trial_palette()$label, border = trial_palette()$main),
    transform(row(y4, hs[4], lab[[1]], cols), tx = xc - half + 0.13),
    row(y5, hs[5], lab[[2]]),
    row(y6, hs[6], lab[[3]])
  )
  split <- y4 + hs[4] / 2 + (gap + 0.08) / 2
  arrows <- rbind(
    line(3.2, y1 - hs[1] / 2, 3.2, y3 + hs[3] / 2),
    line(3.2, y2, 3.65, y2),
    line(3.2, y3 - hs[3] / 2, 3.2, split, FALSE),
    line(min(xc, 3.2), split, max(xc, 3.2), split, FALSE),
    line(xc, rep(split, k), xc, rep(y4 + hs[4] / 2, k)),
    line(xc, rep(y4 - hs[4] / 2, k), xc, rep(y5 + hs[5] / 2, k)),
    line(xc, rep(y5 - hs[5] / 2, k), xc, rep(y6 + hs[6] / 2, k))
  )
  diagram(boxes, arrows, size = size, height = c(-0.02, y1 + hs[1] / 2 + 0.02),
          caption = if (!shell) data_note() else "Layout only: XX stands for a number.")
}
