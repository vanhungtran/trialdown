labels_of <- function(p) {
  unlist(lapply(ggplot2::ggplot_build(p)$data, function(d) if ("label" %in% names(d)) as.character(d$label)))
}
draws <- function(p) {
  expect_s3_class(p, "ggplot")
  file <- withr::local_tempfile(fileext = ".png")
  expect_no_warning(ggplot2::ggsave(file, p, width = 6.4, height = 4, dpi = 72))
}

test_that("the profile shows means and t intervals", {
  x <- example_of("parallel")
  s <- fig_profile(x$adeff)$data
  for (i in seq_len(nrow(s))) {
    v <- x$adeff$CHG[x$adeff$AVISIT == s$time[i] & x$adeff$TRTP == s$arm[i]]
    ci <- t.test(v)$conf.int
    expect_equal(c(s$low[i], s$high[i]), ci, ignore_attr = TRUE)
  }
  expect_equal(nrow(s), 6)
  v <- x$adeff$CHG[x$adeff$AVISIT == "Week 4" & x$adeff$TRTP == x$arms[1]]
  v <- v[!is.na(v)]
  first <- function(p) with(p$data[p$data$time == "Week 4" & p$data$arm == x$arms[1], ], c(mean - low, high - mean))
  expect_equal(first(fig_profile(x$adeff, error = "sd")), rep(sd(v), 2))
  expect_equal(first(fig_profile(x$adeff, error = "se")), rep(sd(v) / sqrt(length(v)), 2))
  none <- fig_profile(x$adeff, error = "none")
  expect_equal(first(none), c(0, 0))
  expect_no_match(paste(labels_of(none), none$labels$caption), "Error bars")
  draws(none)
})

test_that("a profile of percentages has the exact intervals", {
  x <- example_of("parallel")
  d <- transform(x$adeff, Y = as.numeric(AVAL <= BASE / 2))
  p <- fig_profile(d, value = "Y", percent = TRUE, n = TRUE)
  for (i in seq_len(nrow(p$data))) {
    v <- d$Y[d$AVISIT == p$data$time[i] & d$TRTP == p$data$arm[i]]
    v <- v[!is.na(v)]
    test <- binom.test(sum(v), length(v))
    expect_equal(unlist(p$data[i, c("mean", "low", "high")]), 100 * c(test$estimate, test$conf.int), ignore_attr = TRUE)
    expect_identical(p$data$n[i], as.character(length(v)))
  }
  expect_true(all(p$data$low >= 0 & p$data$high <= 100))
  draws(p)
  # In the layout more is better, and the test product does better
  shell <- fig_profile(percent = TRUE)$data
  last <- shell[shell$time == "Visit 5", ]
  expect_gt(last$mean[last$arm == x$arms[1]], last$mean[last$arm == x$arms[2]])
  expect_error(fig_profile(d, percent = TRUE), "0 \\(no\\) and 1 \\(yes\\)")
})

test_that("an arm keeps its colour and shape when another is left out", {
  x <- example_of("dose_escalation")
  all <- arm_colours(x$study)
  expect_length(unique(all), length(x$arms))
  p <- fig_box(x$adpp[x$adpp$PARAM == "Cmax (ng/mL)", ], arm = "TRTA")
  used <- ggplot2::ggplot_build(p)$data[[2]]
  k <- setdiff(x$arms, control_arm(x$study))
  expect_equal(unique(used$fill[order(used$group)]), unname(all[k]))
  study <- x$study
  study$design <- "parallel"
  study$arms <- rep(study$arms, 2)
  expect_error(arm_colours(study), "Split the figure")
})

test_that("the forest plot prints what it draws", {
  study <- read_study(example_study())
  est <- data.frame(label = c("A", "B"), estimate = c(-4.125, 1), lower = c(-6, -1), upper = c(-2, 3))
  p <- fig_forest(est)
  # With a true minus, as in the tables
  expect_true(all(c("\u22124.13 (\u22126.00 to \u22122.00)", "1.00 (\u22121.00 to 3.00)") %in% labels_of(p)))
  expect_equal(levels(p$data$row), c("B", "A"))
  draws(fig_forest(transform(est, estimate = exp(estimate), lower = exp(lower), upper = exp(upper)), ratio = TRUE,
                   margin = 1.5, favours = c("Favours test", "Favours control")))
})

test_that("a layout names the planned analyses and visits", {
  study <- read_study(example_study())
  rows <- c("Primary analysis", "Women", "Men", "Below 40 years", "40 years and older", "Per-protocol set")
  p <- fig_forest(shell_labels = rows)
  expect_equal(levels(p$data$row), rev(rows))
  expect_gt(fig_height(p), fig_height(fig_forest()))
  draws(p)
  # One panel per dose
  p <- fig_forest(shell_labels = list("High dose" = rows[1:3], "Low dose" = rows[1:3]))
  expect_equal(ggplot2::ggplot_build(p)$layout$layout$group, factor(c("High dose", "Low dose"), c("High dose", "Low dose")))
  expect_equal(nrow(p$data), 6)
  draws(p)
  p <- fig_profile(visits = c("Baseline", "Week 4", "Week 12"))
  expect_equal(levels(p$data$time), c("Baseline", "Week 4", "Week 12"))
  draws(p)
})

test_that("a layout has no invented number and points where the endpoint should go", {
  study <- read_study(example_study("dose_escalation"))
  axis <- function(p, which) {
    x <- ggplot2::ggplot_build(p)$layout$panel_params[[1]][[which]]$get_labels()
    setdiff(x[!is.na(x)], "")
  }
  for (p in list(fig_profile(), fig_individual(), fig_individual(log = TRUE), fig_box(), fig_box(log = TRUE))) {
    expect_true(all(axis(p, "y") %in% c("XX", "0")))
    expect_true("XX" %in% axis(p, "y"))
  }
  expect_setequal(axis(fig_forest(), "x"), c("XX", "0"))
  expect_setequal(axis(fig_forest(ratio = TRUE), "x"), c("XX", "1"))
  expect_true(all(fig_profile()$data$mean <= 0))
  expect_true(all(fig_profile(increase = TRUE)$data$mean >= 0))
  expect_true(all(fig_forest(increase = TRUE)$data$estimate > 0))
  expect_true(all(fig_forest(ratio = TRUE, increase = TRUE)$data$estimate > 1))
  expect_true("XX.XXX (XX.XXX to XX.XXX)" %in% labels_of(fig_forest(digits = 3)))
  # In a challenge trial the symptoms rise in all arms, and most in the control
  last <- function(p) with(p$data[p$data$time == tail(levels(p$data$time), 1), ], tapply(mean, arm, sum))
  worse <- last(fig_profile(increase = TRUE, higher_better = FALSE))
  expect_true(all(worse > 0))
  expect_equal(names(which.max(worse)), control_arm(study))
  expect_equal(names(which.min(last(fig_profile(increase = TRUE)))), control_arm(study))
  expect_equal(names(which.max(last(fig_profile()))), control_arm(study))
  expect_equal(sort(unique(fig_individual(shell_times = c(1, 24, 48))$data$time)), c(1, 24, 48))
  # Single profiles of a cross-over trial: the control has the lowest values
  study <- read_study(example_study("crossover"))
  expect_equal(names(which.min(with(fig_individual()$data, tapply(value, arm, max)))), control_arm(study))
})

test_that("several comparisons get a panel each", {
  study <- read_study(example_study())
  est <- data.frame(label = rep(c("Primary", "Per protocol"), 2), arm = rep(c("High", "Low"), each = 2),
                    estimate = 1:4, lower = 0:3, upper = 2:5)
  expect_error(fig_forest(est), "More than one estimate for Primary, Per protocol")
  p <- fig_forest(est, group = "arm")
  b <- ggplot2::ggplot_build(p)
  expect_equal(as.character(b$layout$layout$group), c("High", "Low"))
  expect_equal(nrow(b$data[[2]]), 4)
  expect_equal(nrow(ggplot2::ggplot_build(fig_forest(est[1:2, ], group = "arm"))$layout$layout), 1)
  expect_gt(fig_height(p), fig_height(fig_forest(est[1:2, ])))
  many <- data.frame(label = seq_len(60), estimate = 1, lower = 0, upper = 2)
  expect_equal(fig_height(fig_forest(many)), 8.2)
  expect_error(fig_height(ggplot2::ggplot()), "fig_height() takes figures", fixed = TRUE)
})

# The size of a text in inches, measured by the png device in the font of the figure
on_device <- function(code) {
  file <- withr::local_tempfile(fileext = ".png")
  grDevices::png(file, 6.4, 6, units = "in", res = 220)
  withr::defer(grDevices::dev.off())
  force(code)
}
inches <- function(u) grid::convertWidth(u, "in", valueOnly = TRUE)
text_size <- function(text, points, bold = FALSE) {
  t <- grid::textGrob(text, gp = grid::gpar(fontsize = points, lineheight = 1, fontfamily = figure_font(),
                                            fontface = if (bold) "bold" else "plain"))
  c(wide = inches(grid::grobWidth(t)), high = grid::convertHeight(grid::grobHeight(t), "in", valueOnly = TRUE))
}

# At the height that fig_height() gives, one unit of a figure with boxes is an inch, every
# text lies inside its box, and no two boxes overlap
expect_text_inside <- function(p, info) {
  boxes <- Filter(function(l) all(c("xmin", "head") %in% names(l$data)), p$layers)[[1]]$data
  texts <- Filter(function(l) "box" %in% names(l$data), p$layers)
  on_device({
    g <- ggplot2::ggplotGrob(p)
    fixed <- function(u) inches(sum(u[grid::unitType(u) != "null"]))
    limits <- p$coordinates$limits
    expect_equal((fig_height(p) - fixed(g$heights)) / diff(limits$y), 1, tolerance = 0.03, info = info)
    expect_equal((6.4 - fixed(g$widths)) / diff(limits$x), 1, tolerance = 0.001, info = info)
    place <- do.call(rbind, lapply(texts, function(l) {
      bold <- identical(l$aes_params$fontface, "bold")
      z <- vapply(l$data$label, text_size, c(wide = 0, high = 0), l$aes_params$size * ggplot2::.pt, bold)
      left <- l$data$x - l$data$hjust * z["wide", ]
      data.frame(box = l$data$box, bold = bold, left = left, right = left + z["wide", ],
                 low = l$data$y - z["high", ] / 2, high = l$data$y + z["high", ] / 2)
    }))
  })
  b <- boxes[place$box, ]
  band <- ifelse(is.na(b$band), 0, 0.06)
  expect_true(all(place$left > b$xmin + band & place$right < b$xmax & place$low > b$ymin & place$high < b$ymax), info = info)
  both <- merge(place[place$bold, ], place[!place$bold, ], by = "box")
  expect_true(all(both$low.x > both$high.y), info = info)
  apart <- function(i, j) {
    boxes$xmin[i] >= boxes$xmax[j] | boxes$xmin[j] >= boxes$xmax[i] | boxes$ymin[i] >= boxes$ymax[j] | boxes$ymin[j] >= boxes$ymax[i]
  }
  pairs <- utils::combn(nrow(boxes), 2)
  expect_true(all(apart(pairs[1, ], pairs[2, ])), info = info)
}

arms_named <- function(study, labels, dose = "Twice daily for 12 weeks") {
  study$arms <- lapply(seq_along(labels), function(i) {
    list(id = LETTERS[i], label = labels[i], dose = dose, control = i == length(labels))
  })
  study
}

test_that("the text of the design and of the flow stays inside the boxes", {
  labels <- c("Product X 1%", "Product X 0.5%", "Product X 0.1%", "Active control", "Vehicle")
  study <- read_study(example_study("parallel"))
  for (k in 2:5) for (dose in c("", "Two fingertip units on each lesion, twice daily for the first 12 weeks")) {
    s <- arms_named(study, c(labels[seq_len(k - 1)], "Vehicle"), dose)
    expect_text_inside(fig_schema(s), paste(k, "arms"))
    expect_text_inside(fig_flow(study = s), paste(k, "arms, flow"))
  }
  study <- read_study(example_study("crossover"))
  orders <- list(c("A then B", "B then A"), c("A then B then C", "B then C then A", "C then A then B"),
                 c("A then B then D then C", "B then C then A then D", "C then D then B then A", "D then A then C then B"))
  for (o in orders) {
    s <- arms_named(study, c(labels[seq_len(length(o) - 1)], "Vehicle"))
    s$sequences <- o
    expect_text_inside(fig_schema(s), paste(length(o), "periods"))
    expect_text_inside(fig_flow(study = s), paste(length(o), "periods, flow"))
  }
  study <- read_study(example_study("dose_escalation"))
  for (k in c(3, 6, 8)) {
    s <- arms_named(study, c(paste(10 * 2^(seq_len(k) - 1), "mg"), "Placebo"))
    expect_text_inside(fig_schema(s), paste(k, "cohorts"))
  }
  # A randomised withdrawal has its open run-in before randomisation, with short or long text
  study <- read_study(example_study("parallel"))
  study$primary_endpoint <- "time_to_event"
  for (text in list(c("16 weeks", "Product W 100 mg once daily"),
                    c("[Length of the run-in, for example 12 weeks]", "[Test product, dose and regimen, taken open label by all participants]"))) {
    s <- arms_named(study, c("Product W 100 mg", "Placebo"), "One tablet once daily, as in the run-in")
    s$run_in <- list(treatment = text[2], duration = text[1], criterion = "A response at weeks 12 and 16")
    expect_text_inside(fig_schema(s), paste("run-in", text[1]))
    expect_text_inside(fig_flow(study = s), paste("run-in flow", text[1]))
    d <- example_trial_data(s)
    expect_text_inside(fig_flow(d$adsl, study = s), paste("run-in flow with data", text[1]))
  }
  for (design in designs) {
    x <- example_of(design)
    arm <- if (design == "crossover") "TRTSEQP" else "TRT01P"
    expect_text_inside(fig_flow(x$adsl, arm = arm), paste(design, "flow with data"))
  }
})

for (design in designs) {
  test_that(paste("the flow shows the counts of the data:", design), {
    x <- example_of(design)
    arm <- if (design == "crossover") "TRTSEQP" else "TRT01P"
    d <- x$adsl
    text <- gsub("\\s+", " ", gsub("\u00a0", " ", paste(labels_of(fig_flow(d, arm = arm)), collapse = " | ")))
    has <- function(what, n) expect_match(text, paste0(what, " (n = ", n, ")"), fixed = TRUE)
    r <- d[d$RANDFL == "Y", ]
    has("Assessed for eligibility", nrow(d))
    has("Not randomised", sum(d$RANDFL == "N"))
    has("Randomised", nrow(r))
    for (g in unique(r[[arm]])) {
      z <- r[r[[arm]] == g, ]
      has(g, nrow(z))
      has("Received treatment", sum(z$SAFFL == "Y"))
      has("Discontinued", sum(!is.na(z$DCSREAS)))
      has("Per-protocol set", sum(z$PPROTFL == "Y"))
    }
  })

  test_that(paste("every figure is drawn with and without data:", design), {
    x <- example_of(design)
    for (p in list(fig_schema(), fig_flow(), fig_profile(), fig_individual(), fig_forest(), fig_box())) draws(p)
    for (p in list(fig_flow(), fig_profile(), fig_individual(), fig_forest(), fig_box())) {
      expect_match(p$labels$caption, "Shell: .*XX stands for a number\\.$")
      expect_equal(p$labels$title, "SHELL")
    }
    draws(fig_flow(x$adsl, arm = if (design == "crossover") "TRTSEQP" else "TRT01P"))
    draws(fig_individual(x$adpc, arm = "TRTA", log = TRUE, centre = "geomean"))
    draws(fig_box(x$adpp, arm = "TRTA", panel = "PARAM", log = TRUE))
    # The design of the trial has no data that could be simulated
    for (p in list(fig_box(x$adpp, arm = "TRTA"), fig_flow(x$adsl))) expect_match(p$labels$caption, "Simulated data")
    expect_no_match(paste("", fig_schema()$labels$caption), "Simulated|Shell")
  })
}

test_that("a logarithmic axis says what it leaves out", {
  x <- example_of("dose_escalation")
  p <- fig_individual(x$adpc, arm = "TRTA", log = TRUE)
  expect_match(p$labels$caption, paste(sum(x$adpc$AVAL <= 0), "value(s) at or below zero"), fixed = TRUE)
})

test_that("the line of the geometric mean agrees with the table", {
  x <- example_of("dose_escalation")
  line <- fig_individual(x$adpc, arm = "TRTA", log = TRUE, centre = "geomean")$layers[[2]]$data
  t <- tlf_pk(transform(x$adpc, HOURS = paste(ATPTN, "h")), param = "HOURS")
  doses <- setdiff(x$arms, control_arm(x$study))
  hidden <- 0
  for (h in unique(x$adpc$ATPTN)) for (j in seq_along(doses)) {
    cell <- block(t, paste(h, "h"))["Geometric mean", j]
    v <- line$value[line$time == h & line$arm == doses[j]]
    info <- paste(doses[j], h, "h")
    if (cell == "-") {
      hidden <- hidden + 1
      expect_length(v, 0)
    } else {
      expect_equal(v, as.numeric(cell), tolerance = 0.0051, info = info)
    }
  }
  expect_gt(hidden, length(doses))
})

test_that("the line of the normal plot is that of qqline()", {
  p <- fig_residuals(lm(mpg ~ wt, mtcars))
  r <- residuals(lm(mpg ~ wt, mtcars))
  q <- qqnorm(r, plot.it = FALSE)
  z <- p$data[p$data$panel == "Residuals against normal quantiles", ]
  expect_equal(sort(z$x), sort(q$x), ignore_attr = TRUE)
  line <- p$layers[[1]]$data
  expect_equal(line$slope[2] * qnorm(0.75) + line$intercept[2], quantile(r, 0.75), ignore_attr = TRUE)
  draws(p)
})

test_that("the simulated parameters follow from the simulated concentrations", {
  x <- example_of("dose_escalation")
  z <- x$adpc[x$adpc$USUBJID == x$adpc$USUBJID[1], ]
  p <- x$adpp[x$adpp$USUBJID == z$USUBJID[1], ]
  expect_equal(p$AVAL[p$PARAM == "Cmax (ng/mL)"], max(z$AVAL))
  expect_equal(p$AVAL[p$PARAM == "Tmax (h)"], z$ATPTN[which.max(z$AVAL)])
  # A pure exponential has a known area
  expect_equal(trapezoid(0:10, exp(-0.3 * 0:10)), (1 - exp(-3)) / 0.3)
})

test_that("the flow names its four phases and those who were not treated", {
  phases <- function(p) Filter(function(l) identical(l$aes_params$angle, 90), p$layers)[[1]]$data$label
  x <- example_of("parallel")
  p <- fig_flow(x$adsl)
  expect_equal(phases(p), c("Enrolment", "Allocation", "Follow-up", "Analysis"))
  text <- gsub("\\s+", " ", gsub("\u00a0", " ", paste(labels_of(p), collapse = " ")))
  left <- table(factor(x$adsl$TRT01P[x$adsl$RANDFL == "Y" & x$adsl$SAFFL != "Y"], x$arms))
  for (n in left[left > 0]) expect_match(text, paste0("Did not receive treatment (n = ", n, ")"), fixed = TRUE)
  expect_equal(lengths(regmatches(text, gregexpr("Did not receive", text))), sum(left > 0))
  example_of("single_arm")
  expect_equal(phases(fig_flow())[2], "Treatment")
})

test_that("text is broken where its width asks for it", {
  read_study(example_study())
  note <- paste("Participants who stop the treatment early are followed until the last planned visit,",
                "unless they withdraw their consent to the trial.")
  for (width in c(0.9, 2.5, 6)) for (even in c(FALSE, TRUE)) {
    lines <- strsplit(wrap(note, width, even = even), "\n", fixed = TRUE)[[1]]
    expect_equal(paste(lines, collapse = " "), note)
    expect_true(all(text_width(lines, look$note) <= width))
    # A line ends only where the next word has no place
    if (!even) {
      more <- paste(head(lines, -1), sub(" .*", "", tail(lines, -1)))
      expect_true(all(text_width(more, look$note) > width - 0.02))
    }
  }
  expect_equal(lines_of(wrap(note, 2.5, even = TRUE)), lines_of(wrap(note, 2.5)))
  expect_equal(wrap(c("One line", "", "Two\nlines"), 6), c("One line", "", "Two\nlines"))
  # A number stays with the word after it
  dose <- "Product W 100 mg once daily, open label, for 12 weeks"
  for (width in seq(0.5, 2, 0.05)) {
    lines <- strsplit(wrap(dose, width, even = TRUE), "\n", fixed = TRUE)[[1]]
    expect_equal(paste(lines, collapse = " "), dose)
    expect_false(any(grepl("[0-9]$", lines)))
  }
  # Later lines hang, and a word that is longer than the line is cut without a loss
  expect_match(wrap(note, 2.5, hang = "\u00a0\u00a0"), "\n\u00a0\u00a0[a-z]")
  long <- "Hydroxychloroquine-sulphate/placebo"
  expect_equal(gsub("\n", "", wrap(long, 0.6)), long)
  expect_true(all(text_width(wrap(long, 0.6), look$note) <= 0.6))
  # A device needs no more room than was counted
  width <- text_width(c(note, long), look$note)
  real <- on_device(vapply(c(note, long), text_size, c(wide = 0, high = 0), look$note)["wide", ])
  expect_true(all(real <= width * 1.005))
})

test_that("a figure has the font of the document, or the standard font without a word", {
  study <- read_study(example_study())
  withr::defer(read_study(example_study()))
  here <- unique(systemfonts::system_fonts()$family)
  use <- function(font) {
    file <- withr::local_tempfile(fileext = ".yml")
    write_lines(c(paste("font:", font), grep("^font:", read_lines(example_study()), value = TRUE, invert = TRUE)), file)
    read_study(file)
  }
  use(here[1])
  expect_equal(figure_font(), here[1])
  expect_equal(theme_trial()$text$family, here[1])
  use("No Such Font At All")
  expect_equal(figure_font(), "")
  for (device in list(grDevices::png, grDevices::pdf)) for (p in list(fig_schema(), fig_flow(), fig_profile(n = TRUE), fig_forest())) {
    file <- withr::local_tempfile(fileext = ".out")
    device(file)
    expect_no_warning(print(p))
    grDevices::dev.off()
  }
  # A font for the labels of all figures goes first
  withr::defer(ggplot2::update_geom_defaults("text", list(family = "")))
  ggplot2::update_geom_defaults("text", list(family = here[1]))
  expect_equal(figure_font(), here[1])
})

test_that("notes and legends stay on the page also in a wide font", {
  wide <- intersect(c("Verdana", "DejaVu Sans"), systemfonts::system_fonts()$family)
  skip_if(!length(wide), "a wide font")
  withr::defer(ggplot2::update_geom_defaults("text", list(family = "")))
  x <- example_of("single_arm")
  narrow <- list(fig_schema(), fig_waterfall(x$adrs), fig_box(), fig_forest())
  ggplot2::update_geom_defaults("text", list(family = wide[1]))
  figures <- list(fig_schema(), fig_waterfall(x$adrs), fig_box(), fig_forest())
  room <- 6.4 - sum(look$side) / 72
  for (i in seq_along(figures)) {
    lines <- strsplit(figures[[i]]$labels$caption, "\n", fixed = TRUE)[[1]]
    expect_true(all(on_device(vapply(lines, text_size, c(wide = 0, high = 0), look$note)["wide", ]) <= room))
    expect_gte(fig_height(figures[[i]]), fig_height(narrow[[i]]))
  }
  expect_gt(lines_of(figures[[3]]$labels$caption), lines_of(narrow[[3]]$labels$caption))
  # The text of the boxes too
  expect_text_inside(figures[[1]], "design in a wide font")
  expect_text_inside(fig_flow(), "flow in a wide font")
})

five_arms <- function() {
  arms_named(read_study(example_study("parallel")),
             c("Product X 10 mg once every day", "Product X 20 mg once every day", "Product X 40 mg once every day",
               "Comparator twice daily, tablet", "Placebo, matching all products"))
}

test_that("the ticks of a time axis are planned times or even steps, with 0 if there is room", {
  read_study(example_study())
  expect_equal(time_ticks(c(4, 8, 12), 5), c(4, 8, 12))
  expect_equal(time_ticks(c(0.5, 1, 2, 4, 6, 8, 12, 24), 2.7), c(0, 6, 12, 18, 24))
  expect_equal(time_ticks(c(28, 29, 30, 31, 32, 56), 1), c(36, 48))
  shown <- function(p) ggplot2::ggplot_build(p)$layout$panel_params[[1]]$x$get_labels()
  expect_equal(shown(fig_individual()), c("0", "6", "12", "18", "24"))
})

test_that("a legend gets as many rows as its labels need", {
  study <- five_arms()
  rows <- function(p) p$guides$guides$colour$params$nrow
  p <- fig_profile(study = study)
  expect_equal(rows(p), 3)
  expect_equal(rows(fig_profile(study = arms_named(study, c("A", "B", "C", "D", "E")))), 1)
  expect_gt(fig_height(p), fig_height(fig_profile(study = arms_named(study, c("A", "B", "C", "D", "E")))))
  # Two labels and their keys side by side, measured by the device
  labels <- on_device(vapply(arm_labels(study), text_size, c(wide = 0, high = 0), look$text)["wide", ])
  expect_lt(2 * max(labels) + (2 * 31.5 + 10) / 72, 6.4 - sum(look$side) / 72)
  draws(p)
})

test_that("the numbers under the axis are those of the participants with a value", {
  x <- example_of("parallel")
  p <- fig_profile(x$adeff, n = TRUE)
  below <- p$layers[[length(p$layers)]]$data
  expect_equal(nrow(below), 6)
  for (i in seq_len(nrow(below))) {
    v <- x$adeff$CHG[x$adeff$AVISIT == below$at[i] & x$adeff$TRTP == below$arm[i]]
    expect_identical(below$text[i], as.character(sum(!is.na(v))))
  }
  expect_true(all(c("Participants", x$arms) %in% labels_of(p)))
  expect_gt(fig_height(p), fig_height(fig_profile(x$adeff)))
  expect_false("Participants" %in% labels_of(fig_profile(x$adeff)))
  expect_setequal(fig_profile(n = TRUE)$layers[[length(p$layers)]]$data$text, "XX")
  # With times on a continuous axis the numbers stand at the ticks
  d <- transform(x$adeff, WEEK = as.numeric(sub("\\D+", "", AVISIT)))
  p <- fig_profile(d, time = "WEEK", n = TRUE)
  expect_setequal(p$layers[[length(p$layers)]]$data$at, c(4, 8, 12))
  draws(p)
  draws(fig_profile(n = TRUE, study = five_arms(), xlab = NULL, ylab = NULL))
})

test_that("the forest plot has heads, directions and headings of groups", {
  read_study(example_study())
  est <- data.frame(label = c("All", "Women", "Men"), group = c("Trial", "Sex", "Sex"),
                    estimate = c(0.8, 0.7, 0.9), lower = c(0.6, 0.5, 0.6), upper = c(1.1, 1, 1.3))
  expect_true(all(c("Analysis", "Estimate (95% CI)") %in% labels_of(fig_forest(est))))
  expect_false("Analysis" %in% labels_of(fig_forest(est, heads = NULL)))
  expect_lt(fig_height(fig_forest(est, heads = NULL)), fig_height(fig_forest(est)))
  # No direction unless it is given, and then beside the reference line, also of a ratio
  expect_false(any(grepl("Favours", labels_of(fig_forest(est)))))
  numbers <- c("estimate", "lower", "upper")
  for (ratio in c(FALSE, TRUE)) {
    d <- est
    if (!ratio) d[numbers] <- log(est[numbers])
    p <- fig_forest(d, group = "group", ratio = ratio, favours = c("Favours A", "Favours B"))
    expect_true(all(c("Trial", "Sex", "Favours A", "Favours B") %in% labels_of(p)))
    b <- Filter(function(d) "Favours A" %in% d$label, ggplot2::ggplot_build(p)$data)[[1]]
    expect_equal(b$x, c(0, 0))
    expect_equal(sign(b$dx), c(-1, 1))
    expect_equal(as.integer(b$PANEL), c(2, 2))
    draws(p)
  }
  expect_error(fig_forest(est, favours = "Favours A"), "favours needs two texts")
  expect_error(fig_forest(est, heads = "Subgroup"), "heads needs two texts")
})

test_that("a figure can be changed like any other ggplot and keeps its height", {
  for (design in c("parallel", "single_arm")) {
    x <- example_of(design)
    figures <- list(fig_schema(), fig_flow(), fig_profile(n = TRUE), fig_individual(), fig_forest(), fig_box(),
                    fig_survival(), fig_waterfall(), fig_swimmer(), fig_residuals(lm(mpg ~ wt, mtcars)))
    for (p in figures) {
      h <- fig_height(p)
      expect_true(h > 1 && h <= 8.2)
      q <- p + ggplot2::labs(caption = "Another note", x = NULL, y = NULL) +
        ggplot2::theme(plot.caption = ggplot2::element_text(colour = "black"), legend.position = "bottom")
      expect_equal(q$labels$caption, "Another note")
      expect_equal(fig_height(q), h)
      draws(q)
    }
  }
})

test_that("a figure on a wide page uses its width", {
  study <- five_arms()
  expect_equal(figure_width(), 6.4)
  narrow <- fig_schema(study)
  old <- knitr::opts_current$get("fig.width")
  withr::defer(knitr::opts_current$set(fig.width = old))
  withr::local_options(knitr.in.progress = TRUE)
  knitr::opts_current$set(fig.width = 9.9)
  expect_equal(figure_width(), 9.9)
  expect_equal(diff(fig_schema(study)$coordinates$limits$x), 9.9 - sum(diagram_side) / 72)
  expect_lte(fig_height(fig_schema(study)), fig_height(narrow))
  expect_equal(fig_profile(study = study)$guides$guides$colour$params$nrow, 2)
  # A landscape page is lower
  many <- data.frame(label = seq_len(60), estimate = 1, lower = 0, upper = 2)
  expect_equal(fig_height(fig_forest(many)), 5.4)
})

test_that("each arm can be told from the paper and, without colour, from the other arms", {
  light <- function(colour) {
    v <- grDevices::col2rgb(colour) / 255
    drop(c(0.2126, 0.7152, 0.0722) %*% ifelse(v <= 0.03928, v / 12.92, ((v + 0.055) / 1.055)^2.4))
  }
  for (study in list(five_arms(), read_study(example_study("dose_escalation")))) {
    expect_true(all(1.05 / (light(arm_colours(study)) + 0.05) >= 3))
    expect_equal(anyDuplicated(arm_symbols(study)), 0)
    expect_equal(anyDuplicated(arm_dashes(study)), 0)
  }
})

test_that("the names of the arms under a profile have room at the left", {
  room <- function(p) on_device({
    g <- ggplot2::ggplotGrob(p)
    inches(sum(g$widths[seq_len(min(g$layout$l[startsWith(g$layout$name, "panel")]) - 1)]))
  })
  needed <- function(label) {
    lines <- strsplit(wrap(label, 1.7, look$text), "\n", fixed = TRUE)[[1]]
    on_device(max(vapply(c("Participants", lines), text_size, c(wide = 0, high = 0), look$text)["wide", ])) + 5 / 72
  }
  # The axis ends below 100, so its numbers are narrower than those of pretty()
  ends <- c(24, 43, 44)
  d <- data.frame(USUBJID = rep(1:60, 3), AVISIT = rep(paste("Week", c(4, 8, 12)), each = 60),
                  AVAL = unlist(lapply(ends, function(k) rep(1:0, c(k, 60 - k)))))
  for (label in c("[Test product]", "Product X 0.1% twice daily", "A")) {
    s <- study_with(design = "single_arm", primary_endpoint = "binary")
    s$arms[[1]]$label <- label
    d$TRTP <- label
    p <- fig_profile(d, value = "AVAL", percent = TRUE, n = TRUE, study = s)
    expect_gte(room(p), needed(label))
    draws(p)
  }
  # Whatever steps the axis takes: from -0.05 to 0.29 it counts in tenths, pretty() in twentieths
  s$arms[[1]]$label <- "[Test product]"
  for (top in c(0.2, 0.29, 0.35, 0.5, 0.9, 1.3, 2.9, 7, 12, 29, 44, 130, 1300)) {
    d <- data.frame(ATPTN = rep(c(0.5, 1, 2, 4, 6), each = 2), TRTP = "[Test product]",
                    CHG = top * rep(c(-0.18, 0.2, 0.4, 1, 0.7), each = 2))
    p <- fig_profile(d, time = "ATPTN", error = "none", xlab = "Hours", n = TRUE, study = s)
    expect_gte(room(p), needed("[Test product]"))
  }
})

test_that("the empty profile of a non-inferiority trial agrees with the hypotheses", {
  # Both follow the sign of the margin
  for (margin in list("[margin]", -2, 2)) {
    s <- study_with(comparison = "noninferiority", sample_size = list(type = "continuous", margin = margin))
    rises <- grepl("lower limit", noninferiority_text(s), fixed = TRUE)
    expect_identical(rises, !identical(margin, 2))
    expect_identical(all(fig_profile(study = s)$data$mean >= 0), rises)
  }
})

test_that("the forest plot of a non-inferiority trial has the margin on its side", {
  read_study(example_study())
  line <- function(p) {
    lines <- Filter(function(l) inherits(l$geom, "GeomVline"), p$layers)
    unname(vapply(lines, function(l) l$data$xintercept, 0))
  }
  expect_equal(line(fig_forest()), 0)
  # Without a value the layout has a line and no number
  open <- fig_forest(margin = NA)
  expect_lt(line(open)[2], min(open$data$lower))
  expect_match(open$labels$caption, "Dashed line: margin of non-inferiority.", fixed = TRUE)
  expect_gt(line(fig_forest(margin = 2))[2], 0)
  expect_gt(line(fig_forest(margin = NA, ratio = TRUE))[2], 1)
  expect_lt(line(fig_forest(margin = 0.8, ratio = TRUE))[2], 1)
  draws(open)
  # With results a margin that is still open is left out
  est <- data.frame(label = "Primary analysis", estimate = 1, lower = 0, upper = 2)
  expect_equal(line(fig_forest(est, margin = NA)), 0)
  expect_no_match(fig_forest(est, margin = NA)$labels$caption, "Dashed")
  expect_equal(line(fig_forest(est, margin = -1)), c(0, -1))
})

test_that("the design and the flow count clusters, and one arm is not randomised", {
  text <- function(p) gsub("\\s+", " ", gsub("\u00a0", " ", paste(c(labels_of(p), p$labels$caption), collapse = " | ")))
  s <- study_with(cluster = "practices", sample_size = list(type = "continuous", delta = 4, sd = 7.5, cluster_size = 25,
                                                            icc = 0.1, power = 0.9))
  expect_match(text(fig_schema(s)), paste(sample_size(s)$clusters, "clusters"), fixed = TRUE)
  expect_match(text(fig_schema(s)), "R: randomisation of the clusters.", fixed = TRUE)
  d <- example_trial_data(s)$adsl
  flow <- text(fig_flow(d, study = s))
  for (a in arm_labels(s)) {
    z <- d[d$TRT01P %in% a, ]
    n <- length(unique(z$CLUSTID))
    expect_match(flow, paste0(a, " (n = ", nrow(z), ") Clusters (n = ", n, ")"), fixed = TRUE)
    expect_match(flow, paste0("Clusters in the full analysis set (n = ", length(unique(z$CLUSTID[z$FASFL == "Y"])), ")"), fixed = TRUE)
  }
  one <- study_with(design = "single_arm", primary_endpoint = "binary",
                    sample_size = list(type = "performance_goal", p0 = 0.8, p1 = 0.9, power = 0.9))
  for (p in list(fig_schema(one), fig_flow(study = one), fig_flow(example_trial_data(one)$adsl, study = one))) {
    expect_no_match(text(p), "andomis|Stage|luster")
    expect_match(text(p), arm_labels(one), fixed = TRUE)
  }
  for (k in list(s, one)) {
    expect_text_inside(fig_schema(k), "schema")
    expect_text_inside(fig_flow(study = k), "flow")
  }
})
