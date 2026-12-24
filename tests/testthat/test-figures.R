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
    expect_equal(c(s$mean[i] - s$half[i], s$mean[i] + s$half[i]), ci, ignore_attr = TRUE)
  }
  expect_equal(nrow(s), 6)
  v <- x$adeff$CHG[x$adeff$AVISIT == "Week 4" & x$adeff$TRTP == x$arms[1]]
  v <- v[!is.na(v)]
  first <- function(p) p$data$half[p$data$time == "Week 4" & p$data$arm == x$arms[1]]
  expect_equal(first(fig_profile(x$adeff, error = "sd")), sd(v))
  expect_equal(first(fig_profile(x$adeff, error = "se")), sd(v) / sqrt(length(v)))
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
  expect_true(all(c("-4.13 (-6.00 to -2.00)", "1.00 (-1.00 to 3.00)") %in% labels_of(p)))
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
  expect_error(fig_height(fig_profile()), "fig_height() takes figures", fixed = TRUE)
})

# Measured by a graphics device: at the height that fig_height() gives, every
# text of a figure with boxes lies inside its box, and no two boxes overlap
expect_text_inside <- function(p, info) {
  withr::local_pdf(NULL)
  inches <- function(u) grid::convertHeight(u, "in", valueOnly = TRUE)
  g <- ggplot2::ggplotGrob(p)
  fixed <- g$heights[grid::unitType(g$heights) != "null"]
  units <- diff(p$coordinates$limits$y)
  expect_equal((fig_height(p) - inches(sum(fixed))) / units, 1, tolerance = 0.03, info = info)
  d <- ggplot2::ggplot_build(p)$data
  box <- Filter(function(l) all(c("xmin", "ymax") %in% names(l)), d)[[1]]
  text <- Filter(function(l) "label" %in% names(l), d)[[1]]
  wide <- (6.4 - 8 / 72) / 6.4
  for (i in seq_len(nrow(box))) {
    t <- grid::textGrob(text$label[i], gp = grid::gpar(fontsize = text$size[i] * ggplot2::.pt, lineheight = 1))
    w <- grid::convertWidth(grid::grobWidth(t), "in", valueOnly = TRUE)
    left <- text$x[i] * wide - text$hjust[i] * w
    expect_gt(left, box$xmin[i] * wide)
    expect_lt(left + w, box$xmax[i] * wide)
    expect_lt(inches(grid::grobHeight(t)), box$ymax[i] - box$ymin[i])
    for (j in seq_len(i - 1)) {
      apart <- box$xmin[i] >= box$xmax[j] || box$xmin[j] >= box$xmax[i] ||
        box$ymin[i] >= box$ymax[j] || box$ymin[j] >= box$ymax[i]
      expect_true(apart, info = paste(info, text$label[i], text$label[j]))
    }
  }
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
    expect_match(fig_profile()$labels$caption, "Layout only")
    draws(fig_flow(x$adsl, arm = if (design == "crossover") "TRTSEQP" else "TRT01P"))
    draws(fig_individual(x$adpc, arm = "TRTA", log = TRUE, centre = "geomean"))
    draws(fig_box(x$adpp, arm = "TRTA", panel = "PARAM", log = TRUE))
    p <- fig_box(x$adpp, arm = "TRTA")
    expect_match(p$labels$caption, "Simulated data")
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
