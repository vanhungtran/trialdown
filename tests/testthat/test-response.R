# The first cohorts of the example with the results typed in: responses and
# participants of each cohort
trial_of <- function(responses, n, best = "SD") {
  s <- read_study(example_study("single_arm"))
  arms <- arm_labels(s)[seq_along(n)]
  d <- do.call(rbind, lapply(seq_along(n), function(i) {
    data.frame(TRT01A = arms[i], AVALC = rep(c("PR", best), c(responses[i], n[i] - responses[i])))
  }))
  d$USUBJID <- seq_len(nrow(d))
  d
}
footnotes <- function(ft) paste(unlist(ft$footer$dataset), collapse = " ")

test_that("the response rate is that of the data", {
  x <- example_of("single_arm")
  d <- x$adrs
  design <- sample_size(x$study)$stages
  t <- tlf_response(d, also = c("Disease control" = "DCRFL"))
  best <- block(t, "Best overall response, n (%)")
  rate <- block(t, "Objective response")
  further <- block(t, "Disease control")
  expect_length(t$col_keys, 4)
  for (j in 1:3) {
    z <- d[d$TRT01A == x$arms[j], ]
    expect_equal(headers(t)[j + 1], paste0(x$arms[j], " (N = ", nrow(z), ")"))
    for (k in names(best_responses)) expect_count(best[k, j], sum(z$AVALC == best_responses[[k]]), nrow(z))
    hits <- sum(z$AVALC %in% c("CR", "PR"))
    r <- two_stage_rate(hits, nrow(z), design)
    expect_count(rate["n (%)", j], hits, nrow(z))
    expect_near(numbers(rate["95% confidence interval (%)", j]), 100 * c(r$lower, r$upper), 1)
    expect_near(numbers(rate["Unbiased estimate (%)", j]), 100 * r$unbiased, 1)
    expect_identical(unname(rate["One-sided p-value for a rate of 10%", j]), fmt_p(r$p))
    expect_identical(unname(rate["Stages completed", j]), if (nrow(z) > 18) "2" else "1")
    expect_identical(unname(rate["Criterion (7 or more of 29)", j]), if (hits >= 7 && nrow(z) == 29) "Met" else "Not met")
    control <- sum(z$DCRFL == "Y")
    expect_count(further["n (%)", j], control, nrow(z))
    expect_near(numbers(further["95% confidence interval (%)", j]), 100 * binom.test(control, nrow(z))$conf.int, 1)
  }
})

test_that("the criterion waits for the end of a stage", {
  result <- function(responses, n, ...) {
    t <- tlf_response(trial_of(responses, n), ...)
    list(rate = unname(block(t, "Objective response")), notes = footnotes(t))
  }
  # Both stages; the first one only; too few participants for a decision
  x <- result(c(7, 2, 1), c(29, 18, 10))$rate
  expect_identical(x[5, ], c("2", "1", "0"))
  expect_identical(x[6, ], c("Met", "Not met", "Open"))
  expect_identical(x[3:4, 3], c("-", "-"))
  expect_identical(x[2, 3], limits_text(100 * exact_interval(1, 10)[1], 100 * exact_interval(1, 10)[2]))
  # Enough responses for the second stage, which has not begun; 6 of 29
  x <- result(c(5, 4, 6), c(18, 12, 29))$rate
  expect_identical(x[5, ], c("1", "0", "2"))
  expect_identical(x[6, ], c("Open", "Open", "Not met"))
  # Another number in the second stage: the p-value decides, and a note says so
  x <- result(c(7, 7, 8), c(29, 31, 31))
  expect_identical(x$rate[6, ], c("Met", "Not met", "Met"))
  expect_match(x$notes, "differs from the plan: the criterion is met if the p-value is at most 0.025", fixed = TRUE)
  expect_no_match(result(7, 29)$notes, "differs from the plan")
  # A cohort that ended, and a late response of someone already enrolled
  late <- result(c(3, 3), c(20, 20), ended = "Biliary tract cancer")$rate
  expect_identical(late[5:6, 1], c("1", "Not met"))
  expect_identical(late[2, 1], limits_text(100 * exact_interval(3, 20)[1], 100 * exact_interval(3, 20)[2]))
  expect_identical(late[5, 2], "2")
  expect_error(result(3, 20, ended = "Lung cancer"), "unknown cohort: Lung cancer")
})

test_that("nobody is left out of the response rate without a word", {
  d <- trial_of(7, 29)
  for (missing in list(NA, "")) {
    d$AVALC[29] <- missing
    expect_error(tlf_response(d), "1 participant(s) have no best response in AVALC", fixed = TRUE)
  }
  d$AVALC[29] <- "NE"
  expect_identical(unname(block(tlf_response(d), "Objective response")[1, 1]), "7 (24.1)")
  d$AVALC[29] <- "UNK"
  expect_error(tlf_response(d), "Unknown best response: UNK")
  d$AVALC[29] <- "SD"
  expect_error(tlf_response(rbind(d, d[1, ])), "more than one row for a participant")
  d$TRT01A[1] <- NA
  expect_error(tlf_response(d), "1 participant(s) have no arm", fixed = TRUE)
})

test_that("an open design gives no estimate, and no design the exact interval", {
  d <- trial_of(c(7, 2), c(29, 18))
  s <- current_study()
  s$sample_size$p0 <- "[rate]"
  t <- tlf_response(d, study = s)
  expect_identical(unname(block(t, "Objective response")[, 1]), c("7 (24.1)", rep("-", 4), "Open"))
  expect_match(footnotes(t), "[The two-stage design is still open", fixed = TRUE)
  s$sample_size <- list(type = "none", planned = "60")
  t <- tlf_response(d, study = s, level = 0.9)
  x <- block(t, "Objective response")
  expect_identical(rownames(x), c("n (%)", "90% confidence interval (%)"))
  expect_near(numbers(x[2, 1]), 100 * binom.test(7, 29, conf.level = 0.9)$conf.int, 1)
  expect_no_match(footnotes(t), "stage")
})

test_that("each analysis of the response rate has its own participants", {
  d <- trial_of(c(7, 0), c(29, 18))
  d$A <- ifelse(d$AVALC == "PR", "Y", "N")
  d$B <- ifelse(seq_len(47) %in% c(1, 29), NA, d$A)
  d$C <- ifelse(d$TRT01A == "Salivary gland cancer", NA, "Y")
  t <- tlf_rates(d, c("All" = "A", "Without two" = "B", "First cohort" = "C"))
  all <- block(t, "All")
  expect_identical(unname(all[1, ]), c("29", "18"))
  expect_near(numbers(all[3, 1]), 100 * binom.test(7, 29)$conf.int, 1)
  expect_identical(unname(all[2:3, 2]), c("0", limits_text(0, 100 * binom.test(0, 18)$conf.int[2])))
  less <- block(t, "Without two")
  expect_identical(unname(less[1, ]), c("27", "18"))
  expect_count(less[2, 1], 6, 27)
  expect_identical(unname(block(t, "First cohort")[, 2]), c("0", "-", "-"))
  expect_equal(headers(t)[2], "Biliary tract cancer (N = 29)")
  d$A[1] <- "yes"
  expect_error(tlf_rates(d, "A"), "values other than Y, N and missing")
  expect_error(tlf_rates(rbind(d, d[1, ]), "B"), "more than one row")
  expect_identical(rownames(rows_of(tlf_rates(analyses = c("All" = "A")))),
                   c("All", "Participants", "With a response, n (%)", "95% confidence interval (%)"))
})

# Kaplan-Meier curve with Greenwood's variance, written out
product_limit <- function(time, event) {
  t <- sort(unique(time[event]))
  risk <- vapply(t, function(x) sum(time >= x), 0)
  died <- vapply(t, function(x) sum(time == x & event), 0)
  s <- cumprod(1 - died / risk)
  data.frame(t, s, v = cumsum(died / (risk * (risk - died))))
}
limits_at <- function(k, x) {
  i <- sum(k$t <= x)
  if (i == 0) return(c(1, NA, NA))
  if (k$s[i] == 0) return(c(0, NA, NA))
  w <- qnorm(0.975) * sqrt(k$v[i]) / log(k$s[i])
  c(k$s[i], k$s[i]^exp(-w), k$s[i]^exp(w))
}
first_below <- function(k, p) {
  i <- which(k$s <= p + 1e-9)[1]
  if (is.na(i)) NA else if (abs(k$s[i] - p) < 1e-9) mean(k$t[i + 0:1]) else k$t[i]
}

test_that("the times to events are those of a Kaplan-Meier curve written out", {
  x <- example_of("single_arm")
  for (code in c("PFS", "OS", "DOR")) {
    d <- x$adtte[x$adtte$PARAMCD == code, ]
    t <- tlf_survival(d, times = c(6, 12), least = 6)
    counts <- block(t, "Participants, n (%)")
    quarts <- block(t, "Time to the event (months)")
    at <- block(t, "Without an event (%)")
    for (j in seq_along(x$arms)) {
      z <- d[d$TRT01A == x$arms[j], ]
      event <- z$CNSR == 0
      expect_count(counts["With an event", j], sum(event), nrow(z))
      expect_count(counts["Censored", j], sum(!event), nrow(z))
      for (why in unique(z$EVNTDESC)) expect_count(counts[why, j], sum(z$EVNTDESC == why), nrow(z))
      if (nrow(z) < 6) {
        expect_true(all(quarts[, j] == "-", at[, j] == "-"))
        next
      }
      k <- product_limit(z$AVAL, event)
      for (i in 1:3) {
        want <- first_below(k, 1 - i / 4)
        if (is.na(want)) expect_match(quarts[i, j], "^NR") else expect_near(numbers(quarts[i, j])[1], want, 1)
      }
      for (i in 1:2) {
        m <- c(6, 12)[i]
        if (m > max(z$AVAL) && min(k$s) > 0) expect_identical(unname(at[i, j]), "-") else {
          want <- 100 * limits_at(k, m)
          expect_near(numbers(at[i, j]), want[!is.na(want)], 1)
        }
      }
      # Follow-up: being censored is the event
      follow <- first_below(product_limit(z$AVAL, !event), 0.5)
      cell <- unname(block(t, "Follow-up (months)")[1, j])
      if (is.na(follow)) expect_identical(cell, "NR") else expect_near(numbers(cell), follow, 1)
    }
  }
  # The limits of the median are the times at which the limits of the curve pass 50%
  d <- x$adtte[x$adtte$PARAMCD == "OS" & x$adtte$TRT01A == x$arms[1], ]
  k <- product_limit(d$AVAL, d$CNSR == 0)
  l <- vapply(k$t, function(m) limits_at(k, m)[2:3], c(0, 0))
  want <- c(k$t[which(l[1, ] <= 0.5)[1]], k$t[which(l[2, ] <= 0.5)[1]])
  expect_near(numbers(block(tlf_survival(d), "Time to the event (months)")[2, 1])[-1], want, 1)
})

test_that("times that cannot be used stop", {
  s <- read_study(example_study("single_arm"))
  d <- data.frame(USUBJID = 1:4, TRT01A = arm_labels(s)[1], AVAL = 1:4, CNSR = c(0, 1, 0, 2), EVNTDESC = "x")
  expect_identical(unname(block(tlf_survival(d), "Participants, n (%)")[c("With an event", "Censored"), 1]), c("2 (50.0)", "2 (50.0)"))
  # The curve reaches zero after 4 months in the second cohort, and ends at 50% in the first
  e <- rbind(d, transform(d, TRT01A = arm_labels(s)[2], CNSR = 0))
  at <- block(tlf_survival(e, times = c(4, 6)), "Without an event (%)")
  expect_identical(unname(at[, 2]), c("0.0 (-)", "0.0 (-)"))
  expect_match(at[1, 1], "^37.5 \\(")
  expect_identical(unname(at[2, 1]), "-")
  expect_error(tlf_survival(transform(d, AVAL = c(1, NA, 3, 4))), "missing or negative")
  expect_error(tlf_survival(transform(d, AVAL = -AVAL)), "missing or negative")
  expect_error(tlf_survival(transform(d, CNSR = NA)), "0 for an event")
  expect_error(tlf_survival(transform(d, TRT01A = NA)), "4 record(s) have no arm", fixed = TRUE)
  expect_error(fig_survival(d, least = 5), "No arm has 5 or more participants")
})

# What a figure draws, by the kind of its layer
drawn <- function(p, geom) {
  i <- which(vapply(p$layers, function(l) inherits(l$geom, geom), NA))
  ggplot2::ggplot_build(p)$data[[tail(i, 1)]]
}

test_that("the curves and the numbers at risk are those of the data", {
  x <- example_of("single_arm")
  d <- x$adtte[x$adtte$PARAMCD == "PFS", ]
  p <- fig_survival(d, by = 6)
  step <- drawn(p, "GeomStep")
  k <- product_limit(d$AVAL[d$TRT01A == x$arms[1]], d$CNSR[d$TRT01A == x$arms[1]] == 0)
  one <- step[step$group == 1, ]
  for (m in c(3, 8, 15)) expect_equal(one$y[max(which(one$x <= m))], limits_at(k, m)[1])
  expect_equal(unique(step$colour), unname(arm_colours(x$study)))
  risk <- p$layers[[length(p$layers)]]$data
  for (i in seq_len(nrow(risk))) {
    expect_identical(risk$text[i], as.character(sum(d$TRT01A == x$arms[risk$i[i]] & d$AVAL >= risk$time[i])))
  }
  # One mark for each time at which someone is censored, also before the first event
  marks <- drawn(p, "GeomLinerange")
  expect_equal(nrow(marks), nrow(unique(d[d$CNSR > 0, c("TRT01A", "AVAL")])))
  expect_true(any(marks$y == 1))
  expect_equal(marks$ymax - marks$ymin, rep(0.044, nrow(marks)))
  # A cohort with few participants is named and not drawn; the others keep their colours
  d <- x$adtte[x$adtte$PARAMCD == "DOR", ]
  p <- fig_survival(d, least = 6)
  expect_match(p$labels$caption, "Not drawn, with fewer than 6 participants: Salivary gland cancer.", fixed = TRUE)
  expect_equal(unique(drawn(p, "GeomStep")$colour), unname(arm_colours(x$study)[c(1, 3)]))
  for (q in list(p, fig_survival(x$adtte[x$adtte$PARAMCD == "PFS", ]), fig_survival(x$adtte[x$adtte$PARAMCD == "OS", ]),
                 fig_survival(), fig_waterfall(), fig_waterfall(x$adrs), fig_swimmer(), fig_swimmer(x$adex[1:9, ], x$admark))) {
    file <- withr::local_tempfile(fileext = ".png")
    expect_no_warning(ggplot2::ggsave(file, q, width = 6.4, height = fig_height(q), dpi = 72))
  }
})

test_that("the waterfall plot has a bar for each participant with a value", {
  x <- example_of("single_arm")
  p <- fig_waterfall(x$adrs)
  have <- x$adrs[!is.na(x$adrs$PCHGBEST), ]
  expect_equal(nrow(p$data), nrow(have))
  for (k in x$arms) {
    v <- p$data$value[p$data$arm == k]
    expect_equal(v, sort(have$PCHGBEST[have$TRT01A == k], decreasing = TRUE))
    expect_match(p$labels$caption, paste(k, sum(x$adrs$TRT01A == k) - length(v)), fixed = TRUE)
  }
  expect_setequal(unique(drawn(p, "GeomCol")$fill), response_colours[c("CR", "PR", "SD", "PD")])
  # A long bar is cut and the note says so
  d <- trial_of(1, 3)
  d$PCHGBEST <- c(-40, 180, 12)
  p <- fig_waterfall(d)
  expect_equal(p$data$shown, c(100, 12, -40))
  expect_match(p$labels$caption, "1 bar(s) above +100% are cut.", fixed = TRUE)
  d$AVALC[1] <- "?"
  expect_error(fig_waterfall(d), "Unknown best response: ?", fixed = TRUE)
})

test_that("the swimmer plot has a bar for each participant and only their marks", {
  x <- example_of("single_arm")
  who <- x$adrs$USUBJID[x$adrs$AVALC %in% c("CR", "PR")]
  d <- x$adex[x$adex$USUBJID %in% who, ]
  p <- fig_swimmer(d, x$admark)
  expect_equal(nrow(p$data), length(who))
  # Longest treatment at the top of each cohort
  for (k in unique(d$TRTA)) {
    z <- p$data[p$data$arm == k, ]
    expect_false(is.unsorted(z$end[order(z$row)]))
  }
  dots <- p$layers[[length(p$layers)]]$data
  own <- x$admark[x$admark$USUBJID %in% who, ]
  expect_equal(nrow(dots), nrow(own))
  expect_equal(sum(dots$mark == "First response"), length(who))
  expect_equal(nrow(p$layers[[2]]$data), sum(d$ONGOFL == "Y"))
  expect_match(p$labels$caption, "Arrow: treatment goes on")
  expect_no_match(fig_swimmer(transform(d, ONGOFL = "N"))$labels$caption, "Arrow")
  expect_error(fig_swimmer(rbind(d, d[1, ])), "more than one row")
  many <- data.frame(USUBJID = who[1], AVAL = 1:6, EVENT = letters[1:6])
  expect_error(fig_swimmer(d, many), "5 kinds of marks")
})

test_that("median lines are drawn where they can be read", {
  x <- example_of("single_arm")
  lines <- function(p) sum(vapply(p$layers, function(l) inherits(l$geom, "GeomSegment"), NA))
  # Three medians that stand apart, and three close to each other
  pfs <- x$adtte[x$adtte$PARAMCD == "PFS", ]
  os <- x$adtte[x$adtte$PARAMCD == "OS", ]
  p <- fig_survival(pfs)
  expect_match(p$labels$caption, "Dashed lines: median.", fixed = TRUE)
  drawn_at <- sort(drawn(p, "GeomSegment")$x)
  half <- vapply(x$arms, function(a) limits_at(product_limit(pfs$AVAL[pfs$TRT01A == a], pfs$CNSR[pfs$TRT01A == a] == 0), 0)[1], 0)
  expect_length(drawn_at, length(half))
  expect_equal(lines(fig_survival(os)), 0)
  expect_no_match(fig_survival(os)$labels$caption, "median")
  expect_equal(lines(fig_survival(os, medians = TRUE)), 2)
  expect_equal(lines(fig_survival(pfs, medians = FALSE)), 0)
  # Each line ends where the curve crosses one half
  for (i in seq_along(x$arms)) {
    fit <- km_fit(pfs$AVAL[pfs$TRT01A == x$arms[i]], pfs$CNSR[pfs$TRT01A == x$arms[i]] == 0)
    expect_true(min(fit$time[fit$surv <= 0.5]) %in% drawn_at)
  }
})

test_that("a legend is there if there is something to tell apart", {
  x <- example_of("single_arm")
  one <- x$adtte[x$adtte$PARAMCD == "OS" & x$adtte$TRT01A == x$arms[2], ]
  p <- fig_survival(one)
  expect_equal(p$theme$legend.position, "none")
  expect_equal(unique(drawn(p, "GeomStep")$colour), unname(arm_colours(x$study)[2]))
  expect_equal(unique(drawn(p, "GeomStep")$linetype), unname(arm_dashes(x$study)[2]))
  expect_equal(fig_survival()$theme$legend.position, "top")
  # Four long entries of the waterfall plot stand in as many rows as the width asks for
  rows <- function(p) p$guides$guides$fill$params$nrow
  expect_equal(rows(fig_waterfall(x$adrs)), 1)
  long <- setNames(best_responses, paste("Response of the target lesions:", names(best_responses)))
  expect_gt(rows(fig_waterfall(x$adrs, categories = long)), 1)
  expect_gt(fig_height(fig_waterfall(x$adrs, categories = long)), fig_height(fig_waterfall(x$adrs)))
})

test_that("many participants still give a figure that can be read", {
  x <- example_of("single_arm")
  letters_of <- function(p) Filter(function(l) inherits(l$geom, "GeomText"), p$layers)
  many <- function(n) data.frame(TRT01A = x$arms[1], PCHGBEST = seq(60, -90, length.out = n), AVALC = "SD")
  expect_equal(letters_of(fig_waterfall(many(20)))[[1]]$aes_params$angle, 0)
  expect_equal(letters_of(fig_waterfall(many(50)))[[1]]$aes_params$angle, 90)
  expect_length(letters_of(fig_waterfall(many(120))), 0)
  # Three cohorts below each other, or in two columns on a landscape page
  columns <- function(p) max(ggplot2::ggplot_build(p)$layout$layout$COL)
  expect_equal(columns(fig_waterfall(x$adrs)), 1)
  old <- knitr::opts_current$get("fig.width")
  withr::with_options(list(knitr.in.progress = TRUE), {
    knitr::opts_current$set(fig.width = 9.9)
    wide <- fig_waterfall(x$adrs)
    knitr::opts_current$set(fig.width = old)
  })
  expect_equal(columns(wide), 2)
  expect_lt(fig_height(wide), 5.4)
  long <- function(n) data.frame(USUBJID = seq_len(n), TRTA = x$arms[1], TRTDURM = seq_len(n), ONGOFL = "N")
  expect_s3_class(fig_swimmer(long(100))$theme$axis.text.y, "element_blank")
  expect_false(inherits(fig_swimmer(long(40))$theme$axis.text.y, "element_blank"))
  expect_lte(fig_height(fig_swimmer(long(200))), 8.2)
  for (p in list(fig_waterfall(many(50)), fig_waterfall(many(120)), fig_swimmer(long(100)))) {
    file <- withr::local_tempfile(fileext = ".png")
    expect_no_warning(ggplot2::ggsave(file, p, width = 6.4, height = fig_height(p), dpi = 72))
  }
})
