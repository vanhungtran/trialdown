# Page breaks, indentation, digits below each other, and shells like their tables

style_of <- function(ft, what, column = 1) ft$body$styles$pars[[what]]$data[, column]
stays <- function(ft) unname(style_of(ft, "keep_with_next"))
is_heading <- function(ft) unname(ft$body$styles$text$bold$data[, 1])
long_terms <- function(rows) data.frame(term = paste("Term", seq_len(rows)), n = "1 (1.0)")

test_that("a table breaks only between its groups", {
  x <- example_of("parallel")
  N <- arm_n(x$adsl[x$adsl$SAFFL == "Y", ])
  for (ft in list(tlf_ae_terms(x$adae, N), tlf_ae_terms(x$adae, N, severity = "AESEV", events = FALSE),
                  tlf_visits(x$adeff), tlf_baseline(x$adsl), tlf_baseline(), tlf_change(x$adlb))) {
    k <- stays(ft)
    n <- length(k)
    expect_gt(n, 14)
    heading <- is_heading(ft)
    # Row i + 1 starts a page only if it is a heading, and every heading may, except after
    # a first row that stands alone
    expect_identical(which(!k[-n]) + 1L, setdiff(which(heading), 1:2))
    # The notes stay with the last row, and the header is repeated
    expect_true(k[n])
    expect_true(ft$properties$opts_word$repeat_headers)
    expect_false(ft$properties$opts_word$split)
  }
})

test_that("a table of up to 14 rows stays whole, a long group breaks between its terms", {
  read_study(example_study())
  k <- stays(tlf_table(long_terms(14), level = rep(0:1, c(1, 13))))
  expect_true(all(k))
  k <- stays(tlf_table(long_terms(15), level = c(0, rep(1, 6), 0, rep(1, 7))))
  expect_identical(which(!k), 7L)
  # 30 rows: terms with two rows each below a class
  level <- c(0, rep(c(1, 2, 2), 9), 0, 1)
  k <- stays(tlf_table(long_terms(30), level = level))
  before <- which(!k) + 1
  expect_true(all(level[before] < 2))
  expect_identical(before, c(seq(5, 26, by = 3), 29))
  # The last term of a long group is not alone on the next page
  k <- stays(tlf_table(long_terms(30), level = c(0, rep(1, 29))))
  expect_identical(which(!k), 2:28)
})

test_that("rows are indented by their level in every table", {
  x <- example_of("parallel")
  N <- arm_n(x$adsl[x$adsl$SAFFL == "Y", ])
  left <- function(ft) setNames(style_of(ft, "padding.left"), ft$body$dataset[[1]])
  b <- left(tlf_baseline(x$adsl))
  expect_equal(b[c("Age (years)", "n", "Mean (SD)", "Sex", "Female")], c(5, 15, 15, 5, 15), ignore_attr = TRUE)
  s <- tlf_ae_terms(x$adae, N, severity = "AESEV", events = FALSE)
  expect_equal(left(s)[c("Any adverse event", "Nervous system disorders", "Headache", "Mild")], c(5, 5, 15, 25), ignore_attr = TRUE)
  expect_equal(headers(s)[1], "System organ class Preferred term Severity")
  d <- left(tlf_disposition(x$adsl))
  expect_equal(d[c("Screened", "Not randomised", "Randomised", "Treated", "Adverse event")], c(5, 15, 5, 15, 25), ignore_attr = TRUE)
  # Without a heading above them the rows stand at the edge
  expect_equal(unique(left(tlf_sets(x$adsl))), 5)
  e <- tlf_effect()
  expect_equal(style_of(e, "padding.left"), c(5, 5, 5, 5, 15, 15, 15), ignore_attr = TRUE)
  own <- tlf_table(data.frame(Part = c("a", "a", "b"), Row = 1:3, n = 4:6), group = "Part")
  expect_equal(left(own), c(a = 5, "1" = 15, "2" = 15, b = 5, "3" = 15))
  expect_equal(is_heading(own), c(TRUE, FALSE, FALSE, TRUE, FALSE))
})

# Where the last digit before the decimal point of the k-th number of each cell stands, in
# points from the left edge of the column
digit_at <- function(ft, column, k, size = 9) {
  text <- ft$body$dataset[[column]]
  left <- style_of(ft, "padding.left", column)
  at <- gregexpr("[<>\u2212]*[0-9]+(\\.[0-9]+)?", text)
  vapply(seq_along(text), function(i) {
    start <- at[[i]][k]
    if (is.na(start) || start < 1) return(NA_real_)
    whole <- sub("\\..*$", "", regmatches(text, at)[[i]][k])
    left[i] + size * text_em(paste0(substr(text[i], 1, start - 1), whole))
  }, 0)
}

test_that("digits stand below each other, in Calibri and in Arial", {
  for (font in c("Calibri", "Arial", "Times New Roman")) {
    study <- read_study(example_study())
    study$font <- font
    the$study <- study
    d <- example_trial_data(study)
    N <- arm_n(d$adsl[d$adsl$SAFFL == "Y", ])
    ae <- tlf_ae_terms(d$adae, N)
    for (j in ae$col_keys[-1]) {
      # Count, percentage and number of events
      for (k in 1:3) expect_lt(diff(range(digit_at(ae, j, k), na.rm = TRUE)), 0.6)
    }
    b <- tlf_baseline(d$adsl)
    for (j in b$col_keys[-1]) expect_lt(diff(range(digit_at(b, j, 1), na.rm = TRUE)), 0.3)
    v <- tlf_change(d$adlb)
    change <- which(v$body$dataset$label == "Change, mean (SD)")
    for (j in v$col_keys[-1]) {
      expect_lt(diff(range(digit_at(v, j, 1), na.rm = TRUE)), 0.3)
      expect_lt(max(abs(digit_at(v, j, 2)[change] - digit_at(v, j, 2)[change - 1])), 0.6)
    }
    # The figure space of Calibri is wider than its digits
    text <- paste(unlist(ae$body$dataset), collapse = "")
    expect_identical(grepl("\u2002", text), font == "Calibri")
    expect_identical(grepl("\u2007", text), font != "Calibri")
    # A cell begins with its number
    expect_no_match(unlist(ae$body$dataset[-1]), "^[^0-9]")
  }
})

test_that("numbers stand at the same place in every column of a table of arms", {
  x <- example_of("dose_escalation")
  N <- arm_n(x$adsl[x$adsl$SAFFL == "Y", ], "TRT01A")
  ft <- tlf_ae_overview(x$adae, N)
  at <- vapply(ft$col_keys[-1], function(j) digit_at(ft, j, 1)[1], 0)
  # A column that holds only zeros too
  expect_true(any(vapply(ft$body$dataset[-1], function(v) all(v[-1] == "0"), NA)) || length(at) == 5)
  expect_lt(diff(range(at)), 0.3)
  # A mean with three significant digits is not a count with a percentage
  expect_identical(unname(plain(unlist(tlf_pk(x$adpp)$body$dataset))), unname(unlist(tlf_pk(x$adpp)$body$dataset)))
})

test_that("cells keep their text apart from the blanks that align them", {
  read_study(example_study())
  v <- c("5 (5.9) 5", "12 (14.1) 113", "2 (100) 2", "0", "-", "24.5 (5.9)", "\u22124.3 (10.1)", "1.8 (1.3 to NR)",
         "<0.001", "0.021", "Not met", "", "XX.X (XX.X)", "3 or more")
  l <- line_up(v)
  expect_identical(plain(l$text), v)
  expect_identical(which(!l$numeric), c(11L, 12L, 14L))
  expect_identical(l$text[1], "5 \u2002\u2002(5.9) \u2002\u20025")
  expect_identical(l$text[2], "12 \u2002(14.1) 113")
  expect_identical(l$text[3], "2 (100) \u2005\u2002\u2002\u20022")
  # Numbers with other decimals, or in another block, do not move each other
  expect_identical(line_up(c("28.5, 46.5", "9, 100"))$text, c("28.5, 46.5", "9, 100"))
  expect_identical(line_up(c("1 to 5", "2 to 10"), 1:2)$text, c("1 to 5", "2 to 10"))
  expect_identical(line_up(c("1 to 5", "2 to 10"))$text, c("1 to \u20025", "2 to 10"))
})

test_that("a listing prints controlled terms in sentence case", {
  read_study(example_study())
  ae <- data.frame(USUBJID = "DEMO-01-001", AETERM = "HEADACHE at NIGHT", AEDECOD = "COVID-19", AEREL = "NOT RELATED",
                   AEOUT = "RECOVERED/RESOLVED", AEACN = "DOSE NOT CHANGED", RACE = "BLACK OR AFRICAN AMERICAN",
                   DCSREAS = "DEATH DUE TO COVID-19", CMDECOD = "ACETYLSALICYLIC ACID", AESEV = "Mild", AESER = "N")
  columns <- setNames(names(ae), names(ae))
  cells <- function(...) unlist(tlf_listing(ae, columns, ...)$body$dataset, use.names = FALSE)
  expect_identical(cells(), c("DEMO-01-001", "HEADACHE at NIGHT", "COVID-19", "Not related", "Recovered/resolved",
                              "Dose not changed", "Black or African American", "Death due to COVID-19",
                              "ACETYLSALICYLIC ACID", "Mild", "N"))
  expect_identical(cells(sentence_case = FALSE), unlist(ae, use.names = FALSE))
  own <- cells(sentence_case = "CMDECOD")
  expect_identical(own[9], "Acetylsalicylic acid")
  expect_identical(own[4], "NOT RELATED")
  # Short terms stay on one line when a long text needs more room than there is
  long <- data.frame(id = "DEMO-01-0001", text = strrep("general disorders and administration site conditions ", 3),
                     rel = "NOT RELATED", acn = "DOSE NOT CHANGED", out = "NOT RECOVERED/NOT RESOLVED")
  t <- tlf_listing(long, c(Participant = "id", Event = "text", Related = "rel", Action = "acn", Outcome = "out"),
                   orientation = "portrait")
  need <- vapply(t$body$dataset, text_inches, 0, size = 8)
  expect_identical(which(need > t$body$colwidths), c(c2 = 2L))
  # A reason in capitals is a row label of the disposition
  d <- example_trial_data()$adsl
  small <- rownames(rows_of(tlf_disposition(d)))
  d$DCSREAS <- toupper(d$DCSREAS)
  expect_identical(rownames(rows_of(tlf_disposition(d))), small)
  # Ages and days stand below each other at the left edge
  t <- tlf_listing(data.frame(id = c("a", "b"), AGE = c(9, 10)), c(Participant = "id", Age = "AGE"))
  expect_gt(style_of(t, "padding.left", 2)[1], style_of(t, "padding.left", 2)[2])
  expect_equal(style_of(t, "padding.left", 2)[2], 5)
})

test_that("a heading of a listing has two lines at most if there is room", {
  columns <- c(Participant = "id", "Reason for leaving the trial" = "why", "Last day in the trial" = "day",
               "Full analysis set" = "fas")
  d <- data.frame(id = "DEMO-01-0001", why = "Withdrawal of consent", day = 114, fas = "Y")
  lines <- function(names, total) {
    w <- listing_widths(d, names, total)
    vapply(seq_along(names), function(j) {
      # Words fill a line up to the width of the column, as in Word
      n <- 1
      line <- ""
      for (word in strsplit(names[j], " ")[[1]]) {
        longer <- trimws(paste(line, word))
        if (nzchar(line) && text_inches(longer, 8, bold = TRUE) > w[j] - 0.16 + 1e-6) {
          n <- n + 1
          line <- word
        } else line <- longer
      }
      n
    }, 0)
  }
  expect_true(all(lines(names(columns), 9.7) <= 2))
  # The text comes first: without room for both, it stays on one line
  w <- listing_widths(d, names(columns), 3.6)
  expect_gte(w[2] - 0.16 + 1e-6, text_inches("Withdrawal of consent", 8))
  expect_equal(two_lines("Sex", 8), text_inches("Sex", 8, bold = TRUE))
})

test_that("the shell of a listing shows what the columns hold", {
  read_study(example_study())
  t <- tlf_listing(NULL, c(Participant = "USUBJID", Event = "AEDECOD", "First day" = "ASTDY", Death = "DTHDT", Arm = "TRTA"))
  expect_identical(unlist(t$body$dataset[1, ], use.names = FALSE), c("Xxxxxx", "Xxxxxx", "XX", "DD Mon YYYY", "Xxxxxx"))
  expect_identical(t$footer$dataset[[1]], "Shell: XX stands for a number. Xxxxxx stands for text.")
})

# Header, notes and rows of a shell and of the same table with data
alike <- function(shell, table, rows = TRUE) {
  head_of <- function(ft) {
    x <- flextable::information_data_chunk(ft)
    x <- x[x$.part == "header", ]
    gsub("N = ([0-9]+|XX)", "N", tapply(x$txt, list(x$.row_id, x$.col_id), paste, collapse = " "))
  }
  notes_of <- function(ft) ft$footer$dataset[[1]]
  testthat::expect_identical(head_of(shell), head_of(table))
  testthat::expect_identical(utils::head(notes_of(shell), -1), utils::head(notes_of(table), -1))
  labels <- function(ft) gsub("N = ([0-9]+|XX)", "N", rownames(rows_of(ft)))
  if (rows) testthat::expect_identical(labels(shell), labels(table))
}

test_that("a shell has the header, the rows and the notes of its table", {
  x <- example_of("parallel")
  safe <- x$adsl[x$adsl$SAFFL == "Y", ]
  N <- arm_n(safe)
  alike(tlf_baseline(), tlf_baseline(x$adsl))
  alike(tlf_disposition(), tlf_disposition(x$adsl), rows = FALSE)
  alike(tlf_sets(), tlf_sets(x$adsl))
  alike(tlf_ae_overview(), tlf_ae_overview(x$adae, N))
  alike(tlf_ae_terms(), tlf_ae_terms(x$adae, N), rows = FALSE)
  alike(tlf_ae_terms(severity = "AESEV", events = FALSE, at_least = 5),
        tlf_ae_terms(x$adae, N, severity = "AESEV", events = FALSE, at_least = 5), rows = FALSE)
  alike(tlf_terms(), tlf_terms(x$adcm, N), rows = FALSE)
  alike(tlf_visits(visits = paste(c("Baseline", "Week 4", "Week 8", "Week 12"))), tlf_visits(x$adeff))
  alike(tlf_shift(), tlf_shift(x$adlb[x$adlb$PARAMCD == "ALT" & x$adlb$AVISIT == "Week 12", ]))
  p <- unique(x$adlb$PARAM)
  alike(tlf_change(at = "Week 12", params = as.character(p)), tlf_change(x$adlb))
  s <- example_of("single_arm")
  alike(tlf_response(), tlf_response(s$adrs))
  alike(tlf_rates(analyses = c("All" = "DCRFL")), tlf_rates(s$adrs, c("All" = "DCRFL")))
  alike(tlf_survival(), tlf_survival(s$adtte[s$adtte$PARAMCD == "PFS", ]), rows = FALSE)
  e <- example_of("dose_escalation")
  # Six columns: the quartiles have a row of their own in both
  alike(tlf_baseline(), tlf_baseline(e$adsl[e$adsl$RANDFL == "Y", ]))
  expect_true("Q1, Q3" %in% rownames(rows_of(tlf_baseline())))
  one <- e$advs[e$advs$PARAMCD == e$advs$PARAMCD[1], ]
  alike(tlf_visits(arm = "TRTA", visits = as.character(unique(one$AVISIT))), tlf_visits(one, arm = "TRTA"))
  alike(tlf_pk(params = as.character(unique(e$adpp$PARAM))), tlf_pk(e$adpp))
})

test_that("the decimals of a shell follow the data", {
  read_study(example_study())
  m <- rows_of(tlf_baseline(vars = c(Age = "AGE", Weight = "WEIGHTBL", Dose = "DOSE"), digits = c(DOSE = 2)))
  expect_identical(unname(m[rownames(m) == "Mean (SD)", 1]), c("XX.X (XX.X)", "XX.XX (XX.XX)", "XX.XXX (XX.XXX)"))
  expect_identical(unname(m[rownames(m) == "Minimum, maximum", 1]), c("XX, XX", "XX.X, XX.X", "XX.XX, XX.XX"))
  expect_true("XX.XX (XX.XX)" %in% rows_of(tlf_visits(digits = 1)))
  expect_identical(unname(rows_of(tlf_change(digits = c(1, 0)))[c(3, 8), 1]), c("XX.XX (XX.XX)", "XX.X (XX.X)"))
})

test_that("tables by visit give the number of participants per arm", {
  x <- example_of("parallel")
  top <- function(ft) unlist(ft$header$dataset[1, ], use.names = FALSE)
  n <- tapply(x$adeff$USUBJID, factor(x$adeff$TRTP, x$arms), function(v) length(unique(v)))
  expect_identical(unique(top(tlf_visits(x$adeff))[-1]), paste0(x$arms, "\n(N = ", n, ")"))
  expect_identical(unique(top(tlf_visits(x$adeff, N = c("Product X" = 90)))[-1]), c("Product X\n(N = 90)", "Vehicle"))
  # Data without the column USUBJID have no such number
  expect_identical(unique(top(tlf_visits(x$adeff[names(x$adeff) != "USUBJID"]))[-1]), x$arms)
})

test_that("many arms, long names and tables without events fit the page", {
  study <- read_study(example_study("dose_escalation"))
  names <- paste(c("Placebo", "10 mg", "30 mg", "100 mg", "300 mg"), "once daily by mouth in the fasted state")
  study$arms <- Map(function(a, l) replace(a, "label", l), study$arms, names)
  the$study <- study
  for (ft in list(tlf_baseline(), tlf_ae_terms(), tlf_ae_overview(), tlf_visits(), tlf_disposition(), tlf_change())) {
    size <- unique(c(ft$body$styles$text$font.size$data[, -1]))
    expect_equal(sum(ft$body$colwidths), page_width())
    expect_length(unique(round(ft$body$colwidths[-1], 6)), 1)
    # No number is wrapped, and the header breaks between its words only
    for (j in seq_along(ft$col_keys)[-1]) {
      text <- ft$body$dataset[[j]]
      expect_true(all(text_inches(text, size) + style_of(ft, "padding.left", j) / 72 <= ft$body$colwidths[j] + 1e-6 | !nzchar(text)))
      expect_lte(longest_word(headers(ft)[j], size, bold = TRUE), ft$body$colwidths[j])
    }
  }
  x <- example_of("parallel")
  N <- arm_n(x$adsl[x$adsl$SAFFL == "Y", ])
  m <- rows_of(tlf_ae_terms(x$adae[0, ], N))
  expect_identical(dimnames(m)[[1]], "Any adverse event")
  expect_identical(unname(m[1, ]), c("0", "0"))
  expect_true(all(rows_of(tlf_ae_overview(x$adae[0, ], N)) == "0"))
})

test_that("a table of the user can have groups and levels, and be changed with flextable", {
  read_study(example_study())
  x <- data.frame(Part = c("Morning", "Morning", "Evening"), Dose = c("5 mg", "10 mg", "5 mg"),
                  Participants = c("9 (15.0)", "51 (85.0)", "60 (100)"))
  a <- tlf_table(x, group = "Part")
  expect_identical(a$col_keys, c("c1", "c2"))
  expect_identical(a$body$dataset$c1, c("Morning", "5 mg", "10 mg", "Evening", "5 mg"))
  expect_identical(plain(a$body$dataset$c2), c("", "9 (15.0)", "51 (85.0)", "", "60 (100)"))
  y <- data.frame(Dose = a$body$dataset$c1, Participants = plain(a$body$dataset$c2), depth = c(0, 1, 1, 0, 1))
  b <- tlf_table(y, level = "depth")
  expect_identical(b$body$dataset, a$body$dataset)
  expect_identical(tlf_table(y[1:2], level = y$depth)$body$styles$pars$padding.left$data, a$body$styles$pars$padding.left$data)
  expect_error(tlf_table(y, level = 0:1), "level needs one number per row", fixed = TRUE)
  expect_error(tlf_table(x, group = "part"), "Column not found: part", fixed = TRUE)
  expect_error(tlf_table(x, widths = 1:2), "widths needs 3 values, not 2", fixed = TRUE)
  ft <- flextable::bold(a, i = 3, j = "c2")
  expect_true(ft$body$styles$text$bold$data[3, "c2"])
  # One column, and no rows
  expect_s3_class(tlf_table(data.frame(a = "x")), "flextable")
  expect_s3_class(tlf_table(data.frame(a = c(strrep("long heading ", 20), "x")), level = 0:1), "flextable")
  expect_s3_class(tlf_table(x[0, ]), "flextable")
})
