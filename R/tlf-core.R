# Shared parts of the tables. Every table is first a data frame with the columns
# `label` and `level` (0 heading, 1 row, 2 below that row, ...) and one text column
# per arm. output_ft() adds the header and the widths, and result_ft() makes the
# flextable: indentation, digits below each other, and breaks between the groups.
# tlf_table() uses the same result_ft().

need <- function(data, columns) {
  columns <- unlist(columns)
  missing <- setdiff(columns, names(data))
  if (length(missing)) {
    stop2("Column not found: ", paste(missing, collapse = ", "),
          ". The data have ", paste(names(data), collapse = ", "), ".")
  }
  invisible(TRUE)
}

#' Labels of the arms
#'
#' `arm_labels()` gives the labels under `arms:` in `study.yml`, in their order. Tables,
#' figures and models should use this order. `control_arm()` gives the label of the arm
#' with which the others are compared: the one marked `control: true`, else the last one.
#'
#' @inheritParams cover_page
#' @return A character vector. `control_arm()` gives one label, which is empty for a
#'   single-arm trial.
#' @export
#' @examples
#' study <- read_study(example_study())
#' arm_labels(study)
#' control_arm(study)
arm_labels <- function(study = current_study()) {
  vapply(study$arms, function(a) as.character(a$label %||% a$id %||% "[arm]"), "")
}

# In a within-person trial the sequences are the two allocations to the sites;
# placeholders are replaced by the labels the simulated data carry
sequence_labels <- function(study) {
  if (is_within_person(study)) return(within_allocations(study)$label)
  as.character(unlist(study$sequences))
}

# "Placebo" is written small within a sentence, a name such as "NaCl" is not
in_text <- function(label) sub("^([A-Z])([a-z]+)\\b", "\\L\\1\\E\\2", label, perl = TRUE)

# Columns of a shell: sequences if the arm column holds them, else arms
column_labels <- function(arm, study) {
  s <- sequence_labels(study)
  if (length(s) && grepl("SEQ", arm, ignore.case = TRUE)) s else arm_labels(study)
}

# Treatment values as a factor in the order of study.yml; ids become labels.
# A column with the treatment sequence keeps the order of the sequences.
as_arm <- function(x, study = current_study()) {
  labels <- arm_labels(study)
  ids <- arm_ids(study)
  x <- as.character(x)
  x[!is.na(x) & !nzchar(trimws(x))] <- NA
  sequences <- sequence_labels(study)
  if (length(sequences) && !all(is.na(x)) && all(x %in% c(sequences, NA))) {
    return(factor(x, sequences))
  }
  if (is_external_control(study)) {
    ext <- external_labels(study)["External"]
    ext_id <- as.character(study$external_control$label %||% "")
    if (any(x %in% c(unname(ext), ext_id), na.rm = TRUE)) {
      labels <- c(labels, unname(ext))
      ids <- c(ids, ext_id)
    }
  }
  hit <- match(x, ids)
  x <- ifelse(!x %in% labels & !is.na(hit), labels[hit], x)
  unknown <- setdiff(unique(x[!is.na(x)]), labels)
  if (length(unknown)) {
    stop2("The data have an arm that study.yml does not list: ", paste(unknown, collapse = ", "),
          ". Known: ", paste(labels, collapse = ", "), ".")
  }
  factor(x, labels)
}

#' Number of participants per arm
#'
#' The denominators of the event tables. In a cross-over trial give it a data
#' frame with one row per participant and treatment received, so that each
#' treatment has its own denominator.
#'
#' @param data Data frame with the participants of the analysis set.
#' @param arm,id Names of the columns with the arm and the participant.
#' @param total Add the number of all participants, as `Total`? The event tables
#'   then have a column for it. By default only in a single-arm trial with several
#'   cohorts, which all receive the same treatment. It is not possible if a participant
#'   is in several arms.
#' @inheritParams cover_page
#' @return A named integer vector in the order of `arms:` in `study.yml`.
#' @export
#' @examples
#' study <- read_study(example_study())
#' d <- example_trial_data(study)
#' arm_n(d$adsl, "TRT01A")
arm_n <- function(data, arm = "TRT01A", id = "USUBJID", total = has_total(study),
                  study = current_study()) {
  need(data, c(arm, id))
  a <- as_arm(data[[arm]], study)
  n <- vapply(split(as.character(data[[id]]), a), function(v) length(unique(v)), 1L)
  n <- n[n > 0]
  if (!total) return(n)
  all <- length(unique(as.character(data[[id]])[!is.na(a)]))
  if (all < sum(n)) stop2("A participant is in several arms, so there is no total.")
  c(n, Total = all)
}

# Rows of a column of a table: those of an arm, or all of them
in_column <- function(arm, column) column == "Total" | arm == column

#' Numbers as the tables print them
#'
#' `fmt_num()` gives a number a fixed count of decimals. `fmt_p()` prints
#' p-values with three decimals and small ones as "<0.001". Use them for numbers
#' in the text and in your own tables, so that they agree with the other tables.
#'
#' A final 5 is rounded away from zero, as the `ROUND` function of SAS does.
#' [sprintf()] and [round()] go to the even digit: 1 of 16 participants is 6.3%
#' here and 6.2% there.
#'
#' @param x Numeric vector.
#' @param digits Decimal places.
#' @return A character vector, with `"-"` for missing values.
#' @export
#' @examples
#' fmt_num(100 * 1 / 16)
#' sprintf("%.1f", 100 * 1 / 16)
#' fmt_p(c(0.0496, 0.0002))
fmt_num <- function(x, digits = 1) {
  out <- formatC(round_half(x, digits), format = "f", digits = digits, big.mark = "")
  out[is.na(x) | !is.finite(x)] <- "-"
  # No "-0.0"
  sub("^-(0(\\.0+)?)$", "\\1", out)
}

#' @rdname fmt_num
#' @export
fmt_p <- function(x) ifelse(is.na(x), "-", ifelse(x < 0.001, "<0.001", fmt_num(x, 3)))

# The small number catches a 5 that the computer stores as 4.999...
round_half <- function(x, digits) {
  p <- 10^digits
  sign(x) * floor(abs(x) * p + 0.5 + sqrt(.Machine$double.eps)) / p
}

# "12 (24.0)"; 0 without and 100 without decimals
n_pct <- function(n, N, digits = 1) {
  # ifelse() takes its length from the test, so a single N must be repeated
  N <- rep_len(N, length(n))
  p <- 100 * n / N
  pct <- ifelse(n == N, "100", fmt_num(p, digits))
  ifelse(n == 0, "0", ifelse(N == 0, "-", paste0(n, " (", pct, ")")))
}

decimals <- function(x, most = 3) {
  x <- x[is.finite(x)]
  if (!length(x)) return(0)
  for (d in 0:most) if (all(abs(x - round(x, d)) < 1e-8)) return(d)
  most
}

# Quartiles as in SAS (PCTLDEF = 5), which is type 2 in R
quart <- function(x, p) unname(quantile(x, p, type = 2, na.rm = TRUE))

describe <- function(x, digits = NULL) {
  x <- x[!is.na(x)]
  d <- digits %||% decimals(x)
  if (!length(x)) return(c("0", "-", "-", "-"))
  c(length(x),
    paste0(fmt_num(mean(x), d + 1), " (", if (length(x) > 1) fmt_num(sd(x), d + 1) else "-", ")"),
    paste0(fmt_num(median(x), d + 1), " (", fmt_num(quart(x, 0.25), d + 1), ", ", fmt_num(quart(x, 0.75), d + 1), ")"),
    paste0(fmt_num(min(x), d), ", ", fmt_num(max(x), d)))
}
describe_labels <- c("n", "Mean (SD)", "Median (Q1, Q3)", "Minimum, maximum")

# The numbers of describe() in a shell, for raw values with so many decimals
describe_shell <- function(digits = NULL) {
  raw <- xx(digits %||% 0)
  more <- xx((digits %||% 0) + 1)
  c("XX", sprintf("%s (%s)", more, more), sprintf("%s (%s, %s)", more, more, more), paste0(raw, ", ", raw))
}

# With five or more value columns the quartiles get a row of their own: the cells
# would not fit on one line
describe_rows <- function(cells) {
  if (ncol(cells) < 5) return(table_rows(describe_labels, 1, cells))
  middle <- cells[3, ]
  quartiles <- sub("^[^(]*\\((.*)\\)$", "\\1", middle)
  cells <- rbind(cells[1:2, ], sub(" \\(.*$", "", middle), quartiles, cells[4, ])
  table_rows(c(describe_labels[1:2], "Median", "Q1, Q3", describe_labels[4]), 1, cells)
}

describe_note <- "SD: standard deviation; Q1, Q3: first and third quartile."
describe_decimals <- "Mean, SD, median and quartiles have one decimal more than the data."

table_rows <- function(label, level, cells) {
  cells <- as.data.frame(cells, check.names = FALSE, stringsAsFactors = FALSE)
  cbind(data.frame(label = label, level = level), cells)
}

heading_row <- function(label, columns, level = 0) {
  cells <- as.data.frame(as.list(rep("", length(columns))), col.names = columns)
  names(cells) <- columns
  table_rows(label, level, cells)
}

shell_n <- function(arms) setNames(rep("XX", length(arms)), arms)

# Participants per column for the header: those the user gives, or else those with a
# record in the data. Data without the column USUBJID give none.
header_n <- function(N, data, arm, columns) {
  if (!is.null(N)) return(N)
  if (!"USUBJID" %in% names(data)) return(NULL)
  id <- as.character(data$USUBJID)
  vapply(setNames(nm = columns), function(k) length(unique(id[!is.na(arm) & in_column(arm, k)])), 1L)
}

with_n <- function(columns, n, printed = columns) {
  has <- columns %in% names(n)
  printed[has] <- paste0(printed[has], "\n(N = ", n[columns[has]], ")")
  printed
}

# Terms that CDISC writes in capitals, as "NOT RELATED", in sentence case. Text that is
# not entirely in capitals, words with a digit such as COVID-19 and abbreviations stay.
in_sentence_case <- function(x) {
  code <- !is.na(x) & x == toupper(x) & (grepl("[A-Z]{4}", x) | x %in% c("LOW", "YES", "NO"))
  if (!any(code)) return(x)
  # The odds ratio is written like the word
  keep <- c(setdiff(abbreviation_dictionary()$term, "OR"), "COVID", "NOS", "US", "USA", "UK")
  names_of <- c("African", "American", "Indian", "Alaska", "Native", "Hawaiian", "Pacific", "Islander", "Asian",
                "Hispanic", "Latino")
  lower <- function(s) {
    word <- regmatches(s, gregexpr("[^ /,;()]+|[ /,;()]+", s))[[1]]
    plain <- !grepl("[0-9]", word) & !word %in% keep
    word[plain] <- tolower(word[plain])
    named <- match(word, tolower(names_of))
    word[!is.na(named)] <- names_of[named[!is.na(named)]]
    s <- paste(word, collapse = "")
    paste0(toupper(substr(s, 1, 1)), substring(s, 2))
  }
  x[code] <- vapply(unique(x[code]), lower, "")[x[code]]
  x
}

# Widths of the characters from the blank to "~" in thousandths of the font size. With
# them the tables are the same on every computer. Other fonts count as Arial, scaled by
# the width of their digits.
calibri_widths <- c(
  226, 326, 401, 498, 507, 715, 682, 221, 303, 303, 498, 498, 250, 306, 252, 386,
  rep(507, 10), 268, 268, 498, 498, 498, 463, 894,
  579, 544, 533, 615, 488, 459, 631, 623, 252, 319, 520, 420, 855,
  646, 662, 517, 673, 543, 459, 487, 642, 567, 890, 519, 487, 468, 307, 386, 307, 498, 498, 291,
  479, 525, 423, 525, 498, 305, 471, 525, 230, 239, 455, 230, 799,
  525, 527, 525, 525, 349, 391, 335, 525, 452, 715, 433, 453, 395, 314, 460, 314, 498
)
arial_widths <- c(
  278, 278, 355, 556, 556, 889, 667, 191, 333, 333, 389, 584, 278, 333, 278, 278,
  rep(556, 10), 278, 278, 584, 584, 584, 556, 1015,
  667, 667, 722, 722, 667, 611, 778, 722, 278, 500, 667, 556, 833,
  722, 778, 667, 778, 722, 667, 611, 722, 667, 944, 667, 667, 611, 278, 278, 278, 469, 556, 333,
  556, 556, 500, 556, 556, 278, 556, 556, 222, 222, 500, 222, 833,
  556, 556, 556, 556, 333, 500, 278, 556, 500, 722, 500, 500, 500, 334, 260, 334, 584
)
digit_widths <- c(
  "Times New Roman" = 500, Cambria = 554, Georgia = 614, Verdana = 636, Tahoma = 546, "Segoe UI" = 539,
  "Trebuchet MS" = 524, Garamond = 469, "Book Antiqua" = 500, "Palatino Linotype" = 500, "Century Gothic" = 554
)

# Width of text in units of the font size
text_em <- function(x, bold = FALSE) {
  font <- trial_font()
  w <- if (font == "Calibri") calibri_widths else arial_widths
  if (font %in% names(digit_widths)) w <- w * digit_widths[[font]] / 556
  if (bold) w <- w * if (font == "Calibri") 1.03 else 1.06
  like <- function(s) w[utf8ToInt(s) - 31]
  one <- function(s) {
    code <- utf8ToInt(s)
    v <- w[match(code, 32:126)]
    v[code == 0x2212] <- like("<")
    v[code %in% c(0x2002, 0x2007)] <- like("0")
    v[code %in% c(0x2005, 0x2008)] <- like(".")
    v[code == 0x2003] <- 1000
    v[code == 0x200b] <- 0
    v[is.na(v)] <- like("n")
    sum(v) / 1000
  }
  x <- enc2utf8(x)
  u <- unique(x)
  unname(vapply(u, one, 0)[match(x, u)])
}

# Width of text in inches; of several lines the longest counts
text_inches <- function(x, size, bold = FALSE) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  u <- unique(x)
  w <- vapply(strsplit(u, "\n", fixed = TRUE), function(l) max(0, text_em(l, bold)), 0)
  w[match(x, u)] * size / 72
}

longest_word <- function(x, size, bold = FALSE) {
  max(0, text_inches(unlist(strsplit(unique(as.character(x)), "[ \n]")), size, bold))
}

# Word breaks a line after a hyphen, also between a sign and its number. After a
# true minus it does not.
minus <- function(x) gsub("(^|[ (])-(?=[0-9])", "\\1\u2212", x, perl = TRUE)

# Long sequences of a cross-over trial break after "then"
break_then <- function(x, width = 16) {
  vapply(strsplit(x, "(?<= then) ", perl = TRUE), function(s) {
    out <- s[1]
    for (part in s[-1]) {
      line <- sub("^.*\n", "", out)
      out <- paste0(out, if (nchar(line) + 1 + nchar(part) > width) "\n" else " ", part)
    }
    out
  }, "")
}

# Blanks that fill a width, given in units of the font size: some as wide as a digit and
# at most one as wide as a point. The figure space of Calibri is wider than its digits,
# so the en space takes its place.
blanks <- function(width) {
  calibri <- trial_font() == "Calibri"
  digit <- text_em("0")
  n <- floor(width / digit + 0.25)
  point <- width - n * digit > text_em(".") / 2
  paste0(ifelse(point, if (calibri) "\u2005" else "\u2008", ""), strrep(if (calibri) "\u2002" else "\u2007", n))
}

# A number as the tables print it, "XX.X" of a shell, or a sign that stands for a number
number_pattern <- "[<>]?\u2212?(?:[0-9]+|X+)(?:\\.[0-9X]+)?|\\bN[ACER]\\b|(?<!\\w)-(?!\\w)"

# Digits below each other. The numbers of a cell after the first get blanks in front, so
# that each stands under the same number of the cells above. The blanks go before a
# bracket: "5  (5.9)". The first number keeps its text and is placed by the left
# indentation of the cell (see place_numbers()), so that the cells can be copied to a
# spreadsheet. Counts with percentages agree in the whole column, other numbers with
# those of their block that have the same decimals.
#
# Returns the text and which cells start with a number, and in units of the font size:
# first, the width of the whole part of that number in each cell; lead, the widest of
# them; rest, the widest text after it; words, the widest cell that is not a number.
line_up <- function(x, block = rep(1, length(x)), counts = TRUE) {
  at <- gregexpr(number_pattern, x, perl = TRUE)
  number <- regmatches(x, at)
  text <- regmatches(x, at, invert = TRUE)
  form <- vapply(text, paste, "", collapse = "#")
  numeric <- grepl("^#(([ (),;/%]|to|of)+#)*[ (),;/%]*$", form)
  whole <- lapply(number, sub, pattern = "\\.[0-9X]+$", replacement = "")
  part <- Map(function(n, w) substring(n, nchar(w) + 1), number, whole)
  pick <- function(l, i, j) vapply(l[i], `[`, "", j)
  count <- counts & grepl("^# \\(#\\)( #)?$", form)
  count[count] <- !nzchar(pick(part, count, 1))
  kind <- ifelse(count, "count", paste(block, form, vapply(part, function(p) paste(nchar(p), collapse = " "), "")))
  for (i in split(which(numeric), kind[numeric])) {
    for (j in seq_len(max(lengths(number[i])))[-1]) {
      k <- i[lengths(number[i]) >= j]
      between <- pick(text, k, j)
      width <- text_em(paste0(pick(part, k, j - 1), between, pick(whole, k, j)))
      blank <- blanks(max(width) - width)
      between <- ifelse(endsWith(between, "("), paste0(sub("\\($", "", between), blank, "("), paste0(between, blank))
      for (r in seq_along(k)) text[[k[r]]][j] <- between[r]
    }
  }
  out <- x
  out[numeric] <- vapply(which(numeric), function(r) paste0(text[[r]], c(number[[r]], ""), collapse = ""), "")
  first <- rep(0, length(x))
  # A hyphen for a missing value stands where the last digit would be
  first[numeric] <- text_em(sub("^-$", "0", pick(whole, numeric, 1)))
  list(text = out, numeric = numeric, first = first, lead = max(0, first),
       rest = max(0, (text_em(out) - first)[numeric]), words = max(0, text_inches(out[!numeric], 72)))
}

column_em <- function(v) max(v$lead + v$rest, v$words)

# Puts the first numbers of a column below each other. The block of numbers stands in
# the middle of the column or at its left edge, and a word among them begins where the
# block does.
place_numbers <- function(ft, j, v, width, size, left = FALSE) {
  room <- 72 * width - size * column_em(v)
  if (!any(v$numeric) || room < 2) return(ft)
  start <- if (left) 5 else room / 2
  i <- which(nzchar(v$text))
  from <- round(start + size * ifelse(v$numeric[i], v$lead - v$first[i], 0), 1)
  ft <- flextable::align(ft, i = i, j = j, align = "left", part = "body")
  ft <- flextable::padding(ft, i = i, j = j, padding.right = 0, part = "body")
  for (p in unique(from)) ft <- flextable::padding(ft, i = i[from == p], j = j, padding.left = p, part = "body")
  ft
}

# Which rows stay on the page of the next row. depth is 0 for a row that starts a group.
# A table of up to 14 rows stays whole. A longer one breaks between its groups; a group
# longer than about half a page also breaks before its rows of the first level.
stay_with_next <- function(depth, orientation = "portrait") {
  n <- length(depth)
  if (n <= 14) return(seq_len(n) < n)
  may_start <- depth == 0
  start <- which(may_start)
  end <- c(start[-1] - 1, n)
  for (g in which(end - start + 1 > if (orientation == "landscape") 13 else 22)) {
    inside <- seq(start[g] + 1, end[g])
    parts <- inside[depth[inside] == min(depth[inside])]
    # The heading keeps its first part, and the last row is not alone
    may_start[setdiff(parts[-1], end[g])] <- TRUE
  }
  may_start[c(2, n)] <- FALSE
  c(!may_start[-1], FALSE)
}

# Indentation in points by the level of a row. Rows above the first heading, and those
# of a table without headings, stand at the left edge.
row_depth <- function(level) {
  first <- cumsum(level == 0) == 0
  level[first] <- level[first] - min(level[first], Inf)
  level
}
indent <- function(depth) 5 + 10 * depth

# The look of all result tables. The first column of body holds the labels of the rows,
# header the printed text of the header, level the levels of the rows, widths the width
# of the columns in inches, and values the result of line_up() for the other columns.
result_ft <- function(body, header, level, values, widths, notes = NULL, size = 9, orientation = "portrait") {
  widths <- widths / sum(widths) * page_width(orientation)
  depth <- row_depth(level)
  heading <- level == 0 & any(level > 0)
  body[-1] <- lapply(values, `[[`, "text")
  ft <- flextable::flextable(body)
  ft <- flextable::set_header_labels(ft, values = setNames(as.list(header), names(body)))
  ft <- trial_ft(ft, "output", orientation = orientation, size = size, widths = widths)
  # The values stand on the first line of a long label
  ft <- flextable::valign(ft, valign = "top", part = "body")
  if (length(body) > 1) ft <- flextable::align(ft, j = seq_along(body)[-1], align = "center", part = "all")
  for (j in seq_along(values)) ft <- place_numbers(ft, j + 1, values[[j]], widths[j + 1], size)
  for (d in setdiff(depth, 0)) ft <- flextable::padding(ft, i = which(depth == d), j = 1, padding.left = indent(d))
  if (any(heading)) {
    ft <- flextable::bold(ft, i = which(heading), j = 1)
    # A little air above each heading
    i <- setdiff(which(heading), 1)
    if (length(i)) ft <- flextable::padding(ft, i = i, padding.top = 5)
    # A long heading runs over the empty cells next to it
    empty <- length(body) > 1 & rowSums(as.matrix(body[-1]) != "") == 0
    long <- text_inches(body[[1]], size, bold = TRUE) + 10 / 72 > widths[1]
    for (i in which(heading & empty & long)) ft <- flextable::merge_h_range(ft, i = i, j1 = 1, j2 = length(body))
  }
  if (nrow(body) > 1) {
    ft <- flextable::keep_with_next(ft, value = FALSE, part = "body")
    i <- which(stay_with_next(depth, orientation))
    if (length(i)) ft <- flextable::keep_with_next(ft, i = i, value = TRUE, part = "body")
  }
  if (length(notes)) ft <- add_notes(ft, notes)
  ft
}

# Widths of a table of the arms: the value columns are equally wide and hold their cells
# on one line and the words of their header. The label column gets what its labels need,
# if this is not too much, and what is left over if there are few arms.
output_widths <- function(stub, cells, header, size, orientation) {
  total <- page_width(orientation)
  k <- length(header)
  gap <- 0.14
  need <- max(cells + gap, longest_word(header, size, bold = TRUE) + gap)
  label <- min(max(stub, 1.45), 0.42 * total)
  value <- max(min((total - label) / k, max(1.6, need)), need)
  value <- min(value, (total - 1.2) / k)
  c(total - k * value, rep(value, k))
}

# x: the data frame described above; n: participants per column for the header; head:
# header of the labels, one line per level; unit: what the cells hold, below N; rule:
# what the shell says after "XX stands for a number"; counts: is "12 (34)" a count with
# its percentage?
output_ft <- function(x, n = NULL, head = "", notes = NULL, shell = FALSE, unit = NULL,
                      rule = NULL, counts = TRUE, orientation = "portrait") {
  columns <- setdiff(names(x), c("label", "level"))
  body <- x[c("label", columns)]
  # Keep internal names free of the arm labels, which may repeat or be long
  names(body) <- c("label", paste0("v", seq_along(columns)))
  header <- paste0(with_n(columns, n, break_then(columns)), if (!is.null(unit)) paste0("\n", unit))
  size <- if (length(columns) > 5) 8 else 9
  heading <- x$level == 0 & any(x$level > 0)
  values <- lapply(body[-1], function(v) line_up(minus(v), cumsum(heading), counts))
  # The numbers stand at the same place in every column
  for (w in c("lead", "rest")) values <- lapply(values, replace, w, max(vapply(values, `[[`, 0, w)))
  # The label column has to hold the labels, but a heading may run over empty cells
  inside <- !heading | rowSums(as.matrix(body[-1]) != "") > 0
  stub <- text_inches(x$label, size) * ifelse(heading, 1.05, 1) + (indent(row_depth(x$level)) + 9) / 72
  cells <- max(vapply(values, column_em, 0)) * size / 72
  widths <- output_widths(max(0, stub[inside]), cells, header, size, orientation)
  head <- paste0(strrep("\u2003", seq_along(head) - 1), head, collapse = "\n")
  result_ft(body, c(head, header), x$level, values, widths, size = size, orientation = orientation,
            notes = c(notes, data_note_table(shell, rule)))
}

data_note_table <- function(shell, rule = NULL) {
  if (shell) paste(c("Shell: XX stands for a number.", rule), collapse = " ") else
    if (isTRUE(the$simulated)) "Simulated data." else NULL
}
