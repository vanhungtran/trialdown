# Shared parts of the tables. Every table is first a data frame with the columns
# `label` and `level` (0 heading, 1 row, 2 indented, 3 indented twice) and one
# text column per arm; output_ft() turns it into a flextable.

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
#' The labels under `arms:` in `study.yml`, in their order. Tables, figures and
#' models should use this order.
#'
#' @inheritParams cover_page
#' @return A character vector.
#' @export
#' @examples
#' arm_labels(read_study(example_study()))
arm_labels <- function(study = current_study()) {
  vapply(study$arms, function(a) as.character(a$label %||% a$id %||% "[arm]"), "")
}

sequence_labels <- function(study) as.character(unlist(study$sequences))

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
#'   then have a column for it. By default only in a single-arm trial, where all
#'   cohorts receive the same treatment. It is not possible if a participant is in
#'   several arms.
#' @inheritParams cover_page
#' @return A named integer vector in the order of `arms:` in `study.yml`.
#' @export
#' @examples
#' study <- read_study(example_study())
#' d <- example_trial_data(study)
#' arm_n(d$adsl, "TRT01A")
arm_n <- function(data, arm = "TRT01A", id = "USUBJID", total = is_single(study),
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
describe_shell <- c("XX", "XX.X (XX.X)", "XX.X (XX.X, XX.X)", "XX, XX")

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

# Width of text in inches, from the widths of the letters in Calibri. A rough
# value, but the same on every computer.
text_inches <- function(x, size) {
  em <- function(s) {
    ch <- strsplit(s, "", fixed = TRUE)[[1]]
    w <- rep(0.5, length(ch))
    w[grepl("[A-Z]", ch)] <- 0.58
    w[ch %in% strsplit("mwMW%@", "")[[1]]] <- 0.82
    w[ch %in% strsplit("()[]{}/ijltfrI-", "")[[1]]] <- 0.31
    w[ch %in% strsplit(" .,:;'|", "")[[1]]] <- 0.24
    sum(w)
  }
  x <- as.character(x)
  x[is.na(x)] <- ""
  u <- unique(x)
  w <- vapply(strsplit(u, "\n", fixed = TRUE), function(l) max(0, vapply(l, em, 0)), 0)
  w[match(x, u)] * size / 72
}

longest_word <- function(x, size) {
  max(0, text_inches(unlist(strsplit(as.character(x), "[ \n]")), size))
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

# Widths of a result table: the value columns are equally wide and hold their
# cells on one line, and their headers too if there is room. The label column
# gets the rest.
output_widths <- function(body, header, label_width, size, orientation) {
  total <- page_width(orientation)
  k <- length(header)
  gap <- 0.16
  cells <- max(0, text_inches(unlist(body[-1]), size))
  need <- gap + max(cells, longest_word(header, size))
  want <- gap + max(cells, text_inches(header, size))
  planned <- total / (label_width + k)
  room <- total - min(1.4, gap + max(text_inches(body[[1]], size)))
  value <- max(planned, want)
  if (value * k > room) value <- max(planned, need)
  if (value * k > room) value <- room / k
  c(total - k * value, rep(value, k))
}

# columns: names of the value columns; n: their denominators for the header
output_ft <- function(x, n = NULL, head = "", notes = NULL, shell = FALSE,
                      label_width = NULL, orientation = "portrait") {
  columns <- setdiff(names(x), c("label", "level"))
  level <- x$level
  body <- x[c("label", columns)]
  # Keep internal names free of the arm labels, which may repeat or be long
  keys <- c("label", paste0("v", seq_along(columns)))
  names(body) <- keys
  body[-1] <- lapply(body[-1], minus)
  header <- break_then(columns)
  if (!is.null(n)) {
    has <- columns %in% names(n)
    header[has] <- paste0(header[has], "\n(N = ", n[columns[has]], ")")
  }
  ft <- flextable::flextable(body, col_keys = keys)
  ft <- flextable::set_header_labels(ft, values = setNames(as.list(c(head, header)), keys))
  label_width <- label_width %||% max(1.6, 3.6 - 0.35 * length(columns))
  size <- if (length(columns) > 5) 8 else 9
  ft <- trial_ft(ft, "output", orientation = orientation, size = size,
                 widths = output_widths(body, header, label_width, size, orientation))
  ft <- flextable::align(ft, j = keys[-1], align = "center", part = "all")
  if (any(level == 0)) ft <- flextable::bold(ft, i = which(level == 0), j = 1)
  for (l in 1:3) {
    i <- which(level == l)
    if (length(i)) ft <- flextable::padding(ft, i = i, j = 1, padding.left = 5 + 11 * (l - 1))
  }
  # A little air above each heading, and no heading at the foot of a page
  i <- setdiff(which(level == 0), 1)
  if (length(i)) ft <- flextable::padding(ft, i = i, padding.top = 5)
  i <- which(level == 0 & seq_along(level) < length(level))
  if (length(i)) ft <- flextable::keep_with_next(ft, i = i, value = TRUE, part = "body")
  notes <- c(notes, data_note_table(shell))
  if (length(notes)) ft <- add_notes(ft, notes)
  ft
}

data_note_table <- function(shell) {
  if (shell) "Shell: XX stands for a number." else
    if (isTRUE(the$simulated)) "Simulated data." else NULL
}
