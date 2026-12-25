# The blanks that put digits below each other, and nothing else, are left out
plain <- function(x) gsub("[\u2002\u2005\u2007\u2008]", "", x)

# The cells of a table as text, with the row labels as row names
rows_of <- function(ft) {
  x <- ft$body$dataset
  out <- as.matrix(x[setdiff(names(x), "label")])
  dimnames(out) <- list(x$label, NULL)
  # Numbers are printed with a true minus sign
  gsub("\u2212", "-", plain(out))
}

# The rows below a heading, up to the next heading (a row without cells)
block <- function(ft, heading) {
  m <- rows_of(ft)
  i <- which(rownames(m) == heading)
  stopifnot(length(i) == 1)
  empty <- which(apply(m == "", 1, all))
  end <- min(empty[empty > i], nrow(m) + 1) - 1
  m[(i + 1):end, , drop = FALSE]
}

# Printed text of the last header row, one string per column
headers <- function(ft) {
  x <- flextable::information_data_chunk(ft)
  x <- x[x$.part == "header", ]
  x <- x[x$.row_id == max(x$.row_id), ]
  text <- vapply(ft$col_keys, function(k) paste(x$txt[x$.col_id == k], collapse = ""), "", USE.NAMES = FALSE)
  gsub("\\s*(<br>|\n)\\s*", " ", text)
}

numbers <- function(cell) {
  as.numeric(regmatches(cell, gregexpr("-?[0-9]+(\\.[0-9]+)?", cell))[[1]])
}

# "12 (24.0)" or "12 (24.0) 15" against counts made without the package
expect_count <- function(cell, n, N, events = NULL) {
  cell <- unname(cell)
  if (n == 0) return(testthat::expect_identical(cell, "0"))
  got <- numbers(cell)
  testthat::expect_equal(got[1], n)
  testthat::expect_lte(abs(got[2] - 100 * n / N), 0.05 + 1e-8)
  if (!is.null(events)) testthat::expect_equal(got[3], events)
}

expect_near <- function(printed, exact, digits) {
  testthat::expect_length(printed, length(exact))
  testthat::expect_lte(max(abs(printed - exact)), 0.5 * 10^-digits + 1e-8)
}

# Quartiles as SAS defines them (PCTLDEF = 5), written out
quartile <- function(x, p) {
  x <- sort(x)
  j <- length(x) * p
  if (j == floor(j)) mean(x[c(j, j + 1)]) else x[floor(j) + 1]
}

# The four rows of a numeric variable; d: decimals of the raw values. Tables with many
# columns have five: the quartiles stand below the median.
expect_summary <- function(cells, x, d) {
  x <- x[!is.na(x)]
  cells <- unname(cells)
  if (length(cells) == 5) cells <- c(cells[1:2], paste(cells[3:4], collapse = " "), cells[5])
  testthat::expect_identical(cells[1], as.character(length(x)))
  expect_near(numbers(cells[2]), c(sum(x) / length(x), sqrt(sum((x - mean(x))^2) / (length(x) - 1))), d + 1)
  expect_near(numbers(cells[3]), c(quartile(x, 0.5), quartile(x, 0.25), quartile(x, 0.75)), d + 1)
  expect_near(numbers(sub(",", " ", cells[4])), range(x), d)
}

# The study of an example with other fields; one arm in a single-arm trial
study_with <- function(..., design = "parallel") {
  s <- unclass(read_study(example_study(design)))
  new <- list(...)
  for (k in names(new)) s[[k]] <- new[[k]]
  if (design == "single_arm") s$arms <- s$arms[1]
  structure(s, class = "trial_study")
}

example_of <- function(design) {
  study <- read_study(example_study(design))
  c(list(study = study, arms = arm_labels(study)), example_trial_data(study))
}

designs <- c("parallel", "crossover", "dose_escalation")
