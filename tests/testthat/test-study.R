write_study <- function(..., env = parent.frame()) {
  file <- withr::local_tempfile(fileext = ".yml", .local_envir = env)
  write_lines(c(...), file)
  file
}

test_that("values are kept as they are typed", {
  s <- read_study(write_study(
    "id: 007", "design: parallel", "arms:", "  - {id: N, label: No treatment}", "  - {id: Y, label: Yes, control: true}",
    "documents:", "  sap: {version: 1.0, date: 2026-01-05}"
  ))
  expect_identical(s$id, "007")
  expect_identical(s$documents$sap$version, "1.0")
  expect_identical(arm_ids(s), c("N", "Y"))
  expect_identical(arm_labels(s), c("No treatment", "Yes"))
  expect_identical(control_arm(s), "Yes")
  expect_identical(document_version("sap", s), "version 1.0 of 5 Jan 2026")
  expect_identical(current_study()$id, "007")
})

test_that("code in the study file is not run", {
  s <- suppressWarnings(read_study(write_study("id: !expr stop('run')", "design: parallel")))
  expect_identical(as.character(s$id), "stop('run')")
})

test_that("a file that is not there or holds nothing is reported", {
  expect_error(read_study("nowhere.yml"), "create_trial() makes one", fixed = TRUE)
  expect_error(read_study(write_study("only text")), "holds no fields")
})

test_that("the examples have no problem", {
  for (design in designs) expect_equal(nrow(check_study(example_study(design))), 0)
  expect_output(print(check_study(example_study())), "No problems found in DEMO-01")
})

test_that("each mistake is found", {
  broken <- function(edit) {
    s <- edit(read_study(example_study()))
    x <- check_study(s)
    paste(x$level, x$where, x$message)
  }
  expect_match(broken(function(s) { s$id <- NULL; s }), "error id is empty", all = FALSE)
  expect_match(broken(function(s) { s$design <- "factorial"; s }), "error design is 'factorial'", all = FALSE)
  expect_match(broken(function(s) { s$arms[[2]]$label <- s$arms[[1]]$label; s }), "label used twice: Product X", all = FALSE)
  expect_match(broken(function(s) {
    s$arms <- s$arms[c(1, 1, 2)]
    s$arms[[2]][c("id", "label")] <- c("C", "Low dose")
    s
  }), "note arms 2 comparisons with the control: state how multiplicity is handled", all = FALSE)
  expect_match(broken(function(s) { s$objectives[[1]]$estimand <- NULL; s }), "no estimand", all = FALSE)
  expect_match(broken(function(s) { s$objectives[[1]]$estimand$intercurrent_events[[1]]$strategy <- "LOCF"; s }),
               "strategy 'LOCF' is not one of the five", all = FALSE)
  expect_match(broken(function(s) { s$documents$sap$version <- "9.9"; s }), "version is 9.9 but the history ends with", all = FALSE)
  expect_match(broken(function(s) { s$documents$sap$date <- "14.12.2026"; s }), "not a date written as YYYY-MM-DD", all = FALSE)
  expect_match(broken(function(s) {
    s$documents$protocol$history <- rev(s$documents$protocol$history)
    s
  }), "history dates are not in order", all = FALSE)
  expect_match(broken(function(s) { s$milestones$database_lock <- "2020-01-01"; s }), "is after the database lock", all = FALSE)
  expect_match(broken(function(s) { s$sample_size$planned <- "20"; s }), "20 participants are planned but the assumptions need", all = FALSE)
  expect_match(broken(function(s) { s$sample_size$sd <- "wide"; s }), "'sd' is not a number", all = FALSE)
  expect_match(broken(function(s) { s$title <- "[Title]"; s }), "note all fields 1 still hold", all = FALSE)
  expect_match(broken(function(s) { s$centres <- NULL; s }), "note centres is empty", all = FALSE)
})

test_that("an impossible date is not a date", {
  expect_false(is_iso_date("2026-02-30"))
  expect_true(is_iso_date("2028-02-29"))
  expect_equal(format_date(c("2026-03-09", "[YYYY-MM-DD]", "March 2026")), c("9 Mar 2026", "[YYYY-MM-DD]", "March 2026"))
})

test_that("sample sizes are those of the power functions", {
  s <- read_study(example_study())
  n <- sample_size(s)
  a <- s$sample_size
  exact <- power.t.test(delta = as.numeric(a$delta), sd = as.numeric(a$sd), power = n$power, sig.level = 0.05)$n
  expect_equal(n$per_arm, ceiling(exact))
  # Enough with this number, not enough with one less
  power <- function(k) power.t.test(k, as.numeric(a$delta), as.numeric(a$sd))$power
  expect_gte(power(n$per_arm), n$power)
  expect_lt(power(n$per_arm - 1), n$power)
  expect_equal(n$randomised, 2 * ceiling(n$per_arm / (1 - n$dropout)))
  text <- sample_size_text(s)
  for (k in c(n$per_arm, n$randomised, n$randomised / 2)) expect_match(text, paste0("\\b", k, "\\b"))
})

test_that("a cross-over trial fills its sequences and a binary endpoint is covered", {
  s <- read_study(example_study("crossover"))
  n <- sample_size(s)
  expect_equal(n$evaluable %% 2, 0)
  expect_equal(n$randomised %% 2, 0)
  expect_match(sample_size_text(s), "paired t-test")
  b <- s
  b$design <- "parallel"
  b$sample_size <- list(type = "binary", p_control = "20%", p_test = "0.4", power = "0.9", dropout = "0")
  k <- sample_size(b)$per_arm
  expect_equal(k, ceiling(power.prop.test(p1 = 0.2, p2 = 0.4, power = 0.9)$n))
  expect_match(sample_size_text(b), "a difference between 40% and 20%")
  b$design <- "crossover"
  expect_error(sample_size(b), "not covered")
})

test_that("a comparison counts only the sequences that hold both of its arms", {
  s <- read_study(example_study("crossover"))
  whole <- sample_size(s)
  expect_equal(whole$per_comparison, whole$evaluable)
  # Two dose groups, each of which crosses over with placebo
  s$arms <- list(list(id = "A", label = "High dose"), list(id = "B", label = "Low dose"),
                 list(id = "C", label = "Placebo", control = TRUE))
  s$sequences <- c("High dose then Placebo", "C then A", "Low dose then Placebo", "C then B")
  n <- sample_size(s)
  expect_equal(n$evaluable, 2 * n$per_comparison)
  expect_gte(n$per_comparison, whole$per_comparison)
  expect_equal(n$randomised %% 4, 0)
  a <- s$sample_size
  power <- function(k) power.t.test(k, as.numeric(a$delta), as.numeric(a$sd), type = "paired")$power
  expect_gte(power(n$per_comparison), n$power)
  expect_lt(power(n$per_comparison - 2), n$power)
  expect_match(sample_size_text(s), paste0("With ", n$per_comparison, " evaluable participants for each comparison with placebo (",
                                           n$evaluable, " in total)"), fixed = TRUE)
  # Every participant receives every arm: nothing to add
  s$sequences <- c("A then B then C", "B then C then A", "C then A then B")
  expect_equal(sample_size(s)$per_comparison, sample_size(s)$evaluable)
  # A sequence that is still open says nothing
  s$sequences <- c("[Sequence 1]", "[Sequence 2]")
  expect_equal(sample_size(s)$per_comparison, sample_size(s)$evaluable)
})

test_that("open assumptions stay placeholders in the text", {
  s <- read_study(example_study())
  s$sample_size$sd <- "[SD]"
  expect_true(is.na(sample_size(s)$per_arm))
  expect_match(sample_size_text(s), "With [number] evaluable participants per arm", fixed = TRUE)
  s$sample_size <- list(type = "none", planned = "40", rationale = "Enough to see frequent events.")
  expect_equal(sample_size_text(s, "sap"), "The trial is planned with 40 participants. Enough to see frequent events.")
  expect_match(sample_size_text(s, "report"), "^The trial was planned with 40 participants")
})
