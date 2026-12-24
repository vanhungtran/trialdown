test_that("counts and percentages belong to their row", {
  # One denominator for several counts
  expect_equal(n_pct(c(5, 10, 0, 20), 20), c("5 (25.0)", "10 (50.0)", "0", "20 (100)"))
  # One denominator per count
  expect_equal(n_pct(c(1, 1, 1), c(2, 4, 10)), c("1 (50.0)", "1 (25.0)", "1 (10.0)"))
  expect_equal(n_pct(0, 0), "0")
})

test_that("a final 5 is rounded away from zero", {
  expect_equal(fmt_num(c(6.25, -6.25, 0.05, 0.45), 1), c("6.3", "-6.3", "0.1", "0.5"))
  # Stored as 1.00499999999999989 and 2.67499999999999982
  expect_equal(fmt_num(c(1.005, 2.675), 2), c("1.01", "2.68"))
  expect_equal(n_pct(1, 16), "1 (6.3)")
  expect_equal(fmt_num(c(0.5, 1.5, 2.5), 0), c("1", "2", "3"))
})

test_that("small, missing and large numbers print well", {
  expect_equal(fmt_num(c(-0.04, NA, Inf, 123456.78), 1), c("0.0", "-", "-", "123456.8"))
  expect_equal(fmt_p(c(0.0496, 0.0009, 0.001, NA, 1)), c("0.050", "<0.001", "0.001", "-", "1.000"))
})

test_that("a sequence breaks after then, and only if it is long", {
  expect_equal(break_then(c("Low then High", "A then B then C", "Product Y then Placebo", "A then B then D then C", "Vehicle")),
               c("Low then High", "A then B then C", "Product Y then\nPlacebo", "A then B then\nD then C", "Vehicle"))
})

test_that("a line cannot break between a sign and its number", {
  expect_equal(minus(c("-1.2 (-3.4, -5.6)", "0.1 to -0.2", "12 (50.0)", "-", "Week 4-8")),
               c("\u22121.2 (\u22123.4, \u22125.6)", "0.1 to \u22120.2", "12 (50.0)", "-", "Week 4-8"))
  study <- read_study(example_study())
  d <- data.frame(TRTP = arm_labels(study), AVISIT = "Week 1", AVAL = c(1, 2), CHG = c(-1, -2))
  expect_no_match(unlist(tlf_visits(d)$body$dataset[-1]), "-[0-9]")
})

test_that("decimal places are read from the data", {
  expect_equal(decimals(c(1, 2, NA)), 0)
  expect_equal(decimals(c(1.5, 2)), 1)
  expect_equal(decimals(c(0.1 + 0.2, 1.25)), 2)
  expect_equal(decimals(pi), 3)
  expect_equal(decimals(NA_real_), 0)
})

test_that("quartiles follow definition 5 of SAS", {
  # 8 values: n * p is whole, so two neighbours are averaged
  expect_equal(quart(1:8, c(0.25, 0.5, 0.75)), c(2.5, 4.5, 6.5))
  # 9 values: 2.25 is rounded up to the third value
  expect_equal(quart(1:9, c(0.25, 0.5, 0.75)), c(3, 5, 7))
  expect_equal(quart(c(4, NA, 2), 0.25), 2)
})

test_that("summaries cope with one value and with none", {
  expect_equal(describe(4.5), c("1", "4.50 (-)", "4.50 (4.50, 4.50)", "4.5, 4.5"))
  expect_equal(describe(NA_real_), c("0", "-", "-", "-"))
})
