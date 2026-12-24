# Everything is compared with sums over all possible results of the two stages,
# written out here without the functions of the package.
all_results <- function(n1, r1, n) {
  x <- expand.grid(x1 = 0:n1, x2 = 0:(n - n1))
  x$ends <- x$x1 <= r1
  # Without a second stage only the responses of the first one count
  x$s <- ifelse(x$ends, x$x1, x$x1 + x$x2)
  x
}
chance <- function(x, p, n1, n) dbinom(x$x1, n1, p) * dbinom(x$x2, n - n1, p)

# n1, r1, n, r, p0, p1
some <- list(c(18, 2, 29, 6, 0.1, 0.3), c(10, 1, 38, 7, 0.1, 0.3), c(10, 0, 20, 2, 0.05, 0.25), c(12, 1, 35, 5, 0.1, 0.3))
design_of <- function(v) two_stage(v[5], v[6], n1 = v[1], r1 = v[2], n = v[3], r = v[4])

test_that("the properties of a design are sums over all results", {
  for (v in some) {
    d <- design_of(v)
    x <- all_results(v[1], v[2], v[3])
    met <- !x$ends & x$s > v[4]
    p0 <- chance(x, v[5], v[1], v[3])
    expect_equal(d$type1, sum(p0[met]))
    expect_equal(d$power, sum(chance(x, v[6], v[1], v[3])[met]))
    expect_equal(d$stop_early, sum(p0[x$ends]))
    expect_equal(d$expected, sum(p0 * ifelse(x$ends, v[1], v[3])))
  }
})

test_that("the search finds the designs that a second program finds", {
  # Found by a search written in Python with scipy
  want <- read.table(header = TRUE, text = "
    p0   p1   alpha power optimal    minimax
    0.10 0.30 0.050 0.80  1/10_5/29  1/15_5/25
    0.10 0.30 0.050 0.90  2/18_6/35  2/22_6/33
    0.10 0.30 0.025 0.80  1/10_7/38  2/18_6/29
    0.05 0.25 0.050 0.80  0/9_2/17   0/12_2/16
    0.10 0.35 0.025 0.80  1/8_6/30   1/10_5/22
    0.10 0.30 0.100 0.90  1/12_5/35  1/16_4/25")
  for (i in seq_len(nrow(want))) for (criterion in c("optimal", "minimax")) {
    w <- want[i, ]
    d <- two_stage(w$p0, w$p1, w$alpha, w$power, criterion, max_n = 60)
    expect_equal(paste0(d$r1, "/", d$n1, "_", d$r, "/", d$n), w[[criterion]])
    expect_lte(d$type1, w$alpha)
    expect_gte(d$power, w$power)
  }
})

test_that("the estimate has no bias and the interval covers the true rate", {
  for (v in some[1:3]) {
    d <- design_of(v)
    x <- all_results(v[1], v[2], v[3])
    s <- 0:v[3]
    r <- do.call(rbind, lapply(s, function(k) {
      if (k <= v[2]) two_stage_rate(k, v[1], d, stage = 1) else two_stage_rate(k, v[3], d)
    }))
    # Probability of each number of responses: 0 to r1 end the trial, more do not
    of <- function(p) as.vector(tapply(chance(x, p, v[1], v[3]), factor(x$s, s), sum))
    for (p in seq(0.02, 0.98, 0.04)) {
      w <- of(p)
      expect_equal(sum(w * r$unbiased), p)
      expect_lte(sum(w[r$lower > p]), 0.025 + 1e-8)
      expect_lte(sum(w[r$upper < p]), 0.025 + 1e-8)
    }
    # The p-value is the probability of this result or a higher one
    expect_equal(r$p, rev(cumsum(rev(of(v[5])))))
    second <- r[r$stage == 2, ]
    expect_identical(second$lower > v[5], second$p < 0.025)
    expect_identical(r$met, s > v[4])
  }
})

test_that("the results are those of a second program", {
  # Calculated in Python with scipy: unbiased estimate, limits and p-value
  d <- design_of(some[[1]])
  r <- rbind(two_stage_rate(6, 29, d), two_stage_rate(7, 29, d), two_stage_rate(10, 29, d), two_stage_rate(1, 18, d))
  expect_equal(round(100 * r$unbiased, 1), c(22.2, 24.9, 34.5, 5.6))
  expect_equal(round(100 * r$lower, 1), c(8.2, 10.4, 17.9, 0.1))
  expect_equal(round(100 * r$upper, 1), c(40.3, 43.7, 54.3, 27.3))
  expect_equal(round(r$p, 4), c(0.0576, 0.0207, 0.0003, 0.8499))
  expect_identical(r$met, c(FALSE, TRUE, TRUE, FALSE))
  expect_identical(r$stage, c(2L, 2L, 2L, 1L))
  # Every participant responds
  expect_equal(two_stage_rate(29, 29, d)$upper, 1)
})

test_that("another number in the second stage changes the criterion", {
  d <- design_of(some[[1]])
  for (n in c(19, 23, 24, 30, 31, 35)) {
    x <- all_results(18, 2, n)
    p0 <- chance(x, 0.1, 18, n)
    for (s in 3:10) {
      r <- two_stage_rate(s, n, d)
      expect_equal(r$p, sum(p0[!x$ends & x$s >= s]))
      expect_identical(r$met, r$p <= 0.025)
    }
  }
  expect_false(two_stage_rate(7, 31, d)$met)
  expect_true(two_stage_rate(7, 31, d, alpha = 0.05)$met)
})

test_that("a design or a result that is not possible stops", {
  expect_error(two_stage(0.3, 0.1), "p0 is the smaller one")
  expect_error(two_stage(0.1, 0.3, n1 = 18), "Give n1, r1, n and r, or none")
  expect_error(two_stage(0.1, 0.3, n1 = 18, r1 = 2, n = 18, r = 6), "do not make a two-stage design")
  expect_error(two_stage(0.1, 0.3, n1 = 18, r1 = 6, n = 29, r = 2), "do not make a two-stage design")
  expect_error(two_stage(0.1, 0.12, max_n = 20), "No two-stage design with at most 20 participants")
  d <- design_of(some[[1]])
  expect_error(two_stage_rate(2, 29, d), "2 responses do not lead to the second stage")
  expect_error(two_stage_rate(30, 29, d), "30 responses in 29")
  expect_error(two_stage_rate(3, 18, d, stage = 2), "needs more than 18 participants")
  expect_error(two_stage_rate(3, 18, list()), "result of two_stage()", fixed = TRUE)
  expect_output(print(d), "stage 1: 18 participants; ends with 2 or fewer responses.*7 or more of 29.*type I error 2.1%, power 80.1%")
})
