# The documents of non-inferiority trials

test_that("the documents of a non-inferiority trial are sound", {
  can_render()
  docs <- render_new(comparison = "noninferiority", edit = function(s) {
    s$sample_size[c("margin", "sd", "unit", "power", "dropout")] <- list(2, 5, "points", 0.9, 0.1)
    s
  })
  text <- lapply(docs, expect_sound_word)
  n <- ceiling(power.t.test(delta = 2, sd = 5, sig.level = 0.025, power = 0.9, alternative = "one.sided")$n)
  for (k in c("Protocol", "SAP")) {
    expect_match(text[[k]], paste("With", n, "evaluable participants per arm, a one-sided two-sample t-test at the 2.5% level"), fixed = TRUE)
  }
  expect_match(text$SAP, "if the upper limit of the two-sided 95% confidence interval .* is below the margin")
  cells <- trimws(plain(w_text(w_find(docs$Report$body, "//w:tc/w:p"))))
  expect_equal(cells[which(cells == "Non-inferiority margin")[1] + 1], "2.00")
  expect_match(text$Report, "Dashed line: 2.|whether the interval excludes the margin")
  expect_no_match(paste(text, collapse = " "), "is one of superiority|[Hh]azard ratio|[Ww]ashout")
})

test_that("the documents of a cross-over trial for non-inferiority are sound", {
  can_render()
  docs <- render_new(design = "crossover", comparison = "noninferiority", documents = c("sap", "report"), report = "csr",
                     edit = function(s) {
                       s$sample_size[c("margin", "sd", "unit", "power", "dropout")] <- list(-2, 5, "points", 0.9, 0.1)
                       s
                     })
  text <- lapply(docs, expect_sound_word)
  expect_match(text$SAP, "one-sided paired t-test at the 2.5% level", fixed = TRUE)
  expect_match(text$SAP, "if the lower limit of the two-sided 95% confidence interval .* is above the margin")
  cells <- trimws(plain(w_text(w_find(docs$Report$body, "//w:tc/w:p"))))
  expect_equal(cells[which(cells == "Non-inferiority margin")[1] + 1], "\u22122.000")
  expect_no_match(paste(text, collapse = " "), "is one of superiority|[Hh]azard ratio")
})
