# The documents of trials that compare one arm with a performance goal

test_that("the documents of a trial with a performance goal are sound", {
  can_render()
  docs <- render_new(design = "single_arm", endpoint = "binary", edit = function(s) {
    s$sample_size[c("p0", "p1", "power")] <- list(0.8, 0.9, 0.9)
    s
  })
  text <- lapply(docs, expect_sound_word)
  for (k in c("Protocol", "SAP")) {
    expect_match(text[[k]], "The goal is met if 119 or more of 137 participants have a success.", fixed = TRUE)
  }
  d <- example_trial_data(attr(docs, "study"))$adeff
  last <- d[d$AVISIT == "Week 12", ]
  yes <- sum(last$AVALC %in% "Y" & !last$RESCFL %in% "Y")
  cells <- gsub("\\s+", " ", trimws(plain(w_text(w_find(docs$Report$body, "//w:tc/w:p")))))
  expect_true(sprintf("%d (%.1f)", yes, 100 * yes / nrow(last)) %in% cells)
  expect_equal(cells[which(cells == "p-value, rate above 80%")[1] + 1], fmt_p(binom.test(yes, nrow(last), 0.8, "greater")$p.value))
  # Nothing of a trial with a control, with cohorts or on a tumour
  expect_no_match(paste(text, collapse = " "),
                  "by treatment|treatment in question|comparison with the control|were randomised|[Cc]ohort|[Tt]umour|RECIST|[Uu]nblind")
})

test_that("the documents of a device trial with a performance goal are sound", {
  can_render()
  docs <- render_new(design = "single_arm", product = "device", report = "csr", edit = function(s) {
    s$sample_size[c("p0", "p1", "power")] <- list(0.8, 0.9, 0.9)
    s
  })
  text <- lapply(docs, expect_sound_word)
  expect_match(text$Protocol, "Clinical Investigation Plan")
  expect_match(text$Protocol, "Training in the use of the device")
  expect_match(text$SAP, "device deficiencies")
  expect_no_match(text$SAP, "first dose|number of doses")
})
