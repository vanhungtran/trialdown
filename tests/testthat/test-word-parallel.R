test_that("the documents of a parallel trial are sound", {
  can_render()
  docs <- render_new(design = "parallel", report = "csr", filled = TRUE, edit = function(s) {
    s$documents$protocol$status <- "Final"
    s
  })
  expect_named(docs, c("Protocol", "SAP", "Report"))
  # The protocol has the status Final and is not complete
  left <- grep("placeholder", attr(docs, "messages"), value = TRUE)
  expect_equal(grepl("although the status is Final", left), c(TRUE, FALSE, FALSE))
  text <- lapply(docs, expect_sound_word)
  study <- read_study(example_study())

  # Header, footer and file properties come from study.yml
  for (doc in names(docs)) {
    heads <- paste(unlist(lapply(docs[[doc]]$heads, function(h) w_text(w_find(h, "//w:p")))), collapse = " ")
    info <- document_info(tolower(doc), study)
    for (k in c(study$id, study$sponsor$name, info$version, info$date)) expect_match(heads, k, fixed = TRUE)
    expect_match(docs[[doc]]$core, paste0("<dc:title>", study$id), fixed = TRUE, all = FALSE)
  }

  # The report prints the number of participants that the data hold
  d <- example_trial_data(study)$adsl
  expect_match(text$Report, paste(nrow(d), "participants were screened and", sum(d$RANDFL == "Y"), "were randomised"), fixed = TRUE)
  expect_match(text$Report, "Simulated data")
  expect_no_match(text$Protocol, "Simulated data")

  # Guidance and placeholders have their style
  sap <- docs$SAP$body
  expect_gt(length(w_find(sap, "//w:p[w:pPr/w:pStyle/@w:val = 'Guidance']")), 10)
  shaded <- w_text(w_find(sap, "//w:r[w:rPr/w:rStyle/@w:val = 'Placeholder']"))
  expect_gt(length(shaded), 10)
})
