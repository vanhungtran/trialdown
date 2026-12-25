# The documents of trials that randomise clusters

test_that("the documents of a cluster-randomised trial are sound", {
  can_render()
  docs <- render_new(cluster = TRUE, report = "csr", edit = function(s) {
    s$sample_size[c("delta", "sd", "unit", "cluster_size", "icc", "power", "dropout")] <- list(4, 8, "points", 20, 0.05, 0.9, 0.1)
    s
  })
  text <- lapply(docs, expect_sound_word)
  study <- attr(docs, "study")
  size <- sample_size(study)
  for (k in c("Protocol", "SAP")) {
    expect_match(text[[k]], paste("The trial needs", 2 * size$clusters, "clusters with", 2 * size$clusters * 20, "participants"), fixed = TRUE)
  }
  expect_match(text$SAP, "linear mixed model")
  # The coefficient is named once in the plan of the analysis
  own <- w_text(w_find(docs$SAP$body, "//w:p[not(w:pPr/w:pStyle/@w:val = 'Guidance')]"))
  expect_equal(sum(lengths(regmatches(own, gregexpr("[Ii]ntracluster correlation coefficient", own)))), 1)
  d <- example_trial_data(study)$adsl
  expect_match(text$Report, paste("were enrolled in", length(unique(d$CLUSTID[!is.na(d$TRT01P)])), "clusters"), fixed = TRUE)
  expect_match(text$Report, "intracluster correlation coefficient")
  expect_no_match(paste(text, collapse = " "), "were randomised to|\\bCentres?\\b|[Hh]azard ratio|[Ww]ashout")
})

test_that("the documents of a cluster-randomised trial with a binary endpoint and a margin are sound", {
  can_render()
  docs <- render_new(cluster = TRUE, endpoint = "binary", comparison = "noninferiority", documents = c("sap", "report"),
                     edit = function(s) {
                       s$sample_size[c("margin", "p_test", "p_control", "cluster_size", "icc", "power")] <- list(-0.1, 0.8, 0.8, 30, 0.02, 0.9)
                       s
                     })
  text <- lapply(docs, expect_sound_word)
  expect_match(text$SAP, "margin of \u221210 percentage points", fixed = TRUE)
  cells <- trimws(plain(w_text(w_find(docs$Report$body, "//w:tc/w:p"))))
  expect_equal(cells[which(cells == "Non-inferiority margin")[1] + 1], "\u221210.0")
  # Intervals that ignore the clusters are not printed
  expect_no_match(paste(text, collapse = " "), "Clopper")
})
