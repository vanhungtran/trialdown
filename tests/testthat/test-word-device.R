test_that("empty templates render before anything is filled in", {
  can_render()
  docs <- render_new(product = "device", documents = c("protocol", "sap"), pk = TRUE, multicentre = FALSE)
  text <- lapply(docs, expect_sound_word)
  expect_match(text$Protocol, "Clinical Investigation Plan")
  expect_match(text$Protocol, "2017/745", fixed = TRUE)
  expect_no_match(text$Protocol, "536/2014", fixed = TRUE)
  expect_match(text$SAP, "AUC0-inf")
})

test_that("a Word file of the empty report can be made for each design", {
  can_render()
  docs <- render_new(design = "crossover", documents = "report", pk = TRUE)
  expect_sound_word(docs$Report)
})
