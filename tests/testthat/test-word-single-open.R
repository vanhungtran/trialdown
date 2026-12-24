test_that("the empty report of a single-arm trial renders before anything is filled in", {
  can_render()
  docs <- render_new(design = "single_arm", documents = "report")
  text <- expect_sound_word(docs$Report)
  expect_no_match(text, single_arm_words)
  # Without a design there is no result that depends on it
  expect_match(text, "[The two-stage design is still open", fixed = TRUE)
})
