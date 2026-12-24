test_that("the documents of a dose escalation are sound", {
  can_render()
  docs <- render_new(design = "dose_escalation", example = TRUE, documents = c("protocol", "report"))
  for (doc in docs) expect_sound_word(doc)
})
