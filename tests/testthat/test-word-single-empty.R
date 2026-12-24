test_that("the empty plans of a single-arm trial render before anything is filled in", {
  can_render()
  docs <- render_new(design = "single_arm", documents = c("protocol", "sap"), multicentre = FALSE)
  for (doc in docs) expect_no_match(expect_sound_word(doc), single_arm_words)
})
