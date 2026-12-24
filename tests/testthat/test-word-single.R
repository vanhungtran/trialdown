test_that("the analysis plan of a single-arm trial is sound", {
  can_render()
  docs <- render_new(design = "single_arm", example = TRUE, documents = "sap", pk = TRUE)
  text <- expect_sound_word(docs$SAP)
  expect_no_match(text, single_arm_words)
  # The numbers of the design that follow from study.yml
  stage <- stage_numbers(read_study(example_study("single_arm")))
  expect_match(text, paste0("at least one of them would meet the criterion with a probability of ", stage$any), fixed = TRUE)
  expect_match(text, stage$other, fixed = TRUE)
})
