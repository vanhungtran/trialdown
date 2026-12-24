test_that("the report of a single-arm trial is sound", {
  can_render()
  docs <- render_new(design = "single_arm", example = TRUE, documents = "report", report = "csr", pk = TRUE)
  text <- expect_sound_word(docs$Report)
  expect_no_match(text, single_arm_words)
  study <- read_study(example_study("single_arm"))
  expect_match(text, paste0("at least one of them would meet the criterion with a probability of ", stage_numbers(study)$any), fixed = TRUE)
  d <- example_trial_data(study)$adsl
  expect_match(text, paste0(nrow(d), " participants were screened, ", sum(d$ENRLFL == "Y"), " were enrolled and ",
                            sum(d$SAFFL == "Y"), " were treated"), fixed = TRUE)
})
