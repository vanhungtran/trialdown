# The steps of vignette("analysis-plan"), from the empty template to the last version
test_that("an empty plan for parallel groups can be finished", {
  can_render()
  expect_finished_plan("parallel")
})

test_that("an empty plan for a dose escalation can be finished", {
  can_render()
  expect_finished_plan("dose_escalation")
})
