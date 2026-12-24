test_that("an empty plan for a cross-over trial can be finished", {
  can_render()
  expect_finished_plan("crossover")
})

test_that("an empty plan for a single-arm trial can be finished", {
  can_render()
  expect_finished_plan("single_arm", multicentre = FALSE)
})
