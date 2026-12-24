test_that("the finished example of the design single_arm is complete", {
  can_render()
  expect_finished_example("single_arm")
})

test_that("its report can be had as tables, listings and figures", {
  can_render()
  expect_finished_example("single_arm", "report", "tables")
})
