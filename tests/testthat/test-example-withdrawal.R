test_that("the finished example of the design withdrawal is complete", {
  can_render()
  expect_finished_example("withdrawal")
})

test_that("its report can be had as tables, listings and figures", {
  can_render()
  expect_finished_example("withdrawal", "report", "tables")
})
