test_that("the finished example of the design parallel is complete", {
  can_render()
  expect_finished_example("parallel")
})

test_that("its report can be had as tables, listings and figures", {
  can_render()
  expect_finished_example("parallel", "report", "tables")
})
