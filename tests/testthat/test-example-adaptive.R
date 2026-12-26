test_that("the finished example of the design adaptive is complete", {
  can_render()
  expect_finished_example("adaptive")
})

test_that("its report can be had as tables, listings and figures", {
  can_render()
  expect_finished_example("adaptive", "report", "tables")
})
