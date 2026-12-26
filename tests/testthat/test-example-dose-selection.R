test_that("the finished example of the design dose_selection is complete", {
  can_render()
  expect_finished_example("dose_selection")
})

test_that("its report can be had as tables, listings and figures", {
  can_render()
  expect_finished_example("dose_selection", "report", "tables")
})
