test_that("the finished example of the design factorial is complete", {
  can_render()
  expect_finished_example("factorial")
})

test_that("its report can be had as tables, listings and figures", {
  can_render()
  expect_finished_example("factorial", "report", "tables")
})
