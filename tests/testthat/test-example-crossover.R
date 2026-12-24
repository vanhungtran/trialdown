test_that("the finished example of the design crossover is complete", {
  can_render()
  expect_finished_example("crossover")
})

test_that("its report can be had as tables, listings and figures", {
  can_render()
  expect_finished_example("crossover", "report", "tables")
})
