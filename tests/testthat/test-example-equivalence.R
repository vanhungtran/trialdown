test_that("the finished example of an equivalence trial is complete", {
  can_render()
  expect_finished_example("parallel", comparison = "equivalence")
})

test_that("its report can be had as tables, listings and figures", {
  can_render()
  expect_finished_example("parallel", "report", "tables", comparison = "equivalence")
})
