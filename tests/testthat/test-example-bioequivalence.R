test_that("the finished example of the design bioequivalence is complete", {
  can_render()
  expect_finished_example("bioequivalence")
})

test_that("its report can be had as tables, listings and figures", {
  can_render()
  expect_finished_example("bioequivalence", "report", "tables")
})
