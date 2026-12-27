test_that("the finished example of a within-person trial is complete", {
  can_render()
  expect_finished_example("within_person")
})

test_that("its report can be had as tables, listings and figures", {
  can_render()
  expect_finished_example("within_person", "report", "tables")
})
