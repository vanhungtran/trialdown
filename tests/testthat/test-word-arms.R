more_arms <- function(study, labels) {
  arm <- study$arms[[1]]
  study$arms <- lapply(seq_along(labels), function(i) {
    arm$id <- LETTERS[i]
    arm$label <- labels[i]
    arm$control <- i == length(labels)
    arm
  })
  study
}

test_that("a parallel trial with three arms renders", {
  can_render()
  docs <- render_new(design = "parallel", example = TRUE, documents = "report", report = "tables",
                     edit = function(s) more_arms(s, c("High dose", "Low dose", "Vehicle")))
  text <- expect_sound_word(docs$Report)
  for (label in c("High dose", "Low dose")) expect_match(text, label)
  expect_match(text, "not adjusted for the number of comparisons")
  # In Word no line can break between a sign and its number
  cells <- w_text(w_find(docs$Report$body, "//w:tc/w:p"))
  expect_gt(sum(grepl("\u2212[0-9]", cells)), 10)
  expect_identical(grep("(^|[ (])-[0-9]", cells, value = TRUE), character())
})

test_that("a cross-over trial with three periods renders", {
  can_render()
  docs <- render_new(design = "crossover", example = TRUE, documents = "report", report = "tables",
                     edit = function(s) {
                       s <- more_arms(s, c("High dose", "Low dose", "Vehicle"))
                       s$sequences <- c("A then B then C", "B then C then A", "C then A then B")
                       s
                     })
  text <- expect_sound_word(docs$Report)
  # Three periods in the design, in the headers and in the table by sequence
  expect_match(text, "A then B then C", fixed = TRUE)
  cells <- w_text(w_find(docs$Report$body, "//w:tc/w:p"))
  expect_true(all(c("A then B then C", "B then C then A", "C then A then B") %in% cells))
})
