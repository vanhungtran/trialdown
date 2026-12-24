test_that("the documents of a cross-over trial are sound without guidance", {
  can_render()
  docs <- render_new(design = "crossover", example = TRUE, documents = c("sap", "report"), guidance = FALSE, style = "teal")
  for (doc in docs) {
    expect_sound_word(doc)
    expect_length(w_find(doc$body, "//w:p[w:pPr/w:pStyle/@w:val = 'Guidance']"), 0)
    # The palette replaces the colours of the reference document
    styles <- as.character(doc$styles)
    expect_match(styles, "1A7F8E")
    expect_no_match(styles, "1A4A78")
  }
})
