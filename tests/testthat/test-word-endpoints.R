# The documents of trials with another endpoint than a mean, with every number filled in

test_that("the documents of a trial with a binary endpoint are sound", {
  can_render()
  docs <- render_new(endpoint = "binary", report = "csr", edit = function(s) {
    s$sample_size[c("p_test", "p_control", "power")] <- list(0.5, 0.3, 0.9)
    s
  })
  text <- lapply(docs, expect_sound_word)
  n <- ceiling(power.prop.test(p1 = 0.5, p2 = 0.3, power = 0.9)$n)
  for (k in c("Protocol", "SAP")) {
    expect_match(text[[k]], paste("With", n, "evaluable participants per arm, a two-sided comparison of two proportions"), fixed = TRUE)
  }
  expect_match(text$SAP, "logistic regression")
  expect_match(text$SAP, "The ratio of the two proportions is given as well")
  # The numbers by visit are those of the data
  study <- attr(docs, "study")
  d <- example_trial_data(study)$adeff
  last <- d[d$AVISIT == "Week 12", ]
  yes <- tapply(last$AVALC %in% "Y" & !last$RESCFL %in% "Y", last$TRTP, sum)[arm_labels(study)]
  all <- table(last$TRTP)[arm_labels(study)]
  cells <- plain(w_text(w_find(docs$Report$body, "//w:tc")))
  expect_true(all(trimws(gsub("\\s+", " ", sprintf("%d (%.1f)", yes, 100 * yes / all))) %in% gsub("\\s+", " ", trimws(cells))))
  # Both measures of the effect
  expect_true(all(c("Difference from [Control] (percentage points)", "Ratio to [Control]") %in% trimws(cells)))
  expect_no_match(paste(text, collapse = " "), "mean change|Analysis of covariance|[Ww]ashout|hazard ratio")
})

test_that("the documents of a trial with a time to an event are sound", {
  can_render()
  docs <- render_new(endpoint = "time_to_event", report = "csr", edit = function(s) {
    s$sample_size[c("hazard_ratio", "event_control", "power", "dropout")] <- list(0.65, 0.5, 0.9, 0.1)
    s
  })
  text <- lapply(docs, expect_sound_word)
  events <- ceiling(4 * (qnorm(0.975) + qnorm(0.9))^2 / log(0.65)^2)
  for (k in c("Protocol", "SAP")) {
    expect_match(text[[k]], paste("With", events, "events, a two-sided log-rank test"), fixed = TRUE)
  }
  expect_match(text$SAP, "Kaplan-Meier")
  d <- example_trial_data(attr(docs, "study"))$adtte
  expect_match(text$Report, paste(sum(d$CNSR == 0), "of the", nrow(d), "participants"), fixed = TRUE)
  expect_match(text$Report, "Primary endpoint: Kaplan-Meier curves", fixed = TRUE)
  expect_no_match(paste(text, collapse = " "), "mean change|Analysis of covariance|[Ww]ashout|percentage points")
})
