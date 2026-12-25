test_that("the example keeps observed visits, treatment pairs and populations consistent", {
  dir <- withr::local_tempdir()
  suppressMessages(use_allergy_report(dir))
  study <- read_study(file.path(dir, "study.yml"))
  expect_false(any(check_study(study)$level == "error"))
  expect_equal(nrow(check_placeholders(dir)), 0L)
  env <- new.env(parent = environment())
  for (f in c("simulate-data.R", "analysis.R")) sys.source(file.path(dir, f), envir = env)
  d <- env$simulate_allergy(study)
  expect_identical(d, env$simulate_allergy(study))
  expect_equal(nrow(d$planned), 132)
  expect_equal(nrow(d$visits), 128)
  expect_equal(nrow(d$scores), 128 * 13)
  expect_true(all(d$scores$period <= d$people$last[d$scores$id]))
  expect_true(all(d$scores$tnss %in% 0:12))
  expect_equal(colSums(d$people[c("itt", "fas", "pp")]), c(itt = 44, fas = 42, pp = 39))
  labels <- setNames(arm_labels(study), arm_ids(study))
  a <- env$analyse_allergy(d, labels)
  expect_equal(a$contrasts$Pairs, c(42, 42, 42, 42, 39, 39))
  means <- with(d$scores, tapply(tnss, list(id, arm), mean))
  for (i in seq_len(nrow(a$contrasts))) {
    row <- a$contrasts[i, ]
    sel <- d$people[[tolower(row$Set)]]
    arm <- names(labels)[match(row$Spray, labels)]
    test <- stats::t.test(means[sel, "C"], means[sel, arm], paired = TRUE)
    expect_equal(row$estimate, unname(test$estimate))
    expect_equal(c(row$lower, row$upper), as.numeric(test$conf.int))
  }
  expect_equal(a$exposure$Exposed, as.numeric(table(d$visits$arm)))
  expect_equal(sum(a$exposure$Events), sum(d$visits$event))
  invalid <- d
  invalid$scores$period[1] <- 4L
  expect_error(env$analyse_allergy(invalid, labels))
  invalid <- d
  invalid$scores$tnss[1] <- NA
  expect_error(env$analyse_allergy(invalid, labels))
})

test_that("allergy creation never replaces existing user files", {
  dir <- withr::local_tempdir()
  write_lines("my analysis", file.path(dir, "analysis.R"))
  expect_error(use_allergy_report(dir), "Not overwriting analysis.R")
  expect_identical(list.files(dir), "analysis.R")
  expect_equal(read_lines(file.path(dir, "analysis.R")), "my analysis")
})

test_that("the theme follows treatment IDs, validates geometry and honours page size", {
  dir <- withr::local_tempdir()
  suppressMessages(use_allergy_report(dir, "minimal"))
  study_file <- file.path(dir, "study.yml")
  theme_file <- file.path(dir, "theme.yml")
  s <- read_study(study_file)
  expect_equal(page_width() * 25.4, 160)
  expect_equal(page_width("landscape") * 25.4, 247)
  s$arms <- rev(s$arms)
  s$arms[[1]]$label <- "Untreated"
  expect_identical(arm_colours(s)[["Untreated"]], "#D4860B")
  t <- yaml::read_yaml(theme_file)
  t$margins$header <- 26
  yaml::write_yaml(t, theme_file)
  expect_error(read_study(study_file), "Invalid margins")
  t$margins$header <- 12
  t$palette$main <- "invalid"
  yaml::write_yaml(t, theme_file)
  expect_error(read_study(study_file), "hex colours")
})

test_that("all three allergy modes render and preserve edits", {
  can_render()
  for (mode in c("example", "guided", "minimal")) {
    dir <- withr::local_tempdir()
    suppressMessages(file <- use_allergy_report(dir, mode))
    write_lines(sub("^# Participants$", "# People in this example", read_lines(file)), file)
    files <- list.files(dir, full.names = TRUE)
    before <- tools::md5sum(files)
    expect_no_warning(suppressMessages(out <- render_trial(dir)))
    expect_identical(tools::md5sum(files), before)
    doc <- read_word(out)
    expect_match(xml2::xml_text(doc$body), "People in this example")
    expect_match(xml2::xml_text(doc$body), "Simulated data")
    expect_equal(length(w_find(doc$body, "//w:drawing")), if (mode == "minimal") 0 else 2)
    expect_identical(grepl("Edit the labels", xml2::xml_text(doc$body)), mode == "guided")
    expect_equal(w_attr(w_find(doc$body, "//w:sectPr/w:pgMar"), "left"), "1417")
    expect_equal(w_attr(w_find(doc$styles, "//w:style[@w:styleId='Normal']/w:rPr/w:sz"), "val"), "24")
    if (mode == "guided") {
      suppressMessages(out <- render_trial(dir, guidance = FALSE))
      expect_no_match(xml2::xml_text(read_word(out)$body), "Edit the labels")
    }
  }
})

test_that("standalone output accepts edited page styles without a study file", {
  can_render()
  dir <- withr::local_tempdir()
  t <- read_page_theme("clinical_teal")
  t$page_mm <- NULL
  t$paper <- "letter"
  t$margins$left <- 30
  t$font <- "Arial"
  t$heading_colour <- "#135791"
  t$heading_sizes <- c(18, 14, 11)
  theme <- file.path(dir, "custom.yml")
  yaml::write_yaml(t, theme)
  f <- file.path(dir, "independent.Rmd")
  write_lines(c("# A user heading", "", "My text.", "",
                "<!---BLOCK_LANDSCAPE_START--->", "", "Wide section.", "",
                "<!---BLOCK_LANDSCAPE_STOP--->", "", "The last page."), f)
  out <- rmarkdown::render(f, output_format = report_document(theme), quiet = TRUE)
  doc <- read_word(out)
  expect_equal(w_attr(w_find(doc$body, "//w:sectPr/w:pgMar"), "left"), rep("1701", 3))
  expect_equal(w_attr(w_find(doc$body, "//w:pgSz"), "w"), c("12240", "15840", "12240"))
  heading <- "//w:style[@w:styleId='Heading1']/w:rPr/"
  expect_equal(w_attr(w_find(doc$styles, paste0(heading, "w:color")), "val"), "135791")
  expect_equal(w_attr(w_find(doc$styles, paste0(heading, "w:sz")), "val"), "36")
  expect_true("Arial" %in% w_attr(w_find(doc$styles, "//w:rFonts"), "ascii"))
  expect_false(file.exists(file.path(dir, "study.yml")))
})
