# What users do with the files they were given: sections added, left out and moved,
# tables and figures replaced by code of their own

# The lines from a heading to the next one of the same or a higher level
section_lines <- function(x, heading) {
  from <- which(startsWith(x, heading))
  testthat::expect_length(from, 1)
  level <- function(line) nchar(sub("^(#+) .*$", "\\1", line))
  code <- cumsum(grepl("^```", x)) %% 2 == 1
  heads <- which(grepl("^#+ ", x) & !code)
  after <- heads[heads > from & level(x[heads]) <= level(heading)]
  seq(from, if (length(after)) after[1] - 1 else length(x))
}

# The code of a chunk, without its first and last line
chunk_code <- function(x, label) {
  from <- grep(paste0("^```\\{r ", label, "[,}]"), x)
  testthat::expect_length(from, 1)
  end <- which(x == "```")
  seq(from + 1, end[end > from][1] - 1)
}

replace_lines <- function(x, at, new) append(x[-at], new, after = at[1] - 1)

headings_of <- function(body) {
  p <- w_find(body, "//w:body/w:p[w:pPr/w:pStyle[starts-with(@w:val, 'Heading')]]")
  w_text(p)
}

test_that("sections, tables and figures of the user are in the Word file", {
  can_render()
  dir <- withr::local_tempdir()
  suppressMessages(use_report(dir, "tables", design = "parallel"))
  fill_study(dir)
  file <- file.path(dir, "report.Rmd")
  x <- read_lines(file)

  # A section is left out, and safety is reported before efficacy
  x <- x[-section_lines(x, "## Protocol deviations")]
  safety <- section_lines(x, "# Safety")
  moved <- x[safety]
  x <- x[-safety]
  x <- append(x, moved, after = section_lines(x, "# Efficacy")[1] - 1)

  # Other code in a chunk of the template: any flextable, any ggplot
  x <- replace_lines(x, chunk_code(x, "history"), "flextable::flextable(data.frame(Diagnosis = c(\"My diagnosis\", \"Another\"), n = 1:2))")
  x <- replace_lines(x, chunk_code(x, "fig-profile"), c(
    "ggplot2::ggplot(adsl, ggplot2::aes(AGE, BMIBL)) +",
    "  ggplot2::geom_point()"
  ))

  # A section of the user with a table, a figure, references and a result in the text
  own <- c(
    "## Quality of life {#qol}", "",
    "The mean age was `r sprintf(\"%.1f\", mean(randomised$AGE))` years (Table \\@ref(tab:tbl-own), Figure \\@ref(fig:fig-own)). Section \\@ref(primary) has the primary endpoint, and section \\@ref(qol) is this one.", "",
    "```{r own, tab.id=\"tbl-own\", tab.cap=\"Table of the user\"}",
    "trial_ft(aggregate(AGE ~ TRT01P, randomised, function(v) sprintf(\"%.2f\", mean(v))))", "```", "",
    "```{r fig-own, fig.cap=\"Figure of the user\", fig.height=2}",
    "ggplot2::ggplot(randomised, ggplot2::aes(TRT01P, AGE)) + ggplot2::geom_boxplot()", "```", ""
  )
  x <- append(x, own, after = max(section_lines(x, "## Treatment compliance")))
  write_lines(x, file)

  before <- tools::md5sum(list.files(dir, full.names = TRUE))
  expect_no_warning(said <- capture_messages(out <- render_trial(dir, guidance = FALSE)))
  expect_no_match(said, "from the code")
  doc <- read_word(out)
  text <- expect_sound_word(doc)

  heads <- headings_of(doc$body)
  expect_false(any(grepl("Protocol deviations", heads)))
  expect_no_match(text, "Protocol deviations")
  expect_lt(which(heads == "Safety"), which(heads == "Efficacy"))
  expect_equal(match("Quality of life", heads), match("Treatment compliance", heads) + 1)

  # The numbers follow the new order
  number <- heading_numbers(doc$body)
  expect_identical(number$qol, "2.5")
  expect_identical(number$primary, "4.1")
  expect_match(text, "Section 4.1 has the primary endpoint, and section 2.5 is this one", fixed = TRUE)
  d <- subset(example_trial_data(read_study(file.path(dir, "study.yml")))$adsl, RANDFL == "Y")
  expect_match(text, sprintf("The mean age was %.1f years", mean(d$AGE)), fixed = TRUE)

  caption <- grep("^(Table|Figure) [0-9]+\\. ", w_text(w_find(doc$body, "//w:p")), value = TRUE)
  expect_match(caption, "^Table [0-9]+\\. Table of the user$", all = FALSE)
  expect_match(caption, "^Figure [0-9]+\\. Figure of the user$", all = FALSE)
  own_table <- w_find(doc$body, "//w:tbl[contains(., 'My diagnosis')]")
  expect_length(own_table, 1)
  expect_match(w_text(w_find(own_table[[1]], "preceding-sibling::w:p[1]")), "Medical history$")
  tables <- w_find(doc$body, "//w:tbl[w:tr/w:tc//w:t[. = 'TRT01P']]")
  expect_length(tables, 1)
  expect_match(w_text(tables), sprintf("%.2f", mean(d$AGE[d$TRT01P == sort(unique(d$TRT01P))[1]])), fixed = TRUE)

  # Rendering leaves the files of the user as they are
  expect_identical(tools::md5sum(names(before)), before)

  # A change after that is in the next file, and nobody writes over the text
  x[grep("^## Quality of life", x)] <- "## Quality of life and sleep {#qol}"
  write_lines(x, file)
  expect_error(use_report(dir, "tables"), "Not overwriting")
  expect_error(create_trial(dir), "Not overwriting")
  expect_identical(read_lines(file), x)
  suppressMessages(render_trial(dir))
  expect_true("Quality of life and sleep" %in% headings_of(read_word(out)$body))
})

test_that("a reference to a section that was left out is reported", {
  can_render()
  dir <- withr::local_tempdir()
  suppressMessages(use_report(dir, "tables", design = "parallel"))
  file <- file.path(dir, "report.Rmd")
  x <- read_lines(file)
  write_lines(x[-section_lines(x, "# Changes to the planned analyses")], file)
  expect_warning(suppressMessages(render_trial(dir)), "without a numbered target: changes")
})

test_that("study.yml and the schedule are followed in every document", {
  can_render()
  dir <- withr::local_tempdir()
  suppressMessages(create_trial(dir, "parallel", documents = c("protocol", "sap")))
  fill_study(dir)
  file <- file.path(dir, "study.yml")
  study <- yaml::read_yaml(file)
  study$arms[[1]]$label <- "Renamed product"
  study$documents$sap$version <- "3.2"
  study$documents$sap$history[[length(study$documents$sap$history)]]$version <- "3.2"
  study$sponsor$name <- "Another sponsor"
  yaml::write_yaml(study, file)
  visits <- read_lines(file.path(dir, "schedule.csv"))
  write_lines(c(visits, sub("^[^,]*", "Sleep diary", visits[length(visits)])), file.path(dir, "schedule.csv"))
  suppressMessages(files <- render_trial(dir))
  expect_identical(basename(files), c(paste0(study$id, "_Protocol_v", study$documents$protocol$version, ".docx"),
                                      paste0(study$id, "_SAP_v3.2.docx")))
  for (doc in lapply(files, read_word)) {
    text <- paste(w_text(w_find(doc$body, "//w:p")), collapse = "\n")
    expect_match(text, "Renamed product", fixed = TRUE)
    expect_match(text, "Another sponsor", fixed = TRUE)
  }
  expect_match(paste(w_text(w_find(read_word(files[1])$body, "//w:tbl")), collapse = "\n"), "Sleep diary", fixed = TRUE)
})
