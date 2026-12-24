new_plan <- function(..., filled = FALSE, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  suppressMessages(use_sap(dir, ...))
  if (filled) fill_study(dir)
  dir
}
fields_in <- function(left) unique(sub("[.:0-9].*$", "", left$text[left$file == "study.yml"]))

test_that("a plan lists the fields of the study file that it prints", {
  dir <- new_plan(design = "parallel")
  left <- check_placeholders(dir)
  expect_equal(unique(left$file), c("study.yml", "sap.Rmd", "schedule.csv"))
  not_printed <- c("centres", "planned_period", "duration", "contacts", "exclusion", "statistics")
  expect_identical(intersect(fields_in(left), not_printed), character())
  expect_true(all(c("id", "title", "sponsor", "arms", "objectives", "inclusion", "sample_size", "schema") %in% fields_in(left)))
  documents <- grep("^documents", left$text, value = TRUE)
  expect_equal(unique(sub("^(documents\\.[a-z]+\\.[a-z]+).*$", "\\1", documents)),
               c("documents.protocol.date", "documents.sap.date", "documents.sap.history", "documents.sap.signatures"))
  # study.yml says so where the field stands
  x <- read_lines(file.path(dir, "study.yml"))
  noted <- grep("not printed in the analysis plan", x)
  for (f in not_printed) expect_true(any(abs(grep(paste0("^", f, ":"), x) - noted) <= 3), info = f)

  # The number is that of the note of check_study()
  found <- check_study(file.path(dir, "study.yml"))
  expect_match(found$message, paste("^", sum(left$file == "study.yml"), " still hold", sep = ""), all = FALSE)

  # What is added to the text is on the list, what is deleted is not
  file <- file.path(dir, "sap.Rmd")
  text <- read_lines(file)
  write_lines(c(text, "The trial has `r study$centres`.", "", "```{r who}", "contacts_table()", "# synopsis_table()", "```"), file)
  expect_setequal(setdiff(fields_in(check_placeholders(dir)), fields_in(left)), c("centres", "contacts"))
  write_lines(text[!grepl("eligibility_list|arms_table", text)], file)
  after <- check_placeholders(file)
  expect_setequal(setdiff(fields_in(left), fields_in(after)), "inclusion")
  # The labels of the arms are in every table
  expect_setequal(sub(":.*$", "", grep("^arms", after$text, value = TRUE)), "arms.label")

  # Together with the other documents, the list has every field
  suppressMessages(use_protocol(dir))
  suppressMessages(use_report(dir))
  all <- check_placeholders(dir)
  expect_equal(sum(all$file == "study.yml"), length(placeholders_in_study(read_study(file.path(dir, "study.yml")))))
})

test_that("each field is listed with its line", {
  for (design in c(designs, "single_arm")) {
    dir <- new_plan(design = design)
    left <- check_placeholders(dir)
    left <- left[left$file == "study.yml", ]
    x <- read_lines(file.path(dir, "study.yml"))
    expect_false(anyNA(left$line))
    expect_false(is.unsorted(left$line, strictly = design != "crossover"))
    inner <- regmatches(left$text, regexpr("\\[[^]]*\\]", left$text))
    expect_true(all(mapply(grepl, inner, x[left$line], MoreArgs = list(fixed = TRUE))), info = design)
    key <- sub("^.*\\.", "", sub(": .*$", "", left$text))
    named <- !grepl("^(inclusion|exclusion|schedule_notes|sequences)", left$text)
    expect_true(all(mapply(grepl, paste0(key, ":")[named], x[left$line][named], MoreArgs = list(fixed = TRUE))), info = design)
  }
  x <- c("# [not this]", "a: \"[one", "  two]\"", "b: [x, y]", "c:", "  - \"[Name] and [Name]\"", "  - \"[Name]\"", "d: \"[(1+1) $]\"")
  s <- yaml::yaml.load(paste(x, collapse = "\n"))
  v <- unlist(s)
  v <- v[has_placeholder(v)]
  expect_equal(unname(v), c("[one two]", "[Name] and [Name]", "[Name]", "[(1+1) $]"))
  expect_equal(lines_of_fields(v, x), c(2L, 6L, 6L, 8L))
})

test_that("the list is printed by file, with the number for the whole list only", {
  dir <- new_plan(design = "parallel")
  left <- check_placeholders(dir)
  out <- capture.output(print(left))
  expect_equal(out[1], paste(nrow(left), "placeholder(s) left"))
  expect_equal(grep("^\\S", out[-1], value = TRUE), unique(left$file))
  expect_length(out, 1 + length(unique(left$file)) + nrow(left))
  expect_lte(max(nchar(out)), max(39, getOption("width")))
  expect_no_match(capture.output(print(head(left, 3))), "left")
  finish_plan(dir)
  expect_output(print(check_placeholders(dir)), "^No placeholder")
})

test_that("the version history of a protocol kept elsewhere is not looked at", {
  dir <- new_plan(design = "parallel", filled = TRUE)
  file <- file.path(dir, "study.yml")
  s <- yaml::read_yaml(file, handlers = list("float#fix" = function(x) x))
  s$documents$protocol <- list(version = "3.0", date = "2026-11-30")
  s$documents$report <- NULL
  s$centres <- s$duration <- NULL
  yaml::write_yaml(s, file)
  expect_identical(check_study(file)$message, character())
  # With the protocol in the folder it counts
  suppressMessages(use_protocol(dir))
  expect_setequal(check_study(file)$where, c("centres", "duration", "documents: protocol"))
  s$documents$protocol$history <- list(list(version = "2.0", date = "2026-11-30", author = "A", changes = "B"))
  yaml::write_yaml(s, file)
  expect_match(check_study(file)$message, "version is 3.0 but the history ends with 2.0", all = FALSE)
})

test_that("the number of the protocol may be left out, unless none is calculated", {
  s <- read_study(example_study())
  s$sample_size["planned"] <- list(NULL)
  expect_identical(check_study(s)$message, character())
  s$sample_size$type <- "none"
  expect_match(check_study(s)$message, "planned is empty, and type none calculates no number")
  s$sample_size$planned <- "[number]"
  expect_equal(check_study(s)$level, "note")
  s$sample_size$planned <- "40"
  expect_identical(check_study(s)$message, character())
  # The template of each design can be filled in and checked
  for (design in c(designs, "single_arm")) {
    dir <- new_plan(design = design)
    finish_plan(dir)
    found <- check_study(file.path(dir, "study.yml"))
    expect_identical(found$message[found$level == "error"], character(), info = design)
  }
})

test_that("a block or a chunk without its end stops the call", {
  dir <- new_plan(design = "parallel", filled = TRUE)
  file <- file.path(dir, "sap.Rmd")
  text <- read_lines(file)
  without <- function(i) write_lines(text[-i], file)
  begin <- grep("^::: guidance", text)
  end <- grep("^:::$", text)
  without(end[3])
  message <- paste0("sap.Rmd, line ", begin[3], ": this block has no closing")
  expect_error(check_placeholders(dir), message, fixed = TRUE)
  expect_error(render_trial(dir), message, fixed = TRUE)
  expect_false(dir.exists(file.path(dir, "output")))
  without(begin[3])
  expect_error(check_blocks(file), paste0("line ", end[3] - 1, ": this ::: closes a block that was not opened"), fixed = TRUE)
  open <- grep("^```\\{r", text)
  close <- grep("^```$", text)
  without(close[5])
  expect_error(check_blocks(file), paste0("line ", open[5], ": this chunk has no closing ``` before the next one begins on line ", open[6] - 1), fixed = TRUE)
  without(tail(close, 1))
  expect_error(check_blocks(file), paste0("line ", tail(open, 1), ": this chunk has no closing"), fixed = TRUE)
  # Blocks in blocks, code that is not R, and colons in a chunk are no mistake
  expect_silent(check_blocks("x.Rmd", c("::: a", "::: {.b}", ":::", ":::", "```", "::: c", "```", "```{r}", ":::", "```")))
})

test_that("Knit in RStudio finds the open block as well", {
  dir <- new_plan(design = "parallel", filled = TRUE)
  file <- file.path(dir, "sap.Rmd")
  text <- read_lines(file)
  format <- trial_docx("sap", file.path(dir, "study.yml"))
  expect_silent(format$pre_knit(input = file, metadata = list()))
  write_lines(text[-grep("^:::$", text)[1]], file)
  expect_error(format$pre_knit(input = file, metadata = list()), "this block has no closing")
})

test_that("a study file that cannot be read is explained", {
  read <- function(...) {
    file <- withr::local_tempfile(fileext = ".yml")
    write_lines(c("id: A", ...), file)
    read_study(file)
  }
  expect_error(read("title: Trial of X: a comparison"), "cannot be read at line 2 or the one before it.*2 \\| title: Trial of X: a comparison.*double quotes")
  expect_error(read("title: \"The best", "phase: \"2\""), "line 3 or the one before it.*2 \\| title: \"The best.*3 \\| phase")
  expect_error(read("sponsor:", "\tname: B"), "line 3.*not with tabs")
  file <- withr::local_tempfile(fileext = ".yml")
  writeBin(c(charToRaw("id: A\ntitle: Pr"), as.raw(0xfc), charToRaw("fung\n")), file)
  expect_error(read_study(file), "is not saved as UTF-8 (line 2)", fixed = TRUE)
})

test_that("a Word file that cannot be written is reported before the work begins", {
  dir <- new_plan(design = "parallel", filled = TRUE)
  dir.create(file.path(dir, "output"))
  name <- output_name("sap", read_study(file.path(dir, "study.yml")))
  file <- file.path(dir, "output", name)
  write_lines("a", file)
  time <- file.mtime(file)
  expect_silent(check_closed(file))
  expect_silent(check_closed(file.path(dir, "nowhere.docx")))
  expect_identical(file.mtime(file), time)
  Sys.chmod(file, "444")
  withr::defer(Sys.chmod(file, "644"))
  skip_if(file.access(file, 2) == 0 && .Platform$OS.type == "unix", "this user may write every file")
  expect_error(render_trial(dir), paste0(name, "'. If the file is open in Word, close it there"), fixed = TRUE)
})

test_that("pandoc is looked for, and its absence is explained", {
  withr::defer(rmarkdown::find_pandoc(cache = FALSE))
  places <- pandoc_places()
  expect_true(all(file.exists(file.path(places, "pandoc")) | file.exists(file.path(places, "pandoc.exe"))))
  expect_error(need_pandoc("999"), "pandoc 999 or later was not found.*RSTUDIO_PANDOC")
  skip_if_not(length(places) > 0, "no pandoc in the usual folders")
  withr::local_envvar(RSTUDIO_PANDOC = "", PATH = "")
  rmarkdown::find_pandoc(cache = FALSE)
  expect_true(need_pandoc("1.0"))
  expect_true(rmarkdown::pandoc_available("1.0"))
})

test_that("abbreviations are explained by the study file beside the document", {
  dir <- new_plan(design = "parallel", filled = TRUE)
  file <- file.path(dir, "sap.Rmd")
  n <- length(read_lines(file))
  write_lines(c(read_lines(file), "The QXZ is a score."), file)
  expect_length(read_lines(file), n + 1)
  read_study(example_study("crossover"))
  expect_equal(check_abbreviations(file), "QXZ")
  yml <- read_lines(file.path(dir, "study.yml"))
  i <- grep("^abbreviations:", yml)
  write_lines(append(yml, "  QXZ: Invented score", after = i), file.path(dir, "study.yml"))
  expect_equal(check_abbreviations(file), character())
})
