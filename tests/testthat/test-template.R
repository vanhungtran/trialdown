test_that("blocks are kept or left out, also inside each other", {
  x <- c("a", "<!-- if: pk -->", "b", "# if: design == \"crossover\"", "c", "# end", "d", "<!-- end -->", "e")
  expect_equal(resolve_template(x, template_options("crossover", pk = TRUE)), c("a", "b", "c", "d", "e"))
  expect_equal(resolve_template(x, template_options("parallel", pk = TRUE)), c("a", "b", "d", "e"))
  expect_equal(resolve_template(x, template_options("crossover", pk = FALSE)), c("a", "e"))
  expect_equal(resolve_template(c("a", "", "<!-- if: pk -->", "b", "<!-- end -->", "", "c")), c("a", "", "c"))
  expect_error(resolve_template(c("<!-- if: pk -->", "b")), "without an end")
  expect_error(resolve_template("<!-- end -->"), "was not opened")
  expect_error(resolve_template(c("<!-- if: 1 -->", "<!-- end -->")), "not TRUE or FALSE")
})

combinations <- expand.grid(design = c(designs, "single_arm", "within_person", "diagnostic"),
                            endpoint = c("continuous", "binary", "time_to_event", "tumour_response", "accuracy", "none"),
                            comparison = c("superiority", "noninferiority", "equivalence"), cluster = c(FALSE, TRUE),
                            product = c("drug", "device"), pk = c(FALSE, TRUE), multicentre = c(FALSE, TRUE),
                            report = c("tables", "csr"), interim = c("none", "group_sequential", "adaptive", "dose_selection"),
                            factorial = c(FALSE, TRUE), bioequivalence = c(FALSE, TRUE), withdrawal = c(FALSE, TRUE),
                            stringsAsFactors = FALSE)
# Those that the templates have text for
possible <- vapply(seq_len(nrow(combinations)), function(i) {
  !inherits(try(do.call(template_options, combinations[i, ]), silent = TRUE), "try-error")
}, NA)
combinations <- combinations[possible, ]
label_of <- function(i) paste(unlist(combinations[i, ]), collapse = ", ")
masters <- c("protocol", "sap", "report")

chunks_of <- function(lines) {
  start <- grep("^```\\{r", lines)
  end <- vapply(start, function(i) i + which(grepl("^```\\s*$", lines[-seq_len(i)]))[1], 1)
  list(header = lines[start], code = Map(function(a, b) lines[seq_len(b - a - 1) + a], start, end))
}

# The documents of all combinations; an option that a document does not depend on
# gives the same text again
documents <- unlist(lapply(seq_len(nrow(combinations)), function(i) {
  options <- do.call(template_options, combinations[i, ])
  lapply(masters, function(f) list(lines = document_lines(f, options), master = f, where = paste(f, label_of(i))))
}), recursive = FALSE)
documents <- documents[!duplicated(lapply(documents, `[[`, "lines"))]

test_that("the options fit each other, or the message says what does", {
  # 16 kinds of parallel trial without and 9 with interim analyses (2 endpoints, 2 products and 2
  # designs, and the selection of a dose for a drug and a continuous endpoint), 1 factorial
  # (drug, continuous, superiority), 2 of equivalence (continuous, 2 products), 4 of a cross-over, 2 of a dose escalation, and of one arm 2 with a tumour response
  # (drug) and 4 with a success rate; each with or without pk, in both reports. A bioequivalence
  # study is a cross-over (drug, no endpoint, superiority), with or without several centres. A
  # randomised withdrawal is a parallel trial of a drug with the time to relapse or a relapse by a
  # fixed time
  n <- table(combinations$design)
  expect_equal(as.vector(n[c("parallel", "crossover", "dose_escalation", "single_arm")]), c((16 + 9 + 1 + 2 + 2) * 8, 4 * 8 + 8, 2 * 8, 2 * 4 + 2 * 8))
  expect_equal(sum(combinations$withdrawal), 2 * 8)
  expect_true(all(combinations$product[combinations$withdrawal] == "drug"))
  expect_equal(sum(combinations$bioequivalence), 8)
  # A diagnostic study: a device and its accuracy, with or without several centres, in both reports
  expect_equal(sum(combinations$design == "diagnostic"), 4)
  expect_true(all(combinations$product[combinations$design == "diagnostic"] == "device"))
  expect_equal(sum(combinations$factorial), 8)
  expect_equal(sum(combinations$comparison == "equivalence"), 2 * 8)
  expect_equal(sum(combinations$interim != "none"), 9 * 8)
  expect_equal(sum(combinations$interim == "dose_selection"), 8)
  expect_identical(template_options("single_arm")$endpoint, "tumour_response")
  expect_identical(template_options("single_arm", "device")$endpoint, "binary")
  expect_true(template_options("single_arm", "device")$goal)
  expect_error(template_options("crossover", endpoint = "binary"), "have text for endpoint = \"continuous\", not for \"binary\"", fixed = TRUE)
  expect_error(template_options("dose_escalation", endpoint = "continuous"), "no primary endpoint of efficacy, so leave endpoint out")
  expect_error(template_options("single_arm", "device", endpoint = "tumour_response"), "For a device use endpoint = \"binary\"", fixed = TRUE)
  expect_error(template_options("single_arm", comparison = "noninferiority"), "needs a control group")
  expect_error(template_options("crossover", cluster = TRUE), "written for design = \"parallel\"", fixed = TRUE)
  expect_error(template_options("parallel", endpoint = "time_to_event", cluster = TRUE), "endpoint = \"continuous\" or \"binary\"", fixed = TRUE)
  expect_error(template_options("parallel", cluster = TRUE, multicentre = TRUE), "use multicentre = FALSE", fixed = TRUE)
  # From the arguments of the user
  dir <- file.path(withr::local_tempdir(), "none")
  expect_error(create_trial(dir, endpoint = "survival"), "should be one of")
  expect_error(use_sap(dir, design = "crossover", endpoint = "binary"), "not for \"binary\"", fixed = TRUE)
  expect_error(create_trial(dir, endpoint = "binary", example = TRUE), "has endpoint = continuous; use example = FALSE")
  expect_error(use_sap(dir, comparison = "noninferiority", example = TRUE), "has comparison = superiority")
  expect_error(use_sap(dir, cluster = TRUE, example = TRUE), "has cluster = FALSE")
  expect_false(dir.exists(dir))
})

test_that("another document of the trial gets the endpoint, the comparison and the clusters of the folder", {
  dir <- withr::local_tempdir()
  suppressMessages(use_sap(dir, endpoint = "binary", comparison = "noninferiority", cluster = TRUE))
  suppressMessages(use_report(dir))
  options <- template_options(endpoint = "binary", comparison = "noninferiority", cluster = TRUE)
  expect_identical(read_lines(file.path(dir, "report.Rmd")), document_lines("report", options))
  expect_error(use_protocol(dir, endpoint = "continuous"), "has endpoint = binary. For a trial with endpoint = continuous give a new folder")
  expect_error(use_protocol(dir, comparison = "superiority"), "has comparison = noninferiority")
  expect_error(use_protocol(dir, cluster = FALSE), "has cluster = TRUE")
  suppressMessages(use_protocol(dir))
  expect_identical(read_lines(file.path(dir, "protocol.Rmd")), document_lines("protocol", options))
})

test_that("every combination of the options gives a sound document", {
  for (doc in documents) {
    x <- doc$lines
    expect_false(any(grepl("(<!--|#) *(if:|end *(-->)?$)", x)), info = doc$where)

    ch <- chunks_of(x)
    # The code of each chunk can be read, and each chunk has its own name
    name <- sub("^```\\{r ([^,}]+).*$", "\\1", ch$header)
    bad <- vapply(ch$code, function(code) inherits(try(parse(text = code), silent = TRUE), "try-error"), NA)
    expect_identical(name[bad], character(), info = doc$where)
    expect_identical(name[duplicated(name)], character(), info = doc$where)

    # Each reference has a target
    ids <- regmatches(ch$header, regexpr("tab\\.id *= *\"[^\"]+\"", ch$header))
    tables <- gsub("^.*\"(.*)\"$", "\\1", ids)
    figures <- name[grepl("fig.cap", ch$header, fixed = TRUE)]
    sections <- unlist(regmatches(x, gregexpr("(?<=\\{#)[^ }]+", x, perl = TRUE)))
    text <- x[!grepl("^#", x)]
    refs <- unique(unlist(regmatches(text, gregexpr("(?<=@ref\\()[^)]+", text, perl = TRUE))))
    expect_gt(length(refs), 0)
    targets <- c(paste0("tab:", tables), paste0("fig:", figures), sections)
    expect_identical(setdiff(refs, targets), character(), info = doc$where)
    expect_identical(tables[duplicated(tables)], character(), info = doc$where)
    expect_identical(intersect(tables, sections), character(), info = doc$where)
  }
})

test_that("every combination gives a study file without errors", {
  for (i in seq_len(nrow(combinations))) {
    x <- resolve_template(read_lines(pkg_file("templates", "study.yml")), do.call(template_options, combinations[i, ]))
    file <- withr::local_tempfile(fileext = ".yml")
    write_lines(x, file)
    found <- check_study(file)
    expect_identical(found$message[found$level == "error"], character(), info = label_of(i))
    s <- current_study()
    expect_identical(s$design, combinations$design[i])
    expect_identical(s$product_type, combinations$product[i])
    # The study file says what the text was made for
    expect_identical(primary_type(s), combinations$endpoint[i])
    expect_identical(is_noninferiority(s), combinations$comparison[i] == "noninferiority")
    expect_identical(is_equivalence(s), combinations$comparison[i] == "equivalence")
    expect_identical(is_cluster(s), combinations$cluster[i])
    expect_identical(interim_type(s), combinations$interim[i])
    expect_identical(is_factorial(s), combinations$factorial[i])
    expect_identical(is_withdrawal(s), combinations$withdrawal[i])
  }
})

test_that("every abbreviation in the text is explained", {
  yml <- withr::local_tempfile(fileext = ".yml")
  rmd <- withr::local_tempfile(fileext = ".Rmd")
  write_lines(resolve_template(read_lines(pkg_file("templates", "study.yml"))), yml)
  study <- read_study(yml)
  expect_null(study$abbreviations)
  known <- c(known_abbreviations(study)$term, ignored_terms(study))
  # Many combinations share a line, so each line is read once
  for (f in masters) {
    text <- lapply(Filter(function(doc) doc$master == f, documents), function(doc) {
      write_lines(doc$lines, rmd)
      document_text(rmd, study)
    })
    terms <- terms_in(unique(unlist(text)), study)
    expect_true("SAP" %in% terms, info = f)
    expect_identical(setdiff(terms, known), character(), info = f)
  }
})

test_that("a device is used, not dosed", {
  masters <- paste0(masters, ".Rmd")
  all <- unlist(lapply(masters, function(f) read_lines(pkg_file("templates", f))))
  # Each phrase that is replaced still occurs in a template
  gone <- names(device_words)[!vapply(names(device_words), function(w) any(grepl(w, all, fixed = TRUE)), NA)]
  expect_identical(gone, character())
  for (design in c("parallel", "crossover", "single_arm")) {
    dir <- withr::local_tempdir()
    suppressMessages(create_trial(dir, design, "device"))
    x <- unlist(lapply(file.path(dir, masters), read_lines))
    # What is left is the dose of other medication
    left <- grep("\\bdos(e|es|ed|ing)\\b", x, value = TRUE)
    expect_true(all(grepl("recorded with substance|stable dose|^\\[Substance, dose", left)), info = paste(left, collapse = "\n"))
    y <- read_lines(file.path(dir, "study.yml"))
    expect_false(any(grepl("Dose and regimen|at least one dose", y)))
    study <- read_study(file.path(dir, "study.yml"))
    expect_true("Use" %in% headers(arms_table(study)))
    # Rows of a drug trial or of a trial with cohorts
    rows <- flextable::information_data_chunk(synopsis_table(study))$txt
    expect_false(any(c("Cohorts", "Phase") %in% rows))
    expect_false(any(grepl("ICH E6", read_lines(file.path(dir, "protocol.Rmd")))))
  }
})

test_that("documents and their programs use exported functions only", {
  # Tests load the source, where every function can be found; a user has the exported ones
  ns <- asNamespace("trialdown")
  inside <- setdiff(ls(ns, all.names = TRUE), getNamespaceExports(ns))
  # The master templates hold alternatives and cannot be parsed, so look for names before a bracket
  find <- function(pattern, x) unique(unlist(regmatches(x, gregexpr(pattern, x, perl = TRUE))))
  folders <- c(system.file("templates", package = "trialdown"), system.file("allergy", package = "trialdown"),
               list.dirs(system.file("examples", package = "trialdown"), recursive = FALSE))
  expect_gte(length(folders), 6)
  for (folder in folders) {
    files <- list.files(folder, "[.](R|Rmd)$", full.names = TRUE, recursive = TRUE)
    x <- unlist(lapply(files, readLines, encoding = "UTF-8", warn = FALSE))
    used <- find("(?<![\\w.:$])[A-Za-z.][\\w.]*(?=\\()", x)
    own <- sub("\\s*(<-|=)\\s*function$", "", find("[A-Za-z.][\\w.]*\\s*(<-|=)\\s*function", x))
    expect_gt(length(used), 20)
    expect_equal(setdiff(intersect(used, inside), own), character(), info = folder)
  }
})

test_that("the R Markdown templates are those of the package", {
  for (doc in c("protocol", "sap", "report")) {
    files <- skeleton_files(doc)
    dir <- pkg_file("rmarkdown", "templates", doc, "skeleton")
    expect_setequal(list.files(dir), names(files))
    for (f in names(files)) {
      # Run data-raw/make-skeletons.R if this fails
      expect_identical(read_lines(file.path(dir, f)), files[[f]], info = paste(doc, f))
    }
    y <- yaml::read_yaml(pkg_file("rmarkdown", "templates", doc, "template.yaml"))
    expect_true(y$create_dir)
    out <- withr::local_tempdir()
    file <- rmarkdown::draft(file.path(out, "mine.Rmd"), pkg_file("rmarkdown", "templates", doc), edit = FALSE)
    expect_setequal(list.files(dirname(file)), c("mine.Rmd", setdiff(names(files), "skeleton.Rmd")))
  }
})

test_that("create_trial() writes the files and never overwrites one", {
  dir <- file.path(withr::local_tempdir(), "new", "trial")
  expect_message(create_trial(dir, "crossover", documents = "sap", style = "teal"), "Next: fill in study.yml")
  expect_setequal(list.files(dir), c("study.yml", "schedule.csv", "references.bib", "sap.Rmd", "trial.Rproj"))
  expect_identical(read_study(file.path(dir, "study.yml"))$style, "teal")
  expect_error(create_trial(dir), "Not overwriting study.yml, schedule.csv, references.bib, sap.Rmd")
  # Another document takes the design from the study file
  suppressMessages(use_report(dir))
  expect_match(read_lines(file.path(dir, "report.Rmd")), "lme(CHG", fixed = TRUE, all = FALSE)
  expect_error(use_report(dir), "Not overwriting")
  # The design is that of the folder
  expect_error(use_protocol(dir, design = "parallel"), "has design = crossover.*give a new folder")
  suppressMessages(use_protocol(dir, design = "crossover"))
  expect_true(file.exists(file.path(dir, "protocol.Rmd")))
  # A project file that is there is kept
  write_lines("Version: 1.0", file.path(dir, "trial.Rproj"))
  file.rename(file.path(dir, "trial.Rproj"), file.path(dir, "mine.Rproj"))
  expect_null(add_project_file(dir))
})

test_that("one call gives a folder with everything that the document needs", {
  withr::local_dir(withr::local_tempdir())
  common <- c("study.yml", "schedule.csv", "references.bib")
  said <- capture_messages({
    use_sap("my_study", design = "parallel")
    use_sap("example_study", design = "parallel", example = TRUE)
    use_protocol("my_protocol")
    use_report("my_report", report = "csr")
    create_trial("my_trial", design = "parallel")
  })
  expect_setequal(list.files("my_study"), c(common, "sap.Rmd", "my_study.Rproj"))
  expect_setequal(list.files("example_study"), c(common, "sap.Rmd", "example_study.Rproj"))
  expect_setequal(list.files("my_protocol"), c(common, "protocol.Rmd", "my_protocol.Rproj"))
  expect_setequal(list.files("my_report"), c(common, "report.Rmd", "my_report.Rproj"))
  expect_setequal(list.files("my_trial"), c(common, "protocol.Rmd", "sap.Rmd", "report.Rmd", "my_trial.Rproj"))
  expect_match(read_lines("my_report/report.Rmd"), "^# Ethics", all = FALSE)
  # Each message says what comes next and names every file with its purpose
  expect_length(said, 5)
  expect_true(all(grepl("render_trial\\(\"", said)))
  expect_match(said[1], "sap.Rmd +text and table shells of the analysis plan")
  expect_gt(nrow(check_placeholders("my_study")), 50)
  expect_identical(nrow(check_placeholders("example_study")), 0L)
})

test_that("the finished example is a trial of its own", {
  # The equivalence example is a parallel trial with comparison = "equivalence"
  for (name in c(designs, "single_arm", "within_person", "adaptive", "dose_selection", "factorial", "bioequivalence",
                "equivalence")) {
    design <- if (name == "equivalence") "parallel" else name
    more <- if (name == "equivalence") list(comparison = "equivalence") else list()
    dir <- file.path(withr::local_tempdir(), "example")
    expect_message(do.call(create_trial, c(list(dir, design, style = "teal", example = TRUE), more)),
                   "finished example of an invented trial")
    code <- example_code(name)
    expect_true("simulate-data.R" %in% code)
    expect_false(anyNA(purpose_of(code)))
    expect_setequal(list.files(dir), c("study.yml", "schedule.csv", "references.bib", "protocol.Rmd", "sap.Rmd", "report.Rmd",
                                       code, "example.Rproj"))
    study <- read_study(file.path(dir, "study.yml"))
    # An adaptive or dose-selection trial is a parallel one with an interim section, a factorial one
    # a parallel one with two treatments, a bioequivalence study a cross-over
    expect_identical(design_name(study), design)
    expect_identical(study$design, switch(design, adaptive = , dose_selection = , factorial = "parallel",
                                          bioequivalence = "crossover", design))
    expect_identical(is_equivalence(study), name == "equivalence")
    expect_identical(study$style, "teal")
    # The full report, unless the tables are asked for
    expect_identical(study$documents$report$title, "Clinical Study Report")
    expect_error(create_trial(dir, design, example = TRUE), "Not overwriting")
    csr <- read_lines(file.path(dir, "report.Rmd"))
    dir <- file.path(withr::local_tempdir(), "tables")
    suppressMessages(do.call(use_report, c(list(dir, "tables", design = design, example = TRUE), more)))
    # The report of tables, listings and figures has no synopsis; an example made from the resolved
    # text of the full report would lose the switch between the two
    tables <- read_lines(file.path(dir, "report.Rmd"))
    expect_true(any(grepl("^# Synopsis", csr)), info = name)
    expect_false(any(grepl("^# Synopsis", tables)), info = name)
    expect_true(any(grepl("^# Changes to the planned analyses", tables)), info = name)
    expect_setequal(list.files(dir), c("study.yml", "schedule.csv", "references.bib", "report.Rmd", code, "tables.Rproj"))
    expect_identical(read_study(file.path(dir, "study.yml"))$documents$report$title, "Statistical Report")
    # Another document of the same example
    suppressMessages(use_sap(dir, example = TRUE))
    expect_identical(read_lines(file.path(dir, "sap.Rmd")), read_lines(pkg_file("examples", name, "sap.Rmd")))
  }
  dir <- file.path(withr::local_tempdir(), "none")
  expect_error(create_trial(dir, product = "device", example = TRUE), "only device example is that of design = \"diagnostic\"", fixed = TRUE)
  expect_error(create_trial(dir, "crossover", pk = TRUE, example = TRUE), "has pk = FALSE; use example = FALSE")
  expect_error(use_sap(dir, multicentre = FALSE, example = TRUE), "has multicentre = TRUE")
  expect_false(dir.exists(dir))
  # The example does not go into the folder of another trial
  suppressMessages(use_sap(dir))
  expect_error(use_report(dir, example = TRUE), "holds the trial \\[STUDY-ID\\].*give a new folder")
})

test_that("render_trial() follows the header of the document", {
  can_render()
  dir <- withr::local_tempdir()
  suppressMessages(use_sap(dir, design = "crossover"))
  file <- file.path(dir, "sap.Rmd")
  text <- read_lines(file)
  notes <- function(...) {
    out <- suppressMessages(render_trial(dir, ...))
    length(w_find(read_word(out)$body, "//w:p[w:pPr/w:pStyle/@w:val = 'Guidance']"))
  }
  expect_gt(notes(), 10)
  write_lines(sub("guidance: true", "guidance: false", text, fixed = TRUE), file)
  expect_equal(notes(), 0)
  # The argument is stronger
  expect_gt(notes(guidance = TRUE), 10)
})

test_that("placeholders are listed with file and line", {
  dir <- withr::local_tempdir()
  suppressMessages(create_trial(dir, documents = "protocol"))
  left <- check_placeholders(dir)
  expect_setequal(unique(left$file), c("protocol.Rmd", "schedule.csv", "study.yml"))
  for (f in c("protocol.Rmd", "schedule.csv")) {
    p <- left[left$file == f, ]
    x <- read_lines(file.path(dir, f))
    expect_true(all(mapply(grepl, p$text, x[p$line], MoreArgs = list(fixed = TRUE))))
  }
  # One document: the study file and the schedule beside it belong to it
  expect_equal(check_placeholders(file.path(dir, "protocol.Rmd")), left)

  file <- withr::local_tempfile(fileext = ".Rmd")
  write_lines(c("See [the site](https://example.org), [12], [3-5], [@key], [a word]{.underline} and a note[^1].",
                "The difference was \u22123.1 [\u22124.2, \u22121.9], or [1.2 to 3.4].",
                "::: guidance", "[not this]", ":::",
                "Fill in [this", "one] and the ratio [1:1].", "",
                "```{r t, fig.cap=\"Shell: [caption]\"}",
                "x[not_this, \"[A-Z]+\"]", "# [not this]", "y <- \"a | [in a", "table]\"", "```",
                "```{r}", "this is not code, \"but [this string]", "\"[and this]\"", "```", "[last]"), file)
  found <- check_placeholders(file)
  expect_equal(found$line, c(6L, 7L, 9L, 12L, 17L, 19L))
  expect_equal(found$text, c("[this one]", "[1:1]", "[caption]", "[in a table]", "[and this]", "[last]"))
  write_lines("Nothing.", file)
  expect_equal(nrow(check_placeholders(file)), 0)
})

test_that("comments are not part of the text", {
  x <- c("One <!-- a --> two", "<!--", "Text in [brackets] and an ABC.", "-->", "three <!-- b", "c", "d --> four", "five <!-- open", "six")
  expect_identical(drop_comments(x), c("One  two", "", "", "", "three ", "", " four", "five <!-- open", "six"))
  file <- withr::local_tempfile(fileext = ".Rmd")
  write_lines(x[1:7], file)
  expect_equal(nrow(check_placeholders(file)), 0)
  expect_identical(terms_in_file(file, read_study(example_study())), character())
})

test_that("numbers in brackets are not for the writer, in the text and in tables", {
  open <- c("[1:1]", "[20%]", "[0.80]", "[number]", "[a dose, 5 mg]", "[0000-000000-00-00]", "[...]")
  numbers <- c("[12]", "[3-5]", "[3\u20135]", "[1, 2, 5\u20137]", "[\u22124.25, \u22121.99]", "[1.2; 3.4]",
               "[1.2 to 3.4]", "[4,1; 5,2]", "[10%, 20%]", "[<0.1, 2]", "[0, \u221e]", "[ ]")
  expect_true(all(to_fill_in(open)))
  expect_false(any(to_fill_in(numbers)))
  # The filter that marks them in Word decides alike
  can_render()
  file <- withr::local_tempfile(fileext = ".md")
  out <- withr::local_tempfile(fileext = ".html")
  write_lines(paste0("Text ", c(open, numbers), " and text.\n"), file)
  rmarkdown::pandoc_convert(file, to = "html", output = out, options = c(
    paste0("--lua-filter=", pkg_file("lua", "trialdown.lua")), "--from=markdown-smart"))
  html <- paste(read_lines(out), collapse = "\n")
  marked <- regmatches(html, gregexpr("<span[^>]*Placeholder[^>]*>.*?</span>", html, perl = TRUE))[[1]]
  expect_equal(gsub("<[^>]+>", "", marked), open)
})

test_that("abbreviations are found in the text only", {
  study <- read_study(example_study())
  file <- withr::local_tempfile(fileext = ".Rmd")
  write_lines(c("---", "title: ABC", "---", "Two SAEs and HbA1c in the FAS, see `XYZ` and [QRS].", "::: guidance", "TUV", ":::"), file)
  expect_equal(terms_in_file(file, study), c("FAS", "HbA1c", "SAE"))
  write_lines("Of Cmax, AUC0-inf and CL/F, two AUCs and the t1/2; ABCs and Maximum.", file)
  expect_equal(terms_in_file(file, study), sort(c("Cmax", "AUC0-inf", "CL/F", "AUC", "t1/2", "ABC")))
  expect_equal(check_abbreviations(file, study), "ABC")
  write_lines("Two SAEs and HbA1c in the FAS.", file)
  t <- abbreviation_table(file, study)$body$dataset
  expect_true(all(c("FAS", "HbA1c", "SAE") %in% t$Abbreviation))
  expect_equal(check_abbreviations(file, study), character())
  d <- abbreviation_dictionary()
  expect_identical(d$term[duplicated(d$term)], character())
  expect_false(any(d$meaning == ""))
})

test_that("a schedule with many columns keeps the words of its header whole", {
  study <- read_study(example_study())
  file <- tempfile(fileext = ".csv")
  head <- c("Activity", "Screening", "Qualification session", "\"Period 1\nday 1\"", paste("Visit", 1:7))
  writeLines(c(paste(head, collapse = ","), paste(c("Informed consent", "X", rep("", 9)), collapse = ",")), file)
  ft <- schedule_table(file, study)
  width <- unname(dim(ft)$widths)
  expect_equal(sum(width), page_width("landscape"))
  expect_gt(width[3], longest_word("Qualification", 8.5) + 0.14)
  expect_equal(length(unique(round(width[-c(1, 3)], 4))), 1)
  expect_gte(width[1], 1.8)
  expect_true("Period 1\nday 1" %in% ft$col_keys)
})

test_that("the documents of a bioequivalence study keep nothing of an efficacy trial or of blinding", {
  # Words that a single-dose, open-label study of two products cannot contain, searched in the
  # text of the templates; the text that code writes is searched in the finished example
  words <- paste0("[Uu]nblind|[Pp]lacebo|[Rr]escue medication|[Ff]ull analysis set|[Pp]er-protocol|treatment codes|",
                  "look, smell|[Ii]ntention-to-treat|[Nn]on-inferiority|[Ee]fficacy")
  for (report in c("tables", "csr")) {
    options <- template_options("crossover", bioequivalence = TRUE, report = report)
    for (f in masters) {
      l <- document_lines(f, options)
      start <- grep("^```\\{r", l)
      code <- unlist(lapply(start, function(i) i:(i + which(grepl("^```\\s*$", l[-seq_len(i)]))[1])))
      expect_identical(grep(words, l[-code], value = TRUE), character(), info = paste(f, report))
    }
  }
})

test_that("every reference that a template cites is in its references.bib", {
  bib <- read_lines(pkg_file("templates", "references.bib"))
  cited_in <- function(lines) {
    text <- paste(lines, collapse = "\n")
    found <- unique(regmatches(text, gregexpr("(?<=\\[|; )@[A-Za-z][A-Za-z0-9_-]*", text, perl = TRUE))[[1]])
    setdiff(found, "@key")  # the guidance shows how to cite: [@key]
  }
  for (i in seq_len(nrow(combinations))) {
    options <- do.call(template_options, combinations[i, ])
    keys <- sub("^@[a-z]+\\{([^,]+),.*$", "@\\1", grep("^@[a-z]+\\{", resolve_template(bib, options), value = TRUE))
    cited <- unique(unlist(lapply(masters, function(f) cited_in(document_lines(f, options)))))
    expect_identical(setdiff(cited, keys), character(), info = label_of(i))
  }
})

test_that("the schedule of every combination is one table with the same number of columns in each row", {
  master <- read_lines(pkg_file("templates", "schedule.csv"))
  for (i in seq_len(nrow(combinations))) {
    options <- do.call(template_options, combinations[i, ])
    lines <- resolve_template(master, options)
    lines <- lines[nzchar(trimws(lines))]
    expect_gt(length(lines), 5)
    expect_match(lines[1], "^Activity,", info = label_of(i))
    fields <- utils::count.fields(textConnection(lines), sep = ",", quote = "\"", comment.char = "")
    expect_equal(length(unique(fields)), 1, info = label_of(i))
  }
})

test_that("the data file of each finished example names the study of its study.yml", {
  for (dir in list.dirs(system.file("examples", package = "trialdown"), recursive = FALSE)) {
    id <- yaml::read_yaml(file.path(dir, "study.yml"))$id
    expect_match(readLines(file.path(dir, "simulate-data.R"), n = 1), id, fixed = TRUE, info = basename(dir))
  }
})

test_that("template directives match resolve_template", {
  start <- "^\\s*(<!--|#)\\s*if:\\s*(.+?)\\s*(-->)?\\s*$"
  end <- "^\\s*(<!--|#)\\s*end\\s*(-->)?\\s*$"
  files <- list.files(pkg_file("templates"), recursive = TRUE, full.names = TRUE)
  for (f in files) {
    x <- readLines(f, warn = FALSE, encoding = "UTF-8")
    marks <- grep("^\\s*(<!--|#)", x, value = TRUE)
    marks <- marks[grepl("^\\s*(<!--|#)\\s*(if:|end\\b)", marks)]
    expect_true(all(grepl(start, marks, perl = TRUE) | grepl(end, marks, perl = TRUE)), info = f)
  }
})

test_that("resolved R Markdown chunks are closed and parse", {
  check <- function(lines, where) {
    starts <- grep("^```\\{r", lines)
    fences <- grep("^```", lines)
    closing <- function(i) {
      after <- lines[seq.int(i + 1, length(lines))]
      candidates <- which(grepl("^```\\s*$", after))
      if (length(candidates) == 0) return(Inf)
      i + candidates[1]
    }
    expect_true(length(fences) %% 2 == 0, info = where)
    expect_true(all(vapply(starts, function(i) {
      j <- closing(i)
      j <= length(lines) && grepl("^```\\s*$", lines[j])
    }, logical(1))), info = where)
    for (i in starts) {
      j <- closing(i)
      if (j <= length(lines) && j > i + 1) {
        expect_silent(parse(text = lines[seq.int(i + 1, j - 1)]))
      }
    }
  }
  for (doc in documents) check(doc$lines, doc$where)
  cases <- list(
    parallel = list(design = "parallel"), crossover = list(design = "crossover"),
    within_person = list(design = "within_person"), dose_escalation = list(design = "dose_escalation"),
    single_arm = list(design = "single_arm"), diagnostic = list(design = "diagnostic"),
    withdrawal = list(design = "withdrawal"), external_control = list(design = "external_control"),
    bioequivalence = list(design = "bioequivalence"), factorial = list(design = "factorial"))
  for (name in names(cases)) {
    dir <- withr::local_tempdir()
    suppressMessages(do.call(create_trial, c(list(path = dir, documents = masters), cases[[name]])))
    for (doc in masters) check(read_lines(file.path(dir, paste0(doc, ".Rmd"))), paste(name, doc))
  }
})
