#' Word output format for trial documents
#'
#' Wraps [officedown::rdocx_document()]. The header shows the study identifier,
#' the document title and the sponsor; the footer shows version, date, status, the
#' mark "Confidential" and the page number. All of it comes from `study.yml`, on
#' portrait and on landscape pages. The cover has neither header nor footer.
#'
#' @section Look of the documents:
#' These entries of `study.yml` hold for all documents of a trial. Each may be left out.
#' * `theme:` use `clinical_teal` or a complete YAML file such as the one
#'   written by [use_allergy_report()]. This overrides style, font and paper.
#'   For a report without study metadata see [report_document()].
#' * `style:` colours of headings, tables and figures: `navy` (default), `teal` or
#'   `grey`; see [trial_palette()].
#' * `font:` font of the text, the tables and the figures; default `Calibri`. It has to
#'   be on the computer of the reader too.
#' * `paper:` `A4` (default) or `letter`.
#' * `logo:` a picture for the cover, a png or jpg file next to `study.yml`.
#' * `confidentiality:` the text at the foot of the cover. With `""` it is left out.
#' * `page_mark:` the short mark in the footer of each page; default `Confidential`.
#'   With `""` it is left out.
#' * `word_template:` a Word file of your own with styles, header, footer and margins;
#'   see [use_word_template()].
#'
#' @section Text:
#' Three things in the text are handled on the way to Word:
#' * Blocks fenced with `::: guidance` hold instructions to the writer. They are
#'   printed on a tinted ground, or left out with `guidance = FALSE`.
#' * Text in `[square brackets]` is still to be filled in and is highlighted.
#' * `# Heading {.unnumbered}` gives a heading without a number,
#'   `# Heading {.unnumbered .unlisted}` one that also stays out of the table of
#'   contents, and `# Heading {.appendix}` gives "Appendix 1", "Appendix 2" and
#'   so on. `# Heading {.hidden}` is counted but not printed: ICH E3 numbers the title
#'   page of a study report as section 1, so `# Title page {.hidden}` above the cover
#'   makes the synopsis section 2. It has to stand before the first numbered heading.
#'
#' Headings become bookmarks in Word. Give tables an id that no heading has, for
#' example with the prefix `tbl-`; otherwise a cross-reference points to the
#' section instead of the table.
#'
#' @param document `"protocol"`, `"sap"` or `"report"`.
#' @param study Path to the study file, relative to the R Markdown file.
#' @param guidance Print the instructions to the writer?
#' @param ... Further arguments to [officedown::rdocx_document()].
#' @return An R Markdown output format.
#' @export
#' @examples
#' \dontrun{
#' # In the YAML header of an R Markdown file:
#' # output:
#' #   trialdown::trial_docx:
#' #     document: sap
#' #     guidance: true
#' rmarkdown::render("sap.Rmd", trial_docx("sap", guidance = FALSE))
#' }
trial_docx <- function(document = c("protocol", "sap", "report"),
                       study = "study.yml", guidance = TRUE, ...) {
  document <- match.arg(document)
  s <- read_study(study)
  the$document <- document

  args <- list(...)
  args$reference_docx <- args$reference_docx %||% reference_docx(document, s)
  args$tables <- modifyList(
    list(caption = list(style = "Table Caption", pre = "Table", sep = ".")),
    args$tables %||% list()
  )
  args$plots <- modifyList(
    list(style = "Figure", align = "center",
         caption = list(style = "Image Caption", pre = "Figure ", sep = ". ")),
    args$plots %||% list()
  )
  args$pandoc_args <- c(
    args$pandoc_args,
    rmarkdown::pandoc_lua_filter_args(pkg_file("lua", "trialdown.lua")),
    rmarkdown::pandoc_metadata_arg("trialdown-guidance", if (guidance) "true" else "false")
  )
  format <- do.call(officedown::rdocx_document, args)

  officedown_pre <- format$pre_knit
  format$pre_knit <- function(input, ...) {
    check_blocks(input)
    if (!is.null(officedown_pre)) officedown_pre(input, ...)
  }

  officedown_post <- format$post_processor
  format$post_processor <- function(metadata, input_file, output_file, clean, verbose) {
    output_file <- officedown_post(metadata, input_file, output_file, clean, verbose)
    finish_docx(output_file, document, s)
    output_file
  }
  format
}

# A ::: block without its end takes in all the text behind it, and guidance = FALSE
# would leave that text out. A chunk without its end takes text for code.
check_blocks <- function(file, x = read_lines(file)) {
  at <- function(i, ...) stop2(basename(file), ", line ", i, ": ", ...)
  chunk <- 0L
  open <- integer()
  for (i in seq_along(x)) {
    if (chunk > 0) {
      if (grepl("^\\s*```+\\s*$", x[i])) {
        chunk <- 0L
      } else if (grepl("^\\s*```+\\s*\\{", x[i])) {
        at(chunk, "this chunk has no closing ``` before the next one begins on line ", i, ".")
      }
    } else if (grepl("^\\s*```", x[i])) {
      chunk <- i
    } else if (grepl("^:::+\\s*$", x[i])) {
      if (!length(open)) at(i, "this ::: closes a block that was not opened.")
      open <- open[-length(open)]
    } else if (grepl("^:::", x[i])) {
      open <- c(open, i)
    }
  }
  if (chunk > 0) at(chunk, "this chunk has no closing ```.")
  if (length(open)) at(open[1], "this block has no closing ::: line. Without it the text behind would be taken for a part of the block.")
  invisible(TRUE)
}

# Repair page breaks and sections, fill in the numbers, and set the title and
# subject that Word shows under File > Info.
finish_docx <- function(file, document, study) {
  dir <- tempfile("trialdown-docx-")
  on.exit(unlink(dir, recursive = TRUE))
  officer::unpack_folder(file, dir)
  part <- function(name) file.path(dir, "word", name)
  read <- function(name) if (file.exists(part(name))) xml2::read_xml(part(name))
  doc <- read("document.xml")
  numbering <- read("numbering.xml")
  scheme <- skip_hidden(doc, heading_scheme(read("styles.xml"), numbering))
  tidy_breaks(doc)
  tidy_sections(doc, page_width("landscape", study))
  space_before_text(doc)
  keep_with_list(doc)
  hang_lists(doc)
  fill_fields(doc, scheme)
  xml2::write_xml(doc, part("document.xml"), options = "as_xml")
  if (!is.null(numbering)) xml2::write_xml(numbering, part("numbering.xml"), options = "as_xml")

  info <- document_info(document, study)
  core <- file.path(dir, "docProps", "core.xml")
  if (file.exists(core)) {
    y <- paste(read_lines(core), collapse = "\n")
    set <- function(y, tag, value) {
      y <- gsub(sprintf("(?s)<%1$s\\b[^>]*/>|<%1$s\\b[^>]*>.*?</%1$s>", tag), "", y, perl = TRUE)
      sub("</cp:coreProperties>",
          sprintf("<%1$s>%2$s</%1$s></cp:coreProperties>", tag, xml_escape(value)), y)
    }
    y <- set(y, "dc:title", paste(study$id %||% "", info$title))
    y <- set(y, "dc:subject", study$title %||% "")
    write_lines(y, core)
  }
  officer::pack_folder(dir, file)
  invisible(file)
}

#' Set up an R Markdown document of a trial
#'
#' Call it in the first chunk. It reads the study file, sets chunk options and
#' the default look of tables and figures, and forgets any simulated data of an
#' earlier render. Warnings of the code are not printed in the document;
#' [render_trial()] lists them.
#'
#' Figures default to 6.4 inches wide, or to the text width of a selected page theme.
#' A figure of this package gets the height that suits its
#' content (see [fig_height()]), any other figure is 3.8 inches high. A `fig.height` in the
#' chunk goes first.
#'
#' @param study Path to the study file.
#' @param document `"protocol"`, `"sap"` or `"report"`; tells the cover page and
#'   the version history which entry of `study.yml` to use.
#' @return The study, as from [read_study()].
#' @export
#' @examples
#' study <- trial_setup(example_study(), "sap")
trial_setup <- function(study = "study.yml", document = c("protocol", "sap", "report")) {
  document <- match.arg(document)
  s <- read_study(study)
  the$document <- document
  the$simulated <- FALSE
  t <- page_theme(s)
  # NA passes warnings on to the caller. FALSE would hide that a model did not
  # converge, or that a figure left out values.
  knitr::opts_chunk$set(
    echo = FALSE, message = FALSE, warning = NA, comment = NA,
    fig.width = if (is.null(t)) 6.4 else page_width(study = s),
    fig.height = structure(3.8, auto = TRUE), dpi = t$figure_dpi %||% 220, dev = "png",
    # The standard device of Windows draws sloping lines in steps
    dev.args = if (.Platform$OS.type == "windows" && capabilities("cairo")) list(type = "cairo")
  )
  knitr::opts_hooks$set(fig.cap = fit_height)
  flextable::set_flextable_defaults(
    font.family = trial_font(s), font.size = t$table_size %||% 9.5, padding = t$table_padding %||% 3, digits = 2,
    big.mark = "", na_str = "", table.layout = "fixed"
  )
  ggplot2::theme_set(theme_trial())
  s
}

# The size of a picture is set before the code of its chunk runs, so a figure that asks
# for a height is made once more beforehand. The mark "auto" is on the default height
# only, not on one that the writer gave.
fit_height <- function(options) {
  if (!isTRUE(attr(options$fig.height, "auto"))) return(options)
  options$fig.height <- as.numeric(options$fig.height)
  if (isFALSE(options$eval) || !any(grepl("\\bfig_[a-z]+\\(", options$code))) return(options)
  if (exists(".Random.seed", globalenv(), inherits = FALSE)) {
    old <- get(".Random.seed", globalenv())
    on.exit(assign(".Random.seed", old, globalenv()))
  }
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  plot <- tryCatch(
    suppressMessages(suppressWarnings(eval(parse(text = options$code), new.env(parent = knitr::knit_global())))),
    error = function(e) NULL
  )
  if (!is.null(attr(plot, "fig_height"))) options$fig.height <- fig_height(plot)
  options
}

#' Render the documents of a trial
#'
#' Renders `protocol.Rmd`, `sap.Rmd` and `report.Rmd` of a folder to Word files
#' named after the study, the document and its version, for example
#' `ABC-001_SAP_v1.0.docx`. The options in the header of each R Markdown file are
#' followed. Problems found by [check_study()] are printed first,
#' and after each document the warnings of its code, the number of placeholders that
#' are left and the abbreviations without an explanation. The Word file does not show
#' the warnings, so look into each of them, for example if a model did not converge or
#' a figure left out values.
#'
#' The numbers of sections, tables and figures and the references to them are in
#' the file. The page numbers in the lists of contents are not: Word adds them
#' when the file is opened. Answer "Yes" to the question about updating fields,
#' or press Ctrl+A and then F9. A reference to a table, figure or section that
#' does not exist gives a warning.
#'
#' Each call writes the Word file anew. A file of the same version is replaced, and
#' what was changed in it by hand is lost, so make changes in the R Markdown file
#' or in `study.yml`. Close the file in Word first.
#'
#' Word files are written with pandoc 2.19 or later. If R does not know where it is,
#' it is looked for in the folders of RStudio, Quarto and pandoc.
#'
#' @param path Folder of the trial.
#' @param documents Documents to render; default: all that exist.
#' @param guidance Print the instructions to the writer? Use `FALSE` for a
#'   version that leaves the team. Default: as `guidance:` in the header of each
#'   document says.
#' @param output_dir Folder for the Word files.
#' @param quiet Hide the output of knitr and pandoc?
#' @return Paths of the Word files, invisibly.
#' @export
#' @examples
#' \dontrun{
#' create_trial("example-trial", design = "parallel", example = TRUE)
#' render_trial("example-trial")
#'
#' create_trial("my-trial", design = "parallel")
#' render_trial("my-trial", "sap", guidance = FALSE)
#' }
render_trial <- function(path = ".", documents = NULL, guidance = NULL,
                         output_dir = file.path(path, "output"), quiet = TRUE) {
  old_document <- the$document
  old_simulated <- the$simulated
  on.exit({
    the$document <- old_document
    the$simulated <- old_simulated
  }, add = TRUE)
  all <- c("protocol", "sap", "report")
  there <- all[file.exists(file.path(path, paste0(all, ".Rmd")))]
  if (!length(there)) stop2("No protocol.Rmd, sap.Rmd or report.Rmd in '", path, "'.")
  documents <- if (is.null(documents)) there else match.arg(documents, all, several.ok = TRUE)
  missing <- setdiff(documents, there)
  if (length(missing)) stop2("Not found in '", path, "': ", paste0(missing, ".Rmd", collapse = ", "))

  study_file <- normalizePath(file.path(path, "study.yml"), mustWork = TRUE)
  study <- read_study(study_file)
  problems <- check_study(study)
  if (any(problems$level == "error")) print(problems)
  for (doc in documents) {
    check_blocks(file.path(path, paste0(doc, ".Rmd")))
    check_closed(file.path(output_dir, output_name(doc, study)))
  }
  need_pandoc()

  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  out <- vapply(documents, function(doc) {
    input <- file.path(path, paste0(doc, ".Rmd"))
    warned <- character()
    file <- withCallingHandlers(
      render_rmd(
        input,
        output_format = "trialdown::trial_docx",
        output_options = c(list(document = doc, study = study_file), if (!is.null(guidance)) list(guidance = guidance)),
        output_file = output_name(doc, study),
        output_dir = normalizePath(output_dir),
        envir = new.env(parent = globalenv()),
        quiet = quiet
      ),
      warning = function(w) {
        # Only those of the code; a missing cross-reference stays a warning
        if (!isTRUE(getOption("knitr.in.progress"))) return()
        chunk <- knitr::opts_current$get("label")
        warned <<- c(warned, paste0(if (length(chunk)) paste0(chunk, ": "), trimws(gsub("\\s+", " ", conditionMessage(w)))))
        tryInvokeRestart("muffleWarning")
      }
    )
    message("Rendered ", file)
    warned <- unique(warned)
    if (length(warned)) {
      more <- length(warned) - 10
      message("  ", length(warned), " warning(s) from the code of ", basename(input), ", by chunk:\n",
              paste0("    ", head(warned, 10), collapse = "\n"), if (more > 0) paste0("\n    and ", more, " more"))
    }
    left <- nrow(check_placeholders(input, study))
    if (left) {
      final <- identical(tolower(document_info(doc, study)$status), "final")
      message("  ", left, " placeholder(s) left", if (final) ", although the status is Final",
              "; see check_placeholders(\"", input, "\")")
    } else {
      message("  No placeholder left")
    }
    terms <- check_abbreviations(input, study)
    if (length(terms)) {
      message("  Without an explanation in the list of abbreviations: ", paste(terms, collapse = ", "),
              "; add under abbreviations: in study.yml")
    }
    file
  }, "")
  invisible(unname(out))
}

# Internal seam for tests that check the document state without writing a Word file.
render_rmd <- function(...) rmarkdown::render(...)

# Word locks the file that it shows. Opened for changes, a file stays as it is.
check_closed <- function(file) {
  if (!file.exists(file)) return(invisible(TRUE))
  free <- tryCatch({
    con <- suppressWarnings(file(file, "r+b"))
    close(con)
    TRUE
  }, error = function(e) FALSE)
  if (!free) {
    stop2("Cannot write '", file, "'. If the file is open in Word, close it there; ",
          "to keep it, give the document a new version in study.yml.")
  }
  invisible(TRUE)
}

# pandoc comes with RStudio and Quarto, but outside of them R does not know where
# it is
need_pandoc <- function(version = "2.19") {
  if (!rmarkdown::pandoc_available(version)) {
    places <- pandoc_places()
    if (length(places)) rmarkdown::find_pandoc(cache = FALSE, dir = places)
  }
  if (!rmarkdown::pandoc_available(version)) {
    stop2("pandoc ", version, " or later was not found. It writes the Word file and comes with RStudio, with Quarto ",
          "or from https://pandoc.org. If it is on this computer, tell R its folder: ",
          "Sys.setenv(RSTUDIO_PANDOC = \"path/to/the/folder\")")
  }
  invisible(TRUE)
}

# Folders that hold pandoc, among those in which RStudio, Quarto and pandoc itself
# are installed
pandoc_places <- function() {
  programs <- Sys.getenv(c("ProgramFiles", "LOCALAPPDATA"))
  programs <- programs[nzchar(programs)]
  quarto <- Sys.which("quarto")
  bin <- c(
    if (nzchar(quarto)) dirname(normalizePath(quarto, mustWork = FALSE)),
    file.path(programs, "Quarto", "bin"), file.path(programs, "Programs", "Quarto", "bin"),
    file.path(programs, "RStudio", "resources", "app", "bin", "quarto", "bin"),
    "/Applications/quarto/bin", "/Applications/RStudio.app/Contents/Resources/app/quarto/bin",
    "/opt/quarto/bin", "/usr/lib/rstudio/resources/app/bin/quarto/bin", "/usr/lib/rstudio-server/bin/quarto/bin"
  )
  places <- c(file.path(rep(bin, each = 3), c("tools", "tools/x86_64", "tools/aarch64")),
              file.path(programs, "Pandoc"), "/usr/local/bin", "/opt/homebrew/bin")
  unique(places[file.exists(file.path(places, "pandoc")) | file.exists(file.path(places, "pandoc.exe"))])
}

output_name <- function(document, study) {
  short <- c(protocol = "Protocol", sap = "SAP", report = "Report")[[document]]
  id <- gsub("[^A-Za-z0-9._-]+", "-", study$id %||% "study")
  id <- gsub("^-+|-+$", "", id)
  version <- gsub("[^A-Za-z0-9._-]+", "-", document_info(document, study)$version)
  version <- gsub("^-+|-+$", "", version)
  paste0(id, "_", short, "_v", version, ".docx")
}
