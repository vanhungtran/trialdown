#' Create an editable three-period allergy report
#'
#' The worked example contains simulated data only. Open the project, edit
#' report.Rmd and run [render_trial()]. The file theme.yml controls paper
#' size, margins in mm, font, text and table sizes in points, spacing,
#' heading colours and sizes, palette, figure resolution and treatment colours.
#' A study can also select the preset with `theme: clinical_teal` in study.yml.
#' The theme replaces the study's font, paper and style. Choose either a theme
#' or a custom Word template. For existing reports see [report_document()].
#'
#' @param path New project directory. Existing files are protected.
#' @param mode A complete example, an annotated example with drafting guidance
#'   or a minimal report with section headings and no simulation.
#' @return The path of report.Rmd, invisibly.
#' @export
#' @examples
#' use_allergy_report(tempfile())
use_allergy_report <- function(path, mode = c("example", "guided", "minimal")) {
  mode <- match.arg(mode)
  files <- c("study.yml", "report.Rmd", "theme.yml",
             if (mode != "minimal") c("simulate-data.R", "analysis.R", "figures.R"))
  dest <- file.path(path, files)
  exists <- files[file.exists(dest)]
  if (length(exists)) stop2("Not overwriting ", paste(exists, collapse = ", "), " in '", path, "'.")
  src <- vapply(files, function(f) {
    if (f == "theme.yml") pkg_file("themes", "clinical_teal.yml") else pkg_file("allergy", f)
  }, "")
  content <- lapply(src, read_lines)
  content[["report.Rmd"]] <- resolve_template(content[["report.Rmd"]], list(mode = mode))
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  for (i in seq_along(files)) write_lines(content[[i]], dest[i])
  add_project_file(path)
  message("Created ", path, ". Edit report.Rmd, study.yml and theme.yml, then run render_trial() in the project.")
  invisible(file.path(path, "report.Rmd"))
}
