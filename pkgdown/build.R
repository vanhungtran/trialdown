# Builds the website into docs/. The GitHub workflow runs this file; for a preview
# run it from the package folder with the package installed:
#   source("pkgdown/build.R")

# In the reference the examples print their tables as tables, not as a description
registerS3method("pkgdown_print", "flextable", function(x, visible = TRUE) {
  if (visible) flextable::htmltools_value(x) else invisible()
}, envir = asNamespace("pkgdown"))

pkgdown::build_site_github_pages(new_process = FALSE, install = FALSE)
