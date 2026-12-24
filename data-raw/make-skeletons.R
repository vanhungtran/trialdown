# The entries under File > New File > R Markdown > From Template in RStudio, and
# for rmarkdown::draft(). They are the master templates of inst/templates,
# resolved for a parallel trial of a drug. Run this after each change of a
# master template; a test compares the two.

pkgload::load_all(quiet = TRUE)

entries <- list(
  protocol = c("Clinical trial protocol (Word)", "Protocol of a parallel trial, with its study.yml."),
  sap = c("Statistical analysis plan (Word)", "Analysis plan of a parallel trial, with table shells and its study.yml."),
  report = c("Clinical trial report (Word)", "Tables, listings and figures of a parallel trial, with simulated data and its study.yml.")
)

for (doc in names(entries)) {
  dir <- file.path("inst", "rmarkdown", "templates", doc)
  dir.create(file.path(dir, "skeleton"), recursive = TRUE, showWarnings = FALSE)
  write_lines(c(
    paste("name:", entries[[doc]][1]),
    "description: >",
    paste0("  ", entries[[doc]][2]),
    "  trialdown::create_trial() writes all three documents and covers other designs.",
    "create_dir: true"
  ), file.path(dir, "template.yaml"))
  files <- skeleton_files(doc)
  for (f in names(files)) write_lines(files[[f]], file.path(dir, "skeleton", f))
}
