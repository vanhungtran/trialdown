# Run from the package root with a current trialdown installation.
# The review gallery uses the local figure QA tools. The report runs without them.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
library(trialdown)
dir <- args[1]
use_allergy_report(dir)
dir <- normalizePath(dir)
report <- render_trial(dir)
setwd(dir)
source("simulate-data.R")
source("analysis.R")
source("figures.R")
study <- trial_setup("study.yml", "report")
labels <- setNames(arm_labels(study), vapply(study$arms, function(a) a$id, ""))
results <- analyse_allergy(simulate_allergy(study), labels)
colours <- setNames(unname(arm_colours(study)), names(labels))
plots <- allergy_plots(results, labels, colours)
skill <- Sys.getenv("FIGURES4PAPERS_R",
                    file.path(Sys.getenv("USERPROFILE"), ".codex", "skills", "scientific-figure-making-r"))
source(file.path(skill, "R", "theme_pub.R"))
for (name in names(plots)) {
  save_pub(plots[[name]], file.path("output", name), width = knitr::opts_chunk$get("fig.width"),
           height = 3.45, units = "in", formats = "png", dpi = knitr::opts_chunk$get("dpi"),
           journal = "preprint", strict = TRUE)
}
writeLines(c(
  '<!doctype html><html lang="en"><meta charset="utf-8">',
  '<meta name="viewport" content="width=device-width, initial-scale=1">',
  '<title>Nasal symptoms across three treatments</title>',
  '<style>body{max-width:900px;margin:3em auto;padding:0 5%;font:17px/1.55 Calibri,Arial,sans-serif;color:#16324f}',
  'h1,h2{line-height:1.2} h2{margin:1.7em 0 .5em} img{width:100%;height:auto} a{color:#0f6572}',
  'header{border-bottom:2px solid #1a7f8e;padding-bottom:1em}figure{margin:0 0 2em}figcaption{color:#374151}</style>',
  '<header><strong>ALLERGY-DEMO &nbsp; / &nbsp; SIMULATED DATA</strong>',
  '<h1>Nasal symptoms across three treatments</h1>',
  sprintf('<p>Both figures show the %d participants who completed all three periods. Lower scores indicate fewer symptoms.</p>', length(unique(results$scores$id))),
  sprintf('<a href="%s">Open the Word report</a></header>', basename(report)),
  '<h2>Mean symptom scores over three hours</h2><figure>',
  '<a href="profile.png"><img src="profile.png" alt="Mean symptoms over time for each simulated treatment"></a>',
  '<figcaption>Each curve shows the mean of the four-item total nasal symptom score at 15-minute intervals.</figcaption></figure>',
  '<h2>Within-participant comparisons</h2><figure>',
  '<a href="paired.png"><img src="paired.png" alt="Mean scores joined across three treatments for each participant"></a>',
  '<figcaption>Each line links one participant&#39;s period means. The horizontal order groups treatments and does not show visit order.</figcaption></figure></html>'
), "output/figures_gallery.html", useBytes = TRUE)
