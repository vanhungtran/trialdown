# trialdown

<!-- badges: start -->
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/vanhungtran/trialdown/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/vanhungtran/trialdown/actions/workflows/R-CMD-check.yaml)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
<!-- badges: end -->

Word templates for the protocol, the statistical analysis plan and the report of a clinical trial.

`create_trial()` makes a folder with one R Markdown file per document and one `study.yml`. The three documents read their title, arms, endpoints, estimands, analysis sets, sample size and version numbers from that file. `render_trial()` turns them into Word files with numbered headings, lists of contents, cross-references, header and footer.

![One page each of the protocol, the analysis plan and the report of an invented trial](man/figures/pages.png)

These pages come from the [finished examples](https://vanhungtran.github.io/trialdown/articles/examples.html), which can be downloaded as Word files.

## Install

```r
# install.packages("remotes")
remotes::install_github("vanhungtran/trialdown")
```

From a copy of the folder: `remotes::install_local("trialdown")`.

`render_trial()` needs pandoc 2.19 or later. RStudio and Quarto bring it, and the package looks for it in their folders.

## Try the allergy report

Create a three-period crossover report with simulated data in an empty folder.
The two-period asthma example remains available through `use_report(design = "crossover", example = TRUE)` in a separate folder.

```r
library(trialdown)
use_allergy_report("allergy")
render_trial("allergy")
```

Open the generated RStudio project to edit `report.Rmd`. Inside that project run
`render_trial()`. Change labels, the seed and the report date in `study.yml`.
Keep the treatment IDs A, B and C. They identify the study spray, placebo and
untreated control. The simulation and the two paired comparisons use these IDs.
The report shows who contributed to each comparison. The intervals describe
observed pairs without adjustment for multiplicity, period or sequence.

For writing instructions choose `mode = "guided"`. Hide them with
`render_trial("allergy", guidance = FALSE)`. For a cover and headings only,
choose `mode = "minimal"`. Use a separate folder for each mode.

### Change the page layout

The allergy project includes `theme.yml`. Set paper to A4 or letter. Set margins
in millimetres, font sizes and cell padding in points, and colours in quoted
six-digit hex values. At 25 mm side margins on A4, tables and default plots use
160 mm. Explicit chunk sizes still take precedence. The theme controls the
first three heading levels. The same theme works in other projects by adding
`theme: clinical_teal` to `study.yml`, or copying the complete theme file and
adding `theme: theme.yml`. A theme takes precedence over style, font and paper.
Use either a theme or a custom Word template.

For an existing R Markdown document that needs only Word page styles, use
the following header. No study file is needed.

```yaml
output:
  trialdown::report_document:
    theme: clinical_teal
```

To keep an existing Word reference, replace the theme line with
`reference_docx: format.docx`. This passes the reference to officedown directly.
Existing analysis code, table styles and plot themes remain under your control.

## Write an analysis plan

```r
library(trialdown)

# 1. Look at a plan of an invented trial: demo/output/DEMO-01_SAP_v0.2.docx
use_sap("demo", design = "parallel", example = TRUE)
render_trial("demo")

# 2. Create the files of your plan: parallel, crossover, dose_escalation or single_arm
use_sap("ABC-123", design = "parallel")

# 3. Fill in study.yml (facts), schedule.csv (visits) and sap.Rmd (text)
check_placeholders("ABC-123")        # what is still open, with file and line
check_study("ABC-123/study.yml")     # contradictions

# 4. Render a draft with guidance to the writer, and the final version without
render_trial("ABC-123")
render_trial("ABC-123", guidance = FALSE)
```

`use_protocol()` and `use_report()` work in the same way, and `create_trial("ABC-123", design = "crossover")` makes all three documents with one `study.yml`.

## Guides

* [From one study file to three Word documents](https://vanhungtran.github.io/trialdown/articles/trialdown.html): how the three documents work together
* [Write a trial protocol](https://vanhungtran.github.io/trialdown/articles/protocol.html)
* [Write a statistical analysis plan](https://vanhungtran.github.io/trialdown/articles/analysis-plan.html)
* [Write the report](https://vanhungtran.github.io/trialdown/articles/report.html), with the data sets and columns that it reads
* [Choose the design](https://vanhungtran.github.io/trialdown/articles/designs.html), with the sample size
* [Tables and figures](https://vanhungtran.github.io/trialdown/articles/tables-figures.html): each one as an empty shell and with data
* [Finished examples](https://vanhungtran.github.io/trialdown/articles/examples.html): protocol and report of one trial, and five complete analysis plans

## What the templates cover

| | Protocol | Analysis plan | Report |
|:--|:--|:--|:--|
| Parallel groups, 2 to 5 arms | yes | yes | yes |
| Cross-over, two or more periods | yes | yes | yes |
| Ascending doses, with pharmacokinetics | yes | yes | yes |
| One arm without a control, in one or more cohorts with two stages each | yes | yes | yes |
| Drug or medical device (one arm: drug only) | yes | yes | yes |
| Order of the sections | own, with references to ICH M11 | Gamble and others (2017) | ICH E3, or tables, listings and figures only |

Each section has a short guidance block that says what belongs there and names the guideline. `guidance = FALSE` leaves the blocks out.

Text in `[square brackets]` is to be filled in. Word shows it highlighted, `check_placeholders()` lists it with file and line, and `render_trial()` prints how many places are left, with a remark if the status of the document is Final.

## Tables and figures

A table function prints the empty shell without data and the filled table with data. The plan and the report therefore have the same layout.

```r
study <- read_study(example_study("parallel"))
tlf_baseline()                     # shell for the analysis plan
d <- example_trial_data(study)     # simulated
tlf_baseline(d$adsl)               # table for the report
```

For the report of a real trial, `read_trial_data("data")` reads the SAS or R files of a folder, with the names of the CDISC analysis data model, and `check_trial_data()` names missing columns, unknown codes and records that would be counted twice.

## Checks

* Table cells are compared in the tests with counts that are made without the package.
* `arm_means()` is compared with emmeans, `tipping_point()` with a second program.
* The designs of `two_stage()` are compared with a search in a second program. Their error rates, the bias of the estimate and the coverage of the confidence interval are compared with sums over all possible results.
* The numbers and cross-references in the Word files are read from the XML and compared with the captions and headings.

## Limits

The text on the primary analysis of a parallel or cross-over trial is written for a continuous endpoint. For a binary endpoint `sample_size()` and the guidance help, but the section has to be rewritten. No template text for non-inferiority or cluster-randomised trials, or for a time to an event as primary endpoint. The templates for one arm are written for a tumour response as primary endpoint; the times to progression and to death are secondary there. `sample_size()` covers t-tests, two proportions and the two-stage designs of Simon. With several arms each one is compared with the control, without an adjustment for the number of comparisons. No authority has reviewed the templates.

## Licence

MIT. The guidelines are cited by section number; their text is not part of the package.
