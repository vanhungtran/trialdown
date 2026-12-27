# trialdown

<!-- badges: start -->
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/vanhungtran/trialdown/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/vanhungtran/trialdown/actions/workflows/R-CMD-check.yaml)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
<!-- badges: end -->

Word templates and finished examples for the protocol, the statistical analysis plan and the report of a clinical trial.

One call makes a folder with R Markdown files that are yours to edit: the text, the sections, the statistical methods, the tables, the figures and the code. `render_trial()` turns them into Word files with a cover page, a document history, lists of contents, tables and figures, numbered captions, cross-references, header and footer.

![One page each of the protocol, the analysis plan and the report of an invented trial](man/figures/pages.png)

These pages come from the [finished examples](https://vanhungtran.github.io/trialdown/articles/examples.html), which can be downloaded as Word files.

## Two ways to start

```r
library(trialdown)

# A template for your trial: headings, standard text, guidance, code and [placeholders]
use_sap("my_study", design = "parallel")

# A finished example of an invented trial: read it, or change it into your own
use_sap("example_study", design = "parallel", example = TRUE)

# The other documents, or all three with one study file
use_protocol("my_protocol")
use_report("my_report", report = "csr")
create_trial("my_trial", design = "parallel")

# The Word files, in the folder my_trial/output
render_trial("my_trial")
```

There is a finished example for each `design`: `"parallel"`, `"crossover"`, `"within_person"`, `"dose_escalation"`, `"single_arm"`, `"adaptive"`, `"dose_selection"`, `"factorial"`, `"bioequivalence"`, `"diagnostic"` and `"withdrawal"`, and one for `comparison = "equivalence"`. Each one has a protocol, an analysis plan and a clinical study report (for the diagnostic study, a clinical performance study report) with simulated data, and the code that makes every number.

## Install

```r
# install.packages("remotes")
remotes::install_github("vanhungtran/trialdown")
```

From a copy of the folder: `remotes::install_local("trialdown")`.

`render_trial()` needs pandoc 2.19 or later. RStudio and Quarto bring it, and the package looks for it in their folders.

## From the template to the final version

```r
# 1. Create the files
create_trial("ABC-123", design = "crossover")

# 2. Fill in study.yml (facts), schedule.csv (visits) and the text of the .Rmd files
check_placeholders("ABC-123")        # what is still open, with file and line
check_study("ABC-123/study.yml")     # contradictions

# 3. Render a draft with guidance to the writer, and the final version without
render_trial("ABC-123")
render_trial("ABC-123", guidance = FALSE)
```

`study.yml` holds what the three documents share: title, arms, endpoints, estimands, analysis sets, sample size and versions. Each fact is typed once.

Text in `[square brackets]` is to be filled in. Word shows it highlighted, `check_placeholders()` lists it, and `render_trial()` prints how many places are left. Each section has a short guidance block that says what belongs there and names the guideline.

The files are ordinary R Markdown. Sections can be added, removed and put in another order, and any table or figure can be replaced by your own code; captions, numbers and references follow. The package never overwrites a file that exists.

## Guides

* [From one study file to three Word documents](https://vanhungtran.github.io/trialdown/articles/trialdown.html): how the three documents work together
* [Write a trial protocol](https://vanhungtran.github.io/trialdown/articles/protocol.html)
* [Write a statistical analysis plan](https://vanhungtran.github.io/trialdown/articles/analysis-plan.html)
* [Write the report](https://vanhungtran.github.io/trialdown/articles/report.html), with the data sets and columns that it reads
* [Choose the design](https://vanhungtran.github.io/trialdown/articles/designs.html) and the endpoint, with the sample size
* [Tables and figures](https://vanhungtran.github.io/trialdown/articles/tables-figures.html): each one as an empty shell and with data
* [Finished examples](https://vanhungtran.github.io/trialdown/articles/examples.html) as Word files

## What the templates cover

| Trial | Call | Primary analysis |
|:--|:--|:--|
| Parallel groups, 2 to 5 arms | `design = "parallel"` | analysis of covariance |
| with a binary endpoint | `endpoint = "binary"` | logistic regression, difference and ratio of the proportions |
| with the time to an event | `endpoint = "time_to_event"` | log-rank test, hazard ratio |
| with randomised clusters | `cluster = TRUE` | mixed model, or comparison of the clusters |
| Cross-over, two or more periods | `design = "crossover"` | mixed model with the baselines of the periods |
| Two treatments at the same time on two body sites of each participant (split-body, split-face, split-mouth) | `design = "within_person"` | mixed model of the change at each site, with participant as random effect |
| Parallel or cross-over, non-inferiority | `comparison = "noninferiority"` | confidence interval against a margin |
| Two arms in parallel groups, equivalence with a continuous endpoint | `comparison = "equivalence"` | two one-sided tests: the 95% confidence interval of the difference lies inside the equivalence range |
| Bioequivalence of a test and a reference product, single doses in a cross-over | `design = "bioequivalence"` | analysis of variance of the log Cmax and AUC0-t; 90% confidence interval of the ratio of the geometric means within 80.00% to 125.00% |
| Two arms with an interim analysis that can stop the trial | `design = "group_sequential"` | bounds of an alpha-spending function, result adjusted for the interim analysis |
| and can enlarge the second stage | `design = "adaptive"` | combination test of the two stages |
| Several doses against one control, one dose selected at the interim analysis | `design = "dose_selection"` | closed test that combines a Dunnett test of the first stage with the test of the second |
| Two treatments, each against its own control, in four arms (2 x 2 factorial) | `design = "factorial"` | analysis of covariance with both treatments, each compared with its control in all participants; the interaction is estimated |
| Two arms after an open run-in of the test product: those who respond are randomised to continue it or to switch to placebo (randomised withdrawal) | `design = "withdrawal"` | stratified log-rank test and hazard ratio of the time from randomisation to relapse, or logistic regression of a response kept up to a fixed visit |
| Ascending doses | `design = "dose_escalation"` | safety and pharmacokinetics, no test |
| One arm, tumour response, one or more cohorts | `design = "single_arm"` | response rate in two stages |
| One arm against a performance goal | `design = "single_arm", endpoint = "binary"` | exact test |
| Accuracy of one or two diagnostic tests against a reference standard, in one group of participants | `design = "diagnostic"` | sensitivity and specificity with Wilson confidence intervals; two tests in the same participants compared by the exact McNemar test |

All of them have a protocol with references to ICH M11, an analysis plan in the order of Gamble and others (2017), and a report: a clinical study report in the order of ICH E3, or tables, listings and figures only. `product = "device"` changes the definitions and the wording for a medical device. The templates of `design = "diagnostic"` are written for tests that are medical devices and also follow the items of STARD 2015.

## Fonts, colours and page

`style`, `font`, `paper`, `logo` and the text on the pages are fields of `study.yml`. `use_word_template()` writes the Word template of the package; change its styles in Word and name the file in `study.yml`. See `?trial_docx`.

## Tables and figures

A table function prints the empty shell without data and the filled table with data. The plan and the report therefore have the same layout.

```r
study <- read_study(example_study("parallel"))
tlf_baseline()                     # shell for the analysis plan
d <- example_trial_data(study)     # simulated
tlf_baseline(d$adsl)               # table for the report
```

For the report of a real trial, `read_trial_data("data")` reads the SAS or R files of a folder, with the names of the CDISC analysis data model, and `check_trial_data()` names missing columns, unknown codes and records that would be counted twice.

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

## Checks

* Table cells are compared in the tests with counts that are made without the package.
* `arm_means()` is compared with emmeans, `tipping_point()` with a second program.
* The designs of `two_stage()` are compared with a search in a second program. Their error rates, the bias of the estimate and the coverage of the confidence interval are compared with sums over all possible results.
* The numbers and cross-references in the Word files are read from the XML and compared with the captions and headings.

## Limits

* No authority has reviewed the templates. A statistician and a physician have to read each document before it is used.
* Equivalence of a clinical endpoint is covered for two arms in parallel groups with a continuous endpoint, without clusters or an interim analysis. There is no template text for counts as primary endpoint and for stepped-wedge designs. A bioequivalence study is covered for single doses of a test and a reference product in a two-period cross-over; replicate designs, limits widened for highly variable drugs and studies at steady state are not. An interim analysis is covered for two arms in parallel groups, a test of superiority and a continuous or binary endpoint, and the selection of one of several doses of a drug for a test of superiority with a continuous endpoint. A factorial trial is covered with two treatments in a 2 x 2 design, for a drug in parallel groups, a test of superiority and a continuous endpoint, without an interim analysis. In a cross-over trial the primary endpoint is continuous. A within-person trial is covered for two treatments given at the same time to two sites of each participant, with a continuous endpoint and a test of superiority or non-inferiority, without clusters or an interim analysis; sites treated one after the other and more than two sites are not. A study of diagnostic accuracy is covered for one or two index tests with a positive, negative or indeterminate result, compared with one reference standard in one group of participants, with a sample size from the width of the confidence intervals of the sensitivity and specificity; tests with a continuous result and ROC curves, studies in which only some participants have the reference standard, and randomised comparisons of tests are not. A randomised withdrawal is covered for a drug in two parallel groups after one open run-in of the test product, with a test of superiority and the time to relapse or a response kept up to a fixed visit as primary endpoint, without clusters or an interim analysis; a placebo run-in and more than two arms are not.
* The finished examples show one trial for each design. A binary endpoint, non-inferiority, clusters, a performance goal and a group sequential design have templates, but no finished example; the time to an event has one only in the randomised withdrawal.
* With several arms in parallel groups each one is compared with the control, without an adjustment for the number of comparisons. Only `design = "dose_selection"` adjusts for them, by its closed test.

## Licence

MIT. The guidelines are cited by section number; their text is not part of the package.
