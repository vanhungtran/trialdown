# trialdown 0.2.0

## Finished examples

* `example = TRUE` in `create_trial()`, `use_protocol()`, `use_sap()` and `use_report()` creates the finished documents of an invented trial: text, statistical methods, simulated data, tables, figures and references, without a placeholder. There is one trial for each design. In version 0.1.0 the argument filled in the study file and left the text of the templates open.
* The finished example of an adaptive design (DEMO-06) has the interim analysis of the first stage, a second stage enlarged by the rule of the plan, the combination test of the two stages and the result adjusted for the interim analysis.
* The finished example of a dose selection (DEMO-07) compares three strengths of a cream with vehicle in the first stage, selects one strength at the interim analysis and tests it by the closed test of the two stages. Its report gives the result of each stage, of the closed test and of all participants in one model.
* The finished example of a factorial trial (DEMO-08) compares a cream and tablets, each with its control, in a 2 x 2 design: each product against its control in all participants after multiple imputation, the interaction, the comparisons inside the table, and the safety of each product and of both together.
* The finished example of a bioequivalence study (DEMO-09) compares a generic tablet with the reference tablet after single doses in healthy adults under fasting conditions: concentrations, non-compartmental parameters, the analysis of variance of the log values with the 90% confidence interval of the ratio of the geometric means, and the rules that leave a period out.
* The finished example of an equivalence trial (DEMO-10) compares a new with the current formulation of a cream in parallel groups: two one-sided tests of the change in the EASI against a range of -2.5 to 2.5 points, multiple imputation with means that depend on the arm, a tipping point analysis in both directions and the comparison of the current formulation with the earlier trials against vehicle.
* The finished example of a within-person trial (DEMO-11) compares a cream with its vehicle on two target lesions of each participant, one on the left and one on the right side of the body: a linear mixed model of the change at each lesion with participant as random effect, the correlation between the two lesions against the value assumed for the sample size, sensitivity analyses, and the reactions at the treated lesions by the treatment of the lesion.
* The finished example of a study of diagnostic accuracy (DEMO-12) compares two rapid antigen tests for influenza from a nasal swab, one read by eye and one read by an analyser, with RT-PCR of a nasopharyngeal swab in adults with an acute respiratory illness in four general practices: the sensitivity, specificity, predictive values and likelihood ratios of each test, the paired comparison of the two tests, the indeterminate results counted as wrong, the per-protocol set, the accuracy in subgroups and in each practice, and the adverse events of the swabs.
* `simulate-data.R` and `statistics.R` in the folder of an example hold the simulation and the analyses, to be read and changed.
* `use_allergy_report()` creates an editable three-period crossover report in example, guided or minimal form.

## More kinds of trial

* `endpoint = "binary"` and `endpoint = "time_to_event"` for parallel groups, and `endpoint = "binary"` for one arm against a performance goal, for a drug or a device.
* `comparison = "noninferiority"` for parallel and cross-over trials, `cluster = TRUE` for parallel trials that randomise clusters.
* `comparison = "equivalence"` for two arms in parallel groups with a continuous endpoint. The equivalence range stands under `sample_size:` in `study.yml`, as one number m for -m to m or as two numbers; `sample_size()` gives the size for two one-sided tests, `equivalence_text()` states the hypotheses, and `tlf_effect()`, `tlf_tipping()` and `fig_forest()` show both limits.
* `design = "group_sequential"` and `design = "adaptive"` for two arms in parallel groups with an interim analysis, set under `interim:` in `study.yml`. The trial can stop at the interim analysis for efficacy or futility; in the adaptive design the second stage can also be enlarged when the conditional power lies in a promising zone. The protocol, the plan and the report have text for the bounds, the timing, the data monitoring committee and the analysis by stage.
* `interim_design()` gives the bounds of an alpha-spending function, `sample_size()` the inflated and the largest number of participants, `conditional_power()` and `interim_size()` the rule for the second stage, `interim_result()` the combination test with the estimate, confidence interval and p-value adjusted for the interim analysis, and `interim_simulation()` the operating characteristics. `tlf_boundaries()`, `tlf_operating()`, `fig_boundaries()`, `fig_second_stage()`, `tlf_stages()` and `tlf_adjusted()` show them in the documents.
* `design = "dose_selection"` for several doses of a drug against one control: all doses in the first stage, the dose with the largest z statistic at the interim analysis, or a stop for futility, and the selected dose and the control in the second stage. The final analysis is a closed test with the inverse normal combination of a Dunnett or Bonferroni test of the first stage and the test of the second (`selection_test()`). `sample_size()` finds the number of participants from the assumed advantage of each dose, `tlf_selection()` gives the operating characteristics, and `selection_result()`, `tlf_selection_stages()`, `tlf_closed_test()` and `tlf_selected()` the result. The probabilities come from a numerical integration; the tests compare them with simulations and with the R package rpact. The models of both stages contain the stage as a covariate, so that a dose given in the first stage only is compared with the control of the first stage.
* `design = "factorial"` for a 2 x 2 factorial trial of two treatments, each against its own control, set under `factors:` in `study.yml`. Each treatment is compared with its control at the margins of the 2 x 2 table, in one model with both treatments; the model with their interaction gives the interaction and the comparisons inside the table (`factorial_effects()`, `tlf_factorial()`, `tlf_cells()`, `fig_factorial()`). `sample_size()` gives the number for each comparison and the power for an interaction. The protocol follows the extension of SPIRIT and the report that of CONSORT for factorial trials.
* `design = "bioequivalence"` for a randomised, open-label, two-period, two-sequence cross-over study of single doses of a test and a reference product, set under `bioequivalence:` in `study.yml`. `nca()` calculates Cmax, Tmax, AUC0-t, AUC0-inf and the terminal half-life from the concentrations; `be_anova()` analyses the log Cmax and AUC0-t with sequence, participant within sequence, period and formulation and gives the ratio of the geometric means with its 90% confidence interval and the intra-subject coefficient of variation; `tlf_be()`, `tlf_be_anova()` and `fig_be()` show the result. `sample_size()` finds the number of participants for the two one-sided tests with the exact power of `be_power()`. The text of the protocol, the plan and the report follows the ICH guideline M13A.
* `design = "within_person"` for two treatments given at the same time to two body sites of each participant, such as the left and the right side (split-body, split-face or split-mouth trials), with a continuous endpoint and a test of superiority or non-inferiority. `sites:`, `site_text:` and `sequences:` in `study.yml` name the sites and the two allocations of the treatments to them. `sample_size()` gives the number for a paired t-test from the standard deviation at one site and the correlation between the two sites (`correlation:` under `sample_size:`). The primary analysis is a linear mixed model of the change at each site with treatment, site and the baseline of the site as fixed effects and participant as random effect. Adverse events at a treated site are summarised by the treatment of that site; other adverse events, laboratory values and vital signs by allocation. The texts follow the CONSORT extension for within-person trials (Pandis and others 2017).
* `design = "diagnostic"` for a study of the accuracy of one or two index tests that are medical devices, against a reference standard in one group of participants, set under `index_tests:`, `target_condition:` and `reference_standard:` in `study.yml`. `accuracy()` gives the sensitivity, specificity, predictive values and likelihood ratios with their confidence intervals, `paired_accuracy()` compares two tests done in the same participants, and `tlf_cross()`, `tlf_accuracy()`, `tlf_paired()` and `fig_flow()` show the results. `sample_size()` finds the number of participants from the prevalence and the width of the confidence intervals of the sensitivity and specificity (`type: accuracy`). The protocol, the plan and the report follow the items of STARD 2015.
* `sample_size()` covers the log-rank test, non-inferiority, clusters and the exact test against a performance goal. `noninferiority_text()` states the hypotheses and the rule for the margin.
* `arm_means()` takes logistic regression, Cox models and Kaplan-Meier curves, gives ratios with `ratio = TRUE`, and standard errors without the assumption of equal variances with `robust = TRUE`.
* `tlf_effect()` prints percentages and a margin, `tlf_rates()` tests a rate against a performance goal, and `fig_forest()` and `tlf_tipping()` show the margin.
* `example_trial_data()` simulates these trials from the assumptions of the study file.

## Word documents

* New cover without header and footer. `font`, `paper` (A4 or letter), `logo`, `page_mark` and `confidentiality` are fields of `study.yml`.
* `use_word_template()` puts the Word file with all styles into the folder of the trial, to be changed in Word. The Word template of a company can be used too.
* `theme: clinical_teal` in `study.yml`, or a theme file of your own, controls page geometry, typography, table defaults and treatment colours.
* `report_document()` gives Word output for R Markdown files without a study file.
* Tables: numbers stand below each other, rows are indented by their level, and a table breaks between its groups. Shells have the rows, header and notes of the table with data.
* Listings widen a column until its heading takes two lines at most.
* Figures have the font of the document, their texts are wrapped to the width, and their height is set by the package.
* `fig_profile()` leaves room below the plot for the numbers of participants and the names of the arms, whatever the labels of the axis. In the plan of a non-inferiority trial its shell shows the treatment better in the direction that the margin sets.
* The clinical study report has the front pages that ICH E3 asks for.

## Editing

* Each R Markdown file begins with a note on how to edit it, and the folder has a project file for RStudio.
* `render_trial()` follows the options in the header of the document.
* `read_trial_data()` also reads CSV files.
* `control_arm()` gives the name of the control arm from `study.yml`, so that the text of a document can name it without typing it.

## Changes in the text of the templates

* Parallel groups: the plan says what happens to participants without a value or without a dose, and when missing values are imputed.
* Cross-over: the degrees of freedom of the primary analysis are stated, and the reason for the washout is to be filled in.
* Single arm: sensitivity analysis, confirmation of a response and disease control described exactly.
* Pharmacokinetics: parameters at steady state, choice of the points of the terminal phase, limits for dose proportionality.
* All designs: the schedule of assessments records adverse events from the screening visit on.

# trialdown 0.1.0

First version.

* `create_trial()`, `use_protocol()`, `use_sap()` and `use_report()` write the documents of a trial for a parallel, cross-over or dose escalation design, for a drug or a device, and for a single-arm trial of a drug.
* `study.yml` holds what the documents share. `read_study()` reads it and `check_study()` looks for contradictions.
* `render_trial()` and the output format `trial_docx()` give Word files in which tables, figures, sections and the references to them are numbered.
* `check_placeholders()` lists the text that is still to be filled in, with file and line, and of `study.yml` only the fields that the documents print. `check_abbreviations()` lists the abbreviations without an explanation.
* `vignette("protocol")`, `vignette("analysis-plan")` and `vignette("report")` lead to a finished document each. `vignette("designs")` and `vignette("tables-figures")` show the designs and all tables and figures.
* `render_trial()` finds pandoc also outside of RStudio, and stops with a hint if the Word file is open or if a block or chunk has no end. It lists the warnings of the code, which the Word file does not show.
* Table functions (`tlf_`) and figures (`fig_`) print a shell without data and the result with data.
* `arm_means()` gives least-squares means from `lm()` and `nlme::lme()`, `tipping_point()` a sensitivity analysis for missing values.
* `two_stage()` finds the two-stage designs of Simon for a response rate, `two_stage_rate()` gives the estimate, the confidence interval and the p-value after them. `stage_numbers()` and `stages_table()` print the design in the documents.
* `tlf_response()`, `tlf_rates()`, `tlf_survival()`, `fig_survival()`, `fig_waterfall()` and `fig_swimmer()` report tumour response and times to events.
* `example_trial_data()` simulates data sets with ADaM names for each design. `read_trial_data()` reads the real ones from SAS or R files, and `check_trial_data()` names data sets, columns and codes that the report does not find.
