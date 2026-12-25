# trialdown 0.1.0

* `use_allergy_report()` creates an editable three-period crossover report in example, guided or minimal form. A clinical teal theme controls page geometry, typography, table defaults and treatment colours.
* `report_document()` provides standalone Word output for R Markdown files without a study file.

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
