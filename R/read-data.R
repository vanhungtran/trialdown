#' Real data for the report
#'
#' Both functions are for the first chunk of `report.Rmd`. `read_trial_data()`
#' takes the place of [example_trial_data()]: it reads every data set of a folder,
#' each from the file with its name, such as `adsl.sas7bdat`, `adsl.xpt`,
#' `adsl.rds` or `adsl.csv`. `check_trial_data()` compares the data sets with what the report
#' uses and gives a warning for each difference, so that [render_trial()] lists
#' them.
#'
#' `read_trial_data()` gives the data the form that the tables and figures expect:
#'
#' * Text left blank, as SAS stores a missing value, becomes `NA`.
#' * Column names are written in capital letters.
#' * `AVISIT` and `ATPT` become factors in the order of `AVISITN` and `ATPTN`, so
#'   that the visits are printed in this order.
#' * `adtrt`, with one row per participant and treatment received, is made from
#'   `adsl` if it is missing. In a cross-over trial it has to be there.
#'
#' `check_trial_data()` looks for missing data sets and columns, for several
#' records where the report expects one, such as two endpoints in `adeff`, and for
#' codes that the report does not count, such as `AEREL` with `"Y"` in place of
#' `"RELATED"`. `vignette("report")` lists the data sets, columns and codes.
#'
#' SAS files are read with the package haven. In a CSV file, which separates its columns
#' by commas, dates have the form 2027-03-31 and the first line has the column names.
#' Numbers with a leading zero, such as the centre 01, stay text.
#'
#' @param path Folder with the files, or a named list of data frames that were read
#'   in another way.
#' @param recode Codes to replace, as a list by column. The names are the values in
#'   the data. They are replaced in every data set that has the column.
#' @param d Named list of data frames.
#' @inheritParams cover_page
#' @return `read_trial_data()` returns a named list of data frames, like that of
#'   [example_trial_data()]. `check_trial_data()` returns the text of its warnings,
#'   invisibly.
#' @export
#' @examples
#' study <- read_study(example_study())
#' adsl <- data.frame(USUBJID = c("001", "002"), TRT01A = c("Product X", ""),
#'                    SAFFL = c("Y", "N"), SEX = c("F", "M"))
#' d <- read_trial_data(list(adsl = adsl), recode = list(SEX = c(F = "Female", M = "Male")))
#' d
#' suppressWarnings(print(check_trial_data(d)))
read_trial_data <- function(path = "data", recode = NULL, study = current_study()) {
  d <- if (is.list(path) && !is.data.frame(path)) path else read_folder(path)
  names(d) <- tolower(names(d))
  d <- Map(tidy_data, d, names(d), MoreArgs = list(recode = recode))
  if (is.null(d$adtrt) && !identical(study$design, "crossover") && !is_within_person(study) && !is.null(d$adsl$TRT01A)) {
    treated <- d$adsl$SAFFL %in% "Y"
    d$adtrt <- data.frame(USUBJID = d$adsl$USUBJID[treated], TRTA = d$adsl$TRT01A[treated])
  }
  d
}

read_folder <- function(path) {
  if (!dir.exists(path)) {
    stop2("There is no folder '", path, "'. The analysis data sets belong there, for example adsl.sas7bdat.")
  }
  files <- list.files(path, "\\.(sas7bdat|xpt|rds|csv)$", ignore.case = TRUE, full.names = TRUE)
  if (!length(files)) stop2("No file with the ending .sas7bdat, .xpt, .rds or .csv in '", path, "'.")
  name <- tolower(tools::file_path_sans_ext(basename(files)))
  twice <- unique(name[duplicated(name)])
  if (length(twice)) stop2("More than one file for ", paste(twice, collapse = ", "), " in '", path, "'.")
  type <- tolower(tools::file_ext(files))
  if (any(type %in% c("sas7bdat", "xpt")) && !requireNamespace("haven", quietly = TRUE)) {
    stop2("SAS files are read with the package haven. Install it with install.packages(\"haven\").")
  }
  d <- Map(function(file, type) {
    switch(type, rds = readRDS(file), csv = read_csv(file), xpt = haven::read_xpt(file), haven::read_sas(file))
  }, files, type)
  stats::setNames(d, name)
}

read_csv <- function(file) {
  x <- read.csv(file, colClasses = "character", na.strings = c("", "NA"), check.names = FALSE,
                encoding = "UTF-8", fileEncoding = "UTF-8-BOM")
  x[] <- lapply(x, function(v) {
    given <- v[!is.na(v)]
    # An identifier such as 01 would lose its zero
    if (any(grepl("^0[0-9]", given))) return(v)
    if (length(given) && all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", given))) return(as.Date(v))
    utils::type.convert(v, as.is = TRUE)
  })
  x
}

tidy_data <- function(x, name, recode = NULL) {
  x <- as.data.frame(x)
  names(x) <- toupper(names(x))
  text <- vapply(x, is.character, NA)
  x[text] <- lapply(x[text], function(v) replace(v, !nzchar(trimws(v)), NA))
  for (v in intersect(names(recode), names(x))) {
    old <- as.character(x[[v]])
    new <- unname(recode[[v]])[match(old, names(recode[[v]]))]
    x[[v]] <- ifelse(is.na(new), old, new)
  }
  for (v in intersect(c("AVISIT", "ATPT"), names(x))) {
    if (is.factor(x[[v]])) next
    n <- x[[paste0(v, "N")]]
    if (is.null(n)) {
      n <- match(x[[v]], unique(x[[v]]))
      if (any(n > 1)) {
        warning(name, " has no column ", v, "N, so the visits are printed in the order in which they first appear.",
                call. = FALSE)
      }
    }
    x[[v]] <- factor(x[[v]], unique(x[[v]][order(n)]))
  }
  x
}

#' @rdname read_trial_data
#' @export
check_trial_data <- function(d, study = current_study()) {
  needed <- needed_columns(study)
  said <- character()
  missing <- setdiff(names(needed), names(d))
  if (length(missing)) {
    said <- paste0("There is no data set ", paste(missing, collapse = ", "), ". Tables without data are printed as shells.")
  }
  for (k in intersect(names(needed), names(d))) {
    x <- d[[k]]
    missing <- setdiff(needed[[k]], names(x))
    if (length(missing)) said <- c(said, paste0(k, " has no column ", paste(missing, collapse = ", "), ", which the report uses."))
    said <- c(said, several_records(x, k, primary_type(study)), unknown_codes(x, k, primary_type(study)))
  }
  for (s in said) warning(s, call. = FALSE)
  invisible(said)
}

# The data sets of the report and the columns that it uses
needed_columns <- function(study = current_study()) {
  design <- study$design %||% "parallel"
  # A diagnostic accuracy study has no treatment: one row for each participant and index test
  if (is_diagnostic(study)) {
    return(list(adsl = c("USUBJID", "SITEID", "ENRLFL", "SFREAS", "TRT01P", "TRT01A", "AGE", "SEX", "RACE", "SEVCAT", "ALTDX",
                         "FASFL", "PPROTFL", "SAFFL", "EOSSTT", "DCSREAS"),
                adeff = c("USUBJID", "SITEID", "PARAMCD", "PARAM", "AVALC", "REFC"),
                adae = c("USUBJID", "TRTA", "AEBODSYS", "AEDECOD", "ASTDY", "AENDY", "AESEV", "AEREL", "AESER", "AEACN", "AEOUT",
                         "TRTEMFL"),
                admh = c("USUBJID", "TRTA", "MHBODSYS", "MHDECOD"), addv = c("USUBJID", "TRTP", "DVCAT", "DVTERM")))
  }
  be <- is_bioequivalence(study)
  type <- if (design == "dose_escalation" || be) "none" else primary_type(study)
  cluster <- is_cluster(study)
  tumour <- is_tumour(study)
  within <- design == "within_person"
  # A randomised withdrawal: who started the open run-in, and the phase of an adverse event
  run_in <- is_withdrawal(study)
  # Participants of a within-person trial get both treatments, like those of a cross-over
  cross <- design == "crossover" || within
  names_of <- vapply(study$analysis_sets, function(s) as.character(s$name %||% ""), "")
  pk <- any(grepl("pharmacokinetic", names_of, ignore.case = TRUE))
  # In a cross-over trial these tables are by treatment sequence
  group <- if (cross) "TRTSEQP" else "TRTA"
  visits <- c("AVISITN", "AVISIT")
  out <- list(
    adsl = c("USUBJID", "SITEID", entry(study)$flag, "SFREAS", if (run_in) c("ENRLFL", "RUNREAS"), if (cluster) "CLUSTID", if (type == "time_to_event" && !is_external_control(study)) "STRAT1R",
             if (cross) "TRTSEQP" else c("TRT01P", "TRT01A"), if (tumour || interim_type(study) != "none") "STAGE",
             "AGE", "SEX", "RACE", if (!tumour) "HEIGHTBL", "WEIGHTBL", "BMIBL", if (tumour) c("ECOGBL", "PRIORLN"),
             if (design != "dose_escalation" && !be) "FASFL", if (tumour) "RESPFL",
             if (design != "dose_escalation" && !tumour && !be) "PPROTFL", "SAFFL", if (pk) "PKFL",
             if (tumour) "DCTREAS" else "EOSSTT", "DCSREAS", if (tumour) c("DTHFL", "DTHCAUS", "LDDTHGR1")),
    adtrt = c("USUBJID", "TRTA"),
    adeff = if (within) c("USUBJID", "TRTSEQP", "LOC", "TRTP", visits, "BASE", "AVAL", "CHG", "RESCFL") else
      if (cross && !be) c("USUBJID", "TRTSEQP", "APERIOD", "TRTP", "ATPTN", "ATPT", "BASE", "AVAL", "CHG", "RESCFL") else
      if (type %in% c("continuous", "binary")) c("USUBJID", "SITEID", if (cluster) "CLUSTID", "TRTP", visits, "BASE", "AVAL",
                                                 if (type == "binary") "AVALC" else "CHG", "RESCFL"),
    adrs = if (tumour) c("USUBJID", "TRT01A", "STAGE", "AVALC", "PCHGBEST", "DCRFL"),
    adtte = if (tumour) c("USUBJID", "TRT01A", "PARAMCD", "AVAL", "CNSR", "EVNTDESC") else
      if (type == "time_to_event") c("USUBJID", "SITEID", if (!is_external_control(study)) "STRAT1R", "TRTP", "PARAMCD", "AVAL", "CNSR", "EVNTDESC"),
    admark = if (tumour) c("USUBJID", "AVAL", "EVENT"),
    adae = c("USUBJID", "TRTA", if (within) c("TRTSEQP", "AELOC"), "AEBODSYS", "AEDECOD", "ASTDY", "AENDY", if (tumour) "AETOXGR" else "AESEV",
             "AEREL", "AESER", "AEACN", "AEOUT", "TRTEMFL", if (run_in) "APHASE"),
    adlb = c("USUBJID", group, "PARAMCD", "PARAM", visits, "AVAL", "CHG",
             if (tumour) c("BTOXGR", "ATOXGR", "WORSTFL") else c("BNRIND", "ANRIND")),
    # Vital signs of a within-person trial belong to the participant, so they are by allocation
    advs = c("USUBJID", if (within) "TRTSEQP" else "TRTA", "PARAMCD", "PARAM", visits, "AVAL", "CHG"),
    adcm = c("USUBJID", group, "CMCLAS", "CMDECOD"),
    admh = c("USUBJID", group, "MHBODSYS", "MHDECOD"),
    addv = c("USUBJID", if (cross) "TRTSEQP" else "TRTP", "DVCAT", "DVTERM"),
    adex = c("USUBJID", "TRTA", if (tumour) c("TRTDURM", "ONGOFL", "NCYCLE", "AVGDOSE", "RDI", "NINTER", "NREDUC") else c("TRTDURD", "COMPL")),
    adpc = if (pk) c("USUBJID", "TRTA", "ATPTN", "AVAL", "BLQFL"),
    adpp = if (pk) c("USUBJID", "TRTA", if (be) "PARAMCD", "PARAM", "AVAL", if (design == "dose_escalation") "DOSE",
                     if (be) c("TRTSEQP", "APERIOD"))
  )
  if (is_external_control(study)) {
    out$adsl <- unique(c(out$adsl, "SOURCE", "EXCLREAS", external_covariates(study)$id))
  }
  out[lengths(out) > 0]
}

# More than one record where the report takes each record as one participant
several_records <- function(x, name, endpoint = "continuous") {
  # A diagnostic accuracy study has one record for each participant and index test
  key <- switch(name, adsl = "USUBJID", adrs = "USUBJID",
                adeff = if (endpoint == "accuracy") c("USUBJID", "PARAMCD") else c("USUBJID", "TRTP", "APERIOD", "AVISIT", "ATPT"),
                adlb = c("USUBJID", "PARAMCD", "AVISIT"), advs = c("USUBJID", "TRTA", "APERIOD", "PARAMCD", "AVISIT"),
                adtte = c("USUBJID", "PARAMCD"), adpc = c("USUBJID", "TRTA", "APERIOD", "ATPTN"),
                adpp = c("USUBJID", "TRTA", "APERIOD", "PARAM"))
  key <- intersect(key, names(x))
  if (!length(key)) return(NULL)
  again <- which(duplicated(x[key]))
  if (!length(again)) return(NULL)
  at <- vapply(x[again[1], key, drop = FALSE], as.character, "")
  paste0(name, " has several records for one participant", if (length(key) > 1) " and visit or parameter", ", for example ",
         paste(key, at, collapse = ", "), ". The report counts each of them, so keep one",
         if (name == "adeff" && endpoint != "accuracy") ", and one PARAMCD", ".")
}

# Codes that the report counts. Others would be left out without a word.
report_codes <- list(
  adsl = list(SEX = c("Female", "Male"), EOSSTT = c("COMPLETED", "DISCONTINUED", "ONGOING")),
  adae = list(AEREL = c("RELATED", "NOT RELATED"), AESEV = c("MILD", "MODERATE", "SEVERE"),
              AETOXGR = as.character(1:5)),
  adlb = list(ANRIND = c("Low", "Normal", "High"), BNRIND = c("Low", "Normal", "High")),
  adrs = list(AVALC = c("CR", "PR", "SD", "PD", "NE"))
)

unknown_codes <- function(x, name, endpoint = "continuous") {
  known <- report_codes[[name]]
  known[grep("FL$", names(x), value = TRUE)] <- list(c("Y", "N"))
  # A response; other endpoints need no text value
  if (name == "adeff" && endpoint == "binary") known$AVALC <- c("Y", "N")
  # Results of an index test and of the reference standard
  if (name == "adeff" && endpoint == "accuracy") known$AVALC <- known$REFC <- c("Positive", "Negative", "Indeterminate")
  out <- character()
  for (v in intersect(names(known), names(x))) {
    other <- setdiff(unique(as.character(x[[v]])), c(known[[v]], NA))
    if (length(other)) {
      out <- c(out, paste0(name, ": ", v, " has ", paste(head(other, 5), collapse = ", "), if (length(other) > 5) ", ...",
                           ", but the report counts ", paste(known[[v]], collapse = ", "), ". See recode in ?read_trial_data."))
    }
  }
  out
}
