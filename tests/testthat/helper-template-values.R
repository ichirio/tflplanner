# The value an argument of a new report starts with: the study's, else the
# template's default (a `!series` one the series' value; a table's is its
# own), else (`sample`) the template's sample value
tpl_start_value <- function(x, study = NULL, sample = FALSE) {
  .tpl_study_value(study, x) %||% x$default %||%
    (if (!identical(.tpl_type(x), "table")) .tpl_series_value(study, NULL, x, NULL)) %||%
    if (isTRUE(sample) && length(x$sample)) x$sample
}

# The values a test gives every template of the study's series, as the dialog's
# required fields would hold them typed: one list for the official run
# (test-e2e-programs.R) and the quick check that no template is without values
# (test-template-values.R).  A new template that needs a value no list here has
# goes red in both.
#
# `path` is a study folder with the series' copy, `dat` the study's ADaM data
# (the tflspec sample sets).  Returns one element a template: id, short name,
# kind, the template's name and the `args` its report is given.  (The samples
# of the series -- `ai: false`, sample_* -- are not a report's template, and
# t_pk_conc reads ADPC, which this study has not.)
template_value_cases <- function(path, dat) {
  first <- function(x) as.character(unique(x[!is.na(x)]))[1L]
  # what the dialog's required fields would hold, as typed: the series'
  # arguments (the data a template reads by its kind of report)
  from_of <- list(l_records = "ADAE", f_trend = "ADVS", f_box = "ADVS", t_by_visit = "ADVS",
                  t_listing_summary = "ADVS")
  param_of <- list(f_trend = first(dat$advs$PARAMCD), f_box = first(dat$advs$PARAMCD),
                   t_by_visit = first(dat$advs$PARAMCD), f_km = first(dat$adtte$PARAMCD),
                   f_km_fn = first(dat$adtte$PARAMCD), f_forest_hr = first(dat$adtte$PARAMCD),
                   t_lab_shift = first(dat$adlb$PARAMCD), t_lab_by_visit = first(dat$adlb$PARAMCD),
                   t_vs_by_visit = first(dat$advs$PARAMCD), t_lab_shift_grade = first(dat$adlb$PARAMCD),
                   t_response = "BOR", t_survival = first(dat$adtte$PARAMCD))
  # (what a template's required fields still lack: f_rate_plot's row, with its id,
  # f_scatter_ref's one record a subject)
  extra_of <- list(f_rate_plot = list(events = list(list(id = "ANY", label = "Any adverse event", where = "TRUE",
                                                              data = "rec_sub"))),
                   f_scatter_ref = list(where = 'PARAMCD == "ALT" & AVISIT == "BASELINE"'),
                   t_lab_shift = list(where = 'AVISIT == "WORST POST-BASELINE"'))

  typed <- list(population = "SAF", by = "TRT01A", ref_group = "Control", value = "AVAL", across = "AVISIT", param_var = "PARAMCD",
                columns = list(list(vars = "USUBJID"), list(vars = "AEDECOD"), list(vars = "AESEV")),
                events = list(list(label = "Any adverse event", where = "TRUE")))
  kinds <- report_types()
  tp <- do.call(rbind, lapply(kinds, function(k) .tpl_list(k, path)))
  tp <- tp[!grepl("/(sample_|t_pk_conc$)", tp$name), , drop = FALSE]
  lapply(seq_len(nrow(tp)), function(i) {
    n <- tp$name[i]
    short <- sub("^.*/", "", n)
    prm <- .tpl_params(n)
    args <- list()
    for (x in .tpl_shown(prm)) {
      if (!isTRUE(x$required)) next
      # (the def's own sample first; the typed values only where it has none)
      v <- tpl_start_value(x, sample = TRUE) %||%
        switch(x$name, param = param_of[[short]], from = from_of[[short]], typed[[x$name]])
      if (!is.null(v)) args[[x$name]] <- v
    }
    # (an argument with no default starts with the template's sample value,
    # as a new full report is written: tpl_start_value(sample = TRUE) --
    # the analysis variables a template has no default for, e.g. t_summary's)
    for (x in .tpl_shown(prm)) {
      if (!is.null(args[[x$name]]) || !is.null(tpl_start_value(x))) next
      v <- tpl_start_value(x, sample = TRUE) %||% typed[[x$name]]
      if (!is.null(v)) args[[x$name]] <- v
    }
    args[names(extra_of[[short]])] <- extra_of[[short]]
    # (the maximum severity table has no control group to compare: ref_group excludes worst_var)
    if (short == "t_ae_sev_soc_pt") args$ref_group <- NULL
    list(id = paste0("X-", gsub("_", "-", short)), short = short, kind = tp$kind[i],
         name = n, args = args)
  })
}

# a study of tflspec's example ADaM, registered in the test's home
e2e_study <- function(id, datasets, home) {
  d <- file.path(studies_root(home), id)
  dir.create(file.path(d, study_layout()[["adam"]]), recursive = TRUE)
  dat <- list()
  for (x in datasets) {
    e <- new.env()
    utils::data(list = x, package = "tflspec", envir = e)
    dat[[x]] <- e[[x]]
    saveRDS(e[[x]], file.path(d, study_layout()[["adam"]], paste0(x, ".rds")))
  }
  invisible(tfl_ai_study_init(d, adam = study_layout()[["adam"]], study_id = id, overwrite = TRUE))
  # (the study's copy of the whole series, as create_study() makes one:
  # tflspec's kit copies none)
  invisible(tfl_copy_templates(d, series = test_series))
  invisible(suppressMessages(register_study(d, home = home)))
  list(path = d, data = dat)
}
