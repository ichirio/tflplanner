# A dataset's own R, `then:` of its row in spec/data.yml (1-11-2): what the
# study's setup pipes the data into once a program.  tflspec writes and checks
# it (its R/dataset_then.R); here it is set, tried and, where the app needs the
# data as the programs have it, run.
# Checked for size and speed: 2027-01-02

# The datasets that have R of their own, and it
.dataset_then <- function(p) {
  d <- .study_rows(p, "datasets")
  d <- d[!is.na(d$dataset) & !is.na(d$then), c("dataset", "then")]
  rownames(d) <- NULL
  d
}

# The planner with `text` as the R of each dataset of `datasets` ("": none),
# or why not
.dataset_then_set <- function(p, datasets, text, t = identity) {
  d <- .study_rows(p, "datasets")
  text <- sub("\\s+$", "", text)
  d$then[d$dataset %in% datasets] <- if (nzchar(text)) text else NA_character_
  bad <- .tflspec_fn(".dataset_then_problems")(d)
  bad <- bad[bad$dataset %in% datasets, , drop = FALSE]
  if (nrow(bad)) stop(.dataset_then_say(bad[1L, ], text, t), call. = FALSE)
  set_ard_rows(p, "datasets", "", d)
}

# What is wrong with it, in words (`bad`: a row of tflspec's problems)
.dataset_then_say <- function(bad, text, t) {
  if (bad$what != "parse") return(switch(
    bad$what,
    unknown = sprintf(t("The study has no dataset %s."), bad$names),
    self = sprintf(t("%s is the data itself: the code is piped after it. Another dataset is read as study$adam$<name>."), bad$names),
    circle = sprintf(t("%s reads %s again. Take one of the two out."), bad$names, bad$dataset)))
  e <- .parse_at(text)
  if (is.null(e)) return(t("Write one R expression that takes the data, such as dplyr::filter(SAFFL == \"Y\")."))
  if (is.null(e$line)) return(t("It does not read as R: the code ends too early. Look for a bracket or a quote that is not closed."))
  sprintf(t("It does not read as R (line %d): %s."), e$line, e$message)
}

# The dataset with its R run, as the programs have it: NULL when it has none, or
# it cannot be made
.dataset_made <- function(root, p, dataset) {
  if (toupper(dataset) %in% toupper(.dataset_then(p)$dataset)) .tpl_data_cols(root, p)[[toupper(dataset)]]
}

# The R of `dataset` tried: another R that runs the study's setup as a save would
# write it now (.report_data_glance_end()'s objects `org`, the file's data, and
# `adam`, the data the programs get)
.dataset_then_try <- function(study, dataset) {
  i <- .study_setup_inputs(study$planner)
  setup <- stats::setNames(
    list(.with_study_code(study_setup_code(study$meta, study = i$study, ard = i$ard)), .with_study_code(study_helpers_code())),
    c(.study_setup_path(), .study_helpers_path()))
  read <- function(x) sprintf("%s <- study$%s$%s", x, if (x == "org") "adam_org" else x, make.names(tolower(dataset)))
  .report_data_glance_start(study, dataset, c(.source_study_setup_line("globalenv()"), read("org"), read("adam")), c("org", "adam"), setup = setup)
}

# The R of the datasets list's rows `now`, which do not show it, by the rows they
# were: the dataset's, else (a renamed one) its file's
.datasets_then <- function(was, now) {
  k <- match(now$dataset, was$dataset)
  k[is.na(k)] <- match(now$path[is.na(k)], was$path)
  k[duplicated(k)] <- NA
  was$then[k]
}
