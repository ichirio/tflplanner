# The contract of tflplanner's consumers of tflspec's argument dictionary
# (tflspec#1075, step 0): one fixed set of inputs and what each gives today.
# data-raw/contract/build.R saves every item to
# tests/testthat/fixtures/contract/<name>.rds; test-contract.R compares
# today's output with it.  Both read the items from here, so the set is
# written once.  (The tflspec half is tflspec's own helper-contract.R.)
#
# An item is `run` (a function giving the value) and `deps` (the packages
# whose installed version its output depends on).  An item with no deps
# depends on tflspec, rtfreporter and tflplanner only (tflspec's version is
# not bumped on next, so it is not one to skip on).

# the installed version as text, NA when not installed
contract_version <- function(pkg) {
  if (identical(pkg, "R")) return(as.character(getRversion()))
  tryCatch(as.character(utils::packageVersion(pkg)), error = function(e) NA_character_)
}

# the packages versions.csv records
contract_version_pkgs <- function() {
  c("R", "tflspec", "rtfreporter", "cards", "cardx", "ggplot2", "survival")
}

# The fixed functions of items 1 and 2 (rtfreporter's: plan_sort has a `...`,
# plan_labels a dots_map)
contract_fns <- c("plan_cells", "plan_sort", "plan_labels", "rtf_page")

# The fixed calls of items 3 and 4: the two old names and the model-style
# call the form tests use
contract_calls <- c(continuous = "cards::ard_continuous",
                    categorical = "cards::ard_categorical",
                    ci = "cardx::ard_categorical_ci")

# a value for each field by its kind (the kinds the form has: a variable, a
# number, a choice, a logical, levels ...); `first` sets only the first field
# of each kind, the others stay empty
contract_values <- function(fields, first = FALSE) {
  v <- list()
  seen <- character()
  for (i in seq_len(nrow(fields))) {
    k <- fields$kind[i]
    if (first && k %in% seen) next
    seen <- c(seen, k)
    v[[fields$arg[i]]] <- switch(k,
      column = "AGE", columns = c("AGE", "SEX"), number = "0.9",
      choice = , text = "wilson", logical = "TRUE", levels = "Y",
      formula = , code = "AGE ~ TRT01A", "1")
  }
  v
}

contract_items <- function() {
  it <- function(run, deps = character()) list(run = run, deps = deps)
  fields <- function(nm) .ard_form_fields(contract_calls[[nm]])
  deps_of <- list(continuous = "cards", categorical = "cards", ci = c("cards", "cardx"))
  out <- list()
  # 1. .schema_of(fn)
  for (fn in contract_fns) {
    out[[paste0("schema_of_", fn)]] <- local({
      fn <- fn
      it(function() .schema_of(fn))
    })
  }
  # 2. spec_card_defs(fn): the dots arrangement and the live formal order
  for (fn in contract_fns) {
    out[[paste0("card_defs_", fn)]] <- local({
      fn <- fn
      it(function() spec_card_defs(fn))
    })
  }
  for (nm in names(contract_calls)) {
    out[[paste0("fields_", nm)]] <- local({
      nm <- nm
      # 3. .ard_form_fields(call)
      it(function() fields(nm), deps_of[[nm]])
    })
    # 4. .ard_args_build(values, fields)
    out[[paste0("build_", nm)]] <- local({
      nm <- nm
      it(function() {
        f <- fields(nm)
        blank <- stats::setNames(rep(list(""), nrow(f)), f$arg)
        list(none = .ard_args_build(list(), f),
             blank = .ard_args_build(blank, f),
             first_of_kind = .ard_args_build(contract_values(f, first = TRUE), f),
             all_set = .ard_args_build(contract_values(f), f),
             all_set_other = .ard_args_build(contract_values(f), f, "weights = W, foo(1)"))
      }, deps_of[[nm]])
    })
  }
  # (the values test-ard-args-form.R uses)
  out$build_ci_tested <- it(function() {
    f <- .ard_form_fields("cardx::ard_categorical_ci")
    .ard_args_build(list(method = "wilson", conf.level = "0.9", value = "Y"), f,
                    "weights = W, foo(1)")
  }, c("cards", "cardx"))
  # 5. .ard_fn_entries(): the company's built-in keywords and the catalog
  out$fn_entries <- it(function() .ard_fn_entries(.std_ard_methods(), tflspec::tfl_ard_functions()),
                       c("cards", "cardx"))
  out$fn_entries_old_name <- it(function() {
    .ard_fn_entries(.std_ard_methods(), tflspec::tfl_ard_functions(),
                    current = "cards::ard_continuous")
  }, c("cards", "cardx"))
  out
}

# The value of one item, with the options that change a catalog, the series
# folders or the home unset (the built-in standards, the series tflspec ships),
# the user's folders pointed at a work folder, and the session's cache of the
# dictionary emptied before and after.
contract_value <- function(name) {
  work <- tempfile("tflplanner-contract")
  dir.create(work)
  old_env <- Sys.getenv(c("R_USER_CONFIG_DIR", "R_USER_DATA_DIR", "R_USER_CACHE_DIR"), unset = NA)
  Sys.setenv(R_USER_CONFIG_DIR = file.path(work, "config"),
             R_USER_DATA_DIR = file.path(work, "data"),
             R_USER_CACHE_DIR = file.path(work, "cache"))
  old <- options(tflspec.ard_functions = NULL, tflspec.ard_args = NULL,
                 tflspec.ard_model_args = NULL, tflspec.ard_passed_args = NULL,
                 tflspec.series_dir = system.file("series", package = "tflspec"),
                 tflplanner.home = file.path(work, "home"))
  .arg_defs_reset()
  on.exit({
    options(old)
    for (k in names(old_env)) {
      if (is.na(old_env[[k]])) Sys.unsetenv(k) else do.call(Sys.setenv, as.list(old_env[k]))
    }
    .arg_defs_reset()
    unlink(work, recursive = TRUE)
  }, add = TRUE)
  contract_items()[[name]]$run()
}

# the packages an item depends on
contract_item_deps <- function(name) contract_items()[[name]]$deps
