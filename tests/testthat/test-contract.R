# The contract of tflplanner's consumers of tflspec's argument dictionary
# (tflspec#1075, step 0): what they give today for a fixed set of inputs,
# saved by data-raw/contract/build.R in fixtures/contract/.  A refactor of
# how tflspec builds or caches the dictionary must leave every value,
# default, order and shape as it is; a change that is agreed is saved again
# with build.R (its header says how).  The inputs are in helper-contract.R.
#
# Each test says its kind: "always" (tflspec, rtfreporter and tflplanner
# only) or "third-party" (the output reads cards' or cardx's installed
# formals or functions: the test is skipped when that version is not the one
# recorded in fixtures/contract/versions.csv).

contract_fixture <- function(name) test_path("fixtures", "contract", paste0(name, ".rds"))

# skip when an installed version is not the one the fixtures were made with
contract_skip_other_versions <- function(pkgs) {
  v <- utils::read.csv(test_path("fixtures", "contract", "versions.csv"),
                       stringsAsFactors = FALSE)
  rec <- stats::setNames(as.character(v$version), v$package)
  for (p in pkgs) {
    was <- unname(rec[p])
    now <- contract_version(p)
    skip_if(!identical(now, was),
            sprintf("contract recorded with %s %s", p, if (is.na(was)) "(not installed)" else was))
  }
}

# today's output of an item identical to its fixture; a data frame: its
# names, column classes, row count and attributes (but row.names) first, so
# a failure says what moved
expect_contract_one <- function(was, now, info) {
  if (is.data.frame(was) && is.data.frame(now)) {
    expect_identical(names(now), names(was), info = info)
    expect_identical(lapply(now, class), lapply(was, class), info = info)
    expect_identical(nrow(now), nrow(was), info = info)
    a <- function(x) {
      at <- attributes(x)
      at[setdiff(names(at), "row.names")]
    }
    expect_identical(a(now), a(was), info = info)
  }
  expect_identical(now, was, info = info)
}

expect_contract <- function(name) {
  contract_skip_other_versions(contract_item_deps(name))
  f <- contract_fixture(name)
  expect_true(file.exists(f), info = paste(f, "is missing: run data-raw/contract/build.R"))
  was <- readRDS(f)
  now <- contract_value(name)
  # (a list of results: each element on its own, so a failure names it)
  if (is.list(was) && !is.data.frame(was) && is.list(now) && !is.null(names(was)) &&
        startsWith(name, "build_")) {
    expect_identical(names(now), names(was), info = name)
    for (k in names(was)) expect_contract_one(was[[k]], now[[k]], paste(name, k))
  }
  expect_contract_one(was, now, name)
}

# ---- 1. .schema_of(fn) ----------------------------------------------------------

test_that(".schema_of() of plan_cells, plan_sort, plan_labels and rtf_page is as recorded", {
  # always: tflspec's schema and tfl_arg_defs() for rtfreporter's functions
  for (fn in contract_fns) expect_contract(paste0("schema_of_", fn))
})

# ---- 2. spec_card_defs(fn) ------------------------------------------------------

test_that("spec_card_defs() of the four functions is as recorded", {
  # always: the schema, the dots arrangement and rtfreporter's formals (the live order)
  for (fn in contract_fns) expect_contract(paste0("card_defs_", fn))
})

# ---- 3. .ard_form_fields(call) ---------------------------------------------------

test_that(".ard_form_fields() of the two old names is as recorded", {
  # third-party (cards): the catalog's rows read the function's own formals
  expect_contract("fields_continuous")
  expect_contract("fields_categorical")
})

test_that(".ard_form_fields() of cardx::ard_categorical_ci is as recorded", {
  # third-party (cards, cardx): the catalog's rows read the function's own formals
  expect_contract("fields_ci")
})

# ---- 4. .ard_args_build(values, fields) ----------------------------------------------

test_that(".ard_args_build() of the old names' fields is as recorded", {
  # third-party (cards): the fields come from the function's formals
  expect_contract("build_continuous")
  expect_contract("build_categorical")
})

test_that(".ard_args_build() of cardx::ard_categorical_ci's fields is as recorded", {
  # third-party (cards, cardx): the fields come from the function's formals
  expect_contract("build_ci")
  expect_contract("build_ci_tested")
})

# ---- 5. .ard_fn_entries() ---------------------------------------------------------

test_that(".ard_fn_entries() of the built-in keywords and the catalog is as recorded", {
  # third-party (cards, cardx): the installed column and the functions they export
  expect_contract("fn_entries")
})

test_that(".ard_fn_entries() with an old name kept for a row is as recorded", {
  # third-party (cards, cardx): the installed column and the functions they export
  expect_contract("fn_entries_old_name")
})
