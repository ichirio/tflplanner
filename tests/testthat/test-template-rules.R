# The rules of the bundled templates, said in the app's language

rule_messages <- function() {
  d <- system.file("series/tflspec_v1/templates", package = "tflspec")
  unlist(lapply(sub("[.]yml$", "", list.files(d, "[.]yml$")), function(t) {
    ck <- .tflspec_fn(".tpl_def")(paste0("tflspec_v1/", t), NULL)$check
    stats::setNames(as.character(unlist(lapply(ck, `[[`, "message"))), rep(t, length(ck)))
  }))
}

test_that("every rule of the bundled templates has its Japanese, naming the fields as the screen does", {
  msg <- rule_messages()
  expect_gt(length(msg), 15L)
  asked <- unique(gsub("[{][A-Za-z_]+[}]", "%s", msg))
  # (none missing; one may stand here before tflspec has its rule)
  expect_identical(setdiff(asked, .tpl_rule_texts), character())
  for (i in seq_along(msg)) {
    m <- gsub("[{][A-Za-z_]+[}]", "TRT01A", msg[[i]])
    ja <- .error_view(m, function(x) tr(x, "ja"))
    expect_false(identical(ja, m), info = m)
    expect_identical(.error_view(m), m)
    expect_identical(grepl("TRT01A", ja), grepl("TRT01A", m), info = m)
    # each field: "<its heading>\uff08<argument>", as the card of that template has it
    prm <- .tpl_params(paste0("tflspec_v1/", names(msg)[i]))
    named <- unique(regmatches(ja, gregexpr("(?<=\uff08)[a-z][a-z_]+(?=[\uff09\u3001])", ja, perl = TRUE))[[1L]])
    expect_gt(length(named), 0L)
    # (a sample that fixes some of the arguments of the one it extends)
    if (startsWith(names(msg)[i], "sample_")) named <- intersect(named, names(prm))
    for (a in named) {
      expect_true(a %in% names(prm), info = paste(names(msg)[i], a))
      # (without the heading's own aside in brackets at its end)
      lab <- sub("\uff08[^\uff08\uff09]*\uff09$", "", .tpl_arg_short(prm[[a]], function(x) tr(x, "ja")))
      expect_true(grepl(paste0(lab, "\uff08", a), ja, fixed = TRUE), info = paste(names(msg)[i], a, lab))
    }
  }
})

test_that("a rule the app does not know is shown as it is written", {
  own <- "Our rule: give the visit, or leave the window out."
  e <- structure(class = c("tflspec_template_refused", "error", "condition"),
                 list(message = paste0("tfl_resolve_output(): ours/t_x: ", own), call = NULL,
                      template = "ours/t_x", args = "visit", text = own))
  expect_identical(.error_text(e, function(x) tr(x, "ja")), own)
})
