# The one merge of a study file's text: the lines of what changed (R/study_object.R).
# Unchanged is judged by the text of each scalar, not by what YAML makes of it.

ym_old <- c("# the file's head",
            "flag: Y   # a note",
            "number: 01",
            "ratio: 1.0",
            "empty: ~",
            "day: 2026-12-28",
            "keep: same",
            "datasets:",
            "  # the first",
            "  - dataset: ADSL",
            "    level: ADaM   # its level",
            "  - dataset: ADAE",
            "    level: ADaM")

test_that("a scalar changed in its text only is a change: Y / true, 01 / 1, 1.0 / 1, ~ / null, a date", {
  for (k in list(c("flag: Y", "flag: true"), c("flag: Y", "flag: yes"), c("number: 01", "number: 1"),
                 c("ratio: 1.0", "ratio: 1"), c("empty: ~", "empty: null"),
                 c("day: 2026-12-28", "day: '2026-12-28'"))) {
    new <- sub(k[1L], k[2L], ym_old, fixed = TRUE)
    out <- .yaml_lines_changed(new, ym_old)
    expect_true(k[2L] %in% sub("   #.*$", "", out), info = k[2L])
    expect_null(attr(out, "unmerged"))
  }
})

test_that("what did not change keeps its lines and comments; the change is the new lines only", {
  new <- sub("level: ADaM", "level: SDTM", ym_old, fixed = TRUE)
  new[12:13] <- c("  - dataset: ADAE", "    level: ADaM")
  new[11] <- "    level: SDTM"
  out <- .yaml_lines_changed(new, ym_old)
  # (the head, the flag's note, the first entry's comment above it, the second entry as it was)
  expect_true(all(c("# the file's head", "flag: Y   # a note", "  # the first", "  - dataset: ADAE", "    level: ADaM") %in% out))
  expect_true("    level: SDTM   # its level" %in% out)
})

test_that("a key taken away is gone, an entry taken away is gone, a new entry is added", {
  new <- ym_old[!ym_old %in% c("keep: same", "  - dataset: ADAE", "    level: ADaM")]
  out <- .yaml_lines_changed(new, ym_old)
  expect_false("keep: same" %in% out)
  expect_false(any(grepl("ADAE", out)))
  new2 <- c(ym_old, "  - dataset: ADLB", "    level: ADaM")
  out2 <- .yaml_lines_changed(new2, ym_old)
  expect_identical(out2, new2)
})

test_that("a new text that cannot be read stops; a merge that cannot be done says so and writes the new lines", {
  expect_error(.yaml_lines_changed(c("a: [1", "b: 2"), ym_old))
  old <- c("settings: {a: 1}", "x: 1")
  new <- c("settings: {a: 2}", "x: 1")
  out <- .yaml_lines_changed(new, old)
  expect_identical(as.character(out), new)
})

test_that("a comment at the top of the file stays at the top: spec_version put in front, the first key changed or gone (toc.yml, data.yml, study.yml)", {
  top <- c("# the file's own words", "# on two lines")
  files <- list(
    toc = c(top, "outputs:", "  - id: T-1", "    kind: table"),
    data = c(top, "datasets:", "  - dataset: ADSL", "    path: data/adsl.xpt"),
    study = c(top, "settings:", "  treatment: TRT01A", "keys:", "  id: USUBJID"))
  for (n in names(files)) {
    old <- files[[n]]
    # (spec_version only being added)
    out <- .yaml_lines_changed(c("spec_version: 2", old[-(1:2)]), old)
    expect_identical(out[1:2], top, info = n)
    expect_identical(out[3L], "spec_version: 2", info = n)
    expect_identical(out[-(1:3)], old[-(1:2)], info = n)
    # (the first key changed: its comment stays where it was)
    new <- sub("T-1|ADSL|TRT01A", "X", old[-(1:2)])
    out <- .yaml_lines_changed(c("spec_version: 2", new), old)
    expect_identical(out[1:2], top, info = n)
  }
  # (the first key gone)
  expect_identical(.yaml_lines_changed("b: 2", c(top, "a: 1", "b: 2")), c(top, "b: 2"))
})

test_that("a toc.yml with no report: the last one taken away and the first one added", {
  with <- c("# the TOC", "spec_version: 3", "outputs:", "  - id: T-1", "    kind: table   # note")
  none <- c("spec_version: 3", "outputs: []")
  out <- .yaml_lines_changed(none, with)
  # (the comment above the first key, which is the same, stays)
  expect_identical(as.character(out), c("# the TOC", none))
  expect_identical(.yaml_norm(.yaml_strict(out)), .yaml_norm(.yaml_strict(none)))
  back <- .yaml_lines_changed(with[-1L], none)
  expect_identical(as.character(back), with[-1L])
})

test_that("a part that does not read by itself (a quoted text's line that begins with #) is a merge that cannot be done", {
  new <- c("a: 'x # y'", "c: 2")
  out <- .yaml_lines_changed(new, c("a: \"x", "  # y\"", "c: 1"))
  expect_identical(as.character(out), new)
  expect_match(attr(out, "unmerged"), "do not read by themselves", fixed = TRUE)
})

test_that("a key new in an entry of a list is written at its place, the entry's other lines as they were", {
  old <- c("outputs:", "- id: A", "  kind: table  # mine", "  population: SAF", "- id: B", "  kind: listing")
  new <- c("outputs:", "- id: A", "  kind: table", "  section: '14.1'", "  population: SAF", "- id: B", "  kind: listing")
  expect_identical(.yaml_lines_changed(new, old), append(old, "  section: '14.1'", 3L), ignore_attr = TRUE)
})
