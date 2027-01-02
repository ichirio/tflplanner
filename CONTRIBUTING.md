# Contributing to tflplanner

Thanks for taking the time to contribute! Issues and pull requests are
welcome at <https://github.com/ichirio/tflplanner>.

By participating in this project you agree to abide by its [Code of
Conduct](https://ichirio.github.io/tflplanner/CODE_OF_CONDUCT.md).

## How to contribute

1.  Open or comment on an
    [issue](https://github.com/ichirio/tflplanner/issues) to report a
    bug or propose a change (the issue forms guide you: *Bug report* /
    *Feature request*).
2.  For anything non-trivial, agree the approach on the issue first.
3.  Fork the repository, update your fork’s `main` from upstream, create
    a topic branch, make the change with its tests, and open a pull
    request against `main`. The
    [`next`](https://rdrr.io/r/base/Control.html) branch, the
    `automerge` label and `merge-after:` lines are the maintainers’ own
    workflow; a maintainer adds any label that is needed. The steps for
    updating the fork and rebasing a topic branch are in *Git work for a
    contributor* in `AGENTS.md`.
4.  The package has three areas with owners (`.github/CODEOWNERS`, rules
    in *Areas* in `AGENTS.md`); a change in an area waits for its
    owner’s approval.
5.  Address review feedback; once CI is green and a maintainer approves,
    it is merged.

## Before you open a pull request

- `devtools::test()` passes and `devtools::check()` shows no errors or
  warnings.

- `lintr::lint_package()` reports nothing (the configuration is
  `.lintr`).

- R source files are ASCII: write non-ASCII text as `\uXXXX` escapes.
  The app’s Japanese strings live in `inst/i18n/strings/<file>.csv` (the
  R file that shows them; `common.csv` for several).

- **Record the change in the PR description.** A PR never edits
  `NEWS.md`, `CHANGELOG.md` or `Version:`, and there is no separate memo
  file. Fill the template’s *User-visible change (for NEWS)* field
  without being asked: one or two bullets in NEWS style (what a user can
  now do, or what is fixed, named by its function or argument), or
  “none” for an internal change; then “Breaking: no”, or “Breaking: yes”
  with the migration. The maintainers write `NEWS.md` from the merged
  PRs at release. For example:

  ``` markdown
  ## User-visible change (for NEWS)

  - The AI tab's docs field adds a file at once: on Browse, on Enter, or on
    leaving the field.

  Breaking: no
  ```

  The maintainers bump the version when they tag or release.

## Sorting what tuning the AI finds

When a study’s tuning of the AI kit finds a mistake, sort the finding
before writing it anywhere:

- **A package bug** goes to the code: an issue and a fix with its test.
- **A fault of usage** – how to call a function, an argument, the SPEC’s
  form, a screen – goes to the AI manual and instructions
  (`inst/ai/tflspec-ai-user-manual.md`, `inst/ai/agent/`): fix the
  manual, never a know-how entry. The know-how holds no usage of
  rtfreporter, tflspec or tflplanner; the manuals of the installed
  versions win on it.
- **A general point** – what any statistical programmer would decide for
  that kind of report, such as how to read a SAP or what ADaM implies –
  is a candidate for the STAT know-how, `inst/ai/knowledge/` (see
  below).
- **A company’s practice** goes to that company’s reference pack
  ([`tfl_ai_reference_build()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_reference_build.md)),
  not to this package.
- **A point of one study only** is not kept.

### STAT know-how entries

A know-how entry starts as a candidate, one Markdown file a topic, kept
apart from the package: a candidate is never given to the AI. It has
these parts:

- **Status**: candidate, adopted or dropped.
- **Kind**: SAP interpretation, ADaM knowledge, or report practice.
- **Reports**: table, listing or figure, and the area if known (DM, AE,
  efficacy).
- **Situation**: the documents or instructions that call for it.
- **Decision**: how a statistical programmer would read them and build
  the report.
- **What to ask the statistician**: what it cannot settle (“none” if
  nothing).
- **Example**: a short, general example with fictional values only.
- **Basis**: the kind of document (SAP, shell, ADaM specification) and
  how it was worded, in general terms; never a copy of the original.
- **Tried**: a table of date, model, kind of study, and the result
  without and with the entry.

A candidate is adopted into `inst/ai/knowledge/`, with its line in
`index.md`, only after it has helped on several studies, and with the
maintainer’s OK in its pull request. Until an entry is adopted, the pack
is the index alone. No company information, and fictional data only
(DMY-001, SAMPLE-01).

tflplanner builds on
[rtfreporter](https://github.com/ichirio/rtfreporter); a change the
table layout needs belongs there.
