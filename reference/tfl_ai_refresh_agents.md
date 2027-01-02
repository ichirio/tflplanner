# Make the agent's instruction files again from the installed version

The instruction files in a study's `ai/` are the package's, not the
person's: `ai/AGENTS.md`, `ai/instructions-table.md` and
`ai/instructions-figure.md`, `ai/.github/copilot-instructions.md`,
`ai/CLAUDE.md` and `ai/.claude/settings.json`, `ai/agent_prompt.md` and
the know-how in `ai/knowledge/`. Do not edit them: they are made again,
whole, from the installed tflplanner and tflspec. The study folder's
`AGENTS.md`, `.github/copilot-instructions.md` and `run.R` are the
study's: written only when missing, never replaced. A study's own wishes
go in its settings (`study.yml`'s `ai:` keys,
[`tfl_ai_prepare()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_prepare.md)'s
arguments), in `ai/decisions.md`, or in the company's reference
([`tfl_ai_reference_build()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_reference_build.md)).

## Usage

``` r
tfl_ai_refresh_agents(study_dir = ".")
```

## Arguments

- study_dir:

  The study folder (default: the working directory).

## Value

The files written, invisibly, with the attributes `replaced` (the files
replaced with a different text, from the study folder) and `backup` (the
folder of their old copies; `NULL` when none changed).

## Details

This call makes those in `ai/` again from the installed version – after
a package update, or after `study.yml`'s `ai:` keys change (review,
language, ...) – with the study's settings and the inputs
[`tfl_ai_prepare()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_prepare.md)
recorded (`ai/agent_inputs.yml`; a study prepared before it was
recorded: the defaults). Each file it replaces with a different text is
first copied to `ai/.backup/<date-time>/`, at its path from the study
folder, and a message names them all – among them
`ai/.claude/settings.json`: permissions added there by hand are replaced
too, and are in the backup. The requests, the drafts (`ai/spec/`),
`ai/decisions.md`, `ai/study_facts.md`, `ai/adam_summary.md`,
`ai/templates.md`, the progress, questions and defaults and the study's
SPEC are not touched. The versions that made the files are kept in
`ai/agent_inputs.yml` (and `ai/prepare.yml`); while the installed ones
differ, tflplanner's AI tab offers "Update" (this call), and `run.R`
([`tfl_ai_run()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_run.md)),
the API's send
([`tfl_ai_api_start()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_start.md))
and making or adding requests
([`tfl_ai_prepare()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_prepare.md),
[`tfl_ai_write_requests()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_write_requests.md))
make them again first, as this call does.

## See also

[`tfl_ai_prepare()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_prepare.md)
