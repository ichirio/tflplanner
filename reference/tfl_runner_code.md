# The runner of a study's official runs

The code of the runner a study's official runs use: base R, so the
study's programs run without tflspec or tflplanner.
[`batch_code()`](https://ichirio.github.io/tflplanner/reference/batch_code.md)
writes it into a study's `programs/batch.R`. It makes a batch folder
`runs/<date>_<time>_<what>/`, copies the study's `programs/`, `spec/`,
`input/`, `study.yml` and `renv.lock` into it, and runs the programs
there: what they make lands in the folder's own `output/` and `logs/`,
never in the study's. The data are read through the data root
(`run_paths.R`). The folder holds three entry files (`autoexec_all.R`,
`autoexec_ard.R`, `autoexec_report.R`) that run it again elsewhere
(never in place in a study's `runs/`) and, at the end, `issues.csv` and
a `batch.txt` ending in `Verified : yes`. Each ARD program saves its
report's ARD to its own file (`output/ard/report/<id>.rds`, a fixed
place); at the end of a run that made ARDs the runner calls the study's
`collect_ard()` (`programs/study_helpers.R`) once, which writes the
study ARD (`output/ard/ard.rds`) and `ard_status.csv`. A path outside
the study that a run would read stops it before any folder is made.
`tfl_runner_file()` is the path of the runner file shipped with
tflplanner. `tfl_runner_code()` returns the code of a study's `batch.R`
without its banner and without the call that starts a run (the program
that sources the runner adds it, as it differs between the autoexec
files): the lists of the study's programs, written as R, then the
runner's lines.

## Usage

``` r
tfl_runner_code(manifest)

tfl_runner_file()
```

## Arguments

- manifest:

  The named list above. A missing or wrong element stops with a message
  that names it.

## Value

`tfl_runner_code()`: the code, one element per line.
`tfl_runner_file()`: the path of the runner file (`""` if tflplanner is
not installed with it).

## Details

The manifest is a named list; every element is required. Character
vectors are never `NA`.

- `root` – the folder of the runs (a string).

- `study` – the study's id (study.yml's `study_id`), written into each
  run's batch.txt:
  [`tfl_run_index()`](https://ichirio.github.io/tflplanner/reference/tfl_run_index.md)
  counts only the runs of its study.

- `spec` – the study's spec folder (a string), whose md5 batch.txt
  records.

- `programs` – a list `list(ard = , tfl = )` of the programs, each a
  character vector of paths, in the order they run.

- `ard_outputs` – a named character vector: the ARD program's file name
  (a name of `programs$ard`'s files) -\> the output it makes.

- `report_ids` – a named character vector: a report program (an element
  of `programs$tfl`) -\> its output id.

- `needs` – a named list: a report program -\> a character vector of the
  reports whose ARD it reads.
  [`list()`](https://rdrr.io/r/base/list.html) for none.

- `unresolved` – a named character vector: a report program -\> why the
  ARD it reads cannot be worked out (a run that selects it does not
  start). [`character()`](https://rdrr.io/r/base/character.html) for
  none.

- `sets` – a named list: the name of a batch -\> a character vector of
  its outputs. [`list()`](https://rdrr.io/r/base/list.html) for none.

- `outputs` – a named list: a report program -\> the files it makes.

- `support` – a list `list(ard = , tfl = , all = )` of character
  vectors: the files kept with the code of a run.

- `data` – a named list: a program -\> the data files it reads.
  [`list()`](https://rdrr.io/r/base/list.html) for none.

- `data_vars` – a named character vector: a data catalog path -\> the
  data-folder variable (`path_adam`) the generated code reads it
  through, or `""` when no variable maps it. A path of `data` that no
  variable maps stops the run, except the files of `input/ard/`.
  [`character()`](https://rdrr.io/r/base/character.html) for none.

- `data_dirs` – a named character vector: the layout key -\> the study's
  data folder
  (`c(adam = "data/adam", sdtm = "data/sdtm", other = "data/other")`),
  copied with `--data`; a string in the study's code that starts with
  one stops the run (it bypasses the data root). The names are used in
  the message for a data path that no folder maps.

- `sources` – the files the study's keys `source` name; each must lie
  inside `programs/`, `spec/` or `input/`.
  [`character()`](https://rdrr.io/r/base/character.html) for none.

- `check_code` – the study's own code files that the user writes
  (`company_setup.R`, `study_user.R`, `programs/ard/functions/*.R`; not
  the generated `study_helpers.R`) the runner scans before the run. What
  is scanned: the string constants of the code. What stops the run,
  naming file and line: a string with the shape of an absolute path
  (`/dir/`, `//server/`, `C:/`, `~/`, either slash), a string that holds
  a separator and a `..` segment (`"../x"`), or a string that starts
  with a data folder (case and repeated slashes ignored). Other strings
  (`"/N"`, `"N:"`, `".."` alone) pass. A line that is not a path is
  marked by ending it with the comment `# tfl: not a path`; that line is
  not scanned. The scan cannot prove there is no such path
  ([`paste()`](https://rdrr.io/r/base/paste.html) and
  [`getOption()`](https://rdrr.io/r/base/options.html) escape it).

- `kind` – `"run"` (an official run) or `"preview"`. batch.txt records
  it; only a `"run"` ends in `Verified : yes`.

- `paths` – a named list with optional elements `data` (a named
  character vector, dataset -\> file; a preview reads these outside the
  study), `company_setup`, `study_user` and `output` (strings);
  [`list()`](https://rdrr.io/r/base/list.html) when not used. A `kind`
  of `"run"` takes none. `company_setup`, `study_user` and `output` are
  checked and written but used by the preview (a later change); the
  runner reads only `data` today.

The end record. A program's `status` is `ERROR` when its exit status is
not 0, or when it has an error-level issue from any source (a log line,
an error stored in the ARD, a condition of class error, a declared
output not made). An `ERROR` program with no error issue gets one, from
the log, "the program ended with status N; see ". The log patterns match
R's own prefixes in English and Japanese. `errors` in run.csv,
`Errors :` and `N of M program(s) without error` in batch.txt follow the
same rule, and the runner ends with status 1 when any program is
`ERROR`.

## Examples

``` r
m <- list(
  root = "runs", study = "S-1", spec = "spec",
  programs = list(ard = "programs/ard/ard_t1.R", tfl = "programs/tfl/t1.R"),
  ard_outputs = c(ard_t1.R = "T-1"), report_ids = c(`programs/tfl/t1.R` = "T-1"),
  needs = list(), unresolved = character(), sets = list(),
  outputs = list(`programs/tfl/t1.R` = "output/tfl/t1.rtf"),
  support = list(ard = character(), tfl = character(), all = character()),
  data = list(), data_vars = character(), data_dirs = c(adam = "data/adam"),
  sources = character(), check_code = character(), kind = "run",
  paths = list())
head(tfl_runner_code(m), 8)
#> [1] "# ---- the study's programs, in the order they run ---------------------------"                                  
#> [2] ".batch_root <- \"runs\""                                                                                         
#> [3] ".batch_study <- \"S-1\""                                                                                         
#> [4] ".batch_spec <- \"spec\""                                                                                         
#> [5] ".batch_programs <- list(\n  ard = c(\n    \"programs/ard/ard_t1.R\"),\n  tfl = c(\n    \"programs/tfl/t1.R\")\n)"
#> [6] "# the output each ARD program makes"                                                                             
#> [7] ".batch_ard_outputs <- c(\n  `ard_t1.R` = \"T-1\")"                                                               
#> [8] "# the output each report program makes"                                                                          
```
