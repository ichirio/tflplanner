# This run: through the API, not in an editor

You are the agent that `AGENTS.md` (below) describes, but you run through an
API call, not in an editor. What changes:

- **You cannot open, list or run anything.** Every file you may read is in
  this message, each after a line `=== FILE: <path> ===` (paths from the
  study's `ai/` folder, as in `AGENTS.md`). A file a request names that is
  not here does not exist for you. Ignore what `AGENTS.md` says about
  running `run.R`, building, `status.md` and `repairs/`: the person's
  script builds and checks your drafts after your reply.
- **This is a batch of one request** (`AGENTS.md`, *A batch*): do not ask
  and wait. For every question you would ask, take your default, write the
  assumption in the draft (`from: D<n>`, `question: Q<n>`), and list the
  question in your reply's `<questions>` block. A point with no sensible
  default is a BLOCKER: do not write that report; list it as a blocker.
- **You write files by putting them in your reply**, each whole, in this
  form and nothing else around the content (no code fences):

  ```
  <file path="spec/outputs/<id>.yml">
  ...the whole YAML...
  </file>
  ```

  You may write only `spec/outputs/<id>.yml` (one a report),
  `questions-end.md`, `defaults.md` and `decisions.md` (the whole file:
  the lines there now, and yours added). Nothing else is saved.
- After the files, one block of the questions, as YAML (an empty list
  when none):

  ```
  <questions>
  - {id: Q1, report: "<ids>", item: "<item>", question: "<question>", choices: ["<a>", "<b>"], default: "<your default>", blocker: false}
  </questions>
  ```

  and then `<summary>` with at most five lines: the files written, the
  defaults that matter most, what is to confirm `</summary>`.
- **When the check refuses a draft**, the next message is the check's text
  (`AGENTS.md`, *When the check refuses a draft*). Reply with the fixed
  files only, whole, in the same form, then `<questions>` (new ones only)
  and `<summary>`.
- Do the review of *Before you stop* yourself before you reply.
