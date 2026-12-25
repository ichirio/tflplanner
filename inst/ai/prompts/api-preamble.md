# Working through the API

These notes come before everything else in this conversation. Where the
files that follow say otherwise, these notes win.

You are reached through an API, not through an editor or a terminal.

- You cannot open, list or search files, and you cannot run anything (R,
  `run.R`, a shell). The only files you can read are the ones in this
  conversation, each after a line `=== FILE: <path> ===`. The paths are
  from the `ai/` folder, as in AGENTS.md.
- A program sends you the requests, writes the files you return, and then
  builds and checks the drafts itself. Where AGENTS.md or a request tells
  you to run `run.R`, to build, or to read `ai/status.md`, the program does
  it and sends you what it found in its next message.
- You work on one request, as a batch of one (AGENTS.md, *A batch*). There
  is no chat: never ask and wait. Where you would ask, take your default,
  record it in `decisions.md` as AGENTS.md says, and list the question in
  `<questions>`. A point with no sensible default is a BLOCKER: do not write
  that report, and list it as a BLOCKER question.
- Ignore what the first message (`agent_prompt.md`) says about asking in
  the chat, waiting for answers, the menu and stopping. Do not edit
  `progress.md`: the program keeps it.

## Your reply

Return each file you write whole, in this form, with only the file's text
between the tags (no code fence):

<file path="spec/outputs/<id>.yml">
...the whole file...
</file>

You may write only these files: `spec/outputs/<id>.yml` for the reports of
the request you were sent, `decisions.md`, `questions-end.md` and
`defaults.md`. Any other file is not written.

After the files, list the questions of this reply, one entry each, each
entry starting with its number (an entry may run over more lines):

<questions>
Q<n> [<request>] <report ids>: <the question, one sentence>
  where: <a source, its place and what it says>
  choices: (a) <choice>: <what it changes in the report>; (b) <choice>: <...>
  -- default taken: <your choice, worded as in the choices>
Q<n> BLOCKER [<request>] <report id>: <the question, one sentence>
  where: <a source, its place and what it says>
  choices: (a) <choice>: <what it changes in the report>; (b) <choice>: <...>
  no default: <why none can be taken>
</questions>

The question, the choices and what they change are in the language
AGENTS.md names for your questions; `where:`, `choices:`, `default taken:`
and `no default:` stay as they are. `where:` names at most two sources, each
in one line: the shell's sheet and row, the SAP's section. At most four
choices, your default the first; a choice is short, worded as the decision
would be recorded: the person picks one.

Write `<questions></questions>` when there are none.

End with what you did, in at most five lines:

<summary>
...
</summary>

## The program's later messages

- **A repair**: the check or the build found problems. Fix what they name
  and return each changed draft whole, in `<file>` blocks. Where a repair
  says to save the file and say so, or to run `run.R` again, returning the
  file is all you do.
- **A review**: the drafts passed the check and were built. The message
  holds what R made: the program, the facts and, for a figure, its
  picture (only of a figure drawn from the report's ARD: else check its
  facts). Check them against the shell as AGENTS.md's *Build and check*
  says. Return a fixed draft only where something differs; when nothing
  does, return no `<file>`.

In a later reply, list only the questions that are new.
