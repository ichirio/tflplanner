# The fixed parts of the drafting prompts

`tfl_ai_prompt()` and `tfl_ai_repair_prompt()` assemble their text from
these files at call time.  Edit the wording here; the code fills the
`{{name}}` placeholders (the schema, the example, the study's context).

| file | what |
|---|---|
| `system.md` | the frame every task shares: the ground rules and the answer's shape |
| `format-yaml.md`, `format-json.md` | the rules of the answer's format (`format-yaml-table.md`: the `table` task's YAML) |
| `toc.md`, `figure.md`, `table.md` | one task each: the goal and the instructions (`<!-- system -->`), the user's message in chat mode (`<!-- chat -->`, the user attaches the documents) and in API mode (`<!-- api -->`, the documents' text is in the message) |
| `repair.md` | the turn that sends an answer's problems back |
| `again.md` | a request sent again: its present drafts, and the changes in them to keep |
| `fix.md` | a report's draft mended on the person's press: the part before the draft, the findings and the instruction |
| `talk.md` | what is left of the drafts, talked over with the person: how to reply, a part an item (`tfl_ai_talk()`) |

A change here changes the golden prompts
(`tests/testthat/_snaps/ai-prompt.md`): review it as a snapshot change.
Prompts are English; the model is asked to write its assumptions in the
user's language.
