# Requests

For the agent (AGENTS.md; its first message is `agent_prompt.md`): do the
requests it is given, in this order -- ask what is not settled, then write each
report's draft as `spec/outputs/<id>.yml`. Then check the drafts: tflplanner's
"Check" (`tfl_ai_collect_answers()`).

| request | reports | characters | outputs |
|---|---|---|---|
| T-DM | 2 | 7509 | 14.1.1, 14.1.2 |
| T-AE | 2 | 6500 | 14.3.1.2, 14.3.1.1 |
| T-LB-SUM | 1 | 5664 | 14.3.4.1 |
| T-LB-SHIFT | 1 | 7283 | 14.3.4.2 |
| L-SAE | 1 | 6277 | 16.2.7.1 |
| F-KM | 1 | 4285 | 14.2.1 |
