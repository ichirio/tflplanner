# Status (written by run.R, 2026-12-25 15:55; the defaults the drafts took: ai/defaults.md)

Messages: ai/build.log

Reports (in the answers) 8, TOC items 8: 8 have an RTF.

templates: TRUE

| request | report | answer | RTF | the first problem |
|---|---|---|---|---|
| T-DM | 14.1.1 | ok | ai/output/tfl/14.1.1.rtf |  |
| T-DM | 14.1.2 | ok | ai/output/tfl/14.1.2.rtf |  |
| T-AE | 14.3.1.2 | ok | ai/output/tfl/14.3.1.2.rtf |  |
| T-AE | 14.3.1.1 | ok | ai/output/tfl/14.3.1.1.rtf |  |
| T-LB-SUM | 14.3.4.1 | ok | built; the file holds single subjects and is not for the agent |  |
| T-LB-SHIFT | 14.3.4.2 | ok | ai/output/tfl/14.3.4.2.rtf |  |
| L-SAE | 16.2.7.1 | ok | built; the file holds single subjects and is not for the agent |  |
| F-KM | 14.2.1 | warning | built; its picture is not for the agent | figure, x_label: the time axis "Time" has no unit: write it with the data's (AVALU), "Time (Months)" |

## Next, each request

- T-DM: done: the report files are written
- T-AE: done: the report files are written
- T-LB-SUM: done: the report files are written
- T-LB-SHIFT: done: the report files are written
- L-SAE: done: the report files are written
- F-KM: done: the report files are written

## 手で設定

下の項目は下書きでは直せません。あなたが設定してください。

- 14.2.1: page, {COMPANY}: {COMPANY} prints "Sample Pharma", the series' sample value. Give the real one in the study's spec/options.yml (`tokens:`), or in the report's `tokens:`.
