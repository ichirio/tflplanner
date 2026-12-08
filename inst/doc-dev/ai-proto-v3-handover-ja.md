# AI 連携（API）試作 v3: 引き継ぎメモ（2026-12-08）

詳しい中身（コードの地図・送る形・AWS の認証の順・オプション・未決の問い）は
`inst/doc-dev/ai-connection-handover.md`（英語）にあります。このメモは v3 で変わった所と、今の状態だけです。

## ブランチ

- `proto/ai-screens-v3`。土台は tflplanner#1010 の head（`s1/kit-v3-examples` 8d37874b、#1006 の上）。
  **#1010 はまだ next に入っていないので、next への rebase は残っています。**
- 元の `proto/ai-screens`（b579f576、古い next の上）はそのまま残してあります。
- 元の 10 commit を cherry-pick し、ぶつかりは DESCRIPTION だけ（Imports に curl・digest を足す。
  next で shiny・DT が Suggests に移ったので、digest は shiny 経由ではなく本当の新しい依存）。

## v3 で直したこと

- AI キットが tflplanner に移った（#1006）ので、送るループは `tfl_ai_doc_text()`・`tfl_ai_requests()`・
  `tfl_ai_collect_answers()` を tflplanner の物として呼びます（前は `tflspec::`）。
- 試作の関数 2 つが、キットの関数と同じ名前で引数が違っていたので名前を変えました:
  `.ai_kinds()` → `.ai_conn_kinds()`、`.ai_agent_files(dir, conn)` → `.ai_conn_agent_files()`。
  （そのままだと手順 1「依頼を書く」が "unused arguments" で止まった。）
- test-ai-draft を試作の画面（手順の名前 0〜4、共通の依頼の表、「AI の SPEC の下書き」、
  帳票ごとに 1 回数える状態の数）に合わせました。

## 動く物・試した物

- テスト: test-ai-* 69 ファイルを 1 つの R で（NOT_CRAN=true・CI=true、R 4.6.1）: 474 件、失敗 0、スキップ 3。
  入れた物: rtfreporter next 1c542c70、tflspec next 004b5ff0、tflplanner このブランチ。
- 画面（モックの送信、何も送らない）: 0 AI の設定（API のつなぎ先）、2 AI に依頼（送る前・送っている間・終わった時）、
  3 検査と質問、4 プレビュー。写真は `C:/Yrepo/_work/tflp-ai-proto-v3-shots/`（幅 1600）。
- ダミー試験 DMY-001 は `create_ai_sample_study(series = "tflspec_v1")` ＋ `tfl_ai_prepare()` で作り、
  シリーズのコピーがある形で読めます（依頼 7 件・帳票 8）。

## モックだけの物（本物では試していない）

- **v3 では本物の API に送っていません。** 送る部分（`R/ai_http.R`・`R/ai_api_run.R`）は v3 で変えていません
  （キットの関数の呼び先だけ）。本物で試したのは 12-04 の元のブランチ（ダミー試験・CDISC Pilot、Sonnet 5.5）。
- Amazon Bedrock は手元の偽のサーバーだけ（元のブランチと同じ）。
- 質問のチャット（「この質問について AI に聞く」）はモックだけ。

## 残っていること

1. #1010 が next に入ったら、このブランチを next に rebase する。
2. v3 の SPEC（`common:` なし、`analysis:` がリスト）で、本物の API の一通り（依頼 → 検査 → 直しの文 → 送り直し）を 1 回流す。
3. tflspec の next にもまだ AI キットの関数があり、tflspec を読み込むと tflplanner の `print.tfl_ai_*` などの
   S3 メソッドが上書きされる（"Registered S3 methods overwritten by 'tflspec'"）。tflspec 側から消す PR を待つ。
4. 画面の文の日本語の網羅（test-i18n-coverage・test-app-robust）はこのブランチでは流していない。
5. 画面の細かい所（写真で見えた物）: モックの送信では下書きのファイルを書かないので、3 の状態の行（OK 4・WARNING 4）と
   4 の一覧（not answered・下書き 0）が食い違って見える。3 の行の開く所が API でも「エージェントの仮定と要確認」。
   「送っている間」の写真は、画面の再計算中で薄く写っている。
6. 元のメモの未決の問い（プリアンブルの置き場所、ビルドの深さ、費用の守り、ストリーミングなど）はそのまま。

## 動かし方

```sh
# R 4.6.1、作業用のライブラリとホーム（ユーザーの物は使わない）
. C:/Yrepo/_work/_aiproto3-env.sh          # R_USER_*、HOME、R_LIBS（子の R にも渡る）
Rscript C:/Yrepo/_work/_aiproto3-run/setup.R   # DMY-001 とつなぎ先（キーは書かない）
TFLPLANNER_AI_MOCK=true PORT=7492 Rscript C:/Yrepo/_work/_aiproto3-run/app.R   # モック
# テスト
Rscript C:/Yrepo/_work/_aiproto3-run/tests.R "^ai-"
```

本物に送る時は、モックを外し、キーを `ANTHROPIC_API_KEY`（R を起動するプロセスの環境変数）か keyring に置きます。
`options(tflplanner.ai_ledger =, tflplanner.ai_budget_usd =)` で使った量の記録と上限を付けられます。
