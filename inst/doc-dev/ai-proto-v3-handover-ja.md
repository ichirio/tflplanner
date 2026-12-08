# AI 連携（API）試作 v3: 引き継ぎメモ（2026-12-08）

詳しい中身（コードの地図・送る形・AWS の認証の順・オプション・未決の問い）は
`inst/doc-dev/ai-connection-handover.md`（英語）にあります。このメモは v3 で変わった所と、今の状態だけです。

## ブランチ

- `proto/ai-screens-v3`。12-08 に next（81bc97cb、#1006・#1010・#1009 入り）へ rebase しました（ぶつかり無し）。
  rebase の前の head は手元のブランチ `backup/proto-v3-pre-rebase-5904c64e` に残してあります。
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

1. （済み）next への rebase。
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

## API キーを画面から入れる（12-08）

- 0「AI の設定」で API のつなぎ先（認証が API キー）を選ぶと、「API キー (keyring)」の入力欄（伏せ字）と
  「保存」「削除」、状態の行「キー: OS の鍵の保管所にあり / 環境変数にあり / 無し」が出ます。
  値も長さも画面に出しません。保存すると欄は空に戻ります。
- キーは keyring（Suggests）で OS の鍵の保管所に、サービス名 `tflplanner`・名前は key_env
  （既定 `ANTHROPIC_API_KEY`）で入れます。ファイルには書きません。送る時と「つなぎ方を試す」は、
  鍵の保管所 → 環境変数の順に読みます。「削除」は鍵の保管所の物だけ消します（環境変数は残る）。
- keyring が入っていない時は入力欄を出さず、「キーはアプリの外で環境変数に置く」と短く出します。
- 試作のライブラリ `C:/Yrepo/_work/_lib-aiproto3` に keyring 1.4.1（CRAN のバイナリ、filelock も）を入れました。
- テスト: `test-ai-key-entry.R`（偽の鍵の保管所。本物のキーと OS の保管所は使わない）。

### 本物の API に 1 回送る手順（ユーザー）

1. PowerShell で
   `powershell -ExecutionPolicy Bypass -File C:\Yrepo\_work\_aiproto3-run\start-real.ps1`
   （作業用のホームとライブラリ、モックなし、ダミー試験 DMY-001、ポート 7493。キーは読みません）
2. 「アプリを起動します: http://127.0.0.1:7493」が出たら、ブラウザーでその URL を開く。
3. AI タブ → 0「AI の設定」→ 左の一覧で「Anthropic API」を選ぶ。
4. 「API キー (keyring)」にキーを貼り付けて「保存」。状態が「キー: OS の鍵の保管所にあり」になる。
5. 「つなぎ方を試す」（短い 1 通。結果の行に ✓ と秒数・トークン数）。
6. 2「AI に依頼」で依頼を 1 つだけチェックして送る。使う量の上限は 5 USD（`app-real.R`）、
   記録は `C:/Yrepo/_work/ai-api-check/ledger-gui.csv`。
7. 終わったら、必要なら 0 の「削除」で鍵の保管所から消す。止める時は PowerShell で Ctrl+C。
