# tflplanner 利用ガイド（日本語）

> この記事は、tflplanner を使い始めるための前提となる暫定版の案内です。
> 将来、英語化するか、パッケージのドキュメントへ統合して削除する可能性があります。
> tflplanner
> 自体も開発中（experimental）で、画面や関数は変わることがあります。

## tflplanner とは

tflplanner は、臨床試験の TFL（Tables, Listings, Figures）を
[rtfreporter](https://github.com/ichirio/rtfreporter) で作るための、
試験単位の管理ツール（Shiny アプリ）です。 1 試験を 1
フォルダとして扱い、入力データ・定義・プログラム・成果物・実行記録をまとめて管理します。

全体の流れは次のとおりです。

    帳票の一覧 :  画面で追加（または会社の TOC を取り込む） ⇒ 帳票ごとの定義
    ARD   :  Web GUI（ARD 定義） ⇒ （Excel：任意） ⇒ ARD 作成プログラム ⇒ 試験 ARD
             （他で作った ARD を取り込んで使うこともできる）
    表    :  試験 ARD から output_id で取得 ⇒ normalize ⇒ Rework ⇒ Table の定義 ⇒ RTF
    Listing / 図 : SDTM / ADaM ⇒ 帳票プログラム ⇒ RTF
    自分の R  : データ・内容の手順を R プログラムに ⇒ そのコードが手順を作る ⇒ 体裁は帳票の設定から ⇒ RTF
    正式実行 : autoexec_*.R ⇒ runs/<日時>_<内容>/（ログ・結果・コード）

- **ARD 作成と帳票作成は分かれています。** 担当者が違っても、また ARD
  がすべてそろう前でも、 すでに入っている帳票から表を作り始められます。
- **Excel は必須ではありません。** 定義はアプリが保持し、Excel
  は書き出し・読み込み （Excel
  で一括編集したいとき、定義をファイルとして残したいとき）のためだけにあります。
  定義は、保存のたびに試験フォルダの `spec/` へ YAML の SPEC
  として書き出されます
  （定義は帳票プログラムの中にも書き出されるので、プログラムは実行時に
  SPEC を読みません）。
- **帳票の型は 3 つです。**
  Table、Listing、Figure。どの型も、「帳票の作成」タブで手順に沿って作ります
  （1 解析データ → 2 ARD → 3 コンテンツ → 4
  ページと出力。テンプレートから作った帳票は 1 解析データ → 2
  テンプレート → 3 ページと出力）。データの手順（画面では 2
  ARD）と内容の手順（3 コンテンツ）は、 それぞれ画面（GUI）か自分の R
  プログラムかを選べます（11 章）。

### 設計の考え方

- **生成されるコードは、人が読んで仕上げるためのものです。**
  短く素直で保守しやすい、
  統計プログラマーが手で書くのに近いコードを目指しています。よくある使い方は、解析の大部分を
  アプリで組み立て、生成されたプログラムをコピーし、ツールの外で手を加えて仕上げる、という流れです。
- **よく使う解析と表の形を、少ない操作で。**
  コードを簡潔に保つため、考えられるすべての形に
  対応するよりも、よく使う解析と表のレイアウトを簡単な操作で設定できることを優先しています。
- **画面で表せないことは R コードで書きます。** 条件・派生列・引数・ARD
  の後処理などの部分的なコードや、 手順をまるごと書く R プログラム（11
  章）は、定義（SPEC）の中に R コードとして保存されます。
  生成されるプログラムは、そのコードを決まった位置に入れます（11.1
  節）。
- **全帳票に共通するものは 1 回だけ定義します。**
  ヘッダー・フッター・ページの体裁や、
  会社名・解析の種類・治験実施計画書番号などの試験情報は一か所で定義して使い回し、
  帳票ごとのプログラムにはその帳票固有の値だけが入ります。
- **流れは「画面 ⇒ 定義 ⇒ コード」です。**
  画面が定義を書き（定義を外で直すときは「書き出す → コピーを直す →
  取り込む」です）、
  コードは定義から生成されます。生成されたコードそのものをツールの中で編集することはしません。

## 1. インストール

R 4.3 以上が必要です。最初の 1 回だけ、R のコンソールで 3
つを一緒に入れます（版の番号が同じでも、古いコミットのものが残らないように）。

``` r

install.packages("remotes")
remotes::install_github("ichirio/rtfreporter", upgrade = "never")
remotes::install_github("ichirio/tflspec", upgrade = "never")
remotes::install_github("ichirio/tflplanner", dependencies = TRUE, upgrade = "never")
# 3つのバージョンと ref。3つとも、入れた ref と同じであること（"next" と出たら入れ直す）
sapply(c("rtfreporter", "tflspec", "tflplanner"), function(p) with(packageDescription(p), paste(Version, RemoteRef, substr(RemoteSha, 1, 8))))
```

GitHub
に出られない環境では、受け取ったパッケージのファイルをこの順で入れます。

``` r

install.packages(c("rtfreporter_<version>.tar.gz", "tflspec_<version>.tar.gz",
                   "tflplanner_<version>.tar.gz"), repos = NULL, type = "source")
```

### 1.1 セットアップ（対話形式）

``` r

tflplanner::setup_tflplanner()
```

引数なしで呼ぶと、コンソールで行う 3
つのことを順に聞きます。どれも、確認してから行います。

1.  ホーム（tflplanner
    が試験の保存状態を置く場所）と、新しい試験フォルダを作る場所、画面の言語
2.  tflplanner
    のプログラムが使うパッケージ（cards、cardx、dplyr、logrx、haven
    など）のうち、まだ入っていないもの
3.  ダブルクリックで起動するショートカット（[`add_shortcut()`](https://ichirio.github.io/tflplanner/reference/add_shortcut.md)）

これ以外の設定（試験フォルダの場所、言語、会社標準、サンプル試験）は、アプリの設定画面で変えられます。

### 1.2 ショートカット

[`add_shortcut()`](https://ichirio.github.io/tflplanner/reference/add_shortcut.md)
が作るもの:

| OS      | 場所                           | 中身                 |
|---------|--------------------------------|----------------------|
| Windows | デスクトップとスタートメニュー | 「tflplanner」       |
| macOS   | `~/Applications`               | `tflplanner.app`     |
| Linux   | `~/.local/share/applications`  | `tflplanner.desktop` |

「更新して起動」のショートカットは、頼んだときだけ作ります:
`add_shortcut(update = TRUE)`（Windows
は「tflplanner（更新して起動）」、macOS は
`tflplanner (update).app`、Linux は右クリックの「更新して起動」）。

- ショートカットは起動のたびに R を探します（Windows は R
  のインストーラーが書くレジストリから）。R
  を更新してもそのまま使えます。黒いコンソールの画面は出ません。
- 同じポート（デフォルト 7470、`setup_tflplanner(port = )`
  で変更）で起動済みなら、そのアプリを開きます。ブラウザを閉じると、数秒後にアプリも止まります。
- タスクバーへのピン留めはプログラムからはできない決まりです。スタートメニューの
  tflplanner
  を右クリックして「タスクバーにピン留めする」を選んでください。
- 削除は
  [`remove_shortcut()`](https://ichirio.github.io/tflplanner/reference/add_shortcut.md)
  です。

### 1.3 更新

tflplanner
は、自分自身もほかのパッケージも勝手に更新しません。更新は自分で行います。起動時に新しい版があるかを確かめて画面の上に知らせる機能は、デフォルトでオフです（設定画面でオンにできます。知らせるだけで、何もインストールしません）。

更新は、アプリを閉じてから R
で次を実行するか、ショートカット「tflplanner（更新して起動）」（`add_shortcut(update = TRUE)`
で作ったとき）で起動します。rtfreporter → tflspec → tflplanner
の順に、別の R プロセスで更新します。

``` r

tflplanner::update_tflplanner()                       # リリース版（CRAN にあれば CRAN、なければ GitHub のリリース）
tflplanner::update_tflplanner("dev")                  # 開発版（GitHub の main）
tflplanner::update_tflplanner(from = "D:/packages")   # 手元のパッケージファイルから
```

選んだ版（リリース版／開発版）は記録され、「更新して起動」も同じ版を使います。[`tflplanner_packages()`](https://ichirio.github.io/tflplanner/reference/tflplanner_packages.md)
で、入っている版と最新の版を一覧できます。

## 2. 環境設定

1.1
のセットアップを使わずに、コードで設定することもできます（スクリプトで環境を作るとき）。

### 2.1 ホームと試験フォルダの置き場所

tflplanner は、試験フォルダとは別に「ホーム」を持ちます。
ホームには、各試験の最新の保存状態（`state.json`）と保存履歴が置かれ、これがマスターです。

``` r

library(tflplanner)
setup_tflplanner(
  home     = "C:/tflplanner_home",  # ホーム（試験フォルダは C:/tflplanner_home/studies）
  language = "ja",                  # 画面の言語（デフォルトは "en"）
  sample   = TRUE                   # サンプル試験 DMY-001-SAMPLE を追加する
)
tflplanner_home()                   # ホームの場所
studies_root()                      # 新しい試験フォルダを作る場所
```

これ 1 回で、ホーム・試験フォルダの置き場所・サンプル試験がそろいます。
試験フォルダをホームとは別の場所に置くときは、`studies_root = "C:/studies"`
を足します。

ホームのデフォルトの場所は `tools::R_user_dir("tflplanner", "data")`
です。 別の場所にしたい場合は `setup_tflplanner(home = "D:/tflplanner")`
とするか、 オプション `tflplanner.home` を使います。

ホームと試験フォルダの置き方は、次の 2 つのどちらかです。

- 1.  ホームの中に試験フォルダ：`<ホーム>/studies/<試験>`（`studies_root`
      を指定しないときのデフォルト）
- 2.  別々の場所：例 `C:/tflplanner_home` と `C:/studies`

**ホームを試験フォルダの置き場所（`studies_root`）や試験フォルダの中に置くことはできません。**
試験を片付けるときに、ホームまで消してしまうおそれがあるためです。
そのような設定は
[`setup_tflplanner()`](https://ichirio.github.io/tflplanner/reference/setup_tflplanner.md)
もアプリの設定も受け付けません。
以前の版でそう置いていた場合は、アプリの試験タブに注意が出ます。
tflplanner
を閉じてホームのフォルダを移し、`setup_tflplanner(home = "<新しい場所>")`
を実行してください。

各試験の保存状態は `<ホーム>/state/<試験 ID>/` にあります（0.0.2.9200
より前は
`<ホーム>/studies/<試験 ID>/`。最初に使うときに自動で移します。移すだけで、消しません）。

試験の一覧から外す（［登録解除］、[`unregister_study()`](https://ichirio.github.io/tflplanner/reference/create_study.md)）、もう一度載せる（［既存フォルダを登録］、[`register_study()`](https://ichirio.github.io/tflplanner/reference/create_study.md)）、フォルダを開く、はアプリと
R
のどちらでもできます。登録解除しても試験フォルダは消えません。ホームに置いていた保存状態・履歴・保存前の変更は試験フォルダの
`.tflplanner/` に移り、再登録で元どおりに戻ります。tflplanner
は試験フォルダを削除しません。消したいときは、エクスプローラーなどで自分で消してください（ごみ箱に入ります）。

### 2.2 会社標準の準備

アプリが提示する選択肢や、自動で埋めるデフォルト値は、すべて
**会社標準（Excel ブック 1 冊）** から読みます。
会社ごとの標準を作り、環境構築時に 1 度取り込みます。

``` r

# 1. 組み込みのドラフトを書き出す
standards_template("company_standards.xlsx")

# 2. Excel で編集する（下の表を参照）

# 3. 取り込む（ホームの standards/ にコピーされる）
setup_tflplanner(standards = "company_standards.xlsx")

# 組み込みのドラフトに戻す
setup_tflplanner(standards = "builtin")
```

アプリの試験タブにある「設定」からも、ダウンロード・取り込み・ドラフトへの戻しができます。
ブックに含めなかったシートは、組み込みのドラフトのものが使われます。

| シート | 内容 |
|----|----|
| `settings` | 言語、新規試験の丸め方、被験者キー（USUBJID）、試験 ARD の置き場所など |
| `choices` | 表の各列のプルダウン候補 |
| `cell_presets` / `header_presets` | 表の定義で使うセル・列見出しのプリセット |
| `statistics` / `categorical_formats` | Table ビルダーの統計量と桁（d = データの小数桁数）、カテゴリの書式 |
| `ard_methods` | ARD の手法キーワード（呼ぶ関数、種類、デフォルトの引数・書式） |
| `ard_statistics` | ARD で選べる統計量のカタログ（デフォルトの書式、tflplanner が計算する関数） |
| `code_templates` | 帳票プログラムに埋め込むコードのテンプレート（後述） |
| `listing_types` | 選べる Listing の種類（現在は rtfreporter の `multiline`） |
| `toc_map` | 会社の TOC（帳票の一覧の Excel / CSV）のどの列が何か（帳票 ID・種別・タイトル・集団・脚注など）。TOC を取り込むときに自動で当てる（10 章） |
| `figure_settings` / `figure_colors` / `figure_markers` | 図の会社の体裁（`theme_tfl()`、群の色・記号）。`figure_colors` の `treatment` の行の順番が群の色の順番（1 行目が 1 番目の群）。白黒印刷向けに、`figure_settings` の `treatment_shapes` / `treatment_linetypes` で群ごとの点の形・線種も決められる（デフォルトは空欄 = 使わない） |
| `populations` / `datasets` | 新規試験が最初に持つ解析対象集団とデータカタログ |
| `default_<シート>` | 新規試験の「試験標準」（ヘッダー・フッターなど）。`{STUDY_ID}` は試験 ID に置き換わる |

会社の **独自の ARD 関数**（cards / cardx
に無い解析）は、ブックではなく、ホームの `standards/ard_functions/` に R
ファイルとして置きます（4.6 節）。

### 2.3 サンプル試験

`sample = TRUE` を付けると、試験フォルダにサンプル試験
**DMY-001-SAMPLE** をコピーします。 架空の試験 DMY-001（Placebo、Drug A
10 mg、Drug A 20 mg）を作り終えたもので、 データ・SPEC・全帳票（約
30）の結果（RTF と
ARD）が入っています。結果は作成済みで、数秒でコピーできます。
まずはこの試験で各画面を触ってみるのがおすすめです。

| 帳票 | 内容 |
|----|----|
| 14.1.x | 解析対象集団、被験者の内訳、人口統計学的特性、ベースラインの疾患特性、曝露 |
| 14.2.x | 全生存期間・無増悪生存期間の Table、Kaplan-Meier 曲線、部分集団別ハザード比の Forest plot |
| 14.3.1.x、14.3.2 | 有害事象（概要、SOC / PT 別、重篤、関連あり、中止に至ったもの、Grade 3 以上）、死亡 |
| 14.3.3.x ～ 14.3.6.x | 臨床検査値とバイタルサインの来院別の要約、シフト表、推移図、箱ひげ図 |
| 16.2.x | Listing（有害事象による投与中止、死亡、重篤な有害事象） |

ほとんどの帳票はシリーズ tflspec_v1
のテンプレートで作ってあり、テンプレートの使い方の見本になります
（14.1.1 だけはテンプレートを使わずに書いた帳票です）。 AI
連携のサンプル（同じ架空の試験 DMY-001 の元になる資料だけを持つ試験）の
8 帳票もすべて入っています。 番号の対応は、試験フォルダの `README.md`
にあります。データは AI 連携のサンプルと同じものが作られます。 帳票は
SPEC の `spec/outputs/` にあるものがすべてで、帳票を足すときは SPEC を 1
つ足します。

後から追加する場合は、[`create_sample_study()`](https://ichirio.github.io/tflplanner/reference/create_sample_study.md)
を実行するか、
アプリの試験タブの「設定」にある「サンプル試験を追加」を押します。
自分の試験 ID で練習用にコピーしたいときは、試験タブの「新規試験」で
「サンプル試験をコピー」を選びます（`create_sample_study(study_id = "MY-01")`
と同じ）。 `create_sample_study(run = FALSE)` は、結果を入れずに SPEC
とデータだけで作ります（帳票は未実行）。

サンプル試験には、ARD の作成から帳票までのすべての定義が入っています。

| どこで | 何を見るか |
|----|----|
| データ タブ | データセット（`datasets`）、解析対象集団（`populations`）、試験 ARD（作成の状態とエラー）、取り込んだ ARD |
| 帳票一覧 タブ | 帳票の一覧 |
| 帳票の作成 \> 1 解析データ | 表の解析対象集団と解析データ。Listing のデータセットと条件、Listing の Rework |
| 帳票の作成 \> 2 ARD | 帳票ごとの **解析の定義**（`analyses`）。ARD プログラム（コード）。ARD が要らない Listing では閉じています |
| 帳票の作成 \> 3 コンテンツ | 先頭に表の Rework。Table は Table ビルダーと Table の定義（列・行・セル・列見出し）、Listing は行の定義と列、Figure はプロットデザイナー。上の「GUI \| R プログラム」で R プログラムにすると、コードの欄 |
| 帳票の作成 \> 4 ページと出力 | ページ・ヘッダー・タイトル・脚注・節・説明と、1 ページ目の見本 |
| 試験フォルダの `spec/` | 上の定義の YAML の SPEC：`data.yml`、`defaults.yml`、`toc.yml`、帳票ごとの `outputs/<id>.yml` |
| 試験フォルダの `programs/` と `runs/` | 生成されたプログラムと、正式実行の実行フォルダ（ログ・結果・コード） |

### 帳票の作成の手順

「帳票の作成」タブは、選んだ帳票を手順に沿って作ります。手順の名前は、帳票の種類で変わります。

| 帳票 | 手順 |
|----|----|
| コードの帳票（Table・Listing・Figure） | 1 解析データ、2 ARD、3 コンテンツ、4 ページと出力 |
| テンプレートから作った帳票 | 1 解析データ、2 テンプレート、3 ページと出力 |

コードの帳票は、手順ごとに右側が「SPEC \| コード \| 結果」の 3
つに分かれます。

テンプレートから作った Table は、2 テンプレートの右側が次の 5
つのタブです。左から、作られる順に並びます。

テンプレート SPEC \| ARD コード \| ARD 結果 \| 帳票コード \| 帳票結果

- テンプレート SPEC は、帳票の YAML
  と、展開した内容（読み取り専用）です。
- ARD コードと ARD 結果は、その帳票の ARD を作るコードと、できた ARD
  です。ARD を作らないテンプレートでは、この 2 つは灰色で選べません。
- 帳票コードは Table のプログラム、帳票結果は Table
  の見本です。開いたとき最初に選ばれるのは帳票結果です。
- ARD が古いとき、帳票結果は最後の Table を薄くして「ARD
  が古くなっています」と出します。「仮実行」で作り直します。

Table の Rework は 3
コンテンツの先頭にあります（テンプレートの帳票にはありません）。Listing
の Rework は 1 解析データにあります。

### 2.4 起動

ふだんはショートカット（1.2）から起動します。R
から起動するときは次のとおりです。

``` r

tflplanner::launch_app()          # 別の R プロセスで起動（コンソールは空いたまま。RStudio のアドイン「Launch tflplanner」も同じ）
tflplanner::run_app()             # この R で起動（最後に開いた試験から）
tflplanner::run_app("ABC-101")    # 試験を指定して
```

## 3. 試験を作る

試験タブの「新規試験」で作成します。一覧は 1 行 1 試験で、
クリックすると右に内容を表示し、ダブルクリックで開きます。

    ABC-101/
      study.yml            試験の情報
      ABC-101.Rproj        開くと作業ディレクトリが試験フォルダになる
      data/adam/  data/sdtm/  data/other/     入力データ
      input/ard/           他で作って取り込んだ ARD（読み取り専用）と imports.csv（4.5 節）
      input/toc/           取り込んだ TOC の写しと記録（10 章）
      spec/                表・レポートの定義ブック、ARD 定義のコピー（ard_definition.json）
      programs/            batch.R、autoexec_all.R（正式実行）、study_setup.R（どのプログラムも最初に読む試験の設定）
      programs/ard/        ARD プログラム（帳票ごと）、autoexec_ard.R
      programs/ard/functions/   試験で使う独自の ARD 関数（4.6 節）
      programs/tfl/        帳票プログラム、autoexec_report.R
      output/ard/report/   作業用の ARD（帳票ごとに <id>.rds と記録 <id>.csv。まとめたファイルはありません）
      output/tfl/          作業用の RTF
      runs/                正式実行の実行フォルダ

プログラムはすべて試験フォルダを作業ディレクトリとして動き、ファイルを相対パスで参照するため、
フォルダごと移動・コピーしても動きます。

### 3.1 定義ファイルを外で直す

試験の正（もと）は、試験フォルダの
`spec/`（表・レポートの定義ブック、`ard_definition.json`、 Listing
と図の定義、`spec/figures/` の図の設計）と `study.yml` です。tflplanner
のホームにある保存状態は、
その写しと、ファイルごとの指紋（中身から計算した値）です。

**おすすめの流れ：書き出す → 写しを直す → 取り込む**

1.  試験タブの「ファイル」の **定義ファイルを書き出す** で、`spec/` と
    `study.yml` の写しを zip で受け取ります。
2.  写しの YAML
    ファイルを直します。ファイル名は変えてかまいません（中身で見分けます）。
3.  **定義ファイルを取り込む**
    で、直したファイル（`.yml`、`.json`、または zip）を選びます。
    - 取り込む前に、一時フォルダで確かめます：シート・列・値・ID
      の確認、R のコードが入るセル
      （条件、作る列、`args`、`post`、コード、図の設計のコード）がすべて
      R として読めるか、 ARD
      の定義と図の設計の確認、触れる帳票のプログラムを書いて R
      として読めるか。
    - エラーがあれば、ファイル・シート・行・列・問題を一覧にして、何も変えません。警告は見せるだけで、取り込めます。
    - 問題がなければ、違う部分（シート・帳票の一覧・図など）を並べるので、取り込む部分を選びます。
    - 取り込む前に、今のファイルを `spec/.backup/<日付>-<時刻>/`
      に残してから、試験を保存します。

**`spec/` は直接直さないことをおすすめします。**
直しても動きます（コードは外で直したファイルを検出して取り込みます）が、アプリは黙って取り込まず、確認します。

- 試験を開いたとき、`spec/` や `study.yml`
  がアプリの保存状態と違っていれば、取り込みと同じ確認画面
  （「定義ファイルがアプリの外で変更されています」）が出ます。違う部分を並べるので、取り込む部分を選びます。
  選ばなかった部分は試験のままで、そのとき今のファイルは `spec/.backup/`
  に残ります。 **試験はそのままにする**
  を選ぶと、何も取り込みません（変わったファイルも `spec/.backup/`
  に残ります）。
- 開いている間に直した場合は、保存しようとしたときに「定義ファイルが変更されています」と出ます
  （外で変わったファイルを黙って上書きしません）。**変わったファイルを読み込む（未保存の変更は残す）**
  を選ぶと、
  未保存の変更は残り、部分ごとに合わせて取り込みます。同じ部分を両方で変えていたときは、どちらを残すかを聞きます。
  **最後の保存内容でファイルを上書きする** を選ぶこともできます。
- 読めないとき（シート名の誤り、R
  として読めないセルなど）は、最後に保存した状態で開き、問題を一覧にします。
  直して読み込み直すか、**最後の保存内容でファイルを上書きする**
  を選ぶまで、保存はできません。 上書きするときは、置き換えるファイルを
  `spec/.rejected/` に残します。

**間違えたときは「バックアップから戻す」**：取り込みのたびに、その前のファイルが
`spec/.backup/` に残ります。 試験タブの「ファイル」の
**バックアップから戻す …**
で日時を選ぶと、何が変わるかを見せてから戻します （今の状態も先に
`spec/.backup/` に残すので、戻しすぎても取り消せます）。

「定義ファイルを取り込む」は、**この試験の定義**（`spec/` と
`study.yml`）を取り込む機能で、 会社標準の設定とは別です。

R からは
[`export_spec_files()`](https://ichirio.github.io/tflplanner/reference/export_spec_files.md)、[`preview_spec_import()`](https://ichirio.github.io/tflplanner/reference/export_spec_files.md)、[`import_spec_files()`](https://ichirio.github.io/tflplanner/reference/export_spec_files.md)、
[`spec_status()`](https://ichirio.github.io/tflplanner/reference/reload_from_spec.md)、[`reload_from_spec()`](https://ichirio.github.io/tflplanner/reference/reload_from_spec.md)、[`write_spec()`](https://ichirio.github.io/tflplanner/reference/reload_from_spec.md)
で同じことができます。

**データ** タブで ADaM / SDTM
のファイルを取り込み、同じタブの「データセット」（`datasets` シート）で
データカタログ（データセット名・区分・パス）を定義します。 Listing
と図もこのカタログからデータを読みます。

## 4. ARD を作る

「帳票の作成」タブの 2 ARD で、帳票ごとの解析を 1
行ずつ定義します（`analyses` シート）。 1 行 = cards / cardx の関数の 1
回の呼び出しです（変数は 1 行に複数書けます）。 2 ARD
を開くと、選んだ帳票の解析が **解析の定義** に並びます
（どの解析が、どのデータ・集団・群で、どの変数を計算するか）。行を押すと下のフォームで編集でき、
シートそのものは「詳細（シート）」に畳まれています。

| 列 | 内容 |
|----|----|
| `output_id` / `analysis_id` | どの帳票の、どの解析か（ARD の列にも入る） |
| `method` | 手法キーワード（continuous, categorical, hierarchical, mean_ci, ttest など）か、任意の `pkg::関数`（[`cards::ard_summary`](https://pharmaverse.github.io/cards/reference/ard_summary.html) など、cards / cardx の関数を一覧から選べる） |
| `parent` | まとめて実行する親の解析（4.2 節）。空欄なら単独の解析 |
| `dataset` / `population_id` / `where` | 解析データ（解析対象集団で絞り、さらに条件を付ける） |
| `by` / `variables` | 群と解析変数（複数は `|` 区切り） |
| `statistics` | 統計量（下の「解析」フォームで選べる） |
| `formats` | 統計量ごとの書式（`mean=xx.x | p=xx.x% | AGE:sd=xx.xx | p.value=pvalue`） |
| `args` / `code` | 追加の引数、custom 手法のコード |
| `post` | ARD を作った後の処理（`add_calculated_row()` で計算した行を足す、`filter_ard_hierarchical()` で 5% 以上だけ残す など） |

解析対象集団（SPEC の `populations`
シート・`population_id`、英語の画面では Population）は、 ICH E9 と CDISC
ARS でいう analysis set のことです。CDISC ARS に書き出すと、 集団は
`AnalysisSet`、解析の `population_id` は `analysisSetId` になります。

- **解析の定義** の行を押すと、下の **解析**
  フォームにその行が出ます。計算するもの（分類ごとの
  一覧から関数を選ぶ。日本語の見出しと説明つき）、データ、解析対象集団、群（列）、変数（行、関数に合う型だけ、
  ラベル付き）、部分集団、統計量と書式、関数の引数（引数ごとの欄とヒント）を編集して「解析に反映」で
  行に反映します。「新しい解析」で行を足せます。
- 統計量は、手法に合うものをカタログから選び、書式を指定できます。
  CV、SE、幾何平均・幾何 CV
  とその信頼区間、対数の平均・SD、パーセンタイル、平均の信頼区間など、
  cards にない統計量は tflplanner
  が関数をプログラムに書き込むので、データの事前加工は要りません。
- 生成される ARD の各行には、書式を適用した `stat_fmt` 列が付きます。
- 信頼区間や検定の手法（mean_ci など）では、statistics
  に書いた統計量だけを残します。
- 生成されるコードは cards
  の今の関数名（`ard_summary()`、`ard_tabulate()`、`ard_tabulate_value()`）を
  使います。対応する版は cards 0.8.0 以上・cardx 0.3.4 以上です。

保存すると、帳票ごとの ARD プログラム `programs/ard/<output_id>.R`
が書き出されます。

- **仮実行**：帳票の作成の「仮実行」ボタン 1
  つで、画面の今の内容（保存していない変更を含む）から、
  まずプレビューを作って表示し（ARD
  は、データ・定義・パッケージが前と同じ時は作り直しません）、続けて裏で、
  帳票のプログラムを同じ ARD で動かして RTF を作ります。RTF
  ができると「RTF を開く」と「ダウンロード」が使えます。
  作った物は試験の `trial/` に、帳票ごとに最新の 1
  回分だけを置きます。試験の定義とプログラムは変えず、
  実行の記録も残しません。
- **正式実行**：試験 ARD
  全体の正式実行は実行タブにあります（後述の「正式実行」を参照）。

### 4.1 コードリスト（値の順とラベル）

コードリスト（表の定義の `codelists`
シート。値・ラベル・順）は**帳票ごと**です。
帳票のプログラムは、読む列にコードリストを当てます：プログラムの先頭に
`cl_sex <- c(F = "Female", M = "Male")` と書き、 データの手順の中で
`set_levels(SEX = cl_sex)` とします。 その列はリストの順の factor
になり、値はラベルになります。 このため ARD
は表に出す文字を持ち、**データに無い値も 0 の行として入ります**（表にも
0 の行が出ます）。
**リストに無い値がデータにあると、プログラムは止まります**（列と値を示します）。

コードリストは、それを当てるデータを作る場所で編集します（画面の 1 か所
＝ 定義の 1 か所 ＝ プログラムの 1 か所）。

- 表：段 1-1 の解析データの「列定義」の ④
- Listing：データの「絞り込み」の下（行もリストの順に並びます）
- 図（プロットデザイナー）：データの手順の最後の「コードリスト」

どこでも、その列のリストの中身（値 → ラベル）が出ます。
データにあってリストに無い値は、先に警告が出ます。［リストに加える］でその帳票のリストに加えられます（会社標準には加えません）。
［編集…］で表の形で直し、［コピー…］で会社標準（標準ブックの `codelists`
シート。デフォルトは CDISC の
SEX・RACE・ETHNIC・AESEV・AESER・AEREL・AEOUT・EOSSTT）や
ほかの帳票からコピーします。ファイルから読み込むこともできます。コピーした行はその帳票のもので、元とはつながりません。

解析ごとの絞り込み（1-2
の「この解析だけの絞り込み」）は、コードリストを当てた後のデータを読みます。
コードリストのある列はラベルで書きます（例 `SEX == "Female"`）。
変数の見出しは、表の定義の `variables` シートの `label` です。
ある表でだけ 0 の行を出したくないときは、`variables` シートの
`empty_levels` を `hide` にします。
コードリストを変えると、それを使う帳票の ARD は「古い」になります。

### 4.2 まとめて実行（ard_stack）

人口統計の表のように、同じデータ・集団・条件・群の解析が並ぶときは、1
つにまとめられます。
解析のフォームの「ほかの解析とまとめる…」で、まとめられる解析を選ぶと、親の行（デフォルトの
ID は `STACK`、 method は
[`cards::ard_stack`](https://pharmaverse.github.io/cards/reference/ard_stack.html)）ができ、選んだ行がその中に入ります（`parent`
列）。 生成されるコードは手で書くのと同じ 1 回の呼び出しです。

``` r

ard <- cards::ard_stack(pop_saf,
    .by = TRT01A,
    cards::ard_summary(variables = AGE, ...),
    cards::ard_tabulate(variables = c(AGEGR1, SEX, RACE), ...),
    .total_n = TRUE)
```

- 親のフォームで、データ・集団・条件・群と、足すもの（群ごとの人数＝列見出しの
  N、全体の人数、 全体の列、欠測の件数、変数のラベル）を決めます。
- 中の解析は、**解析の定義** の ↑↓ で順を変えられます（ARD
  の順、並び順を持たない表の行の順になります）。
- この解析だけ条件や群を変えるときは「STACK
  から外す」、全部戻すときは「まとまりをほどく」。
  ほどくとき、臨床の現場で big N
  と呼ばれる、群ごとの例数（BIGN）と全体の N
  の行を作って残せます（列見出しの N に要ります）。
- ard_stack
  は群が欠測の行を数えません。群が空の被験者がいるデータでは、1
  つずつの解析と数が変わります。
- 「データから表を始める」（5
  章）は、群に欠測が無ければ、この形で作ります。
- 例：人口統計学的特性の表を、STACK
  の中に連続量（CONT）とカテゴリ（CAT）の解析を入れた 1
  つの解析で作れます。列見出しの N と全体の N も STACK
  が作るので、BIGN・TOTAL の行は要りません。

### 4.3 後処理（post）

`post` 列には、ARD を作った後に ARD のまま行う処理を書きます。
生成されるコードは `ard_*(...) |> add_calculated_row(...)` の形です。
差や比などを計算した行を足す、発現率 5% 以上の行だけ残す、などに使います
（CDISC ARS には置き場が無いので、ARS
の書き出しでは「載らないもの」に出ます）。

### 4.4 警告とエラー

cards は、1 つの解析が失敗しても止まりません（3 群のデータに 2
群の検定、など）。 その解析の統計量は ARD に入らず、文が ARD の
`warning` / `error` 列に残ります。 **解析の定義**
では、その解析の行に印が付きます。 試験全体の分は、データタブの「試験
ARD」に一覧が出ます（エラーが先、「エラーだけ」で絞れる。行をクリックするとその解析が開く）。
R では `tflspec::tfl_ard_conditions(ard)`、試験全体は
[`study_ard_conditions()`](https://ichirio.github.io/tflplanner/reference/study_ard_conditions.md)
で一覧にできます。

### 4.5 他で作った ARD を取り込む

CRO や別のプログラムで作った ARD を、試験の `input/ard/`
に取り込んで帳票に使えます。 データタブの「取り込んだ ARD」で「ARD
を取り込む…」を押し、ファイル（rds、JSON、YAML、XPT、CSV）を選びます。

- 取り込むと形と、その帳票の表が読む変数・統計量があるかを検査し、結果を記録します（`input/ard/imports.csv`）。
- 「ARD を作る」「作り直し」「プレビュー」は `output/ard/`
  にだけ書くので、取り込んだ ARD は上書きされません。
- 帳票ごとに、自分の ARD 定義から作るか、取り込んだ ARD
  を使うかを選びます（Report の `ard_source`）。
- 自作の ARD と取り込んだ ARD
  を照合できます（[`cards::compare_ard()`](https://pharmaverse.github.io/cards/reference/compare_ard.html)）。置き換え・外すも記録に残ります。

R では
[`import_ard()`](https://ichirio.github.io/tflplanner/reference/import_ard.md)、[`use_imported_ard()`](https://ichirio.github.io/tflplanner/reference/use_imported_ard.md)、[`compare_imported_ard()`](https://ichirio.github.io/tflplanner/reference/compare_imported_ard.md)、[`ard_imports()`](https://ichirio.github.io/tflplanner/reference/ard_imports.md)
です。

### 4.6 独自の ARD 関数

cards / cardx に無い解析は、自分の `ard_*()` 関数を書いて、解析の
`method` に名前を書けます。

- 会社で使い回す関数は、ホームの `standards/ard_functions/` に R
  ファイルで置きます。 試験で使うと、試験の `programs/ard/functions/`
  にコピーが入り（試験フォルダだけで動くように）、 ARD 定義の `source`
  に足されます（[`use_company_ard_function()`](https://ichirio.github.io/tflplanner/reference/use_company_ard_function.md)）。
- 作り始めは
  [`tflspec::tfl_ard_function_template()`](https://ichirio.github.io/tflspec/reference/tfl_ard_function_template.html)
  のテンプレートが便利です（統計量を足す／検定を包む／
  群ごとの自由な計算、の 3
  種類。テストのテンプレートも書けます）。ファイル先頭の roxygen の 1
  行目が見出し、 次の段落が説明になります。
- 関数は使う前に試します（[`check_company_ard_function()`](https://ichirio.github.io/tflplanner/reference/check_company_ard_function.md)
  /
  [`tflspec::tfl_check_ard_function()`](https://ichirio.github.io/tflspec/reference/tfl_check_ard_function.html)）。
  cards の ARD
  の形か、宣言した統計量（`cards::as_cards_fn(stat_names = )`）を出すかを確かめます。
- 関数のファイルの中身は ARD の fingerprint
  に入るので、関数を直すと、使っている帳票の ARD は「古い」になります。

## 5. 表（Table）を作る

最初の表は、帳票一覧タブの「追加」で Table
を選び、「データから表を始める」をオンにすると、
データ・解析対象集団・群・変数を選ぶだけで作れます。ARD
の定義（データカタログ、解析対象集団、解析）と
表の定義（列・行・変数のラベルと順・統計量）が会社標準の見た目で書かれ、ARD
をプレビューして Table ビルダーが開きます。
データタブで置いたファイルは、データカタログに自動で入ります。

表の帳票プログラムの冒頭には、会社標準のコードテンプレートが埋め込まれます。

``` r

# this report's rows of the study ARD (made by programs/ard/T-14-1-1.R)
ard <- readRDS("output/ard/report/T-14-1-1.rds")
ard <- subset(ard, output_id == "T-14-1-1",
              select = -c(output_id, analysis_id, population_id))
if (!nrow(ard)) stop("The study ARD has no rows for T-14-1-1: run programs/ard/T-14-1-1.R first.")

data <- normalize_ard(ard)
```

（上の 4 行が `code_templates` の `table_data`、最後の 1 行が
`table_process` です。）

データの加工が必要な場合は、「帳票の作成」タブの 3
コンテンツの先頭にある Rework に `mutate` などを書きます。 Rework
は、プログラムが `normalize_ard()`
を実行した後に動きます。`data`（正規化した ARD）から始め、結果を `data`
に残します。 `data` を使わない Rework はエラーで止まります。Rework
が空なら、表の plan が `ard` を正規化します。 テンプレートは
`code_templates` シートで会社ごとに変えられ、
`{OUTPUT_ID}`、`{ARD}`、`{ARD_PROGRAM}`、`{PROGRAM}`、`{STUDY_ID}`
が埋め込まれます。

表のレイアウトは次のどちらかで定義します。

- **Table
  ビルダー**：群の順序、変数と統計量、書式を画面で選び、プレビューを見ながら作成
- **Table の定義**：tflspec の表の定義（Table Spec）の各シート（tables /
  variables / codelists / cells / layout / columns / style /
  col_header）をグリッドで編集。 ARD
  から変数・値・統計量を読み取り、入力を支援します

列見出しの N は解析対象集団の N です（ARD の群ごとの人数を読みます）。

## 6. Listing を作る

「帳票の作成」タブで、Listing
の帳票に次を指定します。データセットと条件は 1 解析データ、行と列は 3
コンテンツです（「追加」で「データから一覧表を始める」を選ぶと、データと列から始められます）。

- 種類（`multiline`）、データセット（SDTM / ADaM
  のカタログから）、条件、並び順（`-` で降順）、1 ページの行数
- 列：重ねる変数（`|` 区切り）、見出し（`\n` で改行）、幅、同じ値を 1
  回だけ表示するか
- 空の幅には、保存のときにデータから決めた幅が入ります（入れた幅は変わりません）。保存後は、プログラムも列の編集もその幅を示します。
- Listing のデータを保存前に加工したいときは、1 解析データの Rework
  に書きます。

「Listing をプレビュー」で、実データで最初のページを確認できます。
テンプレートから作った Listing
は、テンプレートの内容でプレビューされ、プログラムも書かれます（`by`・`by_break`・`by_heading`
も効きます）。

## 7. Figure を作る

図は **プロットデザイナー** で作ります。テンプレート（KM
曲線、平均値の推移など）から始めるか、
空から部品（データ加工・統計量・図全体の設定・レイヤー）を足して組み立てます。
画面の操作、R や YAML での書き方は
[図の作り方（日本語）](https://ichirio.github.io/tflplanner/articles/ja-figures.md)
を見てください。

ggplot2 を自分で書きたい図は、内容の手順を R プログラムにします（11
章）。

## 8. レポートの体裁

「帳票の作成」タブの 4 ページと出力（テンプレートの帳票は 3
ページと出力）で、ページ・ヘッダー・フッター・タイトル・脚注を定義します。右に
1 ページ目の見本が出ます。 「試験標準」（output_id
空欄の行）は、自分の行を持たないすべての帳票に使われます。

## 9. 実行：プレビューと正式実行

|  | プレビュー | 正式実行 |
|----|----|----|
| 実行方法 | 各帳票の「仮実行」、RStudio でプログラムを直接実行 | `autoexec_ard.R` / `autoexec_report.R` / `autoexec_all.R`、アプリの「正式実行を開始」 |
| 結果 | 作業用の `output/` を更新 | 作業用の `output/` を更新し、実行フォルダにも格納 |
| ログ | 残さない | logrx で各プログラムのログを残す |

帳票は「帳票一覧」タブの並びの順に作られます。新しく足した帳票は、ID
の順の位置に入ります（ID の中の数を数として並べ、T-14-1-2 は T-14-1-1
の後・T-14-1-10 の前、T-14-0-1 は F-14-2-1
の前。同じなら文字の順）。一覧全体は「ID 順に並べる」で並べ替えられ、↑ ↓
で 1 つずつ動かせます（TOC から取り込んだ帳票は TOC の順のまま）。

実行タブの帳票の一覧は、帳票ごとに「作成済み／古い／エラー」を出します。
「古い」は、その帳票のプログラム（またはプログラムが読み込むファイル）が
RTF より新しいときです。
ある帳票の定義だけを直して保存したときは、その帳票だけが「古い」になります。

正式実行は実行フォルダ `runs/<日付>_<時刻>_<ard|report|all>/`
を作ります。 アプリの正式実行と
[`run_batch()`](https://ichirio.github.io/tflplanner/reference/run_batch.md)
は「ARD だけ」か「ARD、続いて帳票」のどちらかで、帳票は同じ実行で作った
ARD から作ります（前の実行の ARD は使いません）。
同じ定義でもう一度実行しても、毎回新しい実行フォルダを作ります（同じ秒に始めた実行は
`_2`、`_3` を付けます）。前の実行フォルダは自動では消しません。 ARD
は、実行で選んだ帳票だけが作られます。図の元の表、または帳票自身の ARD
が選んだ帳票に入っていないときは、実行を始めず、足りない帳票の名前を示します（アプリでは「足りない帳票を選ぶ」で選べます。手で実行したときは、ログに書いて終了します）。プログラムが読むほかの帳票の
ARD は、同じ実行に入れておいてください。

**帳票セット**は、正式実行が名前で選べる帳票の組です（Topline、Interim
Analysis、Final など）。
実行タブの「帳票セット」で、一覧の帳票にチェックを付けて名前を付けて保存します（絞り込み欄で
ID や説明を絞って
「表示中をチェック」とすると、まとめて付けられます）。名前の変更・削除もそこで行います。
どの帳票がどのセットに入っているかは、帳票一覧の「帳票セット」列に出ます（ここでは読むだけで、直すのは実行タブです）。
セットを選んで正式実行すると、その帳票だけを実行し、実行フォルダの名前にセット名が付きます。
「正式実行」はそれを実行すること、「帳票セット」はどの帳票を実行するかの選択で、別のものです。

    runs/20260927_143000_all/
      batch.txt            実行者、マシン、日時、R のバージョン、結果
      run.csv              プログラムごとの状態、エラー・警告数、時間、md5
      logs/ard/*.log       logrx のログ
      logs/tfl/*.log
      output/ard/report/   帳票ごとの ARD（<id>.rds）と記録（<id>.csv）
      output/ard/          試験 ARD（ard.rds = 実行の最後の collect_ard()、ard_status.csv）、表のデータ
      output/tfl/          RTF
      code/                実行したプログラムと定義ブック（--no-code で省略）

結果は実行フォルダごとに ZIP
でダウンロードします（帳票ごとのダウンロードはありません）。
実行タブの正式実行の一覧で、各行の「ダウンロード（ZIP）」から選びます。

- **出力**：`output/`、`logs/`、`run.csv`、`batch.txt`。すぐにダウンロードします。
- **全ファイル**：実行フォルダ全体。`zip_download_limit_mb`（設定ファイル
  `config.yml`、既定は 500 MB）以下ならすぐにダウンロードします。
  超えるときはダウンロードせず、バックグラウンドで
  `runs/<実行フォルダ名>.zip` を作り、できたら場所を通知します。

「実行フォルダを開く」は、アプリを自分の PC
で動かしているときだけ使えます。

``` r

# コマンドラインから（試験フォルダで）
# Rscript programs/autoexec_all.R              ARD、続いて帳票
# Rscript programs/ard/autoexec_ard.R          ARD だけ
# Rscript programs/tfl/autoexec_report.R       帳票だけ
# Rscript programs/autoexec_all.R --no-code    コードを含めない
# Rscript programs/tfl/autoexec_report.R T-14-1-1.R   指定したものだけ

# R から
s <- open_study("ABC-101")
run_batch(s, c("ard", "tfl"), code = TRUE)
list_batches(s)
```

logrx がインストールされていない環境では、R CMD BATCH
のログに切り替わります。

## 10. TOC から帳票の一覧を作る

会社の TOC（帳票の一覧の Excel / CSV。帳票
ID・種別・タイトル・集団・脚注など）を取り込むと、
帳票の一覧とタイトル・脚注が一度にできます。帳票一覧タブの「TOC
を取り込む…」を押し、 ファイル（xlsx・xls・csv）を選びます。

1.  **列の対応づけ**：会社標準の `toc_map` で、TOC の見出しから「帳票
    ID」「種別」「タイトル」などの列を自動で当てます。
    直せます。「この対応づけを会社標準に覚える」で次の試験からも当たります。
2.  **何が変わるか**：取り込む前に、帳票ごとに「新しい／変更あり／変更なし／TOC
    に無い」と、変わる行を見せます。 ID
    から推測した種別には印が付き、新しい帳票の種別は直せます。
3.  **取り込む**：その場で保存し、TOC のコピーと記録を `input/toc/`
    に残します。

**節（見出し）**：TOC の見出しの行（ID が無く、文字が 1
つだけの行。例「14.1 Demographics」）は、その下の帳票の節になります。
節の列（「Section」「Heading」など）があれば、そちらを使います。
節は帳票の一覧の「節」の列に入り、「帳票の作成」の左の一覧は節ごとにまとまります。節の無い帳票は、ID
の数字（T-14-1-1 → 14.1）でまとめます。
節は、帳票の追加のダイアログや、段 2
の「データ準備コード」のタブで直せます。ここで付けた節は、取り込み直しても変わりません。

**取り込み直し**（TOC が改訂されたとき）は、TOC
にある項目だけを更新します。

- 表の中身・ARD・ページの設定・ここで足した行には触りません。
- ここで手で直した行を TOC も変えていたときは、行ごとに「TOC
  の文にする」を選べます（デフォルトは今の文のまま）。
- 既にある帳票の種別は変えません（違えば知らせるだけ。ID
  から推測した種別は違いに数えません）。
- 見出しが帳票のタイトル・集団を印字する試験（`{OUTPUT_TITLE}`
  など）では、TOC の変わったタイトルも「変更あり」に出ます。
- TOC から消えた帳票は消さずに残し、そう知らせます。消すのは利用者です。

**試しに取り込む TOC**：17 帳票の TOC が 2
つ、パッケージに入っています。

``` r

system.file("extdata", "SAMPLE-01_TOC.xlsx", package = "tflplanner")
system.file("extdata", "SAMPLE-01_TOC_changed.xlsx", package = "tflplanner")
```

1 つ目は 17 帳票（見出しは 2 行目、節の見出し行、Shell
Number・Phase・Topline・Title1〜3・Population・Footnote1〜2、帳票ごとのシェルのシート）。
同じ帳票を持つ試験に取り込むと、各帳票に節が付き（Topline
の帳票セットも）、もう一度取り込むと「変更なし」です。 2 つ目は 2
行を変えたもの（T-14-1-2 のタイトル、T-14-2-1 の脚注）で、1
つ目の後に取り込むと、その 2 帳票が「変更あり」になります。

試験を「既存の試験からコピー」で作ると、TOC
の読み方（`input/toc/profile.yml`：ルールセット・ID
の作り方・シート）もコピーされます。取り込んだ TOC
とその記録はコピーされません。

## 11. 自分の R の手順

帳票の **データ** と **内容**
の手順は、それぞれ画面（GUI）で定義するか、自分の R
プログラムにするかを選べます。 手順の上の **GUI \| R プログラム** で R
プログラムにすると、その手順は定義の代わりにコードで作られます （定義の
report シートの `data_code` /
`content_code`。コードが空でなければその手順はコードです）。
ページと出力の手順は、いつも帳票の設定から作られます（タイトル・脚注・ヘッダー・ページ）。

- データの手順の R プログラムは `data`（図は `df`）を残します。表は
  `ard` だけを残してもよく、正規化はプログラムが行います。
- 内容の手順の R プログラムは `content` を残します（表の
  plan、data.frame、rtftable のページ、ggplot か
  rtfplot、またはそれらのリスト）。 図の ggplot
  は、ページで決めた大きさで描かれます（4
  ページと出力の「図の大きさ」）。
- 「試しに実行」は、保存せずに別の R
  プロセスで帳票の手前までを動かし、最初の表のページと最初の図を見せます。
  エラーがあれば、どの手順のコードの何行目かを示します。

``` r

content <- list(
  head(adsl[, c("USUBJID", "AGE")], 20),
  ggplot2::ggplot(adsl, ggplot2::aes(AGE)) + ggplot2::geom_histogram(bins = 10)
)
```

**決まり**（スイッチの横の「決まり」でも見られます）

1.  読むデータセットを登録します（データの手順のコードの上）。プログラムが最初に小文字の名前（`adsl`、`advs`）で読みます。コードの中でファイルを読みません（[`readRDS()`](https://rdrr.io/r/base/readRDS.html)、`read_xpt()`
    など）。
2.  ARD は帳票の設定で読みます: 表は ARD 定義か取り込んだ ARD、図は ARD
    の元（手順 1）。この帳票の ARD の行が `ard` です。コードの中で
    `ard.rds` を読みません。
3.  各手順は次の手順が読むもの（`data` / `df`、`content`）を残します。
4.  定義の中のコード（表や Listing の Rework、図の code
    段やコードの層）はそのまま使えます。R
    プログラムは手順全体を自分のコードにします。
5.  [`library()`](https://rdrr.io/r/base/library.html)
    は使いません。試験の setup がパッケージを読み込みます（図は
    ggplot2・patchwork・dplyr とデザインが使うもの）。ほかは `pkg::fn()`
    で呼びます。
6.  副作用はなし:
    ファイルを書かず、セッションも変えません（[`setwd()`](https://rdrr.io/r/base/getwd.html)、[`options()`](https://rdrr.io/r/base/options.html)）。帳票を書くのはプログラムです。
7.  帳票ひとつで完結します。ほかの帳票の出力を読みません。ほかの帳票の
    ARD は ARD の元で選びます。

コードは書いている間（コードの下）と「チェック」で確かめます（ルール
U01〜U05：R として読めない、登録していないデータセット、
次の手順に残すものがない、ファイルを読む・パッケージを読み込む、帳票が読まない
`ard`）。

以前の版の「ユーザーコード」の帳票（第 4
の型）は、試験を開くと移ります。ID の頭文字で表・Listing・図になり （F…
は図、L… は Listing、それ以外は表）、コードは内容の手順の R
プログラムに、読むデータは登録に、 「この帳票の ARD を使う」は ARD
の元になります。ファイルは次に保存したときにこの形で書かれます。
図の帳票に ggplot2 を手で書いていた試験も同じく、内容の手順の R
プログラムになります（RTF は同じです）。

解析の中の 1 回きりのコードは ARD の
`custom`、名前を付けて使い回す解析は独自の ARD 関数（4.6 節）、
手順をまるごと書くなら R プログラム、と使い分けます。

### 11.1 生成されたプログラムは直さない

ARD
プログラムと帳票プログラムは、定義（SPEC）から生成されます。生成されたプログラムを直接は直しません。
コードで書きたい所は、定義の中に書きます：Rework のコード、手順の R
プログラム、ARD の `custom`・`args`・`post`、 解析データ・解析対象集団の
`where`／`derive`
など。こうして書いたコードは、プログラムの決まった位置に入ります。

保存はいつも定義からプログラムを書き直します。手で修正されたプログラム（バナーのチェックサムが合わないもの）が
あれば、上書きの前にその版を `programs/.edited/`（場所と日時の名前、例
`tfl_T-14-1-1_20261006-153000.R`）に残し、
保存の通知で知らせます。直したかった点は、そのコピーを見ながら定義に移してください。

生成されたコードをひな型として使いたいときは、別の場所（試験フォルダの外など）にコピーして、そこで直します。
それはツールの外の作業です。

## 12. 多人数での作業

- 保存は部分ごとの 3
  方向マージです。その間に他の人が保存した別の部分の変更は取り込まれ、
  同じ部分を 2 人が変えた場合だけ競合として知らせます。
- 試験 ARD の状態（作成済み・定義変更あり・未作成・エラー）は
  データタブの「試験 ARD」で確認できます。
- 保存はいつも定義からプログラムを書き直します。手で修正されたプログラムは
  `programs/.edited/` にコピーを残してから書き直します（11.1 節）。

## 13. 定義をチェックする

「チェック」タブは、試験の定義全体を見て、次の 3 段階で項目を挙げます。

| 段階 | 意味 | 例 |
|----|----|----|
| エラー | このままでは使えない（プログラムが止まる・読めない） | 解析が読む列がデータにない、コードリストにないデータの値、データセットのファイルがない |
| 要確認 | 使えるが、たぶん間違い | コードリストの値がデータに一度も出てこない、群の変数を同時に解析している |
| 手で設定 | 必要なものがなく、推測もしない | タイトルがない、解析対象集団がない、図の必須項目が空欄 |

- **チェックする**：押した時にチェックを始めます。裏で帳票ごとに進み、見つかった項目を順に足します。もう一度押すと、変わった帳票だけをチェックし直します。タブを開いただけでは始めず、前回の結果と日時を表示します（その後に変更があれば、そのことも表示します）。ファイルは読みません（前回データを読んだときに覚えた、列の型・値・人数を使います）。
- **データも使ってチェックする**：データも読んでチェックします。データセットを読み、列の型・値・解析対象集団の人数などを覚えておきます。データと照らし合わせたチェック（解析が読む列がデータにあるか、コードリストの値が出てくるか
  など）はこれで行われます。2
  回目からは、ファイルか定義が変わったデータセットだけを読み直します。
- **プログラムが読むとおりに確認**：定義をプログラムと同じ方法で読み直します（帳票ごとに
  1 回読むので時間がかかります）。以前の実行タブの「定義の確認」です。
- **項目をクリック**すると、その帳票・その画面に移り、該当する表の行が黄色く光ります。
- 帳票の見出しと、左の帳票一覧（各帳票の右の「エラー / 要確認 /
  手で設定」の数）にも件数が出ます。この件数は、試験を開いたとき・編集が止まって
  2
  秒後・保存したあとに数え直します。見出しの件数をクリックすると、その帳票のその段階の項目だけを表示します。
- 図の助言のうち、1 か所の変更で直るものには「適用」ボタンがあります。
- 会社標準の settings シートの `review_off` に `A12 | C02`
  のようにルール ID
  を書くと、そのルールを全試験で止められます（止めているルールはタブに表示されます）。ルールの一覧は、帳票ごとの規則が
  [`tflspec::tfl_review_rules()`](https://ichirio.github.io/tflspec/reference/tfl_review_rules.html)、データや
  ARD の実行を見る試験全体の規則が tflplanner の `inst/review/rules.csv`
  です。

R からは `study_review(study)` で同じものが得られます（`data = "read"`
でデータも使ってチェック、`deep = TRUE`
でプログラムが読むとおりの確認）。

### 前の版から上げるとき

1.  tflplanner と tflspec を**両方まとめて**更新します（この tflplanner
    が求める tflspec の版は `DESCRIPTION` にあります）。
2.  試験を 1 つずつ開いて**保存**します。プログラムと
    `programs/study_helpers.R`
    が書き直されます（手で直したプログラムは先に `programs/.edited/`
    へコピーされます）。
3.  **チェック**タブで［チェックする］を押します。

- `set_levels()` などの 6
  つの関数（`tag_ard()`、`fmt_ard()`、`keep_stats()`、`fmt_pvalue()`、`save_ard()`）は
  tflspec から外れ、試験の `programs/study_helpers.R`
  に入りました。`tflspec::`
  を付けて呼んでいたり、[`library(tflspec)`](https://github.com/ichirio/tflspec)
  のあと `study_helpers.R`
  を読まずに呼んでいたりするプログラムは、チェックに P02
  として出ます。保存し直すか、`programs/study_helpers.R` を
  [`source()`](https://rdrr.io/r/base/source.html) してください。
- 図の YAML は前の形のまま読めます。保存すると新しい形で書かれます。
- 図のプログラムの形が変わります（データとプロットの 2
  つの部分）。描かれる図は同じです。
