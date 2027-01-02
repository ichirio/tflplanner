# 図を作る（テンプレートの帳票）

> tflplanner と tflspec
> は開発中（experimental）で、画面や関数は変わることがあります。
> 全体の使い方は「[tflplanner
> 利用ガイド（日本語）](https://ichirio.github.io/tflplanner/articles/ja-guide.md)」を見てください。

## 図の帳票

図は Table と同じ **テンプレートの帳票** です。試験フォルダの
`spec/outputs/<帳票ID>.yml` に次を書きます。

| キー | 中身 |
|----|----|
| `template:` | テンプレートの名前（`name:`）と、その引数。引数は `name:` の横に並べます |
| `data:`（任意） | 帳票自身のデータ行（`id`・`from`・`population`・`where`・`then` …）。テンプレートの行と同じ `id` の行は、その行に足す・変える |
| `content:`（任意） | 帳票自身の項目（関数呼び出し 1 つが 1 項目）。テンプレートの項目の後、描画（`rtfplot()`）の前に入る |

例：サンプル試験の無増悪生存期間（PFS）の KM 曲線を、65 歳以上で描き、6
か月に縦線を引く。

``` yaml
id: 14.2.2.9
kind: figure
label: Kaplan-Meier Plot of Progression-Free Survival, 65 Years or Over
template:
  name: tflspec_v1/f_km
  from: ADTTE
  param: PFS
  by: TRT01P
  population: FAS
  time_unit: months
  median_line: true
data:
  - id: adsl_sub          # f_km の被験者の行に条件を足す
    where: !r AGE >= 65
content:
  - geom_vline: {xintercept: 6, linetype: dotted}
```

図のテンプレートは試験のシリーズにあります（`spec/series/<シリーズ>/templates/f_*.yml`）。
引数とその手順（`step:`）、必須かどうかは、そのファイルの `params:`
に書かれています。

``` r

library(tflplanner)
# このセッションだけの一時ホーム（設定は書きません）
old <- options(tflplanner.home = NULL)
invisible(capture.output(setup_tflplanner(home = tempfile("tflplanner-home"))))
s <- suppressMessages(create_sample_study(run = FALSE))

dir <- file.path(s$path, "spec/series/tflspec_v1/templates")
tpl <- lapply(list.files(dir, "^f_.*[.]yml$", full.names = TRUE), yaml::read_yaml)
data.frame(
  name     = vapply(tpl, `[[`, "", "name"),
  label    = vapply(tpl, function(t) t$label %||% "", ""),
  required = vapply(tpl, function(t) paste(names(Filter(function(p) isTRUE(p$required), t$params)),
                                           collapse = ", "), "")
)
#>            name                                                        label
#> 1         f_box                                              Box plot over x
#> 2   f_forest_hr                        Forest plot, hazard ratio by subgroup
#> 3       f_km_fn             KM curves: function version (a sample; use f_km)
#> 4          f_km                                                    KM curves
#> 5   f_rate_plot Rate plot, percentage of subjects and risk difference by row
#> 6 f_scatter_ref Scatter plot of a subject's two values, with reference lines
#> 7       f_trend                                  Estimate with limits over x
#>                             required
#> 1 population, from, param, by, value
#> 2               param, by, ref_group
#> 3              param, population, by
#> 4              param, by, population
#> 5          population, by, ref_group
#> 6                     from, by, x, y
#> 7 population, from, param, by, value
```

テンプレートで描けない図は、帳票の内容を R
のコードにします（利用ガイドの 11 章）。

## 画面で作る

1.  「帳票の作成」の **追加** で、種類 Figure とテンプレートを選びます。
2.  帳票は 4
    つの手順で決めます。各手順の「テンプレートの引数」に、その手順の引数（テンプレートの
    `step:`）が出ます。

| 手順 | 決めるもの（f_km の例） |
|----|----|
| 1 data | 解析対象集団（`population`）、データセット（`from`）、パラメータ（`param`）、レコード・被験者の条件。帳票自身のデータ行 |
| 2 analysis | 群（`by`）、時間の単位、モデル（信頼区間など）。ARD を作るテンプレートでは、その解析 |
| 3 content | 描くもの（中央値の線、信頼帯、打ち切りの印、リスク集合数、軸、凡例）。帳票自身の項目 |
| 4 page | ページ・タイトル・脚注・図の大きさ |

右の列は「テンプレート SPEC \| ARD コード \| ARD 結果 \| 帳票コード \|
帳票結果」です。 **仮実行**
で、帳票のプログラムと同じ手順（解決した帳票の内容を、データ行が読むデータで実行）で図を描き、帳票結果に出します。
ARD を作らない帳票（既定の引数の `f_km`）では、ARD の 2
つのタブは選べません。

![帳票の作成 \> 3
content：F-14-2-3（tflspec_v1/f_km）とプレビュー](figures/fig-template.png)

帳票の作成 \> 3 content：F-14-2-3（tflspec_v1/f_km）とプレビュー

手順 3
には、引数で置く・置かないが決まる項目と、その理由（「条件を満たすときだけ置くもの」）が出ます。

## R で作る

[`add_output()`](https://ichirio.github.io/tflplanner/reference/add_output.md)
の `template` に、テンプレートの名前と引数を渡します。
`params = "minimal"`
は、必須の引数と既定値から変えた引数だけを書きます（`"full"`
はすべて。あとから
[`set_report_params()`](https://ichirio.github.io/tflplanner/reference/set_report_params.md)
で変えられます）。

``` r

s$planner <- add_output(
  s$planner, "14.2.2.9", type = "figure",
  description = "Kaplan-Meier Plot of Progression-Free Survival",
  template = list(name = "tflspec_v1/f_km", from = "ADTTE", param = "PFS",
                  by = "TRT01P", time_unit = "months", median_line = TRUE),
  population = "FAS", params = "minimal")
s <- save_study(s)
cat(readLines(file.path(s$path, "spec/outputs/14.2.2.9.yml")), sep = "\n")
#> spec_version: 3
#> id: 14.2.2.9
#> kind: figure
#> label: Kaplan-Meier Plot of Progression-Free Survival
#> template:
#>   name: tflspec_v1/f_km
#>   from: ADTTE
#>   subject_from: ADSL
#>   param: PFS
#>   by: TRT01P
#>   median_line: true
#>   population: FAS
#> content: []
```

プレビューと同じ図は、帳票を解決して（[`tflspec::tfl_resolve_output()`](https://ichirio.github.io/tflspec/reference/tfl_resolve_output.html)）、その内容を実行すると得られます（[`tflspec::tfl_content_run()`](https://ichirio.github.io/tflspec/reference/tfl_content_run.html)）。
データは、データ行が読むデータセットを小文字の名前で渡します。

``` r

p <- s$planner
o <- tflspec::tfl_resolve_output(p$spec$outputs[["14.2.2.9"]], p$spec$study)
adam <- file.path(s$path, "data/adam")
d <- list(adsl = haven::read_xpt(file.path(adam, "adsl.xpt")),
          adtte = haven::read_xpt(file.path(adam, "adtte.xpt")))
tflspec::tfl_content_run(o, d, study = p$spec$study)
```

![Plot illustrating 'Survival Probability' created with the 'ggsurvfit'
R package.](ja-figures_files/figure-html/draw-1.png)

RTF は帳票のプログラムを実行して作ります。

``` r

run_study(s, "14.2.2.9")   # output/tfl/14.2.2.9.rtf
```

## AI の答え

AI 連携（[AI
連携の流れ](https://ichirio.github.io/tflplanner/articles/ja-ai-flow.md)）では、図の答えも同じ形のテンプレートの帳票です。
`template:` に名前と引数（`name:` の横）、必要なときだけ `data:` の行と
`content:` の項目を書きます。 引数を `args:` の下に書いた答え、`data:`
を行のリストでなく対応表で書いた答え、`template:`
の無い答えは、`problems` に問題として返ります。

``` r

answer <- c(
  "```yaml",
  "tflspec_ai: {task: figure, version: 1, output_id: 14.2.2.9}",
  "template:",
  "  name: tflspec_v1/f_km",
  "  from: ADTTE",
  "  population: FAS",
  "  param: PFS",
  "  by: TRT01P",
  "  time_unit: months",
  "content:",
  "- geom_hline: {yintercept: 0.5, linetype: dashed}",
  "assumptions:",
  "- The shell draws no median line; a dashed line at 0.5 as in the SAP.",
  "```")
a <- tfl_ai_parse(answer, "figure")
str(a$report$template)
```

    #> List of 2
    #>  $ name: chr "tflspec_v1/f_km"
    #>  $ args:List of 5
    #>   ..$ from      : chr "ADTTE"
    #>   ..$ population: chr "FAS"
    #>   ..$ param     : chr "PFS"
    #>   ..$ by        : chr "TRT01P"
    #>   ..$ time_unit : chr "months"
    nrow(a$problems)
    #> [1] 0

試験の文脈（シリーズのテンプレート、データセット、解析対象集団）に対する検査は
`tfl_ai_check(a, tfl_ai_context("figure", ...))` です。
