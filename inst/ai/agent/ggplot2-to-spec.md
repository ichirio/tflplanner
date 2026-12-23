# From ggplot2 code to a figure SPEC

A figure draft is a SPEC (the template and its arguments, data rows if any, and
`content:` items). Write the SPEC directly when you can
see it. When you are unsure
how the shell's figure is said in the SPEC, write it first as ggplot2 code,
the way you would for a program, then convert that code to the SPEC with
the table below. The SPEC is the answer; the code is your working.

## 1. Write the code in the form that converts

Write one chain by default: the data, then the plot.

```r
df <- adlb |>
  filter(PARAMCD == "ALT", SAFFL == "Y", AVISIT %in% vis) |>
  semi_join(adsl |> filter(SAFFL == "Y"), by = "USUBJID") |>
  mutate(AVISIT = reorder(AVISIT, AVISITN))
sm <- df |> group_by(TRT01A, AVISIT) |>
  summarise(n = n(), mean = mean(AVAL), se = sd(AVAL) / sqrt(n()), .groups = "drop")
p <- ggplot(sm, aes(AVISIT, mean, colour = TRT01A, group = TRT01A)) +
  geom_line(position = position_dodge(0.3)) +
  geom_point(position = position_dodge(0.3)) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.2,
                position = position_dodge(0.3)) +
  geom_hline(yintercept = 40, linetype = "dashed") +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(x = "Visit", y = "ALT (U/L)", colour = "Treatment") +
  theme(legend.position = "bottom", axis.text.x = element_text(angle = 45, hjust = 1))
```

- One `|>` pipe a data frame, one `+` chain for the plot, in this order:
  the layers, then the scales, `labs()`, `facet_*()`, `coord_*()`,
  `theme()`.
- If one chain is too hard, cut the code into a few named chunks: the data
  (`df`), each object made from it (`sm`, `fit`, `est`), the plot (`p`), a
  panel under or beside it (the number at risk, a text column). Each chunk
  converts to its part of the SPEC.
- Use plain dplyr verbs and ggplot2 functions. A helper function, a loop,
  or `p$data <- ...` has no SPEC form.
- Keep the code in `ai/code/<output id>.R`. It is not run; it is the record
  of how you got to the SPEC.

## 2. Convert, line by line

### The data (data rows)

A figure starts from the matching template (the study's series' templates in `ai/templates.md`), so most
of this is the template's arguments (`param`, `population`, `by`, `where`),
not rows.  A figure's own data are rows in a flat `data:` list, as a
table's.  The summary and the `survfit` object are the template's own:
they are not written.

| ggplot2 / dplyr | data row key |
|---|---|
| `df <- adlb` | `from: ADLB` |
| `filter(SAFFL == "Y")` or `semi_join(adsl \|> filter(SAFFL == "Y"), by = "USUBJID")` (the analysis set) | `population: SAF` on the subjects row (`from: ADSL`), and `subjects_in:` on the records row |
| `filter(PARAMCD == "ALT")`, any other filter, a record flag (`ANL01FL == "Y"`) | `where:` |
| `semi_join(adsl \|> filter(AGE >= 65), by = "USUBJID")` (a subgroup, not the analysis set) | its own subjects row (`where: 'AGE >= 65'`), then `subjects_in:` |
| `left_join(adsl \|> select(USUBJID, TRT01A))` | `add: TRT01A` |
| a join of another dataset (`left_join(adrs ...)`) | `join:` |
| `mutate(X = ...)` | `derive:` |
| `mutate(AVISIT = reorder(AVISIT, AVISITN))`, `factor(x, levels = )` | `levels:` |
| `distinct()` / `arrange()` / `select()` | `distinct:` / `arrange:` / `keep:` |
| `group_by(...) \|> summarise(...)`, `survfit(...)`, the time unit | the template's own: not written |
| anything else | `then:` (R after the row's steps); a row made by R is `code:` with `id`, `from`, `population` only |

A row's keys, in this order: `id`, `from`, `population`, `subjects_in`,
`subjects_by`, `where`, `add`, `join`, `derive`, `keep`, `levels`,
`distinct`, `arrange`, `then`, `code`.  For example:

```yaml
data:
  - {id: adsl_sub, from: ADSL, population: SAF}
  - {id: adtte_sub, from: ADTTE, subjects_in: adsl_sub, where: 'PARAMCD == "OS"', add: TRT01A}
```

### The layers and settings

A figure on a template takes its axes, limits, legend, colours and the
curves as the template's arguments (`tfl_arg_defs(template = ...)`):
`labs(x =, y =)` is `x_label` / `y_label`, `scale_*_continuous(limits = )`
is `x_max` / `y_max`, `theme(legend.position = )` is `legend_position`.
What no argument does is a `content:` item after the template's, one
function call, its name the key:

| ggplot2 | `content:` item |
|---|---|
| `geom_hline(yintercept = 40, linetype = "dashed")` | `- geom_hline: {yintercept: 40, linetype: dashed}` (likewise `geom_vline`, `geom_point`, `geom_text` ...) |
| `annotate(...)`, `guides(...)`, a `theme()` the arguments cannot say | `- layer_code: {code: 'p <- p + annotate(...)'}`. It runs last, so its `theme()` and `labs()` have the last word |
| `scale_*()`, `theme(...)`, `coord_*()` with exact arguments | `- scale_y_continuous: {limits: [0, 100]}`; an R value is `!r` (`breaks: !r c(0.5, 1, 2)`) |

### Titles

The shell's title lines and population go to `page.titles`, not to the
plot (the report prints them above the figure).

### Rules the build holds you to

- The `args` of a `content:` item are a mapping, one key an argument. A value that
  is R (a vector, a function call) is `!r`: `breaks: !r c(0.5, 1, 2)`.

## 3. What has no SPEC form

- First try a `content:` item, or `layer_code` (`p <- p + ...`).
- A figure of two plots side by side or one under the other: use the
  template's panel arguments (`risktable`). Anything else is an
  `ai: confirm` that names what is lost.
- Never drop a shell item silently: what the SPEC does not draw goes to
  `ai: confirm` (`where`, `item`, `why`).

## 4. Say which way you went

For each figure, add one assumption:

```yaml
ai:
  assumptions:
    - {where: figure, item: route, value: direct, assumption: "the SPEC written directly"}
    # or
    - {where: figure, item: route, value: code, assumption: "ggplot2 first (ai/code/F-14-2-4.R), then converted"}
```

Then check and build the draft as usual (`instructions-figure.md`).
