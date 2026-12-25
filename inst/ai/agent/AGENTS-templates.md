## Templates first (templates: TRUE)

The order is fixed: 1) a template; 2) the template plus added cards; 3)
embedded R only as the very last resort (*How to write a report: the
order*, above).

This study's requests were written with templates (each has the line
`<!-- templates: TRUE -->` near its top). Read `ai/templates.md` once: the templates
there are -- tflspec's and the company's -- with their arguments. Each request
names the templates likely for its reports. A template has no study variant.
To change one for a report, set an argument, or add override cards after the
template in `content` (the last one wins).
Cards before functions: when a card template or a card does what a report
needs, use it; use a template or a card of a series function (a sample_*
template, a function of the series' `R/`) only when none does. Generated code
stays readable to an R programmer when it is cards.
When one fits a report, answer that report as the template:
`template: {name: <template>, <argument>: <value>}`, the required arguments
(`population`, `param` where a template has no default for them) and the source datasets
(`from`, and `subject_from` where the template has it, also when they are the default) always and the other
arguments only when they differ from the default, and in `content` only the report's own items for what the
template does not do. When the TOC or the request names a template, use it
(a SAS template name: the template of that name, else the nearest, said under
`ai: confirm`); else the series' template that fits the report's purpose; when
none fits, write the report as a report SPEC, as the schema says
(`ai/instructions-table.md`), on the series' basic templates
(`<series>/page_standard`, `<series>/style_table` or `style_figure`; the report's own items) or the nearest one, the
page differences as override cards after the report's own items. Take a template only from the study's series
(with the series it extends): there are no others. When none fits, write the report as its own items, as above, or
ask. A default that differs from the shell is no reason that a template does not fit: write the argument. Write
the template you took and why as one `ai: confirm` item, `{where: template, item: <template>, why: <one sentence>}`.
A template or an argument `ai/templates.md` does
not list is an error: use only those it lists.
