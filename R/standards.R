# Company standards: the defaults and code lists tflplanner holds itself.
#
# Everything the app offers or fills in by itself -- the dropdowns, the
# presets, the statistics and their decimals, the ARD methods, the listing
# types, the analysis sets and data a new study starts with, the header and
# footer lines every report of a new study inherits -- comes from here.
# A company writes its own in a workbook (company_standards.xlsx, see
# standards_template()) and sets it up once (setup_tflplanner(standards =));
# without one, the built-in draft below applies.
#
# What is NOT here: what comes from the data (variables, levels, labels:
# the ARD and the source data say those) and rtfreporter's own defaults
# (which apply wherever a sheet says nothing).

.bool <- c("TRUE", "FALSE")

.df <- function(...) data.frame(..., stringsAsFactors = FALSE)

# The ARD catalogs (sheets ard_methods, ard_statistics) start from the core
# series' (tflspec_v1's part files, canon 12-12): tflspec::tfl_ard_methods(),
# tflspec::tfl_ard_statistics().

# the draft: what the app held before it read standards
# (made once a session: they are tflspec's and tflplanner's, fixed, and
# making them took seconds of every call -- a study's settings with no
# workbook of its own read them at each save, #1204)
.builtin_standards <- function() {
  if (is.null(.std_cache$builtin)) .std_cache$builtin <- .builtin_standards_make()
  .std_cache$builtin
}

.builtin_standards_make <- function() {
  ch <- function(sheet, column, values) .df(sheet = sheet, column = column,
                                            value = values)
  default <- function(sheet, ...) {
    d <- .empty_sheet(sheet)
    d$output_id <- NULL
    rows <- list(...)
    for (r in rows) {
      d[nrow(d) + 1L, ] <- NA
      for (k in names(r)) d[[k]][nrow(d)] <- r[[k]]
    }
    d
  }
  s <- list(
    # (tflspec's: the study's setup programs read them, tfl_setup_program())
    about = tflspec::tfl_builtin_standards()$about,
    settings = .df(
      key = c("language", "rounding", "font", "font_size", "subject_id",
              "listing_type", "listing_max_rows", "max_levels",
              "review_off", "ai_review_figure", "ai_review_table",
              "ai_review_listing"),
      value = c("en", "r", "", "", "USUBJID",
                "multiline", "", "30", "", "3", "2", "1"),
      note = c("the app's language: en or ja",
               "a new study's rounding, forced on its reports (spec/options.yml rounding:): r or sas; blank: tflspec's default, r",
               "the reports' font (Courier New, Arial ...); blank: rtfreporter's (Courier)",
               "the reports' font size in points (9, 10 ...); blank: rtfreporter's (9)",
               "the subject key of the ARD definition",
               "the listing type a new listing starts with",
               "the rows per page a new listing starts with (blank: as many as fit, rtfreporter's)",
               "a key with more levels gets no levels list when filled from the ARD",
               "rules the study review leaves out, | between them (A12 | C02): see tflspec::tfl_review_rules()",
               "the AI agent's review depth for figures in a new study: none, 0, 1, 2 or 3 (see the AI tab)",
               "the AI agent's review depth for tables in a new study: none, 0, 1, 2 or 3 (see the AI tab)",
               "the AI agent's review depth for listings in a new study: none, 0, 1, 2 or 3 (see the AI tab)")),
    choices = rbind(
      ch("tables", "stats", c("cells", "rows")),
      ch("tables", "value", c("stat", "stat_fmt")),
      ch("tables", "sort", c(".overall | group1 | .depth | -n | label",
                             "FALSE")),
      ch("layout", "pages_split", c("group_safe", "group_force")),
      ch("layout", "blank_where", "between_groups"),
      ch("layout", c("group_page", "group_keep", "blank_first", "blank_last",
                     "blank_counted", "stub_before")[rep(1:6, each = 2)],
         rep(.bool, 6)),
      ch("columns", c("row_title", "decimal_split", "hide")[rep(1:3, each = 2)],
         rep(.bool, 3)),
      ch("style", c("align_count_pct", "auto_width", "header_bold",
                    "header_italic", "bold", "italic",
                    "underline")[rep(1:7, each = 2)],
         rep(.bool, 7)),
      ch("style", c("header_align", "align",
                    "col_header_align")[rep(1:3, each = 3)],
         rep(c("left", "center", "right"), 3)),
      ch("col_header", "bold", .bool),
      ch("col_header", "align", c("left", "center", "right")),
      ch("col_header", "text", c("{col}", "(N={n})", "{col}\n(N={n})",
                                 "{col}\n(N={n})\nn (%)", "Characteristic",
                                 "{col1}", "{col2}", "(N={n:sum})")),
      ch("cells", "digits", c("0", "1", "2", "1,2", "0,1", "2,3")),
      ch("report", "type", c("table", "listing", "figure")),
      ch("report", c("auto_section", "auto_title", "page_header",
                     "page_footer")[rep(1:4, each = 2)], rep(.bool, 4)),
      ch("page", "orientation", c("portrait", "landscape")),
      ch("page", "paper_size", c("letter", "A4"))),
    cell_presets = rbind(
      .df(preset = "Continuous: n / Mean (SD) / Median / Min, Max",
          variable = "continuous", row = c("n", "Mean (SD)", "Median", "Min, Max"),
          template = c("{N}", "{mean} ({sd})", "{median}", "{min}, {max}"),
          digits = c("0", "1,2", "1", "0")),
      .df(preset = "Continuous: n / Mean (SD) / Median / Q1, Q3 / Min, Max",
          variable = "continuous",
          row = c("n", "Mean (SD)", "Median", "Q1, Q3", "Min, Max"),
          template = c("{N}", "{mean} ({sd})", "{median}", "{p25}, {p75}",
                       "{min}, {max}"),
          digits = c("0", "1,2", "1", "1", "0")),
      .df(preset = "Continuous: n / Mean (SD) / Median (Q1, Q3) / Min, Max",
          variable = "continuous",
          row = c("n", "Mean (SD)", "Median (Q1, Q3)", "Min, Max"),
          template = c("{N}", "{mean} ({sd})", "{median} ({p25}, {p75})",
                       "{min}, {max}"),
          digits = c("0", "1,2", "1", "0")),
      .df(preset = "Categorical: n (%)", variable = "categorical", row = NA,
          template = "{n:.0f} ({p:.1f%})", digits = NA),
      .df(preset = "Categorical: n/N (%)", variable = "categorical", row = NA,
          template = "{n:.0f}/{N:.0f} ({p:.1f%})", digits = NA),
      .df(preset = "Categorical: n", variable = "categorical", row = NA,
          template = "{n:.0f}", digits = NA)),
    header_presets = rbind(
      .df(preset = "Arm / (N=n)", line = c("1", "1", "2", "2"),
          cols = c("row_label", ".values", "row_label", ".values"),
          span = c(NA, "each", NA, "each"),
          text = c(NA, "{col}", "Characteristic", "(N={n})")),
      .df(preset = "Arm (N=n) n (%)", line = c("1", "1"),
          cols = c("row_label", ".values"), span = c(NA, "each"),
          text = c(NA, "{col}\n(N={n})\nn (%)")),
      .df(preset = "Arm (N=n) n (%), SOC / PT", line = c("1", "1", "2", "2"),
          cols = c("row_label", ".values", "row_label", ".values"),
          span = c(NA, "each", NA, NA),
          text = c(NA, "{col}\n(N={n})\nn (%)",
                   "System Organ Class\n   Preferred Term", NA))),
    # the rows the table builder offers for a continuous variable: a row is
    # its label and its template (statistics one a row, or several in one);
    # their decimals are the statistics' (default_digits)
    statistics = .df(
      key = c("n", "mean_sd", "mean", "sd", "se", "median", "q1q3", "q1", "q3",
              "median_q1q3", "min_max", "min", "max"),
      row = c("n", "Mean (SD)", "Mean", "SD", "SE", "Median", "Q1, Q3", "Q1",
              "Q3", "Median (Q1, Q3)", "Min, Max", "Min", "Max"),
      template = c("{N}", "{mean} ({sd})", "{mean}", "{sd}", "{se}", "{median}",
                   "{p25}, {p75}", "{p25}", "{p75}", "{median} ({p25}, {p75})",
                   "{min}, {max}", "{min}", "{max}"),
      note = NA_character_),
    categorical_formats = .df(
      key = c("npct", "nNpct", "n"),
      label = c("n (%)", "n/N (%)", "n"),
      template = c("{n:.0f} ({p:.<p>f%})", "{n:.0f}/{N:.0f} ({p:.<p>f%})",
                   "{n:.0f}"),
      note = c("<p> = the decimals of the percent", "", "")),
    ard_methods = tflspec::tfl_ard_methods(),
    ard_statistics = tflspec::tfl_ard_statistics(),
    figure_settings = .tflspec_fig_style()$settings,
    figure_colours = .tflspec_fig_style()$colours,
    figure_markers = .tflspec_fig_style()$markers,
    # (the core series' code_templates.yml: the report programs tflspec
    # makes write them where a report says none)
    code_templates = tflspec::tfl_builtin_standards()$code_templates,
    # a new study's programs/company_setup.R (copied when the study is made;
    # every program runs it first): one line of R a row (the core series'
    # setup_code.yml)
    setup_code = tflspec::tfl_builtin_standards()$setup_code,
    listing_types = .df(type = "multiline", label = "multiline",
                        note = "rtfreporter's listing type: / separator, gutters, a blank row per record"),
    # a TOC in the company's layout: which of its columns is what -- the
    # column names each item may have, " | " between them (case and
    # blanks do not matter); title and footnote take every one the TOC
    # has, in the TOC's order.  By rule set (blank: standard): a company
    # keeps a set a layout, the best match is picked (#299)
    toc_map = .toc_map_builtin(),
    # a TOC rule set's settings, a row a set (blank: the default)
    toc_rules = .toc_rules_builtin(),
    # the company's own words for the ARD form's function search, added to
    # tflplanner's dictionary (inst/ard_search/fn_keywords.csv, its columns):
    # an in-house name for a function (fn = cardx::ard_stats_t_test,
    # keyword = %m_ttest); none by default
    ard_fn_keywords = .df(fn = character(), lang = character(),
                          keyword = character(), rank = character(),
                          note_ja = character(), note_en = character(),
                          args = character()),
    # the analysis sets, by ICH E9's names (a report's {OUTPUT_POPULATION}
    # is its set's name when no row of the tokens sheet says one): their
    # ids and names are tflspec's table of population flags
    populations = .standard_populations(c("SAFFL", "FASFL", "PPROTFL", "ENRLFL", "RANDFL", "PKFL")),
    datasets = .df(
      dataset = c("ADSL", "ADAE", "ADLB", "ADVS", "ADEG", "ADEX", "ADCM",
                  "ADMH", "ADTTE", "ADRS", "DM", "AE", "CM", "MH", "EX",
                  "LB", "VS", "DS"),
      level = c(rep("ADaM", 10), rep("SDTM", 8)),
      path = c(paste0("data/adam/", tolower(c("ADSL", "ADAE", "ADLB", "ADVS",
                                               "ADEG", "ADEX", "ADCM", "ADMH",
                                               "ADTTE", "ADRS")), ".rds"),
               paste0("data/sdtm/", tolower(c("DM", "AE", "CM", "MH", "EX",
                                               "LB", "VS", "DS")), ".rds")),
      derive = NA_character_,
      note = NA_character_),
    # the study's header, every report's: the study's words are tokens
    # (default_tokens), a report's own ({OUTPUT_LABEL} "Table 14.1.1", its
    # title and analysis set) come from its tokens; a line whose tokens a
    # report leaves empty is not printed
    default_header = default("header",
      list(line = "1", left = "{COMPANY}", right = "{ANALYSIS_TYPE}"),
      list(line = "2", left = "PROTOCOL: {STUDY_ID}",
           right = "Page {PAGE} of {TOTAL_PAGES}"),
      list(line = "3"),
      list(line = "4", center = "{OUTPUT_LABEL}"),
      list(line = "5", center = "{OUTPUT_TITLE}"),
      list(line = "6", center = "({OUTPUT_POPULATION})")),
    default_footer = default("footer",
      list(line = "99", left = "{PROGRAM_FULL}       Generated on: {DATETIME}")),
    default_cells = default("cells",
      list(template = "{n:.0f} ({p:.1f%})", note = "every categorical cell")),
    # the company's code lists, copied into a study (company -> study -> report)
    codelists = .builtin_codelists(),
    default_layout = default("layout",
      list(blank_where = "between_groups", blank_first = "TRUE",
           blank_last = "TRUE", blank_counted = "TRUE",
           stub_name = "row_label", stub_before = "TRUE")),
    default_columns = default("columns",
      list(column = "row_label", rel_width = "40"),
      list(column = ".values", rel_width = "18")),
    default_style = default("style", list(align_count_pct = "TRUE")),
    default_col_header = default("col_header",
      list(line = "1", cols = "row_label"),
      list(line = "1", cols = ".values", span = "each", text = "{col}"),
      list(line = "2", cols = "row_label", text = "Characteristic"),
      list(line = "2", cols = ".values", span = "each", text = "(N={n})")),
    # no program: the report's program says its own file name ({PROGRAM}),
    # and the report's ID is rtfreporter's last resort (program_fallback)
    default_report = default("report",
      list(type = "table", file = "{output_id}.rtf")),
    default_page = default("page"),
    default_titles = default("titles"),
    default_footnotes = default("footnotes"),
    # each statistic's decimals, the same for every analysis variable (a
    # table may change them, and give a variable its own)
    default_digits = default("digits",
      list(statistic = "N", digits = "0"),
      list(statistic = "mean", digits = "1"),
      list(statistic = "sd", digits = "2"),
      list(statistic = "se", digits = "2"),
      list(statistic = "median", digits = "1"),
      list(statistic = "p25", digits = "1"),
      list(statistic = "p75", digits = "1"),
      list(statistic = "min", digits = "0"),
      list(statistic = "max", digits = "0")),
    # the study's words in every report's header, set once (the study tab)
    default_tokens = default("tokens",
      list(name = "COMPANY", value = "Company"),
      list(name = "ANALYSIS_TYPE", value = "Final Analysis")))
  s
}

# The analysis sets of these population flags, as the populations sheet
# writes them (tflspec::.population_flags(): the set id and its name)
.standard_populations <- function(flags) {
  pf <- tflspec::.population_flags()
  i <- match(flags, pf$flag)
  .df(population_id = pf$set_id[i], dataset = tflspec::.subject_data(),
      where = sprintf("%s == \"Y\"", flags), derive = NA_character_, note = pf$label[i])
}

# The built-in TOC rule sets: `standard` (today's layout, one report a
# row) and `two-phase` (a phase column, a Topline flag, SAP numbers, shell
# sheets named by the output number)
.toc_map_builtin <- function() {
  std_items <- c("output_id", "type", "title", "population", "footnote",
                 "program", "file", "note", "section", "datasets", "label")
  std_cols <- c("Output ID | Output | Output No. | No. | Number | TLF ID | TFL ID | ID",
                "Type | Kind | Output Type",
                "Title | Title 1 | Title 2 | Title 3 | Title 4",
                "Population | Analysis Set | Analysis Population",
                "Footnote | Footnotes | Footnote 1 | Footnote 2 | Footnote 3",
                "Program | Program Name",
                "File | Output File | File Name",
                "Note | Notes | Comment | Comments",
                "Section | Heading | Section Heading",
                "Datasets | Dataset | Data | Source Data | Input Data | ADaM",
                "Label | Output Label | Display ID | Table Number")
  two_items <- c(std_items, "phase", "topline", "sap_no", "std_shell",
                 "reference", "shell")
  two_cols <- c(
    paste("Shell Number | Output ID | Output No. | Output | TFL ID | TLF ID |",
          "No. | ID"),
    "Type | Kind | Output Type | TFL Type",
    "Title | Title1 | Title2 | Title3 | Title4 | Title 1 | Title 2 | Title 3 | Title 4",
    std_cols[4:10],
    "Label | Output Label | Display ID",
    "g- | Phase | Phases | Part",
    "Topline | Top-line | TL | Topline Flag",
    "SAP NO. | SAP No | SAP Section | SAP",
    "Standard Shell | Std Shell | Shell ID",
    "Reference | Ref. Output | Past Study",
    "Shell Sheet | Shell Name")
  .df(rule_set = c(rep("standard", length(std_items)), rep("two-phase", length(two_items))),
      item = c(std_items, two_items), columns = c(std_cols, two_cols))
}

.toc_rules_builtin <- function() {
  d <- .toc_rule_defaults
  d$id_rule <- NA_character_
  d$type_from <- NA_character_
  out <- as.data.frame(lapply(d, function(v) rep(v, 2L)), stringsAsFactors = FALSE)
  out <- cbind(.df(rule_set = c("standard", "two-phase")), out)
  out$label <- c("Standard", "Two phases")
  out$note <- c("one report a row",
                "a phase column (both = two reports), a Topline flag, SAP numbers, shell sheets")
  out
}

.standards_readme <- function() {
  .df(sheet = c("about", "settings", "choices", "cell_presets",
                "header_presets", "statistics", "categorical_formats",
                "ard_methods", "ard_statistics", "figure_settings",
                "figure_colours", "figure_markers", "code_templates",
                "setup_code", "listing_types", "toc_map", "toc_rules",
                "ard_fn_keywords",
                "populations", "datasets", "codelists",
                "default_<sheet>"),
      description = c(
        "who keeps these standards, and which version",
        "single values: the app's language, a new study's rounding, the subject key, the study ARD's place ...",
        "the values a grid column offers as a dropdown (sheet, column, value; one row per value)",
        "cell presets of the table definition: rows of the cells sheet, grouped by preset",
        "column header presets: rows of the col_header sheet, grouped by preset",
        "the rows the table builder offers for a continuous variable: row label and template (their decimals: default_digits)",
        "the categorical formats the table builder offers; <p> = the decimals of the percent",
        "the ARD methods (keywords): the function, its kind (continuous / categorical / missing / none, for statistic =), default arguments (<id> = the subject key), statistics and formats",
        "the statistics an ARD analysis may ask for: kind, label, default format of stat_fmt (xx.x, xx.x%, pvalue), and the R function of those tflplanner computes",
        "the figure style: one value per key (type blank = every figure; km / waterfall / swimmer = that type); treatment_shapes / treatment_linetypes (optional, blank = not used): the arms' point shapes and line types in order",
        "the figure palettes: a named palette colours the values it names (response: CR, PR ...); one with value blank is used in order (treatment): the order of its rows is the arms' colour order (the first row colours the first arm), so reorder the rows to reorder the colours",
        "the figure markers: event markers by label (Death, Discontinued ...) and the figures' symbols (censor, assessment)",
        "the code written where a report says none: table_data (its rows of the study ARD), table_process (normalize, rework), figure_plot, setup; {OUTPUT_ID} {ARD} {ARD_PROGRAM} {PROGRAM} {STUDY_ID} are filled in",
        "the code every program of a new study runs first, copied to its programs/company_setup.R when the study is made: one line of R a row (column code; note optional), indentation kept; {STUDY_ID} is filled in. The programs need cards, rtfreporter and tflspec attached",
        "the listing types a listing may use (rtfreporter's)",
        "a TOC in the company's layout: for each rule set (blank: standard) and item (output_id, type, title, population, footnote, program, file, note, section, datasets, label; phase, topline, sap_no, std_shell, reference, shell, number), the column names it may have, | between them; an item with no column in a TOC is skipped",
        "the TOC rule sets, a row a set (blank: the default): sheet_names and topline_sheet_names (the TOC's and the Topline sheet's names, * a wildcard), header_rows (rows scanned for the header), phase_values (both=1,2 | ph1=1 | ph2=2), phase_blank (none / all / a value), number_suffix and title_suffix (a phase's, | between), title_line (1, 2, last), topline_values, topline_batch, shell_phase_suffix (-1 | -2), id_rule (column / normalised / type_number / title; blank: the one that gives unique IDs), id_pattern ({type}.{number}, {TYPE}-{number-}), type_from (column / id / title)",
        "the company's words for the ARD form's function search, added to tflplanner's: fn (cards::ard_tabulate, cardx::ard_stats_t_test, a method keyword), lang (en / ja / sas / r), keyword, rank (1 the function for the word, 2 related, 3 near: say why in the notes), note_ja, note_en, args (the arguments the word means, which the form can start from: method = \"glm\", exponentiate = TRUE); empty by default",
        "the populations (population flags) the company may use, its own too: id, dataset, condition, label (note); a new study gets them all, and a report's set chosen (the TOC's, in the data step) makes its analysis data (adsl_<set>)",
        "the data catalog a new study starts with: ADaM and SDTM datasets and their files",
        "the company's code lists, one row a value: set (the list's name; blank: the variable), variable, value, label (what it prints as), order, under (a nested count's inner value: the value one level out it sits under), note; a report copies the ones it needs (Copy... where its data is made: the data step's column definitions, a listing's or a figure's data)",
        "the study-default rows a new study starts with, one sheet per definition sheet (default_header, default_footer, default_cells ...); {STUDY_ID} becomes the study's id"),
      ja = c(
        "\u6a19\u6e96\u306e\u7ba1\u7406\u8005\u30fb\u7248",
        "\u5358\u4e00\u306e\u5024\uff1a\u8a00\u8a9e\u3001\u65b0\u898f\u8a66\u9a13\u306e\u4e38\u3081\u65b9\u3001\u88ab\u9a13\u8005\u30ad\u30fc\u3001\u8a66\u9a13 ARD \u306e\u7f6e\u304d\u5834\u6240\u306a\u3069",
        "\u8868\u306e\u5217\u306e\u30d7\u30eb\u30c0\u30a6\u30f3\u5019\u88dc\uff08\u30b7\u30fc\u30c8\u30fb\u5217\u30fb\u5024\u30011 \u884c 1 \u5024\uff09",
        "\u8868\u306e\u5b9a\u7fa9\u306e\u30bb\u30eb\u306e\u30d7\u30ea\u30bb\u30c3\u30c8\uff08cells \u30b7\u30fc\u30c8\u306e\u884c\u3092\u30d7\u30ea\u30bb\u30c3\u30c8\u3054\u3068\u306b\uff09",
        "\u5217\u898b\u51fa\u3057\u306e\u30d7\u30ea\u30bb\u30c3\u30c8\uff08col_header \u30b7\u30fc\u30c8\u306e\u884c\u3092\u30d7\u30ea\u30bb\u30c3\u30c8\u3054\u3068\u306b\uff09",
        "\u8868\u30d3\u30eb\u30c0\u30fc\u306e\u7d71\u8a08\u91cf\u3002digits \u306e d = \u30c7\u30fc\u30bf\u306e\u5c0f\u6570\u6841\u6570",
        "\u8868\u30d3\u30eb\u30c0\u30fc\u306e\u30ab\u30c6\u30b4\u30ea\u5909\u6570\u306e\u66f8\u5f0f\u3002<p> = % \u306e\u5c0f\u6570\u6841\u6570",
        "ARD \u306e\u624b\u6cd5\u30ad\u30fc\u30ef\u30fc\u30c9\uff1a\u95a2\u6570\u3001\u7a2e\u985e\uff08statistic \u306e\u5f62\uff09\u3001\u65e2\u5b9a\u306e\u5f15\u6570\uff08<id> = \u88ab\u9a13\u8005\u30ad\u30fc\uff09\u3001\u7d71\u8a08\u91cf\u3001\u66f8\u5f0f",
        "ARD \u306e\u7d71\u8a08\u91cf\uff1a\u7a2e\u985e\u3001\u30e9\u30d9\u30eb\u3001stat_fmt \u306e\u65e2\u5b9a\u306e\u66f8\u5f0f\uff08xx.x, xx.x%, pvalue\uff09\u3001tflplanner \u304c\u8a08\u7b97\u3059\u308b\u3082\u306e\u306e R \u95a2\u6570",
        "\u56f3\u306e\u30b9\u30bf\u30a4\u30eb\uff1a\u30ad\u30fc\u3054\u3068\u306b 1 \u3064\u306e\u5024\uff08type \u7a7a\u6b04 = \u3059\u3079\u3066\u306e\u56f3\u3001km / waterfall / swimmer = \u305d\u306e\u7a2e\u985e\u3060\u3051\uff09\u3002treatment_shapes / treatment_linetypes\uff08\u4efb\u610f\u3001\u7a7a\u6b04 = \u4f7f\u308f\u306a\u3044\uff09\uff1a\u7fa4\u306e\u70b9\u306e\u5f62\u30fb\u7dda\u7a2e\u3092\u9806\u306b",
        "\u56f3\u306e\u30d1\u30ec\u30c3\u30c8\uff1a\u5024\u306e\u540d\u524d\u4ed8\u304d\uff08response\uff1aCR\u3001PR \u306a\u3069\uff09\u306f\u305d\u306e\u5024\u306e\u8272\u3001value \u7a7a\u6b04\uff08treatment\uff09\u306f\u9806\u756a\u306b\u4f7f\u3046\u3002treatment \u306e\u884c\u306e\u9806\u756a\u304c\u7fa4\u306e\u8272\u306e\u9806\u756a\uff081 \u884c\u76ee\u304c 1 \u756a\u76ee\u306e\u7fa4\uff09\u3002\u8272\u306e\u9806\u3092\u5909\u3048\u308b\u306b\u306f\u884c\u3092\u4e26\u3079\u66ff\u3048\u308b",
        "\u56f3\u306e\u8a18\u53f7\uff1a\u30e9\u30d9\u30eb\u3054\u3068\u306e\u30a4\u30d9\u30f3\u30c8\u8a18\u53f7\uff08Death\u3001Discontinued \u306a\u3069\uff09\u3068\u56f3\u306e\u8a18\u53f7\uff08censor\u3001assessment\uff09",
        "\u5e33\u7968\u304c\u4f55\u3082\u66f8\u304b\u306a\u3044\u3068\u304d\u306e\u30b3\u30fc\u30c9\uff1atable_data\uff08ARD \u304b\u3089\u306e\u53d6\u5f97\uff09\u3001table_process\uff08normalize\u30fb\u52a0\u5de5\uff09\u3001figure_plot\u3001setup",
        "\u65b0\u3057\u3044\u8a66\u9a13\u306e\u3069\u306e\u30d7\u30ed\u30b0\u30e9\u30e0\u3082\u6700\u521d\u306b\u52d5\u304b\u3059\u30b3\u30fc\u30c9\uff08\u8a66\u9a13\u4f5c\u6210\u6642\u306b programs/company_setup.R \u3078\u30b3\u30d4\u30fc\uff09\u30021 \u884c = R \u306e 1 \u884c\uff08code \u5217\u3001note \u306f\u4efb\u610f\uff09\u3002\u30a4\u30f3\u30c7\u30f3\u30c8\u306f\u4fdd\u305f\u308c\u3001{STUDY_ID} \u306f\u8a66\u9a13 ID \u306b\u7f6e\u304d\u63db\u308f\u308b\u3002cards\u3001rtfreporter\u3001tflspec \u306e library() \u304c\u5fc5\u8981",
        "Listing \u306e\u7a2e\u985e\uff08rtfreporter \u306e\u3082\u306e\uff09",
        "\u81ea\u793e\u69d8\u5f0f\u306e TOC\uff1a\u30eb\u30fc\u30eb\u30bb\u30c3\u30c8\uff08\u7a7a\u6b04\u306f standard\uff09\u3068\u9805\u76ee\uff08output_id\u3001type\u3001title\u3001population\u3001footnote\u3001program\u3001file\u3001note\u3001section\u3001datasets\u3001label\u3001phase\u3001topline\u3001sap_no\u3001std_shell\u3001reference\u3001shell\u3001number\uff09\u3054\u3068\u306e\u5217\u540d\u306e\u5019\u88dc\uff08| \u533a\u5207\u308a\uff09\u3002TOC \u306b\u5217\u306e\u306a\u3044\u9805\u76ee\u306f\u4f7f\u308f\u306a\u3044",
        "TOC \u306e\u30eb\u30fc\u30eb\u30bb\u30c3\u30c8\uff081 \u884c 1 \u30bb\u30c3\u30c8\u3001\u7a7a\u6b04\u306f\u65e2\u5b9a\u5024\uff09\uff1asheet_names \u3068 topline_sheet_names\uff08TOC \u3068 Topline \u30b7\u30fc\u30c8\u306e\u540d\u524d\u3001* \u306f\u30ef\u30a4\u30eb\u30c9\u30ab\u30fc\u30c9\uff09\u3001header_rows\uff08\u898b\u51fa\u3057\u884c\u3092\u63a2\u3059\u884c\u6570\uff09\u3001phase_values\uff08both=1,2 | ph1=1 | ph2=2\uff09\u3001phase_blank\uff08none / all / \u5024\uff09\u3001number_suffix \u3068 title_suffix\uff08\u76f8\u3054\u3068\u3001| \u533a\u5207\u308a\uff09\u3001title_line\uff081\u30012\u3001last\uff09\u3001topline_values\u3001topline_batch\u3001shell_phase_suffix\uff08-1 | -2\uff09\u3001id_rule\uff08column / normalised / type_number / title\u3001\u7a7a\u6b04\u306f ID \u304c\u4e00\u610f\u306b\u306a\u308b\u3082\u306e\uff09\u3001id_pattern\uff08{type}.{number}\u3001{TYPE}-{number-}\uff09\u3001type_from\uff08column / id / title\uff09",
        "\u4f1a\u793e\u72ec\u81ea\u306e\u8a00\u8449\uff08ARD \u753b\u9762\u306e\u95a2\u6570\u691c\u7d22\uff09\u3002tflplanner \u306e\u8f9e\u66f8\u306b\u8db3\u3059\uff1afn\uff08cards::ard_tabulate \u306a\u3069\u3001\u307e\u305f\u306f\u624b\u6cd5\u30ad\u30fc\u30ef\u30fc\u30c9\uff09\u3001lang\uff08en / ja / sas / r\uff09\u3001keyword\u3001rank\uff081 \u672c\u547d\u30fb2 \u95a2\u9023\u30fb3 \u8fd1\u3044\u3082\u306e\uff1d\u6ce8\u8a18\u306b\u7406\u7531\uff09\u3001note_ja\u3001note_en\u3001args\uff08\u305d\u306e\u8a00\u8449\u304c\u610f\u5473\u3059\u308b\u5f15\u6570\u3002\u753b\u9762\u306e\uff3b\u3053\u306e\u8a2d\u5b9a\u3067\u59cb\u3081\u308b\uff3d\u3067\u4f7f\u3046\uff09\u3002\u65e2\u5b9a\u306f\u7a7a",
        "\u4f1a\u793e\u3067\u4f7f\u3046\u53ef\u80fd\u6027\u306e\u3042\u308b\u89e3\u6790\u5bfe\u8c61\u96c6\u56e3\uff08\u96c6\u56e3\u30d5\u30e9\u30b0\u3002\u72ec\u81ea\u306e\u3082\u306e\u3082\uff09\uff1aID\u30fb\u30c7\u30fc\u30bf\u30bb\u30c3\u30c8\u30fb\u6761\u4ef6\u30fb\u30e9\u30d9\u30eb\uff08note\uff09\u3002\u65b0\u3057\u3044\u8a66\u9a13\u306b\u3059\u3079\u3066\u5199\u308a\u3001\u5e33\u7968\u306e\u96c6\u56e3\u3092\u9078\u3076\u3068\uff08TOC\u30fb\u89e3\u6790\u30c7\u30fc\u30bf\u306e\u30b9\u30c6\u30c3\u30d7\uff09\u305d\u306e\u96c6\u56e3\u306e\u89e3\u6790\u30c7\u30fc\u30bf\uff08adsl_<\u96c6\u56e3>\uff09\u304c\u4f5c\u3089\u308c\u308b",
        "\u65b0\u898f\u8a66\u9a13\u304c\u6700\u521d\u306b\u6301\u3064\u30c7\u30fc\u30bf\u30ab\u30bf\u30ed\u30b0\uff08ADaM / SDTM \u3068\u30d5\u30a1\u30a4\u30eb\uff09",
        "\u4f1a\u793e\u306e\u30b3\u30fc\u30c9\u30ea\u30b9\u30c8\uff081 \u884c 1 \u5024\uff09\uff1aset\uff08\u30ea\u30b9\u30c8\u306e\u540d\u524d\u3002\u7a7a\u6b04\u306f\u5909\u6570\u540d\uff09\u3001variable\u3001value\u3001label\uff08\u8868\u793a\uff09\u3001order\u3001note\u3002\u5e33\u7968\u306f\u8981\u308b\u3082\u306e\u3092\u5199\u3059\uff08\u89e3\u6790\u30c7\u30fc\u30bf\u306e\u30b9\u30c6\u30c3\u30d7\u306e\u5217\u5b9a\u7fa9\u3001Listing \u3084\u56f3\u306e\u30c7\u30fc\u30bf\u306e\uff3b\u5199\u3059\u2026\uff3d\uff09",
        "\u65b0\u898f\u8a66\u9a13\u306e\u300c\u8a66\u9a13\u5171\u901a\u306e\u65e2\u5b9a\u300d\u306e\u884c\u3002\u5b9a\u7fa9\u30b7\u30fc\u30c8\u3054\u3068\u306b 1 \u30b7\u30fc\u30c8\u3002{STUDY_ID} \u306f\u8a66\u9a13 ID \u306b\u7f6e\u304d\u63db\u308f\u308b"))
}

#' Company standards
#'
#' tflplanner's own defaults and code lists -- dropdowns, presets,
#' statistics and decimals, ARD methods, listing types, the analysis sets,
#' data catalog and study-default rows a new study starts with -- are a
#' company's standards.  `standards_template()` writes them to a workbook
#' to edit (the built-in draft, or the standards in use);
#' `read_standards()` reads one; [setup_tflplanner()]`(standards = )`
#' installs one in tflplanner's home, and `company_standards()` is what
#' applies: the installed workbook, else the built-in draft.
#'
#' A sheet the workbook leaves out keeps the built-in one.
#'
#' @param path A workbook.
#' @param from `"builtin"` for the draft, `"current"` for the standards in
#'   use.
#' @param home tflplanner's home.
#' @return `standards_template()`: `path`, invisibly.  `read_standards()`
#'   and `company_standards()`: a named list of data frames.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' f <- tempfile(fileext = ".xlsx")
#' standards_template(f)  # the built-in draft, to edit
#' file.exists(f)
#' options(old)
#' @export
standards_template <- function(path, from = c("builtin", "current")) {
  from <- match.arg(from)
  s <- if (from == "builtin") .builtin_standards() else company_standards()
  writexl::write_xlsx(c(list(`_README` = .standards_readme()), s), path)
  invisible(path)
}

#' @rdname standards_template
#' @export
read_standards <- function(path) .std_notes_once(.read_standards(path))

.read_standards <- function(path) {
  b <- .builtin_standards()
  have <- readxl::excel_sheets(path)
  if ("figure_colors" %in% have && !"figure_colours" %in% have) {
    stop("The standards sheet `figure_colors` is the old name of the colour table: name it `figure_colours` ",
         "(its rows have `colour`).", call. = FALSE)
  }
  # a sheet name that is not a standard (a misspelling) is said, not ignored
  unknown <- setdiff(have[!startsWith(have, "_")], names(b))
  if (length(unknown)) {
    warning("Unknown sheet(s) in the standards workbook, not used: ",
            paste(unknown, collapse = ", "), ". Known sheets: ",
            paste(names(b), collapse = ", "), ".", call. = FALSE)
  }
  out <- lapply(names(b), function(s) {
    if (!s %in% have) return(b[[s]])
    if (s == "setup_code") return(.read_setup_code(path, b[[s]]))
    # a TOC rule set's suffixes keep their blanks (" - Phase 1 Part")
    d <- .read_sheet_text(path, s, trim_ws = s != "toc_rules")
    d <- .std_old_columns(d, s)
    # a column the workbook may leave out (added later) reads as blank (an
    # empty sheet too: ard_fn_keywords' rows are none by default)
    req <- .std_required(s, names(b[[s]]))
    for (k in setdiff(names(b[[s]]), c(req, names(d)))) {
      d[[k]] <- rep(NA_character_, nrow(d))
    }
    miss <- setdiff(names(b[[s]]), names(d))
    if (length(miss)) {
      stop("Standards sheet `", s, "` lacks column(s): ",
           paste(miss, collapse = ", "), call. = FALSE)
    }
    d <- d[names(b[[s]])]
    d[] <- lapply(d, function(v) {
      v <- as.character(v)
      v[!is.na(v) & !nzchar(trimws(v))] <- NA
      v
    })
    d <- d[rowSums(!is.na(d)) > 0, , drop = FALSE]
    rownames(d) <- NULL
    if (s == "code_templates") d$code <- .renamed_calls(d$code)
    d
  })
  stats::setNames(out, names(b))
}

# The sheet setup_code: a row a line of R, read as it is -- indentation
# kept, a blank row a blank line (the ones after the last line dropped) --
# and checked (.check_setup_code()).
.read_setup_code <- function(path, builtin) {
  d <- .read_sheet_text(path, "setup_code", trim_ws = FALSE)
  if (!"code" %in% names(d)) {
    stop("Standards sheet `setup_code` lacks column(s): code", call. = FALSE)
  }
  if (!"note" %in% names(d)) d$note <- NA_character_
  d <- d[names(builtin)]
  d[] <- lapply(d, as.character)
  d$code[is.na(d$code)] <- ""
  d$note[!is.na(d$note) & !nzchar(trimws(d$note))] <- NA
  used <- which(nzchar(trimws(d$code)) | !is.na(d$note))
  d <- d[seq_len(if (length(used)) max(used) else 0L), , drop = FALSE]
  rownames(d) <- NULL
  .check_setup_code(d$code)
  d
}

# Columns a company's workbook may lack (written before they were added):
# they read as blank, and a method's blank label is its name (tflspec).
# Every column a sheet gained after its first version is here, so a
# workbook of an earlier version reads (spec 7-2-2-2; test-standards.R
# keeps each sheet's first columns).  ard_methods' later ones are the
# catalog's (tflspec::tfl_ard_methods()): formats, label (tflspec 09-30),
# form and blank_as_missing (tflspec#1215), min_n (tflspec#1248), makes
# (the variables a method's call makes), and
# ard_statistics' min_n (tflspec#1248).
.std_optional <- list(ard_methods = c("formats", "label", "form",
                                      "blank_as_missing", "min_n", "makes"),
                      ard_statistics = "min_n",
                      ard_fn_keywords = "args",
                      toc_map = "rule_set",
                      toc_rules = c("label", "sheet_names", "topline_sheet_names",
                                    "header_rows", "phase_values", "phase_blank",
                                    "number_suffix", "title_suffix", "title_line",
                                    "topline_values", "topline_batch",
                                    "shell_phase_suffix", "id_rule", "id_pattern",
                                    "type_from", "note"),
                      codelists = c("set", "label", "order", "under", "note"))

# The columns a sheet must have (`cols`: the built-in sheet's): all but the
# optional ones.  A study-row sheet (default_*) needs none: it takes the
# columns of the sheet it seeds, which gains columns as rtfreporter does
# (default_report's `template`); setup_code needs `code`.
.std_required <- function(sheet, cols) {
  if (startsWith(sheet, "default_")) return(character())
  if (sheet == "setup_code") return("code")
  setdiff(cols, .std_optional[[sheet]])
}

# Columns a later version renamed or removed (tflspec's sheet columns,
# its .ard_spec_retired): an old workbook's are read, not dropped silently
# (spec 7-2-2-2-1, 7-2-2-2-2).  Reading old files only, not an alias.
# The font sizes were half-points before their rename too (tflspec
# bb3ba2f3): the same value.
.std_renamed <- list(
  default_layout = c(stub_into = "stub_name", group_show = "group_keep",
                     colpages_carry = "colpages_keep"),
  default_columns = c(width = "rel_width"),
  default_report = c(table_font_size = "table_font_size_half_points",
                     title_font_size = "title_font_size_half_points",
                     footnote_font_size = "footnote_font_size_half_points"))
.std_removed <- list(default_layout = "pages_by", default_report = "user_output")

# Sheet `s` read (`d`) with its renamed columns under their new names (a
# message; the new one wins when both are there, a warning) and its
# removed columns left out (a warning when they hold values)
.std_old_columns <- function(d, s) {
  ren <- .std_renamed[[s]]
  for (old in intersect(names(ren), names(d))) {
    new <- ren[[old]]
    same <- if (endsWith(new, "_half_points")) " (the same half-point value)" else ""
    if (new %in% names(d)) {
      .std_note(s, old, warn = TRUE, "Standards sheet `", s, "`: both `", old,
                "` and `", new, "`; `", new, "` is used, `", old, "` is not.")
    } else {
      .std_note(s, old, warn = FALSE, "Standards sheet `", s, "`: `", old,
                "` read as `", new, "`", same, ".")
      d[[new]] <- d[[old]]
    }
    d[[old]] <- NULL
  }
  for (old in intersect(.std_removed[[s]], names(d))) {
    v <- as.character(d[[old]])
    if (any(!is.na(v) & nzchar(trimws(v)))) {
      .std_note(s, old, warn = TRUE, "Standards sheet `", s, "`: column `", old,
                "` is no longer used; its values are not read.")
    }
    d[[old]] <- NULL
  }
  d
}

# The notes of the old columns (.std_old_columns()) of one import -- a
# study made, a workbook taken in -- each sheet's column once (spec
# 7-2-2-2-3), however many times the import reads the workbook: collected
# while .std_notes_once() runs, shown when its outermost call ends.
# Outside one, a note is shown at once.
.std_notes <- new.env(parent = emptyenv())

.std_note <- function(sheet, column, warn, ...) {
  text <- paste0(...)
  key <- paste(sheet, column, sep = "\r")
  if (is.null(.std_notes$keys)) return(.std_note_show(text, warn))
  if (key %in% .std_notes$keys) return(invisible())
  .std_notes$keys <- c(.std_notes$keys, key)
  .std_notes$notes <- c(.std_notes$notes, list(list(text = text, warn = warn)))
  invisible()
}

.std_note_show <- function(text, warn) {
  if (warn) warning(text, call. = FALSE) else message(text)
}

.std_notes_once <- function(expr) {
  if (!is.null(.std_notes$keys)) return(expr)
  .std_notes$keys <- character()
  .std_notes$notes <- list()
  on.exit({
    notes <- .std_notes$notes
    .std_notes$keys <- NULL
    .std_notes$notes <- NULL
    for (n in notes) .std_note_show(n$text, n$warn)
  }, add = TRUE)
  expr
}

# `expr` with the notes it makes dropped (a check that a file reads)
.std_notes_drop <- function(expr) {
  old <- list(keys = .std_notes$keys, notes = .std_notes$notes)
  .std_notes$keys <- character()
  .std_notes$notes <- list()
  on.exit({
    .std_notes$keys <- old$keys
    .std_notes$notes <- old$notes
  }, add = TRUE)
  expr
}

.standards_file <- function(home = tflplanner_home()) {
  file.path(home, "standards", "company_standards.xlsx")
}

# Writing the company workbook safely.  `write_fun(path)` writes a workbook
# to a temp file in the same folder; it must exist and read before it
# replaces the file.  The file it replaces is kept as one `.prev`.  Any
# failed step stops with a message and leaves the current file in place.
.write_standards_safely <- function(write_fun, f) {
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(".std-", dirname(f), ".xlsx")
  on.exit(unlink(tmp), add = TRUE)
  tryCatch(write_fun(tmp), error = function(e)
    stop("The standards were not written (nothing changed): ",
         conditionMessage(e), call. = FALSE))
  if (!file.exists(tmp)) {
    stop("The standards were not written (nothing changed): no file was made.",
         call. = FALSE)
  }
  tryCatch(read_standards(tmp), error = function(e)
    stop("The new standards do not read (nothing changed): ",
         conditionMessage(e), call. = FALSE))
  prev <- paste0(f, ".prev")
  old <- NULL
  if (file.exists(f)) {
    # the current file steps aside first: a file open in Excel fails here,
    # before anything is lost
    old <- tempfile(".std-old-", dirname(f), ".xlsx")
    if (!isTRUE(file.rename(f, old))) {
      stop("The current standards file could not be moved aside (is it open in Excel?): ",
           f, " (nothing changed).", call. = FALSE)
    }
  }
  if (!isTRUE(file.rename(tmp, f))) {
    if (!is.null(old)) file.rename(old, f)
    stop("The new standards could not be put in place: ", f,
         " (the old file is kept).", call. = FALSE)
  }
  if (!is.null(old)) .keep_replaced_standards(old, f)
  invisible(f)
}

# Install a workbook file (setup_tflplanner(standards = <file>)).
.install_standards_file <- function(src, f) {
  .write_standards_safely(function(p) {
    if (!isTRUE(file.copy(src, p, overwrite = TRUE))) {
      stop("could not copy ", src, call. = FALSE)
    }
  }, f)
}

# Does the workbook read (warnings are not failures)?
.standards_reads <- function(path) {
  tryCatch({
    .std_notes_drop(suppressWarnings(read_standards(path)))
    TRUE
  }, error = function(e) FALSE)
}

# The file that was replaced (now at `old`): kept as `<f>.prev` when it
# reads.  When it does not read, the `.prev` stays as it is and the broken
# file is kept as `<f>.broken` (an older .broken is replaced).
.keep_replaced_standards <- function(old, f) {
  prev <- paste0(f, ".prev")
  if (.standards_reads(old)) {
    unlink(prev)
    if (!isTRUE(file.rename(old, prev))) {
      warning("The previous standards could not be kept as ", prev, call. = FALSE)
    }
    return(invisible(TRUE))
  }
  broken <- paste0(f, ".broken")
  unlink(broken)
  if (isTRUE(file.rename(old, broken))) {
    warning("The standards file that was replaced did not read; it is kept as ",
            broken, " and the earlier .prev is unchanged.", call. = FALSE)
  } else {
    warning("The standards file that was replaced did not read and could not be kept (",
            old, "); the earlier .prev is unchanged.", call. = FALSE)
  }
  invisible(FALSE)
}

# Back to the built-in: the file is moved to `.prev` (to `.broken` when it
# does not read, the `.prev` kept), not deleted.  The old `.prev` is removed
# only after the file has stepped aside.
.standards_to_builtin <- function(f) {
  if (!file.exists(f)) return(invisible(f))
  prev <- paste0(f, ".prev")
  old <- tempfile(".std-old-", dirname(f), ".xlsx")
  if (!isTRUE(file.rename(f, old))) {
    stop("The standards file could not be moved aside (is it open in Excel?): ",
         f, call. = FALSE)
  }
  if (!.standards_reads(old)) {
    .keep_replaced_standards(old, f)
    return(invisible(paste0(f, ".broken")))
  }
  unlink(prev)
  if (!isTRUE(file.rename(old, prev))) {
    file.rename(old, f)
    stop("The standards file could not be moved to ", prev, " (it is kept).",
         call. = FALSE)
  }
  invisible(prev)
}

# What tflplanner would drop if it rewrote the workbook `f` from what
# read_standards() keeps: sheets that are not standard sheets (or _README),
# and columns of standard sheets that are not standard columns.  Empty
# when nothing would be lost.
.standards_would_lose <- function(f) {
  b <- .builtin_standards()
  have <- readxl::excel_sheets(f)
  out <- character()
  extra <- setdiff(have, c(names(b), "_README"))
  if (length(extra)) out <- paste0("sheet `", extra, "`")
  for (s in intersect(names(b), have)) {
    cols <- names(readxl::read_excel(f, sheet = s, n_max = 0))
    x <- setdiff(cols, names(b[[s]]))
    if (length(x)) {
      out <- c(out, paste0("column(s) ", paste(x, collapse = ", "),
                           " in sheet `", s, "`"))
    }
  }
  out
}

# Put the previous workbook back; the one in use becomes the `.prev`.
restore_previous_standards <- function(home = tflplanner_home()) {
  f <- .standards_file(home)
  prev <- paste0(f, ".prev")
  if (!file.exists(prev)) stop("There is no previous standards file.", call. = FALSE)
  .install_standards_file(prev, f)
}

# What the settings block says about the workbook in use; an error when
# it no longer reads
.standards_in_use <- function(home = tflplanner_home()) {
  f <- .standards_file(home)
  if (!file.exists(f)) return(list(text = NULL, error = NULL))
  tryCatch({
    a <- company_standards(home)$about
    list(text = sprintf("%s %s (%s)", a$value[a$key == "name"],
                        a$value[a$key == "version"], f), error = NULL)
  }, error = function(e) list(text = NULL, error = conditionMessage(e)))
}

.std_cache <- new.env()

#' @rdname standards_template
#' @export
company_standards <- function(home = tflplanner_home()) {
  f <- .standards_file(home)
  # the built-in ones are made once a session (they are tflspec's, fixed):
  # making them is most of the time of every call that reads a standard
  if (!file.exists(f)) {
    return(.builtin_standards())
  }
  key <- paste(f, file.mtime(f))
  if (!identical(.std_cache$key, key)) {
    .std_cache$value <- read_standards(f)
    .std_cache$key <- key
  }
  .std_cache$value
}

.std_setting <- function(key, default = NA_character_, std = company_standards()) {
  s <- std$settings
  v <- s$value[match(key, s$key)]
  if (length(v) && !is.na(v) && nzchar(v)) v else default
}

# What a new report of the open study starts with: the settings of the study's
# copy of its series (spec 1-2-9-2), as its programs read them; the company
# standards' with no study open
.copy_setting <- function(key, default = NA_character_) {
  .std_setting(key, default, std = list(settings = .study_part("settings")))
}

# a grid column's dropdown values from the standards
.std_choices <- function(sheet) {
  ch <- company_standards()$choices
  ch <- ch[!is.na(ch$sheet) & ch$sheet == sheet, , drop = FALSE]
  split(ch$value, factor(ch$column, levels = unique(ch$column)))
}

# the figure style of tflspec's built-in catalog (the sample programs')
.tflspec_fig_style <- function() {
  old <- options(tflspec.fig_style = NULL)
  on.exit(options(old), add = TRUE)
  tflspec::tfl_fig_style()
}

# the company standards' figure style, as tflspec takes it
.std_fig_style <- function() {
  s <- company_standards()
  list(settings = s$figure_settings, colours = s$figure_colours,
       markers = s$figure_markers)
}

#' Add the company's study defaults a study lacks
#'
#' For a study made without them (before a new empty study started from the
#' company standards): a study that says no report file and program gets the
#' company's (`default_report`, study.yml `settings:`), one with no tokens of
#' its own gets the company's (spec/options.yml `tokens:`), and the analysis
#' sets and data catalog get the company's they do not have (by id).  Nothing
#' already there is changed.  The company's decimals need nothing of the
#' study: a report that says none takes them.  Its look (header, footer,
#' cells, layout ...) and font are not added -- a study's look is its copy of
#' its series.
#'
#' @param x A `tflplanner`.
#' @param study_id The study's id (`{STUDY_ID}` in the defaults).
#' @return The `tflplanner`, with attribute `added` (what was added to:
#'   `report`, `tokens`, `populations`, `datasets`).
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' x <- add_standard_defaults(new_planner(), "STUDY-1")
#' # what got the company's defaults
#' attr(x, "added")
#' options(old)
#' @export
add_standard_defaults <- function(x, study_id) {
  std <- .standard_planner(study_id)
  x <- .spec_in_step(.spec_ensure(x, list(study_id = study_id)))
  st <- x$spec$study
  added <- character()
  # the report files' and programs' names
  r <- std$sheets$report
  r <- r[is.na(r$output_id), , drop = FALSE]
  files <- Filter(function(v) length(v) == 1L && !is.na(v),
                  as.list(r[1L, intersect(c("file", "program"), names(r)), drop = FALSE]))
  if (length(files) && all(vapply(st$study$settings[c("file", "program")], is.null, NA))) added <- "report"
  tokens <- std$spec$study$options$tokens
  if (length(tokens) && !length(st$study$tokens) && !length(st$options$tokens)) added <- c(added, "tokens")
  if (length(added)) {
    x <- .spec_study_edit(x, function(st) {
      if ("report" %in% added) {
        for (k in names(files)) st$study <- .list_set_in(st$study, c("settings", k), files[[k]])
      }
      if ("tokens" %in% added) st$options$tokens <- tokens
      st
    })
  }
  for (sh in c("populations", "datasets")) {
    key <- if (sh == "populations") "population_id" else "dataset"
    new <- std$ard[[sh]]
    new <- new[!new[[key]] %in% x$ard[[sh]][[key]], , drop = FALSE]
    if (nrow(new)) {
      x <- set_ard_rows(x, sh, "", rbind(x$ard[[sh]], new[names(x$ard[[sh]])]))
      added <- c(added, sh)
    }
  }
  attr(x, "added") <- added
  x
}

# The sheets a study's view keeps study rows (a blank output_id) on: the
# study's own tokens (study.yml `tokens:`), the statistics' decimals and
# the report sheet's file and program settings (.study_report_cols).  The
# study-wide look is no row (tflspec#1078: the sheets hold reports only; a
# look is edited in the study's copy of its series), so the company's other
# default_<sheet> rows, and its font, are not put into a study.
.study_row_sheets <- c("report", "digits", "tokens")
.study_report_cols <- c("file", "program", "type", "template", "pattern", "extends")

# The columns of a sheet's grid that the Study defaults target (`target`
# NA) shows but does not take: every one of a look sheet's, the report
# sheet's but its settings (.study_report_cols).  None for a report or ALL.
.study_rows_read_only <- function(sheet, cols, target) {
  if (!(length(target) == 1L && is.na(target))) return(character())
  if (!sheet %in% .study_row_sheets) return(cols)
  if (identical(sheet, "report")) return(setdiff(cols, .study_report_cols))
  character()
}

# A company default_<sheet>'s rows as a study's rows of that sheet: none
# for a look sheet; of the report sheet, its settings only
.std_study_rows <- function(d, sh) {
  if (!sh %in% .study_row_sheets) return(d[0L, , drop = FALSE])
  if (identical(sh, "report")) {
    d[setdiff(names(d), c("output_id", .study_report_cols))] <- NA_character_
  }
  d
}

# A new study's planner with its rounding said, in its object: its own, else the
# company standard's, else tflspec's default (the new study's options.yml always
# says one, spec 1-1-5).  `meta`: the study's fields, for a planner with no spec yet.
.new_study_rounding <- function(p, std = company_standards(), meta = NULL) {
  r <- unname(.forced_rounding_of(p))
  if (length(r) == 1L && !is.na(r) && nzchar(r)) return(p)
  p <- .spec_ensure(p, meta)
  .spec_set_rounding(p, .std_setting("rounding", default = tflspec::.rounding_default(), std = std))
}

# the rounding a planner says (its object's, else its view's), NA for none
.forced_rounding_of <- function(p) {
  r <- p$spec$study$options$rounding %||% p$study[["rounding"]]
  if (is.null(r)) NA_character_ else r
}

# the rows a new study starts with: its study defaults, its ARD definition's
# analysis sets and data catalog, from the company standards `std`
# (company_standards() of one home: create_study() gives its home's).  The
# study's own facts -- rounding, setup code, subject key, analysis sets, data
# catalog, the company's tokens -- are put into its object at once (`meta`: the
# study's fields; the object is made from them; `series`: its name, `series_tokens`:
# the tokens of its series), the report sheets' rows are
# the planner's.
.standard_planner <- function(study_id, std = company_standards(), meta = list(study_id = study_id),
                              series = NULL, series_tokens = list()) {
  s <- std
  p <- new_planner()
  # (the series the study is made with: the bridge copies it, .planner_series())
  p$series <- series
  # (the company's words every report may say, and the series' that it gives
  # a token the standards do not: .std_tokens())
  tok <- .std_tokens(s, series_tokens)
  # ({STUDY_ID} in the sheets stays the token: tflspec gives it the
  # study's id, canon 12-01)
  # (the tokens sheet is the object's: made from options.yml `tokens:` below)
  for (sh in setdiff(c(table_sheets(), report_sheets()), "tokens")) {
    d <- s[[paste0("default_", sh)]]
    if (is.null(d) || !nrow(d)) next
    d <- .std_study_rows(d, sh)
    if (!nrow(d)) next
    d$output_id <- NA_character_
    p$sheets[[sh]] <- .normalize_sheet(d, sh)
    if (sh == "report") p <- .old_program_default(p)
  }
  # the company's note on a set is its label in the new study's sheet
  po <- s$populations
  if (is.null(po$label) && !is.null(po$note)) po$label <- po$note
  su <- s$code_templates$code[match("setup", s$code_templates$name)]
  rounding <- .std_setting("rounding", default = tflspec::.rounding_default(), std = s)
  id <- .std_setting("subject_id", tflspec::.subject_key(), std = s)
  p <- .spec_ensure(p, meta)
  .spec_study_edit(p, function(st) {
    st <- tflspec::tfl_study_rounding(st, rounding)
    if (length(su) && !is.na(su)) st$study <- .list_set_in(st$study, "setup", gsub("{STUDY_ID}", study_id, su, fixed = TRUE))
    st$study <- .list_set_in(st$study, c("keys", "id"), id)
    st <- .study_put_sheet(st, "populations", .normalize_ard_sheet(po, "populations"))
    st <- .study_put_sheet(st, "datasets", .normalize_ard_sheet(s$datasets, "datasets"))
    if (length(tok)) st$options$tokens <- tok
    st
  })
}

# The company standards' default tokens (COMPANY, ANALYSIS_TYPE ...: the
# standards' tokens sheet), spec/options.yml `tokens:`: the company's words
# every report may say (canon 12-01).  `series`: the tokens of the study's
# series (its options.yml `tokens:`): they take a token the company standards
# do not give, or give only as the package's built-in default (COMPANY:
# Company), so a company series' words reach its new study.
.std_tokens <- function(std = company_standards(), series = list()) {
  d <- std$default_tokens
  tok <- list()
  if (!is.null(d) && nrow(d)) {
    keep <- !is.na(d$name) & nzchar(trimws(d$name)) & !is.na(d$value)
    tok <- stats::setNames(as.list(d$value[keep]), trimws(d$name[keep]))
  }
  b <- .builtin_standards()$default_tokens
  for (k in names(series)) {
    if (is.null(tok[[k]]) || identical(tok[[k]], b$value[match(k, b$name)])) {
      tok[[k]] <- as.character(series[[k]])
    }
  }
  tok
}
