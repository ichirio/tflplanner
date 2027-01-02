# Package index

## The app and its home

- [`run_app()`](https://ichirio.github.io/tflplanner/reference/run_app.md)
  [`planner_app()`](https://ichirio.github.io/tflplanner/reference/run_app.md)
  : Start the tflplanner app
- [`setup_tflplanner()`](https://ichirio.github.io/tflplanner/reference/setup_tflplanner.md)
  : Set up tflplanner's home
- [`tflplanner_home()`](https://ichirio.github.io/tflplanner/reference/tflplanner_home.md)
  : Where tflplanner keeps its settings and the studies' saved state
- [`tflplanner_config()`](https://ichirio.github.io/tflplanner/reference/tflplanner_config.md)
  [`studies_root()`](https://ichirio.github.io/tflplanner/reference/tflplanner_config.md)
  : tflplanner's settings

## Install, update and launch

What is done at the R console: the setup, the packages, the updates and
a shortcut that starts the app with a double click.

- [`add_shortcut()`](https://ichirio.github.io/tflplanner/reference/add_shortcut.md)
  [`remove_shortcut()`](https://ichirio.github.io/tflplanner/reference/add_shortcut.md)
  : Make a shortcut that starts tflplanner
- [`launch_app()`](https://ichirio.github.io/tflplanner/reference/launch_app.md)
  : Start tflplanner in its own R process
- [`update_tflplanner()`](https://ichirio.github.io/tflplanner/reference/update_tflplanner.md)
  : Update tflplanner, rtfreporter and tflspec
- [`tflplanner_packages()`](https://ichirio.github.io/tflplanner/reference/tflplanner_packages.md)
  : The packages tflplanner needs, and their versions

## Company standards

- [`standards_template()`](https://ichirio.github.io/tflplanner/reference/standards_template.md)
  [`read_standards()`](https://ichirio.github.io/tflplanner/reference/standards_template.md)
  [`company_standards()`](https://ichirio.github.io/tflplanner/reference/standards_template.md)
  : Company standards
- [`code_templates()`](https://ichirio.github.io/tflplanner/reference/code_templates.md)
  : Code templates
- [`setup_code()`](https://ichirio.github.io/tflplanner/reference/setup_code.md)
  : The company's setup code
- [`add_standard_defaults()`](https://ichirio.github.io/tflplanner/reference/add_standard_defaults.md)
  : Add the company's study defaults a study lacks

## Studies

- [`create_study()`](https://ichirio.github.io/tflplanner/reference/create_study.md)
  [`open_study()`](https://ichirio.github.io/tflplanner/reference/create_study.md)
  [`register_study()`](https://ichirio.github.io/tflplanner/reference/create_study.md)
  [`unregister_study()`](https://ichirio.github.io/tflplanner/reference/create_study.md)
  [`list_studies()`](https://ichirio.github.io/tflplanner/reference/create_study.md)
  : Create, open, register and list studies
- [`create_sample_study()`](https://ichirio.github.io/tflplanner/reference/create_sample_study.md)
  : Add the sample study
- [`create_ai_sample_study()`](https://ichirio.github.io/tflplanner/reference/create_ai_sample_study.md)
  : Add the AI sample study
- [`save_study()`](https://ichirio.github.io/tflplanner/reference/save_study.md)
  : Save a study
- [`reload_from_spec()`](https://ichirio.github.io/tflplanner/reference/reload_from_spec.md)
  [`write_spec()`](https://ichirio.github.io/tflplanner/reference/reload_from_spec.md)
  [`spec_status()`](https://ichirio.github.io/tflplanner/reference/reload_from_spec.md)
  : The study's definition files: read them, compare them, write them
  back
- [`export_spec_files()`](https://ichirio.github.io/tflplanner/reference/export_spec_files.md)
  [`preview_spec_import()`](https://ichirio.github.io/tflplanner/reference/export_spec_files.md)
  [`import_spec_files()`](https://ichirio.github.io/tflplanner/reference/export_spec_files.md)
  : Copy the definition files out, and bring an edited copy back
- [`list_spec_backups()`](https://ichirio.github.io/tflplanner/reference/list_spec_backups.md)
  [`preview_spec_backup()`](https://ichirio.github.io/tflplanner/reference/list_spec_backups.md)
  [`restore_spec_backup()`](https://ichirio.github.io/tflplanner/reference/list_spec_backups.md)
  : Restore a study's definition from a backup
- [`export_ars()`](https://ichirio.github.io/tflplanner/reference/export_ars.md)
  : Export the study's analyses as CDISC ARS
- [`study_layout()`](https://ichirio.github.io/tflplanner/reference/study_layout.md)
  : The folder layout of a study
- [`study_setup_code()`](https://ichirio.github.io/tflplanner/reference/study_setup_code.md)
  [`company_setup_code()`](https://ichirio.github.io/tflplanner/reference/study_setup_code.md)
  : The study's setup programs
- [`study_files()`](https://ichirio.github.io/tflplanner/reference/study_files.md)
  : Files in a study folder
- [`study_status()`](https://ichirio.github.io/tflplanner/reference/study_status.md)
  : What each report of a study has produced
- [`tfl_copy_templates()`](https://ichirio.github.io/tflplanner/reference/tfl_copy_templates.md)
  [`tfl_template_status()`](https://ichirio.github.io/tflplanner/reference/tfl_copy_templates.md)
  [`tfl_template_diff()`](https://ichirio.github.io/tflplanner/reference/tfl_copy_templates.md)
  [`tfl_recopy_templates()`](https://ichirio.github.io/tflplanner/reference/tfl_copy_templates.md)
  : Copy the templates a study uses into the study
- [`tfl_series_values_set()`](https://ichirio.github.io/tflplanner/reference/tfl_series_values_set.md)
  : Change a series's values in a study's copy
- [`apply_adam_levels()`](https://ichirio.github.io/tflplanner/reference/apply_adam_levels.md)
  [`clear_adam_levels()`](https://ichirio.github.io/tflplanner/reference/apply_adam_levels.md)
  : The study's ADaM levels: apply a define.xml or a Define Spec, or
  clear them
- [`study_settings()`](https://ichirio.github.io/tflplanner/reference/study_settings.md)
  [`set_study_settings()`](https://ichirio.github.io/tflplanner/reference/study_settings.md)
  [`copy_company_cells()`](https://ichirio.github.io/tflplanner/reference/study_settings.md)
  : The study's settings
- [`study_codelists()`](https://ichirio.github.io/tflplanner/reference/study_codelists.md)
  [`study_codelist()`](https://ichirio.github.io/tflplanner/reference/study_codelists.md)
  [`set_study_codelist()`](https://ichirio.github.io/tflplanner/reference/study_codelists.md)
  [`reset_study_codelist()`](https://ichirio.github.io/tflplanner/reference/study_codelists.md)
  : The study's code lists
- [`study_setup_text()`](https://ichirio.github.io/tflplanner/reference/study_setup_text.md)
  [`set_study_setup_text()`](https://ichirio.github.io/tflplanner/reference/study_setup_text.md)
  : The setup code every report runs first
- [`export_study_zip()`](https://ichirio.github.io/tflplanner/reference/export_study_zip.md)
  [`zip_batch()`](https://ichirio.github.io/tflplanner/reference/export_study_zip.md)
  : Download a study, or a run, as a ZIP

## The ARD definition and the study ARD

- [`study_ard_conditions()`](https://ichirio.github.io/tflplanner/reference/study_ard_conditions.md)
  : What went wrong inside the analyses while a study's ARD was made
- [`ard_rows()`](https://ichirio.github.io/tflplanner/reference/ard_rows.md)
  [`set_ard_rows()`](https://ichirio.github.io/tflplanner/reference/ard_rows.md)
  : A report's rows of the ARD definition
- [`remove_analysis()`](https://ichirio.github.io/tflplanner/reference/remove_analysis.md)
  : Delete one analysis of a report
- [`copy_analysis()`](https://ichirio.github.io/tflplanner/reference/copy_analysis.md)
  : Copy one analysis of a report
- [`set_analysis_data()`](https://ichirio.github.io/tflplanner/reference/set_analysis_data.md)
  [`remove_analysis_data()`](https://ichirio.github.io/tflplanner/reference/set_analysis_data.md)
  [`import_analysis_data()`](https://ichirio.github.io/tflplanner/reference/set_analysis_data.md)
  : Add, change or remove an analysis data of the ARD definition
- [`set_report_params()`](https://ichirio.github.io/tflplanner/reference/set_report_params.md)
  : Write all of a template report's arguments, or only those it changes
- [`set_report_population()`](https://ichirio.github.io/tflplanner/reference/set_report_population.md)
  : A report's analysis set
- [`ard_program_code()`](https://ichirio.github.io/tflplanner/reference/ard_program_code.md)
  [`ard_autoexec_code()`](https://ichirio.github.io/tflplanner/reference/ard_program_code.md)
  : The ARD programs of a study
- [`study_helpers_code()`](https://ichirio.github.io/tflplanner/reference/study_helpers_code.md)
  : The functions a study's programs call
- [`run_ard()`](https://ichirio.github.io/tflplanner/reference/run_ard.md)
  : Run a report's analyses, or the whole study's
- [`ard_view()`](https://ichirio.github.io/tflplanner/reference/ard_view.md)
  : An ARD as a plain table to read
- [`ard_status()`](https://ichirio.github.io/tflplanner/reference/ard_status.md)
  : Where each output's ARD stands
- [`update_study_ard()`](https://ichirio.github.io/tflplanner/reference/update_study_ard.md)
  : Preview one output's ARD
- [`study_ard()`](https://ichirio.github.io/tflplanner/reference/study_ard.md)
  : One report's ARD, wherever it comes from

## ARDs made elsewhere

- [`import_ard()`](https://ichirio.github.io/tflplanner/reference/import_ard.md)
  : Take an ARD made elsewhere into a study
- [`ard_imports()`](https://ichirio.github.io/tflplanner/reference/ard_imports.md)
  : ARDs taken into a study
- [`use_imported_ard()`](https://ichirio.github.io/tflplanner/reference/use_imported_ard.md)
  : Use an ARD taken in for a report, or stop using it
- [`remove_imported_ard()`](https://ichirio.github.io/tflplanner/reference/remove_imported_ard.md)
  : Stop using an ARD taken in
- [`compare_imported_ard()`](https://ichirio.github.io/tflplanner/reference/compare_imported_ard.md)
  : Compare a report's own ARD with the one taken in

## ARD functions of one’s own

- [`company_ard_functions()`](https://ichirio.github.io/tflplanner/reference/company_ard_functions.md)
  : The company's own ARD functions
- [`use_company_ard_function()`](https://ichirio.github.io/tflplanner/reference/use_company_ard_function.md)
  : Use one of the company's ARD functions in a study
- [`check_company_ard_function()`](https://ichirio.github.io/tflplanner/reference/check_company_ard_function.md)
  : Try one of the company's ARD functions
- [`study_ard_functions()`](https://ichirio.github.io/tflplanner/reference/study_ard_functions.md)
  : A study's own ARD functions
- [`own_ard_functions()`](https://ichirio.github.io/tflplanner/reference/own_ard_functions.md)
  : The ARD functions of one's own a study can use
- [`try_ard_function()`](https://ichirio.github.io/tflplanner/reference/try_ard_function.md)
  : Try one of a study's (or the company's) ARD functions
- [`new_ard_function()`](https://ichirio.github.io/tflplanner/reference/new_ard_function.md)
  : Start an ARD function of one's own from a template
- [`take_company_ard_function()`](https://ichirio.github.io/tflplanner/reference/take_company_ard_function.md)
  : Replace a study's copy of an ARD function with the company's

## Tables, listings and figures

- [`new_planner()`](https://ichirio.github.io/tflplanner/reference/new_planner.md)
  : A new, empty study definition
- [`add_output()`](https://ichirio.github.io/tflplanner/reference/add_output.md)
  [`sort_outputs()`](https://ichirio.github.io/tflplanner/reference/add_output.md)
  [`copy_output()`](https://ichirio.github.io/tflplanner/reference/add_output.md)
  [`rename_output()`](https://ichirio.github.io/tflplanner/reference/add_output.md)
  [`remove_output()`](https://ichirio.github.io/tflplanner/reference/add_output.md)
  : Edit the report list
- [`output_ids()`](https://ichirio.github.io/tflplanner/reference/output_ids.md)
  : The ids of a definition's reports, in the report list's order
- [`read_codelist()`](https://ichirio.github.io/tflplanner/reference/read_codelist.md)
  [`set_codelist()`](https://ichirio.github.io/tflplanner/reference/read_codelist.md)
  : Read a code list into a report
- [`import_codelist()`](https://ichirio.github.io/tflplanner/reference/import_codelist.md)
  : A report's code lists: copy one in
- [`check_planner()`](https://ichirio.github.io/tflplanner/reference/check_planner.md)
  : Check the definition the way the report programs will read it
- [`report_info()`](https://ichirio.github.io/tflplanner/reference/report_info.md)
  : Where a report's program and RTF go
- [`lf_rows()`](https://ichirio.github.io/tflplanner/reference/lf_rows.md)
  [`set_lf_rows()`](https://ichirio.github.io/tflplanner/reference/lf_rows.md)
  : A listing's or figure's definition
- [`preview_listing()`](https://ichirio.github.io/tflplanner/reference/preview_listing.md)
  : The rows of a listing, as they will print
- [`preview_figure()`](https://ichirio.github.io/tflplanner/reference/preview_figure.md)
  : Draw a figure report
- [`set_fig_ard_source()`](https://ichirio.github.io/tflplanner/reference/set_fig_ard_source.md)
  : Where a figure's ARD comes from
- [`step_code()`](https://ichirio.github.io/tflplanner/reference/step_code.md)
  [`set_step_code()`](https://ichirio.github.io/tflplanner/reference/step_code.md)
  [`report_datasets()`](https://ichirio.github.io/tflplanner/reference/step_code.md)
  [`set_report_datasets()`](https://ichirio.github.io/tflplanner/reference/step_code.md)
  : A report's own code for a step
- [`set_card_arg()`](https://ichirio.github.io/tflplanner/reference/set_card_arg.md)
  [`add_card()`](https://ichirio.github.io/tflplanner/reference/set_card_arg.md)
  : Set an argument of a card, or add a card
- [`page_arg()`](https://ichirio.github.io/tflplanner/reference/page_arg.md)
  [`set_page_arg()`](https://ichirio.github.io/tflplanner/reference/page_arg.md)
  [`page_lines()`](https://ichirio.github.io/tflplanner/reference/page_arg.md)
  [`set_page_line()`](https://ichirio.github.io/tflplanner/reference/page_arg.md)
  : A report's page: values and lines
- [`preview_code()`](https://ichirio.github.io/tflplanner/reference/preview_code.md)
  : Run a report's own code and see what it leaves

## Reviewing a study

- [`study_review()`](https://ichirio.github.io/tflplanner/reference/study_review.md)
  : Review a study's definition
- [`tfl_data_facts()`](https://ichirio.github.io/tflplanner/reference/tfl_data_facts.md)
  : What the data hold, for the review

## Input assistance and the table builder

- [`fetch_ard()`](https://ichirio.github.io/tflplanner/reference/fetch_ard.md)
  : Run a report's data part and keep what its ARD holds
- [`ard_meta()`](https://ichirio.github.io/tflplanner/reference/ard_meta.md)
  : What an ARD holds
- [`fill_variables()`](https://ichirio.github.io/tflplanner/reference/fill_variables.md)
  : Fill a report's definition from its ARD
- [`preview_pages()`](https://ichirio.github.io/tflplanner/reference/preview_pages.md)
  : The table as it will print

## Starting from the data

- [`catalog_add_files()`](https://ichirio.github.io/tflplanner/reference/catalog_add_files.md)
  : Put a study's data files into its data catalog
- [`add_group_n()`](https://ichirio.github.io/tflplanner/reference/add_group_n.md)
  : Count the subjects per group for a report's column headers
- [`set_total_column()`](https://ichirio.github.io/tflplanner/reference/set_total_column.md)
  : A Total column for a report

## A TOC taken in

- [`toc_changes()`](https://ichirio.github.io/tflplanner/reference/toc_changes.md)
  : What taking in a TOC would change
- [`toc_apply()`](https://ichirio.github.io/tflplanner/reference/toc_apply.md)
  : Put a TOC into a study's definition
- [`toc_copy_profile()`](https://ichirio.github.io/tflplanner/reference/toc_copy_profile.md)
  : Copy how a study reads its TOC to another study
- [`toc_imports()`](https://ichirio.github.io/tflplanner/reference/toc_imports.md)
  [`toc_last()`](https://ichirio.github.io/tflplanner/reference/toc_imports.md)
  : TOCs taken into a study

## A TOC taken in by the company’s rules

- [`toc_rules()`](https://ichirio.github.io/tflplanner/reference/toc_rules.md)
  : The company's rules for taking in a TOC
- [`toc_import_read()`](https://ichirio.github.io/tflplanner/reference/toc_import_read.md)
  : Take a TOC in by the company's rules

## Programs and runs

- [`program_code()`](https://ichirio.github.io/tflplanner/reference/program_code.md)
  : The R program for one report
- [`autoexec_code()`](https://ichirio.github.io/tflplanner/reference/autoexec_code.md)
  : The program that runs every report program
- [`batch_code()`](https://ichirio.github.io/tflplanner/reference/batch_code.md)
  [`autoexec_all_code()`](https://ichirio.github.io/tflplanner/reference/batch_code.md)
  : The official-run programs of a study
- [`run_study()`](https://ichirio.github.io/tflplanner/reference/run_study.md)
  : Preview a study's reports
- [`run_batch()`](https://ichirio.github.io/tflplanner/reference/run_batch.md)
  [`list_batches()`](https://ichirio.github.io/tflplanner/reference/run_batch.md)
  : Official runs of a study
- [`batch_data_plan()`](https://ichirio.github.io/tflplanner/reference/batch_data_plan.md)
  : The data an official run would keep
- [`compare_batches()`](https://ichirio.github.io/tflplanner/reference/compare_batches.md)
  : Compare two official runs
- [`combine_batch()`](https://ichirio.github.io/tflplanner/reference/combine_batch.md)
  [`combine_batch_reports()`](https://ichirio.github.io/tflplanner/reference/combine_batch.md)
  : Combine an official run's reports into one RTF with a table of
  contents
- [`batch_sets()`](https://ichirio.github.io/tflplanner/reference/batch_sets.md)
  [`set_batch()`](https://ichirio.github.io/tflplanner/reference/batch_sets.md)
  [`rename_batch()`](https://ichirio.github.io/tflplanner/reference/batch_sets.md)
  [`remove_batch()`](https://ichirio.github.io/tflplanner/reference/batch_sets.md)
  : Named batches of a study's reports

## AI kit

The AI kit: the functions that prepare a study’s files for an AI agent,
read and check its answers, and adopt its drafts, and the manual it
works from.

- [`tfl_adam_metadata()`](https://ichirio.github.io/tflplanner/reference/tfl_adam_metadata.md)
  : The ADaM metadata to give an AI assistant

- [`tfl_ai_adam_summary()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_adam_summary.md)
  : The ADaM datasets as a summary for an AI chat

- [`tfl_ai_adopt()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_adopt.md)
  : Adopt the AI's drafts into the study's report files

- [`tfl_ai_adopted_diff()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_adopted_diff.md)
  : What the AI changed in a report since it was adopted

- [`tfl_ai_api_questions()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_questions.md)
  [`tfl_ai_api_answer()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_questions.md)
  [`tfl_ai_api_answer_withdraw()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_questions.md)
  : The questions of a study's AI API requests, and their answers

- [`tfl_ai_api_ask()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_ask.md)
  [`tfl_ai_api_asks()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_ask.md)
  : Ask the AI about one of its questions

- [`tfl_ai_api_connection_save()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_connection_save.md)
  [`tfl_ai_api_connections()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_connection_save.md)
  [`tfl_ai_api_connection_delete()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_connection_save.md)
  : Save, list and delete the AI API's connections

- [`tfl_ai_api_connection_test()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_connection_test.md)
  : Try an AI API connection

- [`tfl_ai_api_key_where()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_key_where.md)
  [`tfl_ai_api_key_set()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_key_where.md)
  : Where an AI API connection's key is, and saving it in the keyring

- [`tfl_ai_api_resend_answered()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_resend_answered.md)
  : Send again the AI API requests whose answers changed

- [`tfl_ai_api_rewritten()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_rewritten.md)
  [`tfl_ai_api_draft_back()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_rewritten.md)
  : Changes in a draft that a send did not keep

- [`tfl_ai_api_run()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_run.md)
  : Send a study's AI requests through the API, check and repair them

- [`tfl_ai_api_start()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_start.md)
  [`tfl_ai_api_jobs()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_start.md)
  [`tfl_ai_api_stop()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_start.md)
  : Send the AI requests in the background, see the jobs, stop one

- [`tfl_ai_api_study_connection()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_study_connection.md)
  : The AI API connection a study uses

- [`tfl_ai_api_study_connection_set()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_study_connection_set.md)
  : Set the AI API connection a study uses

- [`tfl_ai_assumptions()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_assumptions.md)
  : The AI's assumptions and their ids

- [`tfl_ai_batches()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_batches.md)
  : The TOC's tables in batches, one family each

- [`tfl_ai_check()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_check.md)
  : Check a drafting answer in its context

- [`tfl_ai_check_r()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_check_r.md)
  : Check the R functions an AI-written report SPEC draft uses

- [`tfl_ai_collect_answers()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_collect_answers.md)
  : Read the agent's drafts, check them, write the report files

- [`tfl_ai_compare()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_compare.md)
  : Compare a study's AI answers: with templates or the report SPEC only

- [`tfl_ai_confirm()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_confirm.md)
  : What the AI marked to confirm in a study's drafts

- [`tfl_ai_context()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_context.md)
  : The study facts a drafting prompt carries

- [`tfl_ai_decisions_read()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_decisions_read.md)
  [`tfl_ai_decisions_write()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_decisions_read.md)
  : The decisions of a study's AI drafts

- [`tfl_ai_diff()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_diff.md)
  : What a drafting answer changes

- [`tfl_ai_doc_text()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_doc_text.md)
  : A document as Markdown text for the agent

- [`tfl_ai_migrate()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_migrate.md)
  : Put a study's AI drafts apart from its own report files

- [`tfl_ai_outputs()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_outputs.md)
  : The AI's reports, one row a report

- [`tfl_ai_parse()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_parse.md)
  : Read a drafting answer

- [`tfl_ai_prepare()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_prepare.md)
  : Prepare a study's AI table requests in one call

- [`tfl_ai_prepare_settings()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_prepare_settings.md)
  :

  The settings
  [`tfl_ai_prepare()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_prepare.md)
  kept with a study

- [`tfl_ai_prompt()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_prompt.md)
  : A drafting prompt for an AI chat

- [`tfl_ai_read_shell()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_read_shell.md)
  : A TOC / SHELL workbook as text for an AI chat

- [`tfl_ai_reference_build()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_reference_build.md)
  : Write the company's reference pack for AI agents

- [`tfl_ai_refresh_agents()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_refresh_agents.md)
  : Make the agent's instruction files again from the installed version

- [`tfl_ai_repair_prompt()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_repair_prompt.md)
  : The prompt that sends an answer's problems back

- [`tfl_ai_requests()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_requests.md)
  : A study's requests, read again

- [`tfl_ai_review()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_review.md)
  : Review the spec an AI assistant wrote

- [`tfl_ai_run()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_run.md)
  : Run the study's AI drafts through: collect, build, status

- [`tfl_ai_sample_study()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_sample_study.md)
  : Write the sample study for trying the AI flow

- [`tfl_ai_schema()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_schema.md)
  : The schema text of a drafting task

- [`tfl_ai_study_init()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_study_init.md)
  : Start a study folder for drafted report files

- [`tfl_ai_style_adopt()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_style_adopt.md)
  : Adopt conventions learned from past TFLs

- [`tfl_ai_style_diff()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_style_diff.md)
  : Set what an agent learned from past TFLs against the company
  standard

- [`tfl_ai_style_prompt()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_style_prompt.md)
  : A learning kit for an AI agent to write a company's hints from its
  past TFLs

- [`tfl_ai_style_read()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_style_read.md)
  : Read the company's hints an AI agent wrote from its past TFLs

- [`tfl_ai_tasks()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_tasks.md)
  : The tasks AI-assisted drafting knows

- [`tfl_ai_unpack()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_unpack.md)
  : Write an AI assistant's answer into a study's spec files

- [`tfl_ai_write_requests()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_write_requests.md)
  : Write a study's requests, one file a request

- [`tfl_rtf_style_scan()`](https://ichirio.github.io/tflplanner/reference/tfl_rtf_style_scan.md)
  : The look of a folder of RTF reports, as numbers

- [`tfl_rtf_style_tables()`](https://ichirio.github.io/tflplanner/reference/tfl_rtf_style_tables.md)
  : The tables of a folder of past RTF reports, one row each

- [`tflplanner_ai_manual()`](https://ichirio.github.io/tflplanner/reference/tflplanner_ai_manual.md)
  : The AI assistant manual that ships with this package
