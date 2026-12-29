# A figure's and a listing's preview, worked out in an R of their own
# (.own_r_start(), R/own_r.R); the screen takes the result in (R/srv_add_report.R,
# R/srv_double.R).  Both run in the study's code context, from the study as it
# was at the press.

# -> list(a = the ARD read or made for it (.preview_ard(); NULL: the figure
# reads none), png = its pages' files in `dir`, or error = the words for it)
.figure_preview <- function(study, id, kept, dir) {
  words <- function(x) tr(x, tflplanner_language())
  p <- study$planner
  .with_study_context(study$path, {
    a <- NULL
    tryCatch({
      r <- tflspec::tfl_resolve_output(p$spec$outputs[[id]], p$spec$study)
      d <- .tpl_data_cols(study$path, p)
      names(d) <- tolower(names(d))
      # a figure that reads an ARD (forest_hr): the ARD of its analyses made
      # for the preview, as a table template's preview makes its own (not
      # the report's own ARD file, which may not be made); tfl_content_run() adds
      # the helpers (ard_stats ...) when it has `ard`
      src <- .fig_ard_source(p, id)
      if (src$kind %in% c("own", "table")) {
        got <- .preview_ard(study, src$id, kept)
        if (is.null(got$ard)) stop(paste(words("The preview's ARD could not be made:"), got$error), call. = FALSE)
        a <- got
        d$ard <- a$ard
      }
      # (the study: the figure draws its report's set's subjects only, as
      # its program does -- canon 11-15; a set tflspec cannot make them
      # for stops with its message, said below as any error of the preview)
      .local_study_rounding(p$spec$study)
      g <- tflspec::tfl_content_run(r, d, study = .content_study(r, p$spec$study))
      save <- getExportedValue("ggplot2", "ggsave")
      dir.create(dir, recursive = TRUE, showWarnings = FALSE)
      # (a figure of several pages: a list of plots, each its own page)
      f <- vapply(.fig_page_list(g), function(x) {
        f <- tempfile("tplfig", tmpdir = dir, fileext = ".png")
        save(f, x, width = 7.3, height = 4.2, dpi = 110)
        f
      }, "")
      list(a = a, png = unname(f))
    }, error = function(e) list(a = a, error = .error_text(e, words)))
  })
}

# -> list(pages = preview_listing()'s) or list(error = the words for it)
.listing_preview <- function(study, id) {
  .with_study_context(study$path, {
    tryCatch(list(pages = preview_listing(study, id)),
             error = function(e) list(error = .error_text(e, function(x) tr(x, tflplanner_language()))))
  })
}
