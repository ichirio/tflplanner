# (the sample study with its KM figure as "KM", its forest plot as "FOREST", and
# with `plots` a box plot, a trend and a scatter added to it)
fc_study <- function(plots = FALSE, env = parent.frame()) {
  s <- suppressMessages(sample_study_copy(local_home(env)))
  if (plots) {
    args <- list(f_box = c("param: SYSBP", "value: AVAL"), f_trend = c("param: SYSBP", "value: AVAL"),
                 f_scatter_ref = c("where: !r PARAMCD == \"SYSBP\" & AVISITN == 2", "x: BASE", "y: AVAL"))
    for (n in names(args)) {
      writeLines(c("spec_version: 3", paste0("id: X-", n), "kind: figure", paste("label:", n), "template:",
                   paste0("  ", c(paste0("name: tflspec_v1/", n), "population: SAF", "from: ADVS", "by: TRT01A", args[[n]]))),
                 file.path(s$path, "spec", "outputs", paste0("X-", n, ".yml")))
    }
    s <- suppressMessages(open_study(s$path))
  }
  out <- s$planner$spec$outputs
  of <- function(tpl) names(Filter(function(o) identical(basename(o$template$name %||% ""), tpl), out))[1L]
  list(study = s, KM = of("f_km"), FOREST = of("f_forest_hr"), BOX = of("f_box"), TREND = of("f_trend"), SCATTER = of("f_scatter_ref"))
}
