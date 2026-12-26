# tflplanner and tflspec that do not belong together (8-7-1-2, 1-1-2-1).
#
# Every commit of a branch has the same version number, so an installer can
# keep one package of the pair while the other moves on, and tflplanner's
# `tflspec (>= ...)` does not notice.  Two checks say so, with one message:
# - the SPEC form tflplanner was made for -- its bundled sample's study.yml
#   `spec_version`, which the sample-sync tests keep true -- against the one
#   the installed tflspec reads (tflspec::.spec_version), when the app starts
#   and when a study is made (.check_pair());
# - the bundled sample that does not read (create_sample_study()): the same
#   form, other commits.  The sample is never the user's file.

# The SPEC form tflplanner was made for: its sample's `spec_version`; NA
# when it cannot be read (no check then)
.planner_spec_version <- function() {
  f <- system.file("sample", .sample_id, "study.yml", package = "tflplanner")
  v <- if (nzchar(f)) tryCatch(yaml::read_yaml(f)$spec_version, error = function(e) NULL)
  v <- suppressWarnings(as.integer(v))
  if (length(v) == 1L) v else NA_integer_
}

# Stop when tflplanner and the installed tflspec are made for different
# SPEC forms: which one is older, both versions and commits, the command
# that installs the pair.
.check_pair <- function(planner = .planner_spec_version(),
                        spec = .tflspec_spec_version(), lang = .console_language()) {
  spec <- suppressWarnings(as.integer(spec))
  if (length(planner) != 1L || is.na(planner) || length(spec) != 1L || is.na(spec) ||
      planner == spec) {
    return(invisible(TRUE))
  }
  why <- sprintf(tr("tflplanner is made for the SPEC form %s; the installed tflspec reads the form %s. The older package is %s.", lang),
                 planner, spec, if (planner < spec) "tflplanner" else "tflspec")
  stop(.pair_condition(why, lang = lang))
}

# The error of a pair that does not belong together: `why`, then the two
# packages, the command, and `detail` (the original error) when there is
# one.  `versions`: .running_versions()'s table of the two.
.pair_condition <- function(why, detail = NULL, lang = .console_language(),
                            versions = .running_versions(c("tflplanner", "tflspec"))$packages) {
  msg <- c(paste(tr("tflplanner and tflspec do not belong together.", lang), why,
                 sep = if (identical(lang, "ja")) "" else " "),
           .pair_versions_lines(versions, lang),
           tr("Restart R, then install the two together:", lang),
           paste0("  ", .pair_install_command(.pair_ref(versions))),
           if (length(detail)) c(tr("The error:", lang), paste0("  ", detail)))
  structure(class = c("tflplanner_pair_mismatch", "error", "condition"),
            list(message = paste(msg, collapse = "\n"), call = NULL))
}

# One line per package: its version and commit (short), or "installed from
# a file" when it has none
.pair_versions_lines <- function(v, lang = .console_language()) {
  vapply(seq_len(nrow(v)), function(i) {
    how <- switch(if (is.na(v$kind[i])) "none" else v$kind[i],
                  dev = paste0(sprintf(tr("commit %s", lang), v$sha[i]),
                               if (!is.na(v$ref[i])) paste0(" (", v$ref[i], ")")),
                  tag = v$ref[i],
                  tr("installed from a file", lang))
    sprintf("  %s %s, %s", v$package[i], v$version[i], how)
  }, "")
}

# The branch to install the pair from: tflplanner's (RemoteRef), else
# tflspec's; a release tag gives the latest release, none (or HEAD) main
.pair_ref <- function(v) {
  for (i in seq_len(nrow(v))) {
    if (identical(v$kind[i], "tag")) return("*release")
    r <- v$ref[i]
    if (identical(v$kind[i], "dev") && !is.na(r) && nzchar(r)) {
      return(if (r %in% c("HEAD", "main")) NA_character_ else r)
    }
  }
  NA_character_
}

# The one command that installs the three packages of `ref` (NA: main), in
# their order.  remotes compares the commit of each named package, not its
# version, so a package of the same version number is installed again when
# its commit differs; `upgrade = "never"` asks nothing about the others.
.pair_install_command <- function(ref = NA_character_) {
  at <- if (is.na(ref)) "" else paste0("@", ref)
  sprintf("remotes::install_github(c(%s), upgrade = \"never\")",
          paste0("\"", .upstream, at, "\"", collapse = ", "))
}
