# The table builder's form kept by report (R/srv_builder.R: bform_keep(),
# bform_restore()): a report opened again and the same since is drawn from
# it -- nothing built, its inputs' ids the ones it had (tflplanner#1203 G2).

# What the form is drawn from, compared whole: the report's definition (the
# md5 of .program_def_md5(), #1221: the report, the study's rows and
# settings it reads, the study's copy of its series, the code options), the
# ARD the form reads (`m`), the language, the builder's case, and the cards
# added or switched off here, and whether the report is new since the last
# save (none of them in the study).  NULL: not kept (no definition).
.bform_cache_key <- function(p, id, m, lang, case = NULL, added = NULL, off = NULL,
                             fresh = FALSE) {
  def <- tryCatch(.program_def_md5(p, id), error = function(e) NULL)
  if (is.null(def)) return(NULL)
  # (the report list too: the program's key reads this report's rows alone
  # since #1203 G3, but the form reads every report's -- the outputs drawn
  # anew after another report's edit)
  # (and the study's tokens, whose values the program's key leaves out, #749, and
  # its code lists, of which the key has those the program asks for)
  def <- c(def, rlang::hash(list(p$outputs, p$sheets$tokens, p$spec$study$codelists)))
  # (the ARD as bmeta compares it: when it was made and its log are the
  # preview's, not the form's)
  if (is.list(m)) m <- m[setdiff(names(m), c("fetched", "log"))]
  list(def = def, m = m, lang = lang, case = case, added = added, off = off,
       fresh = isTRUE(fresh))
}

# The builder's state a drawing sets (bform): put back with the form
.bform_kept <- c("fresh", "id", "st", "exc", "own_tpl", "last", "meta", "hdr", "hdr_n",
                 "hidden", "total_kind", "tpl", "made", "items", "filter_where", "dots_drawn")
