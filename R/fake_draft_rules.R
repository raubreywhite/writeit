# The rules real_values_used and draft_is_real: a draft with fake values is no paper.
# A project that waits for its run on a server gets a warning. As soon as real values
# of the version exist, the draft fails.
#
# render_built() records whether its values are fake. The rules read that record, and
# not the text or the code of the draft. built_reads_own_version fails a source that
# reads another blocks file than the one of the record.
#
# The runner gives each finding of a rule the level of that rule, so the FAIL and the
# WARN are two rules.

# The newest draft of the project in `path` as list(draft, fake, damaged). `draft` is
# the value of newest_draft(). `fake` is FALSE when the record says that the values are
# real, and NA without a record. A record with a damaged field counts as fake, which is
# the safe side, and `damaged` is the first such field, or character(0).
recorded_draft <- function(path, drafts, draft_pattern) {
  draft <- newest_draft(path, drafts, draft_pattern)
  if (is.null(draft)) {
    return(list(draft = NULL, fake = NA, damaged = character(0)))
  }
  record <- read_rendered(file.path(path, draft$folder))
  if (is.null(record)) {
    return(list(draft = draft, fake = NA, damaged = character(0)))
  }
  damaged <- utils::head(damaged_fields(record), 1)
  return(list(
    draft = draft,
    fake = length(damaged) > 0 || record$fake == "TRUE",
    damaged = damaged
  ))
}

# The one row of the rule `rule` with the status `status` on the draft of `found`, a
# value of recorded_draft() with a damaged field.
damaged_row <- function(rule, status, found) {
  folder <- found$draft$folder
  return(handover_row(
    rule,
    status,
    folder,
    paste0(
      folder,
      ": its record of writeit::render_built() has no valid ",
      found$damaged,
      ", so nothing shows that its values are real"
    )
  ))
}

# The one SKIP row of the rule `rule` when recorded_draft() has no record.
no_record_row <- function(rule, draft) {
  detail <- if (is.null(draft)) {
    "there is no draft"
  } else {
    paste0(draft$folder, " has no record of writeit::render_built()")
  }
  return(handover_row(rule, "SKIP", "", detail))
}

# The rule real_values_used: one FAIL row when the record of the newest draft has a
# damaged field, or when the draft has fake values and a
# file of the glob templates `real_values` for its version has real ones. A file whose
# stamp does not say that it is fake counts as real, which is the safe side.
rule_real_values_used <- function(
  path,
  files,
  real_values = c(
    "results/{version}/blocks.qs2",
    "results/{version}/*/blocks.qs2"
  ),
  drafts = "manuscript/built/*",
  draft_pattern = "^(v[0-9]{3})_m[0-9]{2}$"
) {
  rule <- "real_values_used"
  found <- recorded_draft(path, drafts, draft_pattern)
  if (is.na(found$fake)) {
    return(no_record_row(rule, found$draft))
  }
  if (length(found$damaged) > 0) {
    return(damaged_row(rule, "FAIL", found))
  }
  values <- label_results(path, found$draft$analysis, real_values)
  fake <- vapply(
    values,
    function(f) {
      stamp <- attr(read_results_file(path, f), stamp_attribute, exact = TRUE)
      return(is.list(stamp) && isTRUE(stamp[["fake"]]))
    },
    logical(1)
  )
  real <- values[!fake]
  folder <- found$draft$folder[found$fake && length(real) > 0]
  return(handover_row(
    rule,
    "FAIL",
    folder,
    paste0(
      folder,
      ": the draft has fake values, and ",
      real[1],
      " has real ones",
      recycle0 = TRUE
    )
  ))
}

# The rule draft_is_real: one row when the newest draft has fake values, also when
# real_values_used fails it. The rule set gives it the level warn.
rule_draft_is_real <- function(
  path,
  files,
  drafts = "manuscript/built/*",
  draft_pattern = "^(v[0-9]{3})_m[0-9]{2}$"
) {
  rule <- "draft_is_real"
  found <- recorded_draft(path, drafts, draft_pattern)
  if (is.na(found$fake)) {
    return(no_record_row(rule, found$draft))
  }
  if (length(found$damaged) > 0) {
    return(damaged_row(rule, "WARN", found))
  }
  folder <- found$draft$folder[found$fake]
  return(handover_row(
    rule,
    "WARN",
    folder,
    paste0(folder, ": the draft has fake values", recycle0 = TRUE)
  ))
}
