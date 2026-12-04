# The rules results_contract, results_current and check_blocks (D9), each a
# function of the shape of the argument fn of checkit::rule(): fn(path,
# files, ...) gives a data.frame with the columns rule, status, path and
# detail, one row for each finding. Zero rows means PASS. A row MAY have the
# status SKIP: the rule could not compare. The rule blocks_list is in
# blocks_static.R.
#
# Each rule reads the newest label of newest_label() only. The results
# files are on the disk, because git ignores the results folder, so the
# rules read the disk and not `files`.

# The findings of the rule `rule` with the status `status`, one row for each
# element of `path`.
handover_row <- function(rule, status, path, detail) {
  return(data.frame(
    rule = rep(rule, length(path)),
    status = rep(status, length(path)),
    path = path,
    detail = detail
  ))
}

# The rows `rows`, a list of handover_row() values, as one data.frame.
handover_rows <- function(rule, rows) {
  if (length(rows) == 0) {
    return(handover_row(rule, "FAIL", character(0), character(0)))
  }
  return(do.call(rbind, unname(rows)))
}

# The results files of the newest label: the matches on the disk of each
# template of `results`, with {version} filled, relative to `path`, in
# radix order. A folder does not count. The value is a list with `label`
# and `files`, or a data.frame with one SKIP row of the rule `rule` when
# there is no label or no file.
results_files <- function(path, versions, version_pattern, results, rule) {
  label <- newest_label(path, versions, version_pattern)
  if (is.na(label)) {
    return(handover_row(
      rule,
      "SKIP",
      "",
      paste0("no version matches ", versions)
    ))
  }
  prefix <- file.path(path, "")
  found <- unlist(lapply(fill_template(results, label), function(t) {
    return(Sys.glob(file.path(path, t)))
  }))
  found <- found[!dir.exists(found)]
  files <- sort(unique(substring(found, nchar(prefix) + 1L)), method = "radix")
  if (length(files) == 0) {
    return(handover_row(
      rule,
      "SKIP",
      "",
      paste0("no results file for ", label)
    ))
  }
  return(list(label = label, files = files))
}

# The value of the results file `file` of `path`, or NULL when qs2 cannot
# read it.
read_results_file <- function(path, file) {
  return(tryCatch(
    qs2::qs_read(file.path(path, file)),
    error = function(e) return(NULL)
  ))
}

# The rule results_contract (D9): check_results() on each results file of
# the newest label, the matches of the templates `results`. A file with a
# FAIL gives one FAIL row that lists each FAIL sub-rule as
# "<sub-rule>: <detail>", and a file with no FAIL and a SKIP gives one SKIP
# row that lists the SKIPs. A file with only PASS gives no row. A file that
# qs2 cannot read gives a FAIL. No label or no file gives one SKIP row.
#
# The sub-rule results_current of check_results() is left out: with home
# NULL it is always a SKIP, and the rule results_current compares the md5
# values with the files of the project.
rule_results_contract <- function(
  path,
  files,
  versions = "results/*",
  version_pattern = "^(v[0-9]{3})$",
  results = "results/{version}/results.qs2",
  messages = writeit_messages()
) {
  rule <- "results_contract"
  found <- results_files(path, versions, version_pattern, results, rule)
  if (is.data.frame(found)) {
    return(found)
  }
  rows <- list()
  for (f in found$files) {
    x <- read_results_file(path, f)
    if (is.null(x)) {
      rows[[f]] <- handover_row(
        rule,
        "FAIL",
        f,
        paste0(f, ": qs2 cannot read it")
      )
      next
    }
    checked <- check_results(x, home = NULL, messages = messages)
    checked <- checked[checked$rule != "results_current", , drop = FALSE]
    for (status in c("FAIL", "SKIP")) {
      hit <- checked[checked$status == status, , drop = FALSE]
      if (nrow(hit) > 0) {
        rows[[f]] <- handover_row(
          rule,
          status,
          f,
          paste0(
            f,
            ": ",
            paste(hit$rule, hit$detail, sep = ": ", collapse = "; ")
          )
        )
        break
      }
    }
  }
  return(handover_rows(rule, rows))
}

# The rule results_current (D9): on each results file of the newest label,
# the sub-rule results_current of check_results(x, home = path), with the
# names `inert` left out of manifest$source_md5 before the comparison. A
# FAIL or a SKIP of the sub-rule gives one row "<file>: <detail>"; a PASS
# gives no row. A file that qs2 cannot read gives a SKIP, because
# results_contract fails it. No label or no file gives one SKIP row.
rule_results_current_files <- function(
  path,
  files,
  versions = "results/*",
  version_pattern = "^(v[0-9]{3})$",
  results = "results/{version}/results.qs2",
  inert = character(0),
  messages = writeit_messages()
) {
  rule <- "results_current"
  found <- results_files(path, versions, version_pattern, results, rule)
  if (is.data.frame(found)) {
    return(found)
  }
  rows <- list()
  for (f in found$files) {
    x <- read_results_file(path, f)
    if (is.null(x)) {
      rows[[f]] <- handover_row(
        rule,
        "SKIP",
        f,
        paste0(f, ": qs2 cannot read it")
      )
      next
    }
    x <- without_inert(x, inert)
    checked <- rule_results_current(x, path, messages)
    if (checked$status != "PASS") {
      rows[[f]] <- handover_row(
        rule,
        checked$status,
        f,
        paste0(f, ": ", checked$detail)
      )
    }
  }
  return(handover_rows(rule, rows))
}

# The results object `x` with the names `inert` left out of
# manifest$source_md5. `x` stays as it is when it has no such vector.
without_inert <- function(x, inert) {
  if (length(inert) == 0 || !is.list(x) || !is.list(x[["manifest"]])) {
    return(x)
  }
  md5 <- x[["manifest"]][["source_md5"]]
  if (!is.character(md5) || is.null(names(md5))) {
    return(x)
  }
  x[["manifest"]][["source_md5"]] <- md5[!names(md5) %in% inert]
  return(x)
}

# The rule check_blocks (D9): the values file `blocks_values` of the newest
# label, read with read_blocks(), has the names of the blocks of
# `blocks_file`, in order. The rule parses `blocks_file` and runs none of
# its code. One SKIP row when there is no label or no values file. One FAIL
# row when read_blocks() stops, when `blocks_file` has no list blocks to
# read, or when the names differ.
rule_check_blocks <- function(
  path,
  files,
  versions = "results/*",
  version_pattern = "^(v[0-9]{3})$",
  blocks_file = "manuscript/blocks.R",
  blocks_values = "results/{version}/blocks.qs2",
  block_call = "writeit::block",
  fake_attribute = "writeit_fake",
  messages = writeit_messages()
) {
  rule <- "check_blocks"
  label <- newest_label(path, versions, version_pattern)
  if (is.na(label)) {
    return(handover_row(
      rule,
      "SKIP",
      "",
      paste0("no version matches ", versions)
    ))
  }
  bf <- fill_template(blocks_file, label)
  bv <- fill_template(blocks_values, label)
  if (!utils::file_test("-f", file.path(path, bv))) {
    return(handover_row(rule, "SKIP", bv, paste0(bv, " is absent")))
  }
  values <- tryCatch(
    read_blocks(file.path(path, bv), fake_attribute),
    error = function(e) return(structure(conditionMessage(e), class = "failed"))
  )
  if (inherits(values, "failed")) {
    return(handover_row(rule, "FAIL", bv, paste0(bv, ": ", unclass(values))))
  }
  elements <- blocks_elements_of_file(file.path(path, bf), str2lang(block_call))
  if (is.null(elements)) {
    return(handover_row(
      rule,
      "FAIL",
      bf,
      paste0(
        bf,
        ": there is no list blocks to read, which needs one assignment ",
        "blocks <- list(...) in a file that parses"
      )
    ))
  }
  have <- names(values)
  if (is.null(have)) {
    have <- character(0)
  }
  want <- names(elements)
  if (!identical(have, want)) {
    return(handover_row(
      rule,
      "FAIL",
      bv,
      paste0(
        bv,
        ": the names of the values are ",
        names_text(have),
        ", and the names of the blocks of ",
        bf,
        " are ",
        names_text(want),
        ". Make the values again"
      )
    ))
  }
  return(handover_row(rule, "FAIL", character(0), character(0)))
}

# The names `x` as one text: each name in quotes, separated by commas, or
# "none".
names_text <- function(x) {
  if (length(x) == 0) {
    return("none")
  }
  return(paste(encodeString(x, quote = "\""), collapse = ", "))
}
