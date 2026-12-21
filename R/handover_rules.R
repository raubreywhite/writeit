# The rules results_contract, results_current and check_blocks (D9), each a
# function of the shape of the argument fn of checkit::rule(): fn(path,
# files, ...) gives a data.frame with the columns rule, status, path and
# detail, one row for each finding. Zero rows means PASS. A row MAY have the
# status SKIP: the rule could not compare. The rule blocks_list is in
# blocks_static.R.
#
# results_contract and results_current read the results files of the newest
# label, and of each label of handover_needs(). check_blocks reads the values
# file of the newest label that has one. The results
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

# The newest draft folder of the project in `path`: the folders that the
# glob `drafts` matches and whose basename matches the regex
# `draft_pattern`, the last in radix order. The value is a list with
# `folder`, relative to `path`, and `analysis`, capture group 1 of
# `draft_pattern`. NULL when there is no draft folder.
newest_draft <- function(path, drafts, draft_pattern) {
  found <- Sys.glob(file.path(path, drafts))
  found <- found[dir.exists(found) & grepl(draft_pattern, basename(found))]
  if (length(found) == 0) {
    return(NULL)
  }
  found <- found[order(basename(found), method = "radix")]
  newest <- found[length(found)]
  return(list(
    folder = substring(newest, nchar(file.path(path, "")) + 1L),
    analysis = sub(draft_pattern, "\\1", basename(newest))
  ))
}

# The newest label of `versions` and `version_pattern` that has a values file
# `blocks_values`, also when a newer label has none. NA_character_ when no
# label has one.
newest_blocks_label <- function(
  path,
  versions,
  version_pattern,
  blocks_values
) {
  found <- basename(Sys.glob(file.path(path, versions)))
  found <- found[grepl(version_pattern, found)]
  labels <- unique(sub(version_pattern, "\\1", found))
  has <- vapply(
    labels,
    function(l) {
      return(utils::file_test(
        "-f",
        file.path(path, fill_template(blocks_values, l))
      ))
    },
    logical(1)
  )
  labels <- sort(labels[has], method = "radix")
  if (length(labels) == 0) {
    return(NA_character_)
  }
  return(labels[length(labels)])
}

# What needs the results file and the file blocks.R of a label, as a
# data.frame with the columns `label` and `by`, one row for each need: the
# values file of newest_blocks_label(), and the newest draft folder, which
# needs those of its own analysis version. No row when neither exists.
#
# Open choice: only the values file, which write_blocks() names the blocks
# file, is a need. A file blocks.R alone is none, because the author MAY
# write it before the first run.
handover_needs <- function(
  path,
  versions,
  version_pattern,
  blocks_values,
  drafts,
  draft_pattern
) {
  out <- data.frame(label = character(0), by = character(0))
  label <- newest_blocks_label(path, versions, version_pattern, blocks_values)
  if (!is.na(label)) {
    bv <- fill_template(blocks_values, label)
    out <- rbind(out, data.frame(label = label, by = bv))
  }
  draft <- newest_draft(path, drafts, draft_pattern)
  if (!is.null(draft)) {
    out <- rbind(out, data.frame(label = draft$analysis, by = draft$folder))
  }
  return(out)
}

# One row of the rule `rule` for each unique file of `file`, the absent
# files, which names what needs it, the elements of `by`. The status is
# `status`, FAIL by default.
needed_rows <- function(rule, file, by, status = "FAIL") {
  files <- unique(file)
  who <- vapply(
    files,
    function(f) return(paste(by[file == f], collapse = " and ")),
    character(1),
    USE.NAMES = FALSE
  )
  return(handover_row(
    rule,
    status,
    files,
    paste0(files, " is absent, and it is needed by ", who, recycle0 = TRUE)
  ))
}

# The results files to check and the findings on absent files, a list with
# `files` and `rows`. `files` are the files of label_results() of the newest
# label and of each label of handover_needs(), each file once. `rows` has one
# row for each label of handover_needs() with no results file: a FAIL, or a
# SKIP when `blocks_only` is TRUE. With no file of the newest label and no
# such row, `rows` is one SKIP row, also when another label has a file.
results_files <- function(
  path,
  versions,
  version_pattern,
  results,
  rule,
  blocks_values,
  drafts,
  draft_pattern,
  blocks_only
) {
  label <- newest_label(path, versions, version_pattern)
  needs <- handover_needs(
    path,
    versions,
    version_pattern,
    blocks_values,
    drafts,
    draft_pattern
  )
  labels <- unique(c(label[!is.na(label)], needs$label))
  of_label <- lapply(labels, function(l) {
    return(label_results(path, l, results))
  })
  names(of_label) <- labels
  files <- unique(as.character(unlist(of_label)))
  absent <- lengths(of_label[needs$label]) == 0
  needs <- needs[absent, , drop = FALSE]
  wanted <- vapply(
    needs$label,
    function(l) return(paste(fill_template(results, l), collapse = " or ")),
    character(1),
    USE.NAMES = FALSE
  )
  status <- if (isTRUE(blocks_only)) "SKIP" else "FAIL"
  rows <- needed_rows(rule, wanted, needs$by, status)
  newest_absent <- is.na(label) || length(of_label[[label]]) == 0
  if (newest_absent && nrow(rows) == 0) {
    detail <- if (is.na(label)) {
      paste0("no version matches ", versions)
    } else {
      paste0("no results file for ", label)
    }
    rows <- handover_row(rule, "SKIP", "", detail)
  }
  return(list(files = files, rows = rows))
}

# The results files of the label `label`: the matches on the disk of each
# template of `results`, with {version} filled, relative to `path`, in
# radix order. A folder does not count.
label_results <- function(path, label, results) {
  prefix <- file.path(path, "")
  found <- unlist(lapply(fill_template(results, label), function(t) {
    return(Sys.glob(file.path(path, t)))
  }))
  found <- found[!dir.exists(found)]
  return(sort(unique(substring(found, nchar(prefix) + 1L)), method = "radix"))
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
# results_files(), the matches of the templates `results`. A file with a
# FAIL gives one FAIL row that lists each FAIL sub-rule as
# "<sub-rule>: <detail>", and a file with no FAIL and a SKIP gives one SKIP
# row that lists the SKIPs. A file with only PASS gives no row. A file that
# qs2 cannot read gives a FAIL. results_files() gives the rows when the
# results file is absent: a FAIL when a values file or a draft needs it, and
# else a SKIP. `blocks_only = TRUE` is for a project that has the values
# file and no results file: it gives a SKIP that names the file in place of
# the FAIL.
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
  blocks_values = "results/{version}/blocks.qs2",
  drafts = "manuscript/built/*",
  draft_pattern = "^(v[0-9]{3})_m[0-9]{2}$",
  blocks_only = FALSE,
  messages = writeit_messages()
) {
  rule <- "results_contract"
  found <- results_files(
    path,
    versions,
    version_pattern,
    results,
    rule,
    blocks_values,
    drafts,
    draft_pattern,
    blocks_only
  )
  rows <- list(found$rows)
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

# The rule results_current (D9): on each results file of results_files(),
# the sub-rule results_current of check_results(x, home = path), with the
# names `inert` left out of manifest$source_md5 before the comparison. A
# FAIL or a SKIP of the sub-rule gives one row "<file>: <detail>"; a PASS
# gives no row. A file that qs2 cannot read gives a SKIP, because
# results_contract fails it. An absent results file gives the rows of
# results_contract.
rule_results_current_files <- function(
  path,
  files,
  versions = "results/*",
  version_pattern = "^(v[0-9]{3})$",
  results = "results/{version}/results.qs2",
  inert = character(0),
  blocks_values = "results/{version}/blocks.qs2",
  drafts = "manuscript/built/*",
  draft_pattern = "^(v[0-9]{3})_m[0-9]{2}$",
  blocks_only = FALSE,
  messages = writeit_messages()
) {
  rule <- "results_current"
  found <- results_files(
    path,
    versions,
    version_pattern,
    results,
    rule,
    blocks_values,
    drafts,
    draft_pattern,
    blocks_only
  )
  rows <- list(found$rows)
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

# The rule check_blocks (D9): the values file `blocks_values` of
# newest_blocks_label(), read with read_blocks(), has the names of the blocks of
# `blocks_file`, in order. The rule parses `blocks_file` and runs none of
# its code. One SKIP row when there is no label or no values file. One FAIL
# row when read_blocks() stops, when `blocks_file` has no list blocks to
# read, or when the names differ. One more SKIP row when the newest draft
# folder has no values file of its own analysis version.
#
# Open choice: when the draft has an older values file, the rule does not
# compare it, because blocks.R can have new blocks since that version.
rule_check_blocks <- function(
  path,
  files,
  versions = "results/*",
  version_pattern = "^(v[0-9]{3})$",
  blocks_file = "manuscript/blocks.R",
  blocks_values = "results/{version}/blocks.qs2",
  block_call = "writeit::block",
  fake_attribute = "writeit_fake",
  drafts = "manuscript/built/*",
  draft_pattern = "^(v[0-9]{3})_m[0-9]{2}$",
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
  with_values <- newest_blocks_label(
    path,
    versions,
    version_pattern,
    blocks_values
  )
  if (!is.na(with_values)) {
    label <- with_values
  }
  bf <- fill_template(blocks_file, label)
  bv <- fill_template(blocks_values, label)
  if (!utils::file_test("-f", file.path(path, bv))) {
    return(handover_row(rule, "SKIP", bv, paste0(bv, " is absent")))
  }
  draft <- newest_draft(path, drafts, draft_pattern)
  own <- fill_template_each(blocks_values, draft$analysis)
  own <- own[!utils::file_test("-f", file.path(path, own))]
  return(rbind(
    values_rows(rule, path, bf, bv, block_call, fake_attribute),
    needed_rows(rule, own, rep(draft$folder, length(own)), "SKIP")
  ))
}

# The FAIL row of the rule `rule` on the names of the values file `bv` and
# the blocks of the file `bf` of `path`, or no row when they are equal.
values_rows <- function(rule, path, bf, bv, block_call, fake_attribute) {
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
