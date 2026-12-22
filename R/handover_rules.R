# The rules results_contract, results_current and check_blocks (D9), each a
# function of the shape of the argument fn of checkit::rule(): fn(path,
# files, ...) gives a data.frame with the columns rule, status, path and
# detail, one row for each finding. Zero rows means PASS. A row MAY have the
# status SKIP: the rule could not compare. The rule blocks_list is in
# blocks_static.R.
#
# results_contract and results_current read the results files of the newest
# label, and of each label of handover_needs(). check_blocks reads the values
# file of the newest label that has one and that of the newest draft. The
# results files are on the disk, because git ignores the results folder, so the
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
  found <- glob_in(path, drafts)
  found <- found[dir.exists(found) & grepl(draft_pattern, basename(found))]
  if (length(found) == 0) {
    return(NULL)
  }
  found <- found[order(basename(found), method = "radix")]
  newest <- found[length(found)]
  return(list(
    folder = relative_to(newest, path),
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
  found <- basename(glob_in(path, versions))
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

# One SKIP row of the rule `rule` for each unique file of `file`, the absent results
# files of a project with blocks_only: true. `values` holds the values file of each
# element, and `by` what needs it. With the values file, the results file is on
# another computer, and the rules results_current and check_blocks check the stamp.
# Without it no stamp was checked, so the row is that of needed_rows().
elsewhere_rows <- function(path, rule, file, values, by) {
  there <- utils::file_test("-f", file.path(path, values))
  away <- file %in% file[there]
  files <- unique(file[away])
  stamps <- vapply(
    files,
    function(f) {
      return(paste(unique(values[there & file == f]), collapse = " and "))
    },
    character(1),
    USE.NAMES = FALSE
  )
  return(rbind(
    handover_row(
      rule,
      "SKIP",
      files,
      paste0(
        files,
        " is on another computer. What was checked is the stamp of ",
        stamps,
        recycle0 = TRUE
      )
    ),
    needed_rows(rule, file[!away], by[!away], "SKIP")
  ))
}

# The results files to check and the findings on absent files, a list with
# `files`, `labels`, `needed` and `rows`. `labels` gives the labels of each file,
# and `needed` those of handover_needs(). `files` are the files of label_results() of the newest
# label and of each label of handover_needs(), each file once. `rows` has one
# row for each label of handover_needs() with no results file: a FAIL, or a
# SKIP of elsewhere_rows() when `blocks_only` is TRUE. With no file of the newest label and no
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
  needed <- needs$label
  absent <- lengths(of_label[needs$label]) == 0
  needs <- needs[absent, , drop = FALSE]
  wanted <- vapply(
    needs$label,
    function(l) return(paste(fill_template(results, l), collapse = " or ")),
    character(1),
    USE.NAMES = FALSE
  )
  rows <- if (isTRUE(blocks_only)) {
    values <- fill_template_each(blocks_values, needs$label)
    elsewhere_rows(path, rule, wanted, values, needs$by)
  } else {
    needed_rows(rule, wanted, needs$by)
  }
  newest_absent <- is.na(label) || length(of_label[[label]]) == 0
  if (newest_absent && nrow(rows) == 0) {
    detail <- if (is.na(label)) {
      paste0("no version matches ", versions)
    } else {
      paste0("no results file for ", label)
    }
    rows <- handover_row(rule, "SKIP", "", detail)
  }
  labels <- lapply(files, function(f) {
    has <- vapply(of_label, function(x) return(f %in% x), logical(1))
    return(names(of_label)[has])
  })
  names(labels) <- files
  return(list(
    files = files,
    labels = labels,
    needed = needed,
    rows = rows
  ))
}

# The row of check_results() for the version of the manifest of the results
# object `x`, which MUST be one of `labels`, the labels of its folder. No row
# without a manifest, because check_results() fails that.
version_row <- function(x, labels) {
  manifest <- manifest_of(x)
  if (!is.list(manifest)) {
    return(NULL)
  }
  version <- manifest[["version"]]
  failure <- if (is_one_string(version) && version %in% labels) {
    character(0)
  } else {
    paste0(
      "the manifest has ",
      if (is_one_string(version)) {
        paste("the version", encodeString(version, quote = "\""))
      } else {
        "no version"
      },
      ", and the label of the folder is ",
      paste(labels, collapse = " or ")
    )
  }
  return(result_row("version", failure, ""))
}

# The results files of the label `label`: the matches on the disk of each
# template of `results`, with {version} filled, relative to `path`, in
# radix order. A folder does not count.
label_results <- function(path, label, results) {
  found <- unlist(lapply(fill_template(results, label), function(t) {
    return(glob_in(path, t))
  }))
  found <- found[!dir.exists(found)]
  return(sort(unique(relative_to(found, path)), method = "radix"))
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
# "<sub-rule>: <detail>", also the sub-rule of version_row(), and a file with no FAIL and a SKIP gives one SKIP
# row that lists the SKIPs. A file with only PASS gives no row. A file that
# qs2 cannot read gives a FAIL. results_files() gives the rows when the
# results file is absent: a FAIL when a values file or a draft needs it, and
# else a SKIP. `blocks_only = TRUE` is for a project that has the values
# file and no results file: it gives the SKIP of elsewhere_rows() in place of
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
  blocks_only = FALSE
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
    checked <- rbind(
      check_results(x, home = NULL),
      version_row(x, found$labels[[f]])
    )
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
# results_contract. With `blocks_only = TRUE`, the rule also compares the stamp of
# each values file, see stamp_rows().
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
  blocks_only = FALSE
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
  if (isTRUE(blocks_only)) {
    rows <- c(rows, stamp_rows(path, found$needed, blocks_values, inert))
  }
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
    checked <- rule_results_current(x, path)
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

# The rows of results_current on the stamps of the values files `blocks_values` of
# the labels `labels`, a list: source_md5 of each stamp against the files of `path`,
# without the names `inert`. A values file without a valid stamp fails.
stamp_rows <- function(path, labels, blocks_values, inert) {
  rule <- "results_current"
  file <- unique(fill_template_each(blocks_values, labels))
  there <- utils::file_test("-f", file.path(path, file))
  return(lapply(file[there], function(f) {
    values <- read_results_file(path, f)
    stamp <- attr(values, stamp_attribute, exact = TRUE)
    fault <- stamp_fault(stamp)
    if (!is.null(fault)) {
      return(handover_row(rule, "FAIL", f, paste0(f, ": ", fault)))
    }
    x <- list(manifest = list(source_md5 = stamp[["source_md5"]]))
    checked <- rule_results_current(without_inert(x, inert), path)
    if (checked$status == "PASS") {
      return(NULL)
    }
    detail <- paste0(f, ": ", checked$detail)
    return(handover_row(rule, checked$status, f, detail))
  }))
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

# The rule check_blocks (D9): values_fault() finds no fault in the values file
# `blocks_values` of newest_blocks_label() and in that of the analysis version
# of the newest draft folder. So the names of the values are those of the
# blocks of `blocks_file`, and neither the code of the blocks nor the results
# file changed after the write. The rule parses `blocks_file` and runs none of
# its code. The results file is `results_file`, a template with {version}, or the
# one that the stamp names when `results_file` is "". With
# `blocks_only = TRUE`, an absent results file is not compared.
#
# One FAIL row for each values file with a fault. One SKIP row when there is
# no label or no values file. One more SKIP row when the newest draft folder
# has no values file of its own analysis version.
#
# Open choice: the older values file of a draft counts too, because txt() of
# that draft stops on it.
rule_check_blocks <- function(
  path,
  files,
  versions = "results/*",
  version_pattern = "^(v[0-9]{3})$",
  blocks_file = "manuscript/blocks.R",
  blocks_values = "results/{version}/blocks.qs2",
  results_file = "",
  drafts = "manuscript/built/*",
  draft_pattern = "^(v[0-9]{3})_m[0-9]{2}$",
  blocks_only = FALSE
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
  bv <- fill_template(blocks_values, label)
  if (!utils::file_test("-f", file.path(path, bv))) {
    return(handover_row(rule, "SKIP", bv, paste0(bv, " is absent")))
  }
  draft <- newest_draft(path, drafts, draft_pattern)
  labels <- unique(c(label, draft$analysis))
  own <- fill_template_each(blocks_values, labels)
  there <- utils::file_test("-f", file.path(path, own))
  rows <- lapply(labels[there], function(l) {
    return(values_rows(
      path,
      fill_template(blocks_file, l),
      fill_template(blocks_values, l),
      results_or_null(path, fill_template(results_file, l)),
      blocks_only
    ))
  })
  gone <- own[!there]
  return(rbind(
    do.call(rbind, rows),
    needed_rows(rule, gone, rep(draft$folder, length(gone)), "SKIP")
  ))
}

# The results file `rf` in the folder `path`, or NULL when `rf` is "". A reader then
# takes the file that the stamp names.
results_or_null <- function(path, rf) {
  return(if (nzchar(rf)) file.path(path, rf))
}

# The FAIL row of check_blocks on the values file `bv` of `path`, against the
# blocks file `bf` and the results file `rf` of results_or_null(), or no row when values_fault()
# finds no fault. The detail gives each path relative to `path`.
values_rows <- function(path, bf, bv, rf, blocks_only) {
  fault <- tryCatch(
    values_fault(
      qs2::qs_read(file.path(path, bv)),
      file.path(path, bf),
      rf,
      blocks_only,
      folder = dirname(file.path(path, bv))
    ),
    error = function(e) return(conditionMessage(e))
  )
  if (is.null(fault)) {
    return(handover_row("check_blocks", "FAIL", character(0), character(0)))
  }
  fault <- relative_to(fault, path)
  return(handover_row("check_blocks", "FAIL", bv, paste0(bv, ": ", fault)))
}
