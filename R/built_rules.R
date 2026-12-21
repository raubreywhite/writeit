# The rules built_layout, built_outputs_current, built_reads_own_version and
# draft_names, each a function of the shape of the argument fn of
# checkit::rule(): fn(path, files, ...) gives a data.frame with the columns
# rule, status, path and detail, one row for each finding. Zero rows means
# PASS, except for the first three rules below: with a draft and no
# finding, each gives one PASS row, see built_pass(). The rules read `files$entries`, the files and folders of the checkit
# scope, except built_outputs_current, which reads the disk, because git
# ignores the results folder.
#
# The first three rules read the draft folder of the newest label of
# newest_label() only. Without a label, or without the draft folder of the
# label, there is no draft, and each gives one SKIP row in place of a PASS,
# see built_skip() and built_pass(). A label that `analysis_pattern` does not
# match stops the rule, because then the parameters of the rule set are
# wrong.

# The findings of the rule `rule` with the status FAIL, one row for each
# element of `path`.
built_row <- function(rule, path, detail) {
  return(data.frame(
    rule = rep(rule, length(path)),
    status = rep("FAIL", length(path)),
    path = path,
    detail = detail
  ))
}

# The one PASS row of the rule `rule` when it has no finding, or the
# findings `found` unchanged. With no finding and no draft folder `draft` in
# `path`, it is one SKIP row. The detail is the PASS text of the registry
# with the paths of the newest draft filled in: the runner keeps a PASS row
# that the rule gives, and adds no fix to it.
built_pass <- function(rule, found, detail, path, draft) {
  if (nrow(found) > 0) {
    return(found)
  }
  if (!dir.exists(file.path(path, draft))) {
    return(data.frame(
      rule = rule,
      status = "SKIP",
      path = "",
      detail = paste0("there is no draft, because there is no folder ", draft)
    ))
  }
  return(data.frame(rule = rule, status = "PASS", path = "", detail = detail))
}

# The one SKIP row of the rule `rule` when no entry of `versions` matches
# `version_pattern`: there is no draft to read. A rule with nothing to check
# does not give PASS. When `versions` holds more than one template, the
# detail names each, separated by ", ", so that the value stays one row.
built_skip <- function(rule, versions, version_pattern) {
  return(data.frame(
    rule = rule,
    status = "SKIP",
    path = "",
    detail = paste0(
      "there is no draft, because no entry ",
      paste(versions, collapse = ", "),
      " matches ",
      version_pattern
    )
  ))
}

# The entries of the checkit scope `files`.
scope_entries <- function(files) {
  entries <- files$entries
  if (!is.character(entries)) {
    stop(
      "`files` must be the checkit scope, a list with the element `entries`.",
      call. = FALSE
    )
  }
  return(entries)
}

# The label, the analysis version and the draft folder of the newest label
# of the project in `path`, as a list with `label`, `analysis` and `draft`.
# `label` is NA when no entry of `versions` matches.
built_selection <- function(
  path,
  versions,
  version_pattern,
  analysis_pattern,
  draft
) {
  label <- newest_label(path, versions, version_pattern)
  if (is.na(label)) {
    return(list(label = label, analysis = NA_character_, draft = NA_character_))
  }
  analysis <- analysis_of(label, analysis_pattern)
  if (is.na(analysis)) {
    stop(
      "The label \"",
      label,
      "\" does not match `analysis_pattern` ",
      analysis_pattern,
      ".",
      call. = FALSE
    )
  }
  return(list(
    label = label,
    analysis = analysis,
    draft = fill_template(draft, label, analysis)
  ))
}

# The rule built_layout: the top of the draft folder of the newest label
# holds only .docx files other than reference.docx, output copies (see
# is_output_name()), the folder `resources` and the frozen manifests
# *.frozen.md5 of freeze_built(). One FAIL per other file or folder, in
# radix order. The scope leaves out the Word lock files ~$*. The detail
# does not name the manifest, because freeze_built() writes it last.
rule_built_layout <- function(
  path,
  files,
  versions = "manuscript/built/*",
  version_pattern = "^(v[0-9]{3}_m[0-9]{2})$",
  draft = "manuscript/built/{version}",
  resources = "resources",
  messages = writeit_messages()
) {
  entries <- scope_entries(files)
  label <- newest_label(path, versions, version_pattern)
  if (is.na(label)) {
    return(built_skip("built_layout", versions, version_pattern))
  }
  built <- fill_template(draft, label)
  top <- entries[dirname(entries) == built]
  folder <- dir.exists(file.path(path, top))
  name <- basename(top)
  ok <- (folder & name == resources) |
    (!folder &
      ((grepl("\\.docx$", name) & name != "reference.docx") |
        is_output_name(name) |
        grepl("\\.frozen\\.md5$", name)))
  bad <- sort(top[!ok], method = "radix")
  found <- built_row(
    "built_layout",
    bad,
    paste0(
      bad,
      ": the top of ",
      built,
      "/ holds only the .docx files, the copies of ",
      message_text(messages, "copy_outputs"),
      " and the folder ",
      resources,
      "/",
      recycle0 = TRUE
    )
  )
  return(built_pass(
    "built_layout",
    found,
    pass_built_layout(list(draft = built, resources = resources), messages),
    path,
    built
  ))
}

# The rule built_outputs_current, the part about the copies: each file of
# the folder `outputs` has a copy of the same name and md5 at the top of the
# draft folder, and no file there has an output name that `outputs` lacks.
# A draft folder without the folder `outputs` gives one FAIL. A missing
# folder holds no file. The findings come in four groups: the absent folder
# `outputs`, the missing copies, the copies that differ, and the stale
# output names.
rule_built_outputs_current <- function(
  path,
  files,
  versions = "manuscript/built/*",
  version_pattern = "^(v[0-9]{3}_m[0-9]{2})$",
  analysis_pattern = "^(v[0-9]{3})_m[0-9]{2}$",
  draft = "manuscript/built/{version}",
  outputs = "results/{analysis}/output"
) {
  rule <- "built_outputs_current"
  s <- built_selection(path, versions, version_pattern, analysis_pattern, draft)
  if (is.na(s$label)) {
    return(built_skip(rule, versions, version_pattern))
  }
  output <- fill_template(outputs, s$label, s$analysis)
  built <- s$draft
  found <- top_files(file.path(path, output))
  copies <- top_files(file.path(path, built))
  missing <- found[!found %in% copies]
  both <- found[found %in% copies]
  md5_output <- unname(tools::md5sum(file.path(path, output, both)))
  md5_built <- unname(tools::md5sum(file.path(path, built, both)))
  differs <- both[md5_output != md5_built]
  stale <- copies[is_output_name(copies) & !copies %in% found]
  at <- function(x) return(paste0(built, "/", x, recycle0 = TRUE))
  absent <- output[
    dir.exists(file.path(path, built)) & !dir.exists(file.path(path, output))
  ]
  found <- rbind(
    built_row(
      rule,
      absent,
      paste0(
        absent,
        ": the output folder is absent, and the draft ",
        built,
        " needs it",
        recycle0 = TRUE
      )
    ),
    built_row(
      rule,
      at(missing),
      paste0(
        at(missing),
        ": there is no copy of ",
        output,
        "/",
        missing,
        recycle0 = TRUE
      )
    ),
    built_row(
      rule,
      at(differs),
      paste0(
        at(differs),
        ": the copy differs from ",
        output,
        "/",
        differs,
        recycle0 = TRUE
      )
    ),
    built_row(
      rule,
      at(stale),
      paste0(
        at(stale),
        ": an output name that is not in ",
        output,
        "/",
        recycle0 = TRUE
      )
    )
  )
  return(built_pass(
    rule,
    found,
    pass_built_outputs_current(list(outputs = output, draft = built)),
    path,
    built
  ))
}

# The rule built_reads_own_version: each call of `calls` in a .R, .r, .qmd
# or .Rmd file under the draft folder of the newest label reads the
# analysis version of that label. `calls` names each function in full,
# "pkg::fn", and gives the name of the argument that holds the version.
# A call of pkg::fn, pkg:::fn or the bare fn counts. A call passes when its
# argument is one string that equals the analysis version, or that holds it
# as a whole part of a path split on "/". A variable, another string and a
# call without the argument fail. An output copy at the top of the draft
# folder is not read. One FAIL per file with a failed call, and one per
# file that R cannot parse.
rule_built_reads_own_version <- function(
  path,
  files,
  versions = "manuscript/built/*",
  version_pattern = "^(v[0-9]{3}_m[0-9]{2})$",
  analysis_pattern = "^(v[0-9]{3})_m[0-9]{2}$",
  draft = "manuscript/built/{version}",
  calls = c("writeit::txt" = "path", "writeit::read_blocks" = "path")
) {
  rule <- "built_reads_own_version"
  check_calls(calls)
  entries <- scope_entries(files)
  s <- built_selection(path, versions, version_pattern, analysis_pattern, draft)
  if (is.na(s$label)) {
    return(built_skip(rule, versions, version_pattern))
  }
  inside <- startsWith(entries, paste0(s$draft, "/"))
  copy <- dirname(entries) == s$draft & is_output_name(basename(entries))
  code <- entries[
    inside &
      grepl("\\.(R|r|qmd|Rmd)$", entries) &
      !copy &
      !dir.exists(file.path(path, entries))
  ]
  out <- list()
  for (f in code) {
    exprs <- manuscript_code(file.path(path, f))
    if (is.null(exprs)) {
      out[[f]] <- built_row(rule, f, paste0(f, ": R cannot parse it"))
      next
    }
    bad <- calls_not_reading(exprs, calls, s$analysis)
    if (length(bad) > 0) {
      out[[f]] <- built_row(
        rule,
        f,
        paste0(
          f,
          ": a manuscript in ",
          s$draft,
          "/ reads only the version \"",
          s$analysis,
          "\", and these calls do not: ",
          paste(unique(bad), collapse = "; ")
        )
      )
    }
  }
  if (length(out) == 0) {
    return(built_pass(
      rule,
      built_row(rule, character(0), character(0)),
      pass_built_reads_own_version(list(calls = calls, draft = s$draft)),
      path,
      s$draft
    ))
  }
  return(do.call(rbind, unname(out)))
}

# Stops unless `calls` is a named character vector of argument names, each
# name "pkg::fn" or "fn".
check_calls <- function(calls) {
  ok <- is.character(calls) &&
    !anyNA(calls) &&
    all(nzchar(calls)) &&
    !is.null(names(calls)) &&
    all(grepl(
      "^([A-Za-z.][A-Za-z0-9._]*::)?[A-Za-z.][A-Za-z0-9._]*$",
      names(calls)
    ))
  if (!ok) {
    stop(
      "`calls` must be a named character vector, such as ",
      "c(\"writeit::txt\" = \"path\"): each name a function, as pkg::fn, ",
      "and each value the name of its argument that holds the version.",
      call. = FALSE
    )
  }
  return(invisible(calls))
}

# The deparsed calls of the expressions `exprs` that do not read the
# analysis version `analysis`, for the functions and arguments of `calls`.
# The calls come in the order of `calls`, and in the order of the code for
# each function.
calls_not_reading <- function(exprs, calls, analysis) {
  bad <- character(0)
  for (full in names(calls)) {
    parts <- strsplit(full, "::", fixed = TRUE)[[1]]
    pkg <- if (length(parts) == 2) parts[1] else NA_character_
    fn <- parts[length(parts)]
    target <- call_target(pkg, fn)
    found <- find_calls(exprs, function(cl) return(is_call_of(cl, pkg, fn)))
    for (cl in found) {
      value <- call_argument(cl, target, calls[[full]])
      if (!reads_version(value, analysis)) {
        bad <- c(bad, paste(deparse(cl), collapse = " "))
      }
    }
  }
  return(bad)
}

# The function `fn` of the package `pkg`, or NULL when `pkg` is NA, is not
# installed, or has no function `fn`.
call_target <- function(pkg, fn) {
  if (is.na(pkg) || !requireNamespace(pkg, quietly = TRUE)) {
    return(NULL)
  }
  return(get0(
    fn,
    envir = asNamespace(pkg),
    mode = "function",
    inherits = FALSE
  ))
}

# TRUE when `cl` is a call of fn(), pkg::fn() or pkg:::fn().
is_call_of <- function(cl, pkg, fn) {
  f <- cl[[1]]
  if (identical(f, as.name(fn))) {
    return(TRUE)
  }
  if (is.na(pkg) || !is.call(f) || length(f) != 3) {
    return(FALSE)
  }
  return(
    as.character(f[[1]]) %in%
      c("::", ":::") &&
      identical(f[[2]], as.name(pkg)) &&
      identical(f[[3]], as.name(fn))
  )
}

# The argument `arg` of the call `cl`: by name or by position after
# match.call() against the function `target`, or by name only when
# `target` is NULL. NULL when the call has no such argument, or when R
# cannot match the call to `target`.
call_argument <- function(cl, target, arg) {
  if (is.null(target)) {
    args <- as.list(cl)[-1]
    if (is.null(names(args)) || !arg %in% names(args)) {
      return(NULL)
    }
    return(args[[arg]])
  }
  matched <- tryCatch(match.call(target, cl), error = function(e) return(NULL))
  return(matched[[arg]])
}

# TRUE when `value` is one string that equals `analysis`, or that holds it
# as a whole part of a path split on "/".
reads_version <- function(value, analysis) {
  if (!is.character(value) || length(value) != 1 || is.na(value)) {
    return(FALSE)
  }
  return(analysis %in% strsplit(value, "/", fixed = TRUE)[[1]])
}

# Every call in `x` for which `test` is TRUE, in the order of the code. Only
# calls are walked, because a missing argument (as in x[, 1]) cannot be
# bound to a variable.
find_calls <- function(x, test) {
  out <- list()
  if (is.call(x) && test(x)) {
    out <- list(x)
  }
  if (is.call(x) || is.expression(x)) {
    parts <- as.list(x)
    for (i in seq_along(parts)) {
      if (is.call(parts[[i]])) {
        out <- c(out, find_calls(parts[[i]], test))
      }
    }
  }
  return(out)
}

# The R code of one manuscript file as an expression, or NULL when R cannot
# parse it. For .qmd and .Rmd, it is the code of the R chunks that
# knitr::purl() extracts, and the inline R code.
manuscript_code <- function(file) {
  if (grepl("\\.[rR]$", file)) {
    return(parse_or_null(file))
  }
  out <- tempfile(fileext = ".R")
  on.exit(unlink(out), add = TRUE)
  ok <- tryCatch(
    {
      knitr::purl(
        file,
        output = out,
        quiet = TRUE,
        documentation = 0,
        envir = new.env()
      )
      TRUE
    },
    error = function(e) return(FALSE)
  )
  if (!ok) {
    return(NULL)
  }
  chunks <- parse_or_null(out)
  inline <- tryCatch(
    parse(text = inline_code(file), keep.source = FALSE),
    error = function(e) return(NULL)
  )
  if (is.null(chunks) || is.null(inline)) {
    return(NULL)
  }
  return(c(chunks, inline))
}

# The inline R code of a markdown file: `r code` and `{r} code`. The first
# pattern is the one that knitr uses.
inline_code <- function(file) {
  text <- paste(readLines(file, warn = FALSE), collapse = "\n")
  # Each pattern with the number of the group that holds the code. The
  # second pattern MUST NOT match the fence of a chunk, ```{r}.
  patterns <- list(
    list(knitr::all_patterns$md$inline.code, "\\3"),
    list("(?<!`)`\\{r\\}[ \\t]+([^`]+)`", "\\1")
  )
  code <- character(0)
  for (p in patterns) {
    hits <- regmatches(text, gregexpr(p[[1]], text, perl = TRUE))[[1]]
    code <- c(code, sub(p[[1]], p[[2]], hits, perl = TRUE))
  }
  return(code)
}

# The words of the default patterns of draft_names. A pattern of the rule
# set that is not a default is named as the regular expression.
draft_pattern_words <- c(
  "^v[0-9]{3}_m[0-9]{2}$" = "v, three digits, _m and two digits, such as v001_m01",
  "^v[0-9]{3}_m[0-9]{2}_[A-Z]{2,4}[0-9]?(_si)?\\.docx$" = paste(
    "v, three digits, _m, two digits, _, two to four capital letters, an",
    "optional digit, an optional _si and .docx, such as v001_m01_AB.docx or",
    "v001_m01_AB_si.docx"
  )
)

# The pattern `pattern` in words: the words of draft_pattern_words, or
# "a match of the regular expression <pattern>".
pattern_in_words <- function(pattern) {
  if (pattern %in% names(draft_pattern_words)) {
    return(draft_pattern_words[[pattern]])
  }
  return(paste("a match of the regular expression", pattern))
}

# The rule draft_names (D6): each folder at the top of `built` has a name
# that matches `draft_pattern`, and each .docx file at the top of `manual`
# has a name that matches `manual_pattern`. It checks names only: it does
# not check that a coauthor file has its base draft. One FAIL per folder,
# then one per file, each in radix order. One SKIP when `built` has no
# folder and `manual` has no .docx file. The scope leaves out the Word lock
# files ~$*.
rule_draft_names <- function(
  path,
  files,
  built = "manuscript/built",
  draft_pattern = "^v[0-9]{3}_m[0-9]{2}$",
  manual = "manuscript/manual",
  manual_pattern = "^v[0-9]{3}_m[0-9]{2}_[A-Z]{2,4}[0-9]?(_si)?\\.docx$"
) {
  rule <- "draft_names"
  entries <- scope_entries(files)
  is_dir <- dir.exists(file.path(path, entries))
  folders <- entries[dirname(entries) == built & is_dir]
  docx <- entries[
    dirname(entries) == manual &
      !is_dir &
      grepl("\\.docx$", entries, ignore.case = TRUE)
  ]
  if (length(folders) == 0 && length(docx) == 0) {
    return(data.frame(
      rule = rule,
      status = "SKIP",
      path = "",
      detail = paste0(
        "there is no draft, because there is no folder in ",
        built,
        "/ and no .docx file in ",
        manual,
        "/"
      )
    ))
  }
  folders <- sort(
    folders[!grepl(draft_pattern, basename(folders))],
    method = "radix"
  )
  docx <- sort(docx[!grepl(manual_pattern, basename(docx))], method = "radix")
  return(rbind(
    built_row(
      rule,
      folders,
      paste0(
        folders,
        ": the name of a draft folder in ",
        built,
        "/ is ",
        pattern_in_words(draft_pattern),
        recycle0 = TRUE
      )
    ),
    built_row(
      rule,
      docx,
      paste0(
        docx,
        ": the name of a Word file in ",
        manual,
        "/ is ",
        pattern_in_words(manual_pattern),
        recycle0 = TRUE
      )
    )
  ))
}
