# The rules built_layout, built_outputs_current, built_reads_own_version and
# draft_names, each a function of the shape of the argument fn of
# checkit::rule(): fn(path, files, ...) gives a data.frame with the columns
# rule, status, path and detail, one row for each finding. Zero rows means
# PASS, except for the first three rules below: with a draft and no
# finding, each gives one PASS row, see built_pass(). The rules read `files$entries`, the files and folders of the checkit
# scope, except built_outputs_current and built_reads_own_version, which read the
# disk, because git can ignore the results folder and a source of a draft.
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
  resources = "resources"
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
      "/ holds only the .docx files, the output copies of ",
      "writeit::render_built()",
      " and the folder ",
      resources,
      "/",
      recycle0 = TRUE
    )
  )
  return(built_pass(
    "built_layout",
    found,
    pass_built_layout(list(draft = built, resources = resources)),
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

# The rule built_reads_own_version: the sources of the newest draft name one values
# file, the `blocks_values` that render_built() recorded. So the record tells whether
# the values of the draft are fake. The rule reads text and no code, so it does not
# matter which function reads a file.
#
# In each .qmd, .Rmd and .R file at the top of resources/, each text of values_texts()
# MUST be one string, character for character: the path from resources/, where Quarto
# runs the code, to that file. Another spelling of the path fails. In
# a file of a folder below, each such text fails, whatever it names. So the rule need
# not know from which folder such a file runs. A comment counts too. One FAIL row for
# each text that fails, with its line. One FAIL row when the recorded file is not one of
# the analysis version of the draft. One SKIP row without a record of the values,
# because draft_current fails that draft.
rule_built_reads_own_version <- function(
  path,
  files,
  versions = "manuscript/built/*",
  version_pattern = "^(v[0-9]{3}_m[0-9]{2})$",
  analysis_pattern = "^(v[0-9]{3})_m[0-9]{2}$",
  draft = "manuscript/built/{version}"
) {
  rule <- "built_reads_own_version"
  s <- built_selection(path, versions, version_pattern, analysis_pattern, draft)
  if (is.na(s$label)) {
    return(built_skip(rule, versions, version_pattern))
  }
  built <- file.path(path, s$draft)
  none <- built_row(rule, character(0), character(0))
  if (!dir.exists(built)) {
    return(built_pass(rule, none, "", path, s$draft))
  }
  recorded <- read_rendered(built)$values
  if (is.null(recorded) || is.na(recorded)) {
    detail <- paste0(
      s$draft,
      " has no record of writeit::render_built() that names its values"
    )
    return(handover_row(rule, "SKIP", "", detail))
  }
  # The one spelling of the path from resources/ to the recorded file.
  up <- strrep("../", length(strsplit(s$draft, "/")[[1]]) + 1)
  right <- paste0(up, recorded)
  # The files on the disk, because git can ignore one that the draft reads.
  sources <- render_sources(built)
  sources <- sources[grepl("\\.(qmd|Rmd|R)$", sources, ignore.case = TRUE)]
  rows <- lapply(sources, function(f) {
    texts <- values_texts(file.path(built, f))
    below <- grepl("/.*/", f)
    texts <- texts[below | texts$text != right, , drop = FALSE]
    file <- paste0(s$draft, "/", f)
    return(built_row(
      rule,
      rep(file, nrow(texts)),
      paste0(
        file,
        ":",
        texts$line,
        ": ",
        encodeString(texts$text, quote = "\""),
        if (below) {
          paste0(
            " is in a folder below ",
            built_resources,
            "/, and only a file at the top of it MAY name the values file"
          )
        } else {
          paste0(
            " is not ",
            encodeString(right, quote = "\""),
            ", the path of the values that writeit::render_built() recorded"
          )
        },
        recycle0 = TRUE
      )
    ))
  })
  of_version <- s$analysis %in% strsplit(recorded, "/")[[1]]
  found <- rbind(
    built_row(
      rule,
      s$draft[!of_version],
      paste0(
        s$draft[!of_version],
        ": writeit::render_built() recorded the values of ",
        recorded,
        ", which is no file of the version ",
        s$analysis,
        recycle0 = TRUE
      )
    ),
    do.call(rbind, c(list(none), rows))
  )
  return(built_pass(
    rule,
    found,
    pass_built_reads_own_version(list(draft = s$draft)),
    path,
    s$draft
  ))
}

# Each piece of text of the file `file` that holds .qs2, as a data.frame with `line` and
# `text`. A piece is a whole run of characters without a space or a quote, such as
# blocks.qs2.bak.
values_texts <- function(file) {
  lines <- readLines(file, warn = FALSE, encoding = "UTF-8")
  found <- regmatches(
    lines,
    gregexpr(
      "[^\\s\"'`]*\\.qs2[^\\s\"'`]*",
      lines,
      perl = TRUE,
      ignore.case = TRUE
    )
  )
  return(data.frame(
    line = rep(seq_along(lines), lengths(found)),
    text = as.character(unlist(found))
  ))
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
