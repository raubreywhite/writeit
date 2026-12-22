# The rules methods_no_results (D7) and limitations_heading (D8), each a
# function of the shape of the argument fn of checkit::rule(). They read
# the manuscript text of the newest draft, the files of manuscript_files().
#
# A section runs from a heading to the next heading of the same or a
# higher level, so it holds its subsections. A heading is the text of
# md_lines() or docx_lines(), and it matches a name in any case. A heading
# whose level is NA, such as a .docx style HeadingTitle, counts as level 1.

# The default values of selection group M, as in the rule set.
text_manual_pattern <- "^(v[0-9]{3}_m[0-9]{2})_[A-Z]{2,4}[0-9]?(_si)?\\.docx$"
text_built_md <- "^manuscript/built/(v[0-9]{3}_m[0-9]{2})/(resources/)?[^/]+\\.md$"

# The rule methods_no_results (D7): no formatted value of a block is in the
# Methods section of the manuscript text, the section of the heading
# `heading`. The blocks are the calls of writeit::block() in `blocks_file`, and
# their raw values are in `blocks_values`, both templates with {version} of
# the newest label. Each block is formatted as make_checklists() formats
# it. The project formatters are the list `formatters` that the R file
# `formatters_file` assigns, when that file exists, and they win over
# house_formatters().
#
# The rule looks for the section before it looks for the block values, so a
# manuscript without the section fails also when there are no values.
#
# One FAIL row for each file, block and formatted string that the Methods
# section holds. One FAIL row when the newest draft has no manuscript file,
# when no manuscript file has the section, or when `blocks_file` is absent
# and handover_needs() gives a need of it. Else one SKIP row when there is no
# label, no `blocks_file`, no `blocks_values` or no manuscript file.
#
# The values are those of newest_blocks_label() and those of the analysis
# version of the manuscript, manuscript_analysis(). A block with values in
# both gives the strings of both.
#
# Open choice: an absent `blocks_values` is a SKIP also with a draft, as in
# the rule check_blocks. The rule checks the manuscript, and the values are
# what it compares with. Values on which read_blocks() stops give a FAIL. The SKIP of the version of the manuscript stays
# beside the findings on the values of the other version.
rule_methods_no_results <- function(
  path,
  files,
  manual = "manuscript/manual",
  manual_pattern = text_manual_pattern,
  si_pattern = "_si\\.docx$",
  built_md = text_built_md,
  rendered = TRUE,
  versions = "results/*",
  version_pattern = "^(v[0-9]{3})$",
  blocks_file = "manuscript/blocks.R",
  blocks_values = "results/{version}/blocks.qs2",
  formatters_file = "manuscript/formatters.R",
  heading = "Methods",
  drafts = "manuscript/built/*",
  draft_pattern = "^(v[0-9]{3})_m[0-9]{2}$",
  results_file = "",
  blocks_only = FALSE
) {
  rule <- "methods_no_results"
  manuscript <- manuscript_files(
    path,
    files,
    manual,
    manual_pattern,
    si_pattern,
    built_md,
    rendered
  )
  draft <- newest_draft(path, drafts, draft_pattern)
  needs <- handover_needs(
    path,
    versions,
    version_pattern,
    blocks_values,
    drafts,
    draft_pattern
  )
  # `manuscript` can be the files of an older draft, so return before the rule
  # reads their text.
  no_manuscript <- no_manuscript_rows(
    rule,
    manuscript,
    draft,
    manual_pattern,
    built_md
  )
  if (nrow(no_manuscript) > 0) {
    return(no_manuscript)
  }
  absent <- absent_blocks_rows(rule, path, needs, blocks_file)
  lines <- lapply(manuscript, function(f) return(text_lines(path, f)))
  names(lines) <- manuscript
  unread <- manuscript[vapply(lines, is.null, logical(1))]
  text_found <- rbind(
    absent,
    unread_row(rule, unread),
    no_section_row(rule, lines, heading)
  )
  if (nrow(absent) > 0) {
    return(text_found)
  }
  label <- newest_label(path, versions, version_pattern)
  with_values <- newest_blocks_label(
    path,
    versions,
    version_pattern,
    blocks_values
  )
  own <- manuscript_analysis(
    manuscript,
    manual_pattern,
    built_md,
    draft_pattern
  )
  labels <- if (is.na(label)) {
    label
  } else {
    unique(c(if (is.na(with_values)) label else with_values, own[!is.na(own)]))
  }
  got <- lapply(labels, function(l) {
    return(methods_block_strings(
      path,
      l,
      versions,
      version_pattern,
      blocks_file,
      blocks_values,
      formatters_file,
      results_file,
      blocks_only
    ))
  })
  is_row <- vapply(got, is.data.frame, logical(1))
  if (all(is_row)) {
    return(do.call(rbind, c(list(text_found), got)))
  }
  strings <- merge_strings(got[!is_row])
  if (length(manuscript) == 0) {
    return(no_text_row(rule))
  }
  out <- c(list(text_found), got[is_row])
  for (f in setdiff(manuscript, unread)) {
    out[[length(out) + 1]] <- methods_hits(f, lines[[f]], strings, heading)
  }
  return(do.call(rbind, out))
}

# The FAIL rows of methods_no_results on the file `f` with the lines `lines`
# of text_lines(): one row for each string of `strings` of merge_strings()
# that the section `heading` holds.
methods_hits <- function(f, lines, strings, heading) {
  inside <- section_mask(lines, heading)
  text <- norm_text(paste(lines$text[inside], collapse = "\n"))
  rows <- lapply(names(strings), function(name) {
    found <- vapply(strings[[name]], string_found, logical(1), text = text)
    hit <- strings[[name]][found]
    return(text_row(
      "methods_no_results",
      "FAIL",
      rep(f, length(hit)),
      paste0(
        f,
        ": the ",
        heading,
        " section holds the value \"",
        hit,
        "\" of the block \"",
        name,
        "\", and a result value belongs in the Results section",
        recycle0 = TRUE
      )
    ))
  })
  return(do.call(rbind, rows))
}

# One FAIL row of the rule `rule` when the newest draft folder `draft` of
# newest_draft() has no file in `manuscript`, the value of
# manuscript_files(). That value can be the files of an older draft, whose
# key sorts before the name of `draft`. No row when `draft` is NULL.
no_manuscript_rows <- function(
  rule,
  manuscript,
  draft,
  manual_pattern,
  built_md
) {
  none <- text_row(rule, "FAIL", character(0), character(0))
  if (is.null(draft)) {
    return(none)
  }
  if (length(manuscript) > 0) {
    key <- manuscript_key(manuscript, manual_pattern, built_md)
    both <- sort(c(basename(draft$folder), key), method = "radix")
    if (both[2] == key) {
      return(none)
    }
  }
  return(text_row(
    rule,
    "FAIL",
    draft$folder,
    paste0(
      draft$folder,
      ": the newest draft has no manuscript file, so there is no text to check"
    )
  ))
}

# The draft key of the files `manuscript` of manuscript_files(), which share
# one key.
manuscript_key <- function(manuscript, manual_pattern, built_md) {
  first <- manuscript[1]
  if (grepl(built_md, first)) {
    return(sub(built_md, "\\1", first))
  }
  return(sub(manual_pattern, "\\1", basename(first)))
}

# The analysis version of the files `manuscript` of manuscript_files(), from
# their draft key and `draft_pattern`. NA_character_ when there is no file or
# the key does not match.
manuscript_analysis <- function(
  manuscript,
  manual_pattern,
  built_md,
  draft_pattern
) {
  if (length(manuscript) == 0) {
    return(NA_character_)
  }
  key <- manuscript_key(manuscript, manual_pattern, built_md)
  return(analysis_of(key, draft_pattern))
}

# The one SKIP row of the rule `rule` when there is no draft and no
# manuscript file.
no_text_row <- function(rule) {
  return(text_row(
    rule,
    "SKIP",
    "",
    "there is no draft and no manuscript file, so there is no text to check"
  ))
}

# One FAIL row of the rule `rule` when no manuscript file has a section of
# the heading `heading`. `lines` holds the value of text_lines() of each
# file, named by file. No row when there is no file. One file with it is enough,
# because a supplement has no such section. No row when R cannot read a
# file, because that file can hold the section and fails on its own.
no_section_row <- function(rule, lines, heading) {
  has <- vapply(
    lines,
    function(x) {
      return(is.null(x) || length(section_starts(x, heading)) > 0)
    },
    logical(1)
  )
  file <- if (any(has)) character(0) else utils::head(names(lines), 1)
  return(text_row(
    rule,
    "FAIL",
    file,
    paste0(
      file,
      ": no manuscript file of this draft has the heading \"",
      heading,
      "\". Add it, or give the heading of that section in the parameter ",
      "heading",
      recycle0 = TRUE
    )
  ))
}

# The named lists of strings `x`, one for each label, as one named list: each
# name once, with each of its strings once.
merge_strings <- function(x) {
  all <- do.call(c, x)
  names <- unique(names(all))
  out <- lapply(names, function(n) {
    return(unique(unlist(all[names(all) == n], use.names = FALSE)))
  })
  return(stats::setNames(out, names))
}

# The formatted strings of the blocks of the label `label` for
# methods_no_results, as a named
# list with one character vector for each block, or a data.frame with one
# SKIP or FAIL row when the rule cannot get them.
methods_block_strings <- function(
  path,
  label,
  versions,
  version_pattern,
  blocks_file,
  blocks_values,
  formatters_file,
  results_file,
  blocks_only
) {
  rule <- "methods_no_results"
  if (is.na(label)) {
    return(text_row(
      rule,
      "SKIP",
      "",
      paste0(
        "there is no label, because no entry ",
        versions,
        " matches ",
        version_pattern,
        ", so there are no block values"
      )
    ))
  }
  bf <- fill_template(blocks_file, label)
  bv <- fill_template(blocks_values, label)
  ff <- fill_template(formatters_file, label)
  rf <- results_beside(fill_template(results_file, label), bv)
  for (f in c(bf, bv)) {
    if (!file.exists(file.path(path, f))) {
      return(text_row(rule, "SKIP", f, paste0("there is no file ", f)))
    }
  }
  elements <- blocks_elements_of_file(file.path(path, bf))
  if (is.null(elements)) {
    return(text_row(
      rule,
      "SKIP",
      bf,
      gsub(
        file.path(path, ""),
        "",
        blocks_code(file.path(path, bf))$fault,
        fixed = TRUE
      )
    ))
  }
  formatters <- file_formatters_list(path, ff)
  if (is.null(formatters)) {
    return(text_row(
      rule,
      "FAIL",
      ff,
      paste0(
        ff,
        ": R cannot run it, or it does not assign `formatters`, a named ",
        "list of functions"
      )
    ))
  }
  return(tryCatch(
    block_strings(
      elements,
      read_blocks(
        file.path(path, bv),
        file.path(path, bf),
        file.path(path, rf),
        blocks_only
      ),
      formatters
    ),
    error = function(e) {
      return(text_row(
        rule,
        "FAIL",
        bv,
        paste0(
          bv,
          ": the rule cannot format the block values, because of the error: ",
          gsub(file.path(path, ""), "", conditionMessage(e), fixed = TRUE)
        )
      ))
    }
  ))
}

# The formatted strings of each block of `elements` of
# blocks_elements_of_file(), from the values `values` of read_blocks(): a
# named list, one character vector of unique strings for each block, NA and
# blank strings left out.
block_strings <- function(elements, values, formatters) {
  out <- list()
  for (name in names(elements)) {
    e <- elements[[name]]
    if (!e$is_block || !is_formatter_name(e$format)) {
      next
    }
    value <- format_block(name, e$format, values[[name]], formatters)
    s <- unique(formatted_strings(value))
    out[[name]] <- s[!is.na(s) & nzchar(trimws(s))]
  }
  return(out)
}

# The list `formatters` that the R file `file` of `path` assigns: an empty
# list when the file does not exist, and NULL when R cannot run the file or
# the file gives no named list of functions.
file_formatters_list <- function(path, file) {
  full <- file.path(path, file)
  if (!file.exists(full) || dir.exists(full)) {
    return(list())
  }
  env <- new.env(parent = globalenv())
  ok <- tryCatch(
    {
      sys.source(full, envir = env)
      TRUE
    },
    error = function(e) return(FALSE)
  )
  out <- get0("formatters", envir = env, inherits = FALSE)
  good <- ok &&
    is.list(out) &&
    (length(out) == 0 ||
      (!is.null(names(out)) &&
        all(nzchar(names(out))) &&
        all(vapply(out, is.function, logical(1)))))
  if (!good) {
    return(NULL)
  }
  return(out)
}

# The rule limitations_heading (D8): in each manuscript file with a
# heading `heading`, that section holds a heading whose text holds `word`,
# in any case. One FAIL row for each file without one. One FAIL row when the
# newest draft has no manuscript file, or when no manuscript file has the
# section. One SKIP row when there is no draft and no manuscript file.
rule_limitations_heading <- function(
  path,
  files,
  manual = "manuscript/manual",
  manual_pattern = text_manual_pattern,
  si_pattern = "_si\\.docx$",
  built_md = text_built_md,
  rendered = TRUE,
  heading = "Discussion",
  word = "limitation",
  drafts = "manuscript/built/*",
  draft_pattern = "^(v[0-9]{3})_m[0-9]{2}$"
) {
  rule <- "limitations_heading"
  manuscript <- manuscript_files(
    path,
    files,
    manual,
    manual_pattern,
    si_pattern,
    built_md,
    rendered
  )
  draft <- newest_draft(path, drafts, draft_pattern)
  absent <- no_manuscript_rows(
    rule,
    manuscript,
    draft,
    manual_pattern,
    built_md
  )
  if (nrow(absent) > 0) {
    return(absent)
  }
  if (length(manuscript) == 0) {
    return(no_text_row(rule))
  }
  bad <- character(0)
  of_file <- lapply(manuscript, function(f) return(text_lines(path, f)))
  names(of_file) <- manuscript
  unread <- manuscript[vapply(of_file, is.null, logical(1))]
  for (f in setdiff(manuscript, unread)) {
    lines <- of_file[[f]]
    starts <- section_starts(lines, heading)
    has_word <- !is.na(lines$heading) &
      grepl(tolower(word), tolower(lines$heading), fixed = TRUE)
    for (s in starts) {
      inside <- section_mask(lines, heading, s)
      if (!any(inside & has_word)) {
        bad <- c(bad, f)
        break
      }
    }
  }
  return(rbind(
    unread_row(rule, unread),
    no_section_row(rule, of_file, heading),
    text_row(
      rule,
      "FAIL",
      bad,
      paste0(
        bad,
        ": the ",
        heading,
        " section has no heading that holds the word \"",
        word,
        "\"",
        recycle0 = TRUE
      )
    )
  ))
}

# The lines of the manuscript file `file` of `path`, as md_lines() or
# docx_lines() give them, or NULL when R cannot read a .docx file.
text_lines <- function(path, file) {
  full <- file.path(path, file)
  if (grepl("\\.docx$", file, ignore.case = TRUE)) {
    return(tryCatch(docx_lines(full), error = function(e) return(NULL)))
  }
  return(md_lines(full))
}

# The index of each heading of `lines` whose text is `heading`, in any
# case.
section_starts <- function(lines, heading) {
  return(which(
    !is.na(lines$heading) &
      tolower(trimws(lines$heading)) == tolower(heading)
  ))
}

# TRUE for each line of `lines` inside a section of the heading `heading`:
# the lines after that heading, up to the next heading of the same or a
# higher level. `starts` gives the headings, by default each heading
# `heading`.
section_mask <- function(
  lines,
  heading,
  starts = section_starts(lines, heading)
) {
  n <- length(lines$text)
  level <- lines$level
  level[!is.na(lines$heading) & is.na(level)] <- 1L
  ends <- !is.na(lines$heading)
  inside <- rep(FALSE, n)
  for (s in starts) {
    later <- which(ends & seq_len(n) > s & level <= level[s])
    last <- if (length(later) > 0) later[1] - 1L else n
    if (last > s) {
      inside[seq(s + 1L, last)] <- TRUE
    }
  }
  return(inside)
}

# The findings of the rule `rule` with the status `status`, one row for
# each element of `path`.
text_row <- function(rule, status, path, detail) {
  return(data.frame(
    rule = rep(rule, length(path)),
    status = rep(status, length(path)),
    path = path,
    detail = detail
  ))
}

# One FAIL row of the rule `rule` for each .docx file `file` that R cannot
# read.
unread_row <- function(rule, file) {
  return(text_row(
    rule,
    "FAIL",
    file,
    paste0(
      file,
      ": R cannot read its text, because it is not a .docx file with ",
      "word/document.xml",
      recycle0 = TRUE
    )
  ))
}
