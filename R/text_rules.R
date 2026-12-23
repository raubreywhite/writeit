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

# The rule methods_no_results (D7): no formatted value of a block that is a result,
# see is_result(), is in the Methods section of the manuscript text, the section of the heading
# `heading`. The blocks are the calls of writeit::block() in `blocks_file`, and
# their raw values are in `blocks_values`, both templates with {version} of
# the newest label. Each block is formatted as make_checklists() formats
# it, and a block without a format gives no string. The project formatters are
# those of read_formatters() for `formatters_file`, when that file exists.
#
# The rule looks for the section before it looks for the block values, so a
# manuscript without the section fails also when there are no values.
#
# One FAIL row for each file, block and formatted string that the Methods
# section holds and is_result() takes. One FAIL row when the newest draft has no manuscript file,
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

# The strings of block_strings() for the label `label`, as a named list with one character vector for each block, or a data.frame with one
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
  rf <- results_or_null(path, fill_template(results_file, label))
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
      relative_to(blocks_code(file.path(path, bf))$fault, path)
    ))
  }
  return(tryCatch(
    block_strings(
      elements,
      read_blocks(
        file.path(path, bv),
        file.path(path, bf),
        rf,
        blocks_only
      ),
      read_formatters(file_or_null(file.path(path, ff)))
    ),
    error = function(e) {
      return(text_row(
        rule,
        "FAIL",
        bv,
        paste0(
          bv,
          ": the rule cannot format the block values, because of the error: ",
          relative_to(conditionMessage(e), path)
        )
      ))
    }
  ))
}

# The formatted strings of each block of `elements` of
# blocks_elements_of_file(), from the values `values` of read_blocks(): a
# named list, one character vector of unique strings for each block, only those
# of is_result().
block_strings <- function(elements, values, formatters) {
  out <- list()
  for (name in names(elements)) {
    e <- elements[[name]]
    if (!e$is_block || !is_formatter_name(e$format)) {
      next
    }
    value <- format_block(name, e$format, values[[name]], formatters)
    s <- unique(formatted_strings(value))
    out[[name]] <- s[!is.na(s) & is_result(s)]
  }
  return(out)
}

# One number in a string of plain_signs(): a sign, digits with a comma or a space as
# the thousands separator, decimals and a percent sign, each optional.
number_pattern <- paste0(
  "[-+]?(?:[0-9]{1,3}(?:[, ][0-9]{3})+(?:\\.[0-9]+)?|",
  "[0-9]+(?:\\.[0-9]+)?|\\.[0-9]+)(?: ?%)?"
)

# The same number with decimals, which are not optional.
decimal_pattern <- paste0(
  "[-+]?(?:[0-9]{1,3}(?:[, ][0-9]{3})+|[0-9]+)?\\.[0-9]+(?: ?%)?"
)

# Two numbers with "to" or a comma between them, of which one or both have decimals: "18
# to 64" is a label.
word_separator <- "(?: to |, ?)"
word_range <- paste0(
  "(?:",
  decimal_pattern,
  word_separator,
  number_pattern,
  "|",
  number_pattern,
  word_separator,
  decimal_pattern,
  ")"
)

# Two decimals with a dash between them. A version such as "2.1-0" has a whole number, so
# both need decimals. hyphen_range has no space, as the version "1.1-35.5" has none.
dash_range <- paste0(decimal_pattern, "(?: - ?|- )", decimal_pattern)
hyphen_range <- paste0(decimal_pattern, "-", decimal_pattern)
range_pattern <- paste0(
  "(?:",
  word_range,
  "|",
  dash_range,
  "|",
  hyphen_range,
  ")"
)

# TRUE for each formatted string of `x` that is a result, which a Methods section
# MUST NOT hold: an interval, a p-value, a number of three or more significant
# digits, or a number with a number in brackets. The string is the whole cell, so
# "Aged 18.5 to 24.9" is a label and no result.
is_result <- function(x) {
  x <- without_note_marks(plain_signs(x))
  return(is_interval(x) | is_p_value(x) | is_long_number(x) | is_number_pair(x))
}

# The strings `x` as norm_text() gives them, with "-" for each minus sign and dash,
# and a space for the narrow no-break space. A dash from U+2012 to U+2015
# between two numbers, such as the en dash of a range, gets spaces, because a version has
# a hyphen there.
plain_signs <- function(x) {
  x <- gsub(
    "(?<=[0-9%])[\u2012-\u2015](?=[-+.0-9\u2212])",
    " - ",
    x,
    perl = TRUE
  )
  x <- gsub("[\u2010-\u2015\u2212]", "-", x, perl = TRUE)
  return(norm_text(gsub("\u202f", " ", x, fixed = TRUE)))
}

# The strings `x` without their footnote marks: a superscript such as "^a^", or signs such as
# "*" and a dagger, after a digit, "%" or a closing bracket. A superscript also goes at the
# end and before a bracket, so the unit of "24.5 kg/m^2^ (22.1 to 26.2)" has no digit.
without_note_marks <- function(x) {
  after <- "(?<=[0-9%)\\]])"
  sup <- "\\^[^\\s^]+\\^"
  marks <- paste0(
    after,
    "(?:",
    sup,
    "|[*\u2020\u2021\u00a7\u00b6]+)(?![0-9.])|",
    sup,
    "(?=$|\\s*[(\\[])"
  )
  return(gsub(marks, "", x, perl = TRUE))
}

# One to four words without a digit and without a bracket, such as " percentage points".
unit_words <- "(?: [^\\s0-9()\\[\\]]+){1,4}"

# TRUE for each string of plain_signs() that is an interval and nothing else: the two
# numbers with an optional label in front and optional brackets. The label is CI or CrI,
# with or without a percentage, such as "95% CI" and "90% CrI". The interval is alone or in
# brackets after an estimate, as the house formatter ci writes it. The estimate MAY have
# unit_words after it, when it has decimals or the interval has a label: "12 weeks (0.4 to
# 1.2)" is a label of a time. The form of the house formatter effect counts too, such as
# "(0.80 points, 95% CI 0.46 to 1.16, p < 0.001)". A string that is one
# number with a thousands separator, such as "1,234.5", is no interval. Nor is
# hyphen_range of two numbers without a sign, when it has no percent sign, no bracket and
# no label, because "1.1-35.5" can be a version.
is_interval <- function(x) {
  ci <- "(?:[0-9.]+ ?% ?)?Cr?I:? ?"
  label <- paste0("(?:", ci, ")?")
  alone <- paste0("^[(\\[]?", label, "[(\\[]?", range_pattern, "[)\\]]?$")
  after_estimate <- paste0(
    "^",
    number_pattern,
    " ?[(\\[]",
    label,
    range_pattern,
    "[)\\]]$"
  )
  with_unit <- paste0(
    "^(?:",
    c(decimal_pattern, number_pattern),
    ")",
    unit_words,
    " ?[(\\[]",
    c(label, ci),
    range_pattern,
    "[)\\]]$"
  )
  effect <- paste0(
    "^\\(",
    number_pattern,
    "(?:",
    unit_words,
    ")?, ",
    ci,
    range_pattern,
    "(?:, p [=<] [0-9.]+)?\\)$"
  )
  one_number <- paste0("^", number_pattern, "$")
  bare_hyphen <- paste0("^(?![-+])", hyphen_range, "$")
  may_be_version <- grepl(bare_hyphen, x, perl = TRUE) &
    !grepl("-[-+]|%", x)
  return(
    grepl(
      paste(c(alone, after_estimate, with_unit, effect), collapse = "|"),
      x,
      perl = TRUE
    ) &
      !grepl(one_number, x, perl = TRUE) &
      !may_be_version
  )
}

# TRUE for each string of plain_signs() that is a number and then a number in brackets,
# as the house formatters n_pct and mean_sd write them: "1,037 (68.7%)", "30.7 (4.8)".
is_number_pair <- function(x) {
  pattern <- paste0("^", number_pattern, " ?\\(", number_pattern, "\\)$")
  return(grepl(pattern, x, perl = TRUE))
}

# TRUE for each string of plain_signs() that holds "p =" or "p <", in any case, also
# with the Markdown marks of "*p* = 0.03". The p of "Group = 2" ends a word and does
# not count.
is_p_value <- function(x) {
  return(grepl(
    "(?<![A-Za-z0-9])p[*_]* ?[=<]",
    x,
    ignore.case = TRUE,
    perl = TRUE
  ))
}

# TRUE for each string of plain_signs() that is one number with three or more
# significant digits, from the first digit that is not 0. A whole number below 1,000
# and a year, a whole number from 1900 to 2100 without a separator, do not count.
# "1,950" is a count.
is_long_number <- function(x) {
  digits <- sub("^0+", "", gsub("[^0-9]", "", x))
  below_1000 <- !grepl(".", x, fixed = TRUE) & nchar(digits) <= 3
  year <- grepl("^(19[0-9]{2}|20[0-9]{2}|2100)$", x)
  return(
    grepl(paste0("^", number_pattern, "$"), x, perl = TRUE) &
      nchar(digits) >= 3 &
      !below_1000 &
      !year
  )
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
# case. The number of a heading does not count, such as that of "2. Methods" and "4.1
# Discussion". A .docx can have a tab after the number, and docx_lines() then gives
# "2Methods".
section_starts <- function(lines, heading) {
  name <- sub("^[0-9]+([.][0-9]+)*[.]?\\s*", "", trimws(lines$heading))
  return(which(!is.na(name) & tolower(name) == tolower(heading)))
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
