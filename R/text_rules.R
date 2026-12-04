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
# `heading`. The blocks are the calls of `block_call` in `blocks_file`, and
# their raw values are in `blocks_values`, both templates with {version} of
# the newest label. Each block is formatted as make_checklists() formats
# it. The project formatters are the list `formatters` that the R file
# `formatters_file` assigns, when that file exists, and they win over
# house_formatters(). A block that the values do not hold is not checked:
# the rule check_blocks fails it.
#
# One SKIP row when there is no label, no `blocks_file` or no
# `blocks_values`. One FAIL row for each file, block and formatted string
# that the Methods section holds.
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
  block_call = "writeit::block",
  fake_attribute = "writeit_fake",
  heading = "Methods",
  messages = writeit_messages()
) {
  rule <- "methods_no_results"
  strings <- methods_block_strings(
    path,
    versions,
    version_pattern,
    blocks_file,
    blocks_values,
    formatters_file,
    block_call,
    fake_attribute,
    messages
  )
  if (is.data.frame(strings)) {
    return(strings)
  }
  manuscript <- manuscript_files(
    path,
    files,
    manual,
    manual_pattern,
    si_pattern,
    built_md,
    rendered
  )
  out <- list(text_row(rule, "FAIL", character(0), character(0)))
  for (f in manuscript) {
    lines <- text_lines(path, f)
    if (is.null(lines)) {
      out[[length(out) + 1]] <- unread_row(rule, f)
      next
    }
    inside <- section_mask(lines, heading)
    text <- norm_text(paste(lines$text[inside], collapse = "\n"))
    for (name in names(strings)) {
      hit <- strings[[name]][vapply(
        strings[[name]],
        string_found,
        logical(1),
        text = text
      )]
      out[[length(out) + 1]] <- text_row(
        rule,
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
      )
    }
  }
  return(do.call(rbind, out))
}

# The formatted strings of the blocks for methods_no_results, as a named
# list with one character vector for each block, or a data.frame with one
# SKIP or FAIL row when the rule cannot get them.
methods_block_strings <- function(
  path,
  versions,
  version_pattern,
  blocks_file,
  blocks_values,
  formatters_file,
  block_call,
  fake_attribute,
  messages
) {
  rule <- "methods_no_results"
  label <- newest_label(path, versions, version_pattern)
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
  for (f in c(bf, bv)) {
    if (!file.exists(file.path(path, f))) {
      return(text_row(rule, "SKIP", f, paste0("there is no file ", f)))
    }
  }
  elements <- blocks_elements_of_file(file.path(path, bf), str2lang(block_call))
  if (is.null(elements)) {
    return(text_row(
      rule,
      "SKIP",
      bf,
      paste0(
        bf,
        ": there is no list blocks to read, which needs one assignment ",
        "blocks <- list(...) in a file that parses"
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
    block_strings(elements, file.path(path, bv), formatters, fake_attribute, messages),
    error = function(e) {
      return(text_row(
        rule,
        "FAIL",
        bv,
        paste0(
          bv,
          ": the rule cannot format the block values, because of the error: ",
          conditionMessage(e)
        )
      ))
    }
  ))
}

# The formatted strings of each block of `elements` of
# blocks_elements_of_file() whose raw value the blocks file `file` holds:
# a named list, one character vector of unique strings for each block, NA
# and blank strings left out.
block_strings <- function(elements, file, formatters, fake_attribute, messages) {
  values <- read_blocks(file, fake_attribute)
  out <- list()
  for (name in names(elements)) {
    e <- elements[[name]]
    if (!e$is_block || !is_formatter_name(e$format)) {
      next
    }
    if (!name %in% names(values)) {
      next
    }
    value <- format_block(name, e$format, values[[name]], formatters, messages)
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
# in any case. One FAIL row for each file without one. One PASS row "there
# is no manuscript text" when there is no manuscript file.
rule_limitations_heading <- function(
  path,
  files,
  manual = "manuscript/manual",
  manual_pattern = text_manual_pattern,
  si_pattern = "_si\\.docx$",
  built_md = text_built_md,
  rendered = TRUE,
  heading = "Discussion",
  word = "limitation"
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
  if (length(manuscript) == 0) {
    return(text_row(rule, "PASS", "", "there is no manuscript text"))
  }
  bad <- character(0)
  unread <- character(0)
  for (f in manuscript) {
    lines <- text_lines(path, f)
    if (is.null(lines)) {
      unread <- c(unread, f)
      next
    }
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
section_mask <- function(lines, heading, starts = section_starts(lines, heading)) {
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
