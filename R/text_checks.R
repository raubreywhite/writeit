# The text rules no_em_dash, no_list_lines and no_internal_names, and
# text_notes(). Each reads the .md files of manuscript_files() and cleans
# them with text_clean() first, line by line, so that a line number is the
# line of the file.

# The base patterns of no_internal_names, as in the rule set: a version, a
# spec file, an emulated trial, a data or code file, a results path, a
# snake_case name and a pipeline object.
text_internal_patterns <- c(
  "\\bv[0-9]{3}\\b",
  "spec_v",
  "\\bETT[0-9]",
  "\\.(qs2|rds|xlsx|R|yaml)\\b",
  "results/",
  "\\b[A-Za-z]+_[A-Za-z0-9_]+\\b",
  "plan\\$"
)

# The words and phrases of text_notes() that often mark mannered prose.
text_mannered <- paste0(
  "(?i)\\b(",
  paste(
    c(
      "notably", "importantly", "crucially", "essentially", "indeed",
      "moreover", "furthermore", "additionally", "in other words",
      "it is worth", "note that", "ensures?", "robust(ly)?", "leverag\\w*",
      "comprehensive", "serves? as", "stands? for", "underscor\\w*",
      "highlight\\w*", "nuanced?", "delve\\w*", "pivotal", "intricate",
      "seamless\\w*", "testament", "at a cost", "beside", "showcas\\w*",
      "multifaceted", "foster\\w*", "enhanc\\w*", "garner\\w*",
      "meticulous\\w*", "tapestry", "it is important to", "in summary"
    ),
    collapse = "|"
  ),
  ")\\b"
)

# The corrective contrast of text_notes(): "X, not Y", "not only", "not X
# but Y", "rather than" and "instead of".
text_contrast <- paste0(
  "(?i), not (only )?\\w|\\bnot only\\b|\\bnot \\w+ but\\b|",
  "\\brather than\\b|\\binstead of\\b"
)

# Quoted text, in double or in curly quotation marks. A straight single quote is an apostrophe.
text_quoted <- paste(
  c(
    "\"[^\"]*\"",
    "\u201c[^\u201d]*\u201d",
    "\u2018[^\u2019]*\u2019"
  ),
  collapse = "|"
)

# A reader instruction of text_notes(), a line that tells how to read the paper or where its
# files are:
# - quoted text and a web address, which are skipped
# - a question: the text from the start of its sentence to the question mark
# - "Reading the results", "Read this table" and "how to read"
# - "This section describes"
# - a workbook, and a sheet or a file that the reader has to see or open. "Supplementary File 1"
#   is the label of a publication.
text_instruction <- paste(
  c(
    paste0("(?i)(?:", text_quoted, "|https?://\\S+)(*SKIP)(*F)"),
    paste0("[\\p{L}(](?:", text_quoted, "|[^.!?|\"\u201c\u201d\u2018])*+\\?"),
    paste0(
      "\\bread(?:ing)? (?:the|this|these|each) (?:\\w+ ){0,2}",
      "(?:tables?|figures?|results?|supplement|appendix|panels?|plots?|rows?|columns?)\\b"
    ),
    "\\bhow to read\\b",
    paste0(
      "\\b(?:this|the (?:next|following)) (?:section|supplement|appendix|document) ",
      "(?:describes|covers|explains|presents|shows|lists|contains|holds|gives)\\b"
    ),
    "\\bwork(?:book|sheet)s?\\b",
    paste0(
      "\\b(?:see|open)\\b(?!-)[^.!?]{0,40}?",
      "(?<!supplementary )(?<!supplemental )(?<!additional )\\b(?:sheet|file)s?\\b"
    )
  ),
  collapse = "|"
)

# A clipped sentence of text_notes(): one to three words and a colon that stand for the subject
# and the verb, as in "Censoring: first excess week." A lower-case word or a number follows. A
# heading, a list line and a table line are skipped whole. A list of abbreviations and a marker in
# capitals, such as TODO, are none.
text_clipped <- paste0(
  "^\\s*(?:#|\\||[-*+]\\s|[0-9]+[.)]\\s).*(*SKIP)(*F)|",
  "(?:^|[.!?]\\s+)\\K(?!(?i:(?:[\\w-]+ ){0,2}abbreviations?:))",
  "[A-Z][a-z][\\w-]*(?: [\\w-]+){0,2}:(?= +[a-z0-9])"
)

# The unfinished markers of text_notes().
text_unfinished <- "TODO|\\[VERIFY|NOTE: "

# The lines `x` of an .md file, cleaned, with one element for each line:
# - text: the lines, with an image, an HTML comment and a display math block
#   blank, and each HTML tag and inline math span removed. In
#   a reference section a leading "N. " is removed.
# - ref: TRUE for each line of a reference section, which runs from a
#   heading that holds "references", in any case, to the next heading.
# - lists_ok: TRUE for each line of a section whose level-1 or level-2
#   heading is one of `lists_under`, trimmed and in any case, to the next
#   heading.
# Open choice: `lists_under` is a vector of names, so a name is not split
# at commas; each name is trimmed, and an empty name is dropped.
text_clean <- function(x, lists_under = character(0)) {
  x <- without_images(x)
  open <- cumsum(grepl("<!--", x)) - cumsum(grepl("-->", x))
  x[open > 0 | grepl("-->", x)] <- ""
  x <- gsub("<[^>]+>", "", x)
  one <- grepl("^\\s*\\$\\$.*\\S.*\\$\\$\\s*$", x)
  fence <- grepl("^\\s*\\$\\$", x) & !one
  x[one | fence | cumsum(fence) %% 2 == 1] <- ""
  x <- gsub("\\$[^$]+\\$|\\\\\\(.*?\\\\\\)", "", x, perl = TRUE)
  hd <- grepl("^#", x)
  sect <- cumsum(hd)
  first <- match(sect, sect)
  ref <- sect > 0 &
    (grepl("(?i)^#.*references", x, perl = TRUE) & hd)[first]
  x[ref] <- sub("^\\s*[0-9]+\\.\\s", "", x[ref])
  names_ok <- tolower(trimws(lists_under))
  names_ok <- names_ok[nzchar(names_ok)]
  h12 <- hd & grepl("^#{1,2}\\s", x)
  htext <- tolower(trimws(sub("^#+\\s+", "", x)))
  lists_ok <- sect > 0 & (h12 & htext %in% names_ok)[first]
  return(list(text = x, ref = ref, lists_ok = lists_ok))
}

# An image, ![caption](path) or <img ...>, which can go over the lines of one paragraph.
# Pandoc breaks a long caption so, unless the header has `gfm: {wrap: none}`.
# - The path holds no white space, unless it is in < >. Its brackets come in pairs. After
#   white space, a title in quotes MAY follow it.
# - The tag <img> holds only attributes with a value.
# Text that does not close as an image is none, so the rules read it.
image_pattern <- local({
  # A line break before a blank line or a heading, which ends the paragraph.
  end <- "\\n(?:[ \t]*\\n| {0,3}#{1,6}(?:\\s|$))"
  # One character inside quotes or brackets that is not such a line break.
  one <- function(not) {
    return(paste0(
      "(?:\\\\(?!",
      end,
      ")[\\s\\S]|(?!",
      end,
      ")[^\\\\",
      not,
      "])"
    ))
  }
  quoted <- paste0("(?:\"", one("\""), "*+\"|'", one("'"), "*+')")
  space <- "(?:[ \t]*\\n[ \t]*|[ \t]+)"
  caption <- paste0("(\\[(?:", one("\\[\\]"), "|(?1))*+\\])")
  path <- "(?:<[^<>\\n]*>|((?:\\\\[^\\s]|[^\\s()\\\\]|\\((?2)\\))*+))"
  paste0(
    "(?<!\\\\)!",
    caption,
    "\\(",
    path,
    "(?:",
    space,
    quoted,
    ")?\\)|<img(?:",
    space,
    "[A-Za-z][A-Za-z0-9:_-]*=",
    quoted,
    ")*+[ \t]*\\n?[ \t]*/?>"
  )
})

# The lines `x` without each image of image_pattern. A line keeps its number.
without_images <- function(x) {
  if (!any(grepl("![", x, fixed = TRUE) | grepl("<img", x, fixed = TRUE))) {
    return(x)
  }
  text <- paste(x, collapse = "\n")
  at <- gregexpr(image_pattern, text, perl = TRUE)
  regmatches(text, at) <- lapply(regmatches(text, at), function(hits) {
    return(gsub("[^\n]", "", hits))
  })
  # strsplit() leaves out an empty last line.
  return(strsplit(paste0(text, "\n."), "\n", fixed = TRUE)[[1]][seq_along(x)])
}

# The cleaned lines of the file `file`, as text_clean() gives them.
text_clean_file <- function(file, lists_under = character(0)) {
  return(text_clean(manuscript_lines(file), lists_under))
}

# The first match of the regex `pattern` in each string of `x`.
first_match <- function(x, pattern) {
  return(regmatches(x, regexpr(pattern, x, perl = TRUE)))
}

# The rows of the rule `rule` for the .md files of manuscript_files() in
# `path`: one SKIP row when there is no .md file, and else the FAIL rows of
# `check` for each file. `check` is a function of the cleaned lines of
# text_clean_file() and the file, relative to `path`, and gives a list
# with `line`, the line numbers, and `what`, the text after the line.
text_check_rows <- function(rule, path, files, select, check) {
  manuscript <- do.call(manuscript_files, c(list(path, files), select))
  md <- manuscript[grepl("\\.md$", manuscript)]
  if (length(md) == 0) {
    return(text_row(
      rule,
      "SKIP",
      "",
      "there is no .md file of the newest draft, so there is no text to check"
    ))
  }
  out <- list(text_row(rule, "FAIL", character(0), character(0)))
  for (f in md) {
    hit <- check(f)
    out[[length(out) + 1]] <- text_row(
      rule,
      "FAIL",
      rep(f, length(hit$line)),
      paste0(f, ":", hit$line, ": ", hit$what, recycle0 = TRUE)
    )
  }
  return(do.call(rbind, out))
}

# The rule no_em_dash: one FAIL row for each line of each .md file of the
# newest draft that holds an em dash. One SKIP row when there is no .md
# file.
rule_no_em_dash <- function(
  path,
  files,
  manual = "manuscript/manual",
  manual_pattern = text_manual_pattern,
  si_pattern = "_si\\.docx$",
  built_md = text_built_md,
  rendered = TRUE
) {
  select <- list(manual, manual_pattern, si_pattern, built_md, rendered)
  check <- function(f) {
    x <- text_clean_file(file.path(path, f))$text
    return(list(line = which(grepl("\u2014", x)), what = "an em dash"))
  }
  return(text_check_rows("no_em_dash", path, files, select, check))
}

# The rule no_list_lines: one FAIL row for each list line of each .md
# file of the newest draft whose basename does not match `supplement`,
# outside a section of `lists_under`. The default of `supplement` names the supplement and
# the statistical analysis plan, sap.md. One SKIP row when there is no .md
# file.
rule_no_list_lines <- function(
  path,
  files,
  manual = "manuscript/manual",
  manual_pattern = text_manual_pattern,
  si_pattern = "_si\\.docx$",
  built_md = text_built_md,
  rendered = TRUE,
  lists_under = character(0),
  supplement = "(_si|^sap)\\.md$"
) {
  select <- list(manual, manual_pattern, si_pattern, built_md, rendered)
  check <- function(f) {
    if (grepl(supplement, basename(f))) {
      return(list(line = integer(0), what = character(0)))
    }
    x <- text_clean_file(file.path(path, f), lists_under)
    list_line <- grepl("^\\s*([-*+]|[0-9]+\\.)\\s", x$text, perl = TRUE)
    return(list(
      line = which(list_line & !x$lists_ok),
      what = "a list line in the main text"
    ))
  }
  return(text_check_rows("no_list_lines", path, files, select, check))
}

# The rule no_internal_names: one FAIL row for each line of each .md file
# of the newest draft, outside a reference section, that matches one of
# `patterns` and `extra`. The detail names the first match. One SKIP row
# when there is no .md file. Open choice: with no pattern at all, no line
# matches.
rule_no_internal_names <- function(
  path,
  files,
  manual = "manuscript/manual",
  manual_pattern = text_manual_pattern,
  si_pattern = "_si\\.docx$",
  built_md = text_built_md,
  rendered = TRUE,
  patterns = text_internal_patterns,
  extra = character(0)
) {
  select <- list(manual, manual_pattern, si_pattern, built_md, rendered)
  all_patterns <- c(patterns, extra)
  check <- function(f) {
    x <- text_clean_file(file.path(path, f))
    if (length(all_patterns) == 0) {
      return(list(line = integer(0), what = character(0)))
    }
    re <- paste(all_patterns, collapse = "|")
    i <- which(grepl(re, x$text, perl = TRUE) & !x$ref)
    return(list(
      line = i,
      what = paste0("the internal name \"", first_match(x$text[i], re), "\"")
    ))
  }
  return(text_check_rows("no_internal_names", path, files, select, check))
}

#' List the notes for the read of a manuscript text
#'
#' `text_notes()` gives each unfinished marker, each word that often marks
#' mannered prose, each corrective contrast, each reader instruction and each
#' clipped sentence of the `.md` files `files`.
#' A note is a candidate for a human read: it is not a rule finding.
#'
#' `text_notes()` reads each file as the rules `no_em_dash`,
#' `no_list_lines` and `no_internal_names` of [writeit_rules()] read it. An
#' image, also one whose caption goes over lines, an HTML comment and a display
#' math block become blank lines, and each HTML tag and inline math span is removed. A Word comment and a tracked
#' deletion are no text. A line keeps its
#' number. The kinds of note are:
#' - `"unfinished marker"`: the line holds `TODO`, `[VERIFY` or `NOTE: `.
#' - `"mannered prose"`: the line holds a word such as "notably",
#'   "robust" or "highlight", in any case.
#' - `"corrective contrast"`: the line holds ", not", "not only",
#'   "not X but", "rather than" or "instead of", in any case.
#' - `"reader instruction"`: the line tells how to read the paper or where its
#'   files are. It holds a question, "Reading the results", "Read the table",
#'   "how to read", "This section describes", "workbook", or "see" or "open"
#'   near "sheet" or "file". Text in quotation marks, such as an item of a
#'   questionnaire, and a reference section do not count. Only double quotes
#'   and curly quotes are quotation marks here. A scientific question
#'   gives a note too, and the reader drops it.
#' - `"clipped sentence"`: one to three words and a colon stand for the subject
#'   and the verb, such as "Censoring: first excess week." A lower-case word or a
#'   number follows the colon. A heading, a list, a table, a list of
#'   abbreviations and a reference section do not count.
#'
#' @param files The paths of the `.md` files.
#' @return A data.frame with one row for each note. Its columns are `file`,
#'   the path as `files` gives it, `line`, `kind` and `match`, the first
#'   match on the line. `match` is `NA` for an unfinished marker. The rows
#'   come by file, then by kind in the order above, then by line.
#' @examples
#' f <- tempfile(fileext = ".md")
#' writeLines(
#'   c("Notably, the risk rose. TODO", "We used counts rather than rates."),
#'   f
#' )
#' text_notes(f)
#' unlink(f)
#' @seealso [writeit_rules()] for the text rules that read the same files.
#' @export
text_notes <- function(files) {
  out <- list(notes_rows(character(0), integer(0), character(0), character(0)))
  for (f in files) {
    clean <- text_clean_file(f)
    x <- clean$text
    i <- which(grepl(text_unfinished, x, perl = TRUE))
    out[[length(out) + 1]] <- notes_rows(
      f,
      i,
      "unfinished marker",
      rep(NA_character_, length(i))
    )
    for (kind in c("mannered prose", "corrective contrast")) {
      re <- if (kind == "mannered prose") text_mannered else text_contrast
      i <- which(grepl(re, x, perl = TRUE))
      out[[length(out) + 1]] <- notes_rows(f, i, kind, first_match(x[i], re))
    }
    i <- which(grepl(text_instruction, x, perl = TRUE) & !clean$ref)
    out[[length(out) + 1]] <- notes_rows(
      f,
      i,
      "reader instruction",
      first_match(x[i], text_instruction)
    )
    i <- which(grepl(text_clipped, x, perl = TRUE) & !clean$ref)
    out[[length(out) + 1]] <- notes_rows(
      f,
      i,
      "clipped sentence",
      first_match(x[i], text_clipped)
    )
  }
  return(do.call(rbind, out))
}

# The rows of text_notes() for the file `file`, the lines `line`, the kind
# `kind` and the matches `match`.
notes_rows <- function(file, line, kind, match) {
  return(data.frame(
    file = rep(file, length(line)),
    line = as.integer(line),
    kind = rep(kind, length(line)),
    match = as.character(match)
  ))
}
