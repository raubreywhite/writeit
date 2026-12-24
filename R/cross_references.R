# cross_references() and the rule cross_references_found. The port keeps
# the regular expressions, the loop order and the string operations of the
# source script, including which calls use perl = TRUE.

# The headings "# Supplementary Methods 2: Title" and "## Supplementary Note 2: Title".
# read_caption() reads the captions of tables and figures.
xref_sm_re <- "^#+ *Supplementary Methods ([0-9]+): *(.*)$"
xref_note_re <- "^#+ *(Supplementary Note [0-9]+)[.:] *(.*)$"

# A number of a Nature-style pointer, with its panel letters (3c, 4a-c), and
# a range of two numbers.
xref_num <- "[0-9]+(?:[a-z](?:[\u2013-][a-z])*)?(?![A-Za-z0-9])"
xref_rng <- sprintf("%s(?:(?:\u2013|-| to )%s)?", xref_num, xref_num)

# The label at the start of a Nature-style pointer.
xref_nlab_re <- paste0(
  "^(?:Supplement(?:ary|al) (?:Tables?|Figs?\\.|Figures?|Notes?)|",
  "(?:Extended Data|ED) (?:Tables?|Figs?\\.)|Figs?\\.) "
)

# The pointers: the Nature style first, so that "Supplementary Table 6" is
# read whole, then the old style, with "Figures S1 to S6" and "Tables S8
# and S10".
xref_ptr_re <- paste(
  sprintf(
    paste0(
      "(?:Supplement(?:ary|al) (?:Tables?|Figs?\\.|Figures?|Notes?)|",
      "(?:Extended Data|\\bED) (?:Tables?|Figs?\\.)|\\bFigs?\\.) ",
      "%s(?:(?:,? and |, )%s)*"
    ),
    xref_rng,
    xref_rng
  ),
  paste0(
    "(Tables?|Figures?) (S?[0-9]+)((?: to |,? and |, )S?[0-9]+)*|",
    "Supplementary Methods [0-9]+( (to|and) [0-9]+)?"
  ),
  sep = "|"
)

# A list of numbers after a label, for xref_mixed(): one number, a range, or items that
# end with "and" or "&". The groups are the word in front, the kind and the list. "1,234",
# a decimal and a percentage are no number of a list.
xref_one <- paste0(
  "S?[0-9]+(?:[a-z](?:[\u2013-][a-z])*)?",
  "(?![A-Za-z0-9]|,[0-9]{3}|\\.[0-9]|\\s*%)"
)
xref_dash <- "(?:\\s*[\u2013\u2014-]\\s*| to )"
xref_item <- paste0(xref_one, "(?:", xref_dash, xref_one, ")?")
xref_list_re <- paste0(
  "\\b([Ss]upplement(?:ary|al) )?(Tables?|Figures?|Figs?\\.) (",
  xref_item,
  "(?:(?:, ?",
  xref_item,
  ")*(?:,? and |,? ?& ?)",
  xref_item,
  ")?)"
)

# The run of numbers after "Supplementary" and its kind, each joined by a comma, a
# semicolon, "and", "&", "to", a hyphen or a dash. A number without an S and with a word
# after it, such as that of "S1, 2 weeks" or "S1, 2-week", counts something and is not in
# the run.
xref_joiner <- "(?:\\s*[,;]?\\s*(?:and\\b|to\\b|[&\u2013\u2014-])\\s*|\\s*[,;]\\s*)"
xref_counted <- "(?![\\s\u2013-]+(?!(?:and|to)\\b|S[0-9])[A-Za-z])"
xref_run_re <- paste0(
  "\\b[Ss]upplement(?:ary|al) (?:Tables?|Figures?|Figs?\\.) ",
  xref_one,
  "(?:",
  xref_joiner,
  "(?:(?=S)",
  xref_one,
  "|(?!S)",
  xref_one,
  xref_counted,
  "))+"
)

# The caption of read_caption() that starts at each line of `x`, a list with one element for
# each line, NULL for a line that starts none.
xref_captions <- function(x) {
  first <- which(!duplicated(paragraph_ids(x)))
  out <- vector("list", length(x))
  out[first] <- lapply(unname(paragraph_texts(x)), read_caption)
  return(out)
}

# The titles of the labels in the lines `txt` (a list with one element for each file), named
# by the full label. `captions` holds the value of xref_captions() for each file. A later
# caption replaces an earlier one: file by file, and in each file the captions, then the
# Supplementary Methods headings and the Supplementary Note headings.
xref_titles <- function(txt, captions) {
  title <- character(0)
  for (k in seq_along(txt)) {
    x <- txt[[k]]
    for (caption in captions[[k]]) {
      title[caption$label] <- caption$title
    }
    for (l in grep(xref_sm_re, x, value = TRUE)) {
      m <- regmatches(l, regexec(xref_sm_re, l))[[1]]
      title[paste("Supplementary Methods", m[2])] <- m[3]
    }
    for (l in grep(xref_note_re, x, value = TRUE)) {
      m <- regmatches(l, regexec(xref_note_re, l))[[1]]
      title[m[2]] <- trimws(m[3])
    }
  }
  return(title)
}

# The targets of the Nature-style pointer `p`: "ED" becomes "Extended
# Data", a plural label becomes singular, a panel letter is dropped and a
# range expands.
xref_nexpand <- function(p) {
  lab <- regmatches(p, regexpr(xref_nlab_re, p, perl = TRUE))
  rest <- substring(p, nchar(lab) + 1L)
  lab <- sub("^ED ", "Extended Data ", trimws(lab))
  lab <- sub("^Supplemental ", "Supplementary ", lab)
  lab <- sub("^Supplementary Figures?$", "Supplementary Fig.", lab)
  lab <- sub("(Table|Note)s$", "\\1", sub("Figs\\.$", "Fig.", lab))
  rest <- gsub("([0-9])[a-z](?:[\u2013-][a-z])*", "\\1", rest, perl = TRUE)
  ids <- unlist(lapply(strsplit(rest, ",? and |, ")[[1]], function(r) {
    n <- as.integer(strsplit(r, "\u2013|-| to ")[[1]])
    if (length(n) == 2L) {
      return(seq(n[1], n[2]))
    }
    return(n)
  }))
  return(paste(lab, ids))
}

# The targets of the pointer `p`. An old-style range expands only with
# " to ".
xref_expand <- function(p) {
  if (grepl(xref_nlab_re, p, perl = TRUE)) {
    return(xref_nexpand(p))
  }
  kind <- if (startsWith(p, "Supp")) {
    "Supplementary Methods"
  } else {
    sub("s$", "", sub(" .*", "", p))
  }
  ids <- regmatches(p, gregexpr("S?[0-9]+", p))[[1]]
  if (grepl(" to ", p) && length(ids) == 2L) {
    pre <- sub("[0-9]+$", "", ids[1])
    n <- as.integer(sub("^S", "", ids))
    ids <- paste0(pre, seq(n[1], n[2]))
  }
  return(paste(kind, ids))
}

# The lists of the searched line `y` in which one number has an S and another has none:
# - each run of xref_run_re, such as "Supplementary Figures 1, S2".
# - each other list of xref_list_re after "Supplementary" and a plural, such as that of
#   "Supplementary Tables S1 and 2 show it".
# - each range, such as "Figures 1-S2".
# Without "Supplementary", "Figures 1 and S2" cites Figure 1 and Figure S2.
xref_mixed <- function(y) {
  runs <- regmatches(y, gregexpr(xref_run_re, y, perl = TRUE))[[1]]
  runs <- runs[vapply(runs, has_two_forms, logical(1))]
  for (h in runs) {
    y <- sub(h, " ", y, fixed = TRUE)
  }
  lists <- regmatches(y, gregexpr(xref_list_re, y, perl = TRUE))[[1]]
  is_mixed <- vapply(
    lists,
    function(h) {
      m <- regmatches(h, regexec(xref_list_re, h, perl = TRUE))[[1]]
      items <- strsplit(m[4], ", ?and |,? ?& ?| and |, ?", perl = TRUE)[[1]]
      plural <- grepl("s\\.?$", m[3])
      return(
        any(vapply(items, has_two_forms, logical(1))) ||
          (nzchar(m[2]) && plural && has_two_forms(m[4]))
      )
    },
    logical(1)
  )
  return(c(runs, lists[is_mixed]))
}

# TRUE when one number of the text `x` has an S and another has none.
has_two_forms <- function(x) {
  has_s <- startsWith(regmatches(x, gregexpr("S?[0-9]+", x))[[1]], "S")
  return(any(has_s) && !all(has_s))
}

# The line `x` as it is searched for pointers: a line that starts a caption, and a
# Supplementary Note heading, after its own label. `caption` is that of xref_captions().
xref_searched <- function(x, caption) {
  if (!is.null(caption)) {
    return(sub(caption_pattern, "\\7", caption_text(x), perl = TRUE))
  }
  return(sub("^#+ *Supplementary Note [0-9]+[.:]", "", x))
}

# The sentence of the pointer `h` on the searched line `y`, as the source
# gives it: the first match of [^.|]*<h>[^.|]*, cut to 160 characters and
# trimmed. character(0) when there is no match.
xref_sentence <- function(h, y) {
  re <- sprintf("[^.|]*%s[^.|]*", gsub(".", "\\.", h, fixed = TRUE))
  s <- regmatches(y, regexpr(re, y))
  return(trimws(substr(s, 1, 160)))
}

# The targets of the pointer `h` on the searched line `y`, line `i` of the
# file `name`, with the titles `title`: a list with `rows`, one row for
# each target, and `miss`, the targets with no caption or heading that are
# not a main-text table or figure.
xref_hit <- function(name, i, h, y, title) {
  rows <- list()
  miss <- character(0)
  for (t in xref_expand(h)) {
    has_title <- t %in% names(title)
    main <- grepl("^(Table|Figure|Fig\\.) [0-9]+$", t)
    if (!has_title && !main) {
      miss <- c(miss, t)
    }
    s <- xref_sentence(h, y)
    # As in the source, a pointer whose sentence does not match gives no
    # row.
    if (length(s) == 1) {
      rows[[length(rows) + 1]] <- data.frame(
        file = name,
        line = i,
        target = t,
        title = xref_title(t, title),
        sentence = s,
        found = has_title || main
      )
    }
  }
  return(list(rows = rows, miss = miss))
}

# The title of the target `t` in the titles `title`, or NA. "Fig. 1" and "Figure 1" are one
# figure of the main text.
xref_title <- function(t, title) {
  other <- c(
    sub("^Fig\\. ([0-9]+)$", "Figure \\1", t),
    sub("^Figure ([0-9]+)$", "Fig. \\1", t)
  )
  at <- match(c(t, other), names(title))
  return(unname(title[at[!is.na(at)][1]]))
}

# The row of cross_references() for the list `h` of xref_mixed(), as xref_hit() gives one
# for a target.
xref_mixed_row <- function(name, i, h, y) {
  s <- xref_sentence(h, y)
  n <- length(s)
  return(data.frame(
    file = rep(name, n),
    line = rep(i, n),
    target = rep(h, n),
    title = rep(NA_character_, n),
    sentence = s,
    found = rep(FALSE, n)
  ))
}

# The pointers of the line `x`, line `i` of the file `name`, as xref_hit()
# gives them for each pointer, and the lists of xref_mixed(). `miss` holds the texts of
# the findings. A plain caption line and a Supplementary Methods heading are not searched.
# `caption` as in xref_searched().
xref_line <- function(name, i, x, title, caption) {
  rows <- list()
  miss <- character(0)
  if (isTRUE(caption$plain) || grepl(xref_sm_re, x)) {
    return(list(rows = rows, miss = miss))
  }
  y <- xref_searched(x, caption)
  # A list of two forms gives a finding, and no target.
  mixed <- xref_mixed(y)
  left <- y
  for (h in mixed) {
    left <- sub(h, " ", left, fixed = TRUE)
    rows <- c(rows, list(xref_mixed_row(name, i, h, y)))
  }
  if (length(mixed) > 0) {
    miss <- paste0(
      "\"",
      mixed,
      "\" has a number with an S and one without, so write each supplementary ",
      "number with its S, such as S1 and S2"
    )
  }
  hits <- regmatches(left, gregexpr(xref_ptr_re, left, perl = TRUE))[[1]]
  for (h in hits) {
    found <- xref_hit(name, i, h, y, title)
    rows <- c(rows, found$rows)
    miss <- c(miss, paste(found$miss, "has no caption", recycle0 = TRUE))
  }
  return(list(rows = rows, miss = miss))
}

# The pointers of the files `paths`, named `names`: a list with `rows`, one
# row for each target of each pointer and with no row removed, and `miss`,
# a data.frame with `file`, `line` and `problem` for each target with no
# caption or heading and each list of xref_mixed(), in the order of the lines.
xref_scan <- function(paths, names) {
  txt <- lapply(paths, function(f) {
    return(gsub("\u00a0", " ", manuscript_lines(f)))
  })
  captions <- lapply(txt, xref_captions)
  title <- xref_titles(txt, captions)
  rows <- list(xref_empty())
  miss <- list(data.frame(
    file = character(0),
    line = integer(0),
    problem = character(0)
  ))
  for (k in seq_along(paths)) {
    x <- txt[[k]]
    for (i in seq_along(x)) {
      found <- xref_line(names[k], i, x[i], title, captions[[k]][[i]])
      rows <- c(rows, found$rows)
      miss[[length(miss) + 1]] <- data.frame(
        file = rep(names[k], length(found$miss)),
        line = rep(i, length(found$miss)),
        problem = found$miss
      )
    }
  }
  return(list(rows = do.call(rbind, rows), miss = do.call(rbind, miss)))
}

# The rows of cross_references() with no pointer.
xref_empty <- function() {
  return(data.frame(
    file = character(0),
    line = integer(0),
    target = character(0),
    title = character(0),
    sentence = character(0),
    found = logical(0)
  ))
}

#' List the cross-references of a manuscript beside their items
#'
#' `cross_references()` gives each pointer of the `.md` files `files` beside
#' the title of its item. An item is a table, a figure, an Extended Data
#' item, a Supplementary Note or a Supplementary Methods section.
#'
#' A reader checks that each item holds what its sentence says.
#'
#' `cross_references()` reads two label styles. The old style has the
#' captions `Table S3. Title.` and `Figure 2. Title.` and the headings
#' `# Supplementary Methods 2: Title`. An old-style caption MAY be bold or have
#' "Supplementary" or "Supplemental" in front, such as
#' `**Supplementary Table S1.** Title.`. The Nature style has the captions
#' `**Fig. 4 | Title.**` and `**Extended Data Table 3 | Title.**` and the
#' headings `## Supplementary Table 6. Title`,
#' `## Supplementary Fig. 2. Title` and `## Supplementary Note 2: Title`.
#' The rules for a pointer are:
#' - The target of a pointer is the full label, so "Supplementary Table 6"
#'   does not point to "Table 6".
#' - "ED" is "Extended Data".
#' - A Nature-style range such as "Figs. 4-7" or "Figs. 4 to 7" expands. An
#'   old-style range expands only with " to ", such as "Figures S1 to S6".
#' - A list with "and" or commas expands.
#' - A list after "Supplementary" in which one number has an S and another has none, such as
#'   "Supplementary Figures 1 and S2", has no target. Nor has a range such as
#'   "Figures 1-S2". It gives one row with `found` `FALSE`. Write each supplementary number
#'   with its S.
#' - "Fig. 1" and "Figure 1" are the same figure of the main text.
#' - A panel letter, such as "Fig. 3c", points to its figure.
#' - A no-break space is a space.
#' - A plain old-style caption line, such as `Table S3. Title.`, is not searched for
#'   pointers. Each other caption or heading line is searched after its own label.
#' - A caption starts its paragraph and has a title after its label. It MAY be the text of an
#'   image. The rule `display_numbering` and [make_checklists()] read captions in the same way.
#' - "Supplementary Figure 2" in full points to "Supplementary Fig. 2".
#' - A Word comment and a tracked deletion are no text.
#'
#' Where a label has two captions, such as a list of contents and the
#' caption itself, the title is the one that comes last. The files come in
#' the order of `files`. In each file, the captions of tables and figures come first, then
#' the Supplementary Methods headings, then the Supplementary Note headings.
#'
#' @param files The paths of the `.md` files, such as the main text and the
#'   supplement. A pointer MAY point to an item of another file.
#' @return A data.frame with one row for each target of each pointer, in
#'   file and line order. Its columns are `file`, the path as `files` gives
#'   it, `line`, `target`, the full label, `title`, `sentence` and `found`.
#'   `title` is `NA` when the target has no caption or heading. `sentence`
#'   is the text around the pointer, up to a full stop or a pipe, with at
#'   most 160 characters. `found` is `FALSE` when the target has no caption
#'   or heading and is not a main-text "Table N", "Figure N" or "Fig. N". A
#'   row that repeats an earlier row is removed.
#' @examples
#' f <- tempfile(fileext = ".md")
#' writeLines(
#'   c(
#'     "Fig. 1 and Supplementary Table 2 give the counts.",
#'     "**Fig. 1 | Counts by week.**",
#'     "## Supplementary Table 2. Counts by region"
#'   ),
#'   f
#' )
#' cross_references(f)
#' unlink(f)
#' @seealso [writeit_rules()] for the rule `cross_references_found`.
#' @export
cross_references <- function(files) {
  # Open choice: with no file, the source stops; cross_references() gives
  # no row.
  scan <- xref_scan(files, files)
  x <- scan$rows
  # A row is removed when its line in the source's output repeats an
  # earlier line, as the source's unique(out). That line names the file by
  # its basename and a missing title as "(main text)".
  key <- sprintf(
    "%s:%d | %s | %s | %s",
    basename(x$file),
    x$line,
    x$target,
    ifelse(is.na(x$title), "(main text)", x$title),
    x$sentence
  )
  x <- x[!duplicated(key), ]
  rownames(x) <- NULL
  return(x)
}

# The rule cross_references_found: one FAIL row for each target of each
# pointer of the .md files of the newest draft that has no caption or
# heading and is not a main-text table or figure, with repeats kept. The
# files are read together, so a pointer MAY point to an item of another
# file. One SKIP row when there is no .md file.
rule_cross_references_found <- function(
  path,
  files,
  manual = "manuscript/manual",
  manual_pattern = text_manual_pattern,
  si_pattern = "_si\\.docx$",
  built_md = text_built_md,
  rendered = TRUE
) {
  rule <- "cross_references_found"
  manuscript <- manuscript_files(
    path,
    files,
    manual,
    manual_pattern,
    si_pattern,
    built_md,
    rendered
  )
  md <- manuscript[grepl("\\.md$", manuscript)]
  if (length(md) == 0) {
    return(text_row(
      rule,
      "SKIP",
      "",
      paste(
        "there is no .md file of the newest draft, so there is no",
        "cross-reference to check"
      )
    ))
  }
  miss <- xref_scan(file.path(path, md), md)$miss
  return(text_row(
    rule,
    "FAIL",
    miss$file,
    paste0(
      miss$file,
      ":",
      miss$line,
      ": ",
      miss$problem,
      recycle0 = TRUE
    )
  ))
}
