# cross_references() and the rule cross_references_found. The port keeps
# the regular expressions, the loop order and the string operations of the
# source script, including which calls use perl = TRUE.

# Old-style captions "Table S3. Title." and "Figure 2. Title.", and the
# headings "# Supplementary Methods 2: Title".
xref_cap_re <- "^(Table|Figure) (S?[0-9]+)\\. ([^.]*)\\."
xref_sm_re <- "^#+ *Supplementary Methods ([0-9]+): *(.*)$"

# Nature-style captions "**Fig. 4 | Title.**" and "**Extended Data Table 3
# |**", and the headings "## Supplementary Table 6. Title", "##
# Supplementary Fig. 2. Title" and "## Supplementary Note 2: Title".
xref_ncap_re <- "^\\*\\*((?:Extended Data )?(?:Fig\\.|Table) [0-9]+) *\\|(.*)$"
xref_nhead_re <- "^#+ *(Supplementary (?:Table|Fig\\.|Note) [0-9]+)[.:] *(.*)$"

# A number of a Nature-style pointer, with its panel letters (3c, 4a-c), and
# a range of two numbers.
xref_num <- "[0-9]+(?:[a-z](?:[\u2013-][a-z])*)?(?![A-Za-z0-9])"
xref_rng <- sprintf("%s(?:(?:\u2013|-| to )%s)?", xref_num, xref_num)

# The label at the start of a Nature-style pointer.
xref_nlab_re <- paste0(
  "^(?:Supplementary (?:Tables?|Figs?\\.|Notes?)|",
  "(?:Extended Data|ED) (?:Tables?|Figs?\\.)|Figs?\\.) "
)

# The pointers: the Nature style first, so that "Supplementary Table 6" is
# read whole, then the old style, with "Figures S1 to S6" and "Tables S8
# and S10".
xref_ptr_re <- paste(
  sprintf(
    paste0(
      "(?:Supplementary (?:Tables?|Figs?\\.|Notes?)|",
      "(?:Extended Data|\\bED) (?:Tables?|Figs?\\.)|\\bFigs?\\.) ",
      "%s(?:(?:,? and |, )%s)*"
    ),
    xref_rng,
    xref_rng
  ),
  paste0(
    "(Tables?|Figures?) (S?[0-9]+)((?: to | and |, )S?[0-9]+)*|",
    "Supplementary Methods [0-9]+( (to|and) [0-9]+)?"
  ),
  sep = "|"
)

# The titles of the labels in the lines `txt` (a list with one element for
# each file), named by the full label. A later caption replaces an earlier
# one: file by file, and in each file the old-style captions, the
# Supplementary Methods headings, the Nature-style captions, then the
# Nature-style headings.
xref_titles <- function(txt) {
  title <- character(0)
  for (x in txt) {
    for (l in grep(xref_cap_re, x, value = TRUE)) {
      m <- regmatches(l, regexec(xref_cap_re, l))[[1]]
      title[paste(m[2], m[3])] <- m[4]
    }
    for (l in grep(xref_sm_re, x, value = TRUE)) {
      m <- regmatches(l, regexec(xref_sm_re, l))[[1]]
      title[paste("Supplementary Methods", m[2])] <- m[3]
    }
    for (l in grep(xref_ncap_re, x, value = TRUE)) {
      m <- regmatches(l, regexec(xref_ncap_re, l))[[1]]
      title[m[2]] <- sub("\\.( .*)?$", "", trimws(gsub("\\*", "", m[3])))
    }
    for (l in grep(xref_nhead_re, x, value = TRUE)) {
      m <- regmatches(l, regexec(xref_nhead_re, l))[[1]]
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

# The line `x` as it is searched for pointers: a Nature-style caption or
# heading after its own label.
xref_searched <- function(x) {
  y <- sub("^\\*\\*(?:Extended Data )?(?:Fig\\.|Table) [0-9]+ *\\|", "", x)
  return(sub("^#+ *Supplementary (?:Table|Fig\\.|Note) [0-9]+[.:]", "", y))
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
        title = if (has_title) title[[t]] else NA_character_,
        sentence = s,
        found = has_title || main
      )
    }
  }
  return(list(rows = rows, miss = miss))
}

# The pointers of the line `x`, line `i` of the file `name`, as xref_hit()
# gives them for each pointer. An old-style caption line and a
# Supplementary Methods heading are not searched.
xref_line <- function(name, i, x, title) {
  rows <- list()
  miss <- character(0)
  if (grepl(xref_cap_re, x) || grepl(xref_sm_re, x)) {
    return(list(rows = rows, miss = miss))
  }
  y <- xref_searched(x)
  hits <- regmatches(y, gregexpr(xref_ptr_re, y, perl = TRUE))[[1]]
  for (h in hits) {
    found <- xref_hit(name, i, h, y, title)
    rows <- c(rows, found$rows)
    miss <- c(miss, found$miss)
  }
  return(list(rows = rows, miss = miss))
}

# The pointers of the files `paths`, named `names`: a list with `rows`, one
# row for each target of each pointer and with no row removed, and `miss`,
# a data.frame with `file`, `line` and `target` for each target with no
# caption or heading, in the order of the source's missing lines.
xref_scan <- function(paths, names) {
  txt <- lapply(paths, function(f) {
    return(gsub("\u00a0", " ", readLines(f, warn = FALSE, encoding = "UTF-8")))
  })
  title <- xref_titles(txt)
  rows <- list(xref_empty())
  miss <- list(data.frame(
    file = character(0),
    line = integer(0),
    target = character(0)
  ))
  for (k in seq_along(paths)) {
    x <- txt[[k]]
    for (i in seq_along(x)) {
      found <- xref_line(names[k], i, x[i], title)
      rows <- c(rows, found$rows)
      miss[[length(miss) + 1]] <- data.frame(
        file = rep(names[k], length(found$miss)),
        line = rep(i, length(found$miss)),
        target = found$miss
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
#' `# Supplementary Methods 2: Title`. The Nature style has the captions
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
#' - A panel letter, such as "Fig. 3c", points to its figure.
#' - A no-break space is a space.
#' - An old-style caption line is not searched for pointers. A Nature-style
#'   caption or heading line is searched after its own label.
#'
#' Where a label has two captions, such as a list of contents and the
#' caption itself, the title is the one that comes last. The files come in
#' the order of `files`. In each file, the old-style captions come first,
#' then the Supplementary Methods headings, then the Nature-style captions,
#' then the Nature-style headings.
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
      miss$target,
      " has no caption",
      recycle0 = TRUE
    )
  ))
}
