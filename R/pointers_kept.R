# The rule pointers_kept: a pointer that the newest draft took over from the draft before it
# still names the same display. The number of a display can change, and its title tells which
# display it is.

# The rule pointers_kept. `manual`, `manual_pattern`, `si_pattern`, `built_md` and `rendered`
# select the files of a draft, see manuscript_files(). The draft before is the newest older
# one with a .md file.
#
# One FAIL row for each pointer of moved_pointers(). One PASS row with the number of pointers
# that it compared. One SKIP row without a .md file in the newest draft, or without a draft
# before it.
rule_pointers_kept <- function(
  path,
  files,
  manual = "manuscript/manual",
  manual_pattern = text_manual_pattern,
  si_pattern = "_si\\.docx$",
  built_md = text_built_md,
  rendered = TRUE
) {
  rule <- "pointers_kept"
  select <- list(manual, manual_pattern, si_pattern, built_md, rendered)
  now <- do.call(manuscript_files, c(list(path, files), select))
  now <- now[grepl("\\.md$", now)]
  if (length(now) == 0) {
    return(text_row(
      rule,
      "SKIP",
      "",
      "there is no .md file of the newest draft, so there is no pointer to check"
    ))
  }
  key <- sub(built_md, "\\1", now[1])
  entries <- scope_entries(files)
  is_newest <- grepl(built_md, entries) &
    sub(built_md, "\\1", entries) == key
  files$entries <- entries[!is_newest]
  # A Word file of a coauthor is no draft with a .md file.
  select[[1]] <- ""
  before <- do.call(manuscript_files, c(list(path, files), select))
  if (length(before) == 0) {
    return(text_row(
      rule,
      "SKIP",
      "",
      paste("there is no draft before", key, "to compare its pointers with")
    ))
  }
  old_key <- sub(built_md, "\\1", before[1])
  found <- moved_pointers(
    draft_pointers(path, before),
    draft_pointers(path, now),
    old_key
  )
  if (nrow(found$moved) > 0) {
    return(text_row(rule, "FAIL", found$moved$file, found$moved$detail))
  }
  return(text_row(
    rule,
    "PASS",
    "",
    paste0(
      "pointers compared with ",
      old_key,
      ": ",
      found$compared,
      " of ",
      found$all,
      if (found$compared > 0) ", and none of them stayed behind",
      if (length(found$new) > 0) {
        paste0(
          ". These have a display with another title, so read them: ",
          paste(found$new, collapse = ", ")
        )
      }
    )
  ))
}

# The pointers of the .md files `md` of one draft: `titles`, the title of each display, named by
# its key such as "tab_s1"; and `pointers`, a data.frame with one row for each pointer of each
# sentence: `file`; `line`, the first line of its paragraph; `text`, the pointer; `place`, the
# sentence without the numbers of its pointers, the number of the pointer in it and the name
# of the file; and `targets`, a list of
# the keys that it names.
draft_pointers <- function(path, md) {
  txt <- lapply(file.path(path, md), function(f) {
    return(gsub("\u00a0", " ", manuscript_lines(f)))
  })
  titles <- xref_titles(txt, lapply(txt, xref_captions))
  # A heading such as "# Supplementary Methods 2:" has no title.
  titles <- titles[has_title_text(titles)]
  names(titles) <- vapply(names(titles), target_key, character(1))
  titles <- titles[!duplicated(names(titles), fromLast = TRUE)]
  rows <- list()
  for (k in seq_along(md)) {
    texts <- paragraph_texts(txt[[k]])
    line <- match(names(texts), paragraph_ids(txt[[k]]))
    for (i in seq_along(texts)) {
      for (s in pointer_sentences(texts[[i]])) {
        rows <- c(rows, sentence_pointers(s, md[k], line[i]))
      }
    }
  }
  return(list(
    titles = titles,
    pointers = do.call(rbind, c(list(no_pointers()), rows))
  ))
}

# The value `pointers` of draft_pointers() without a row.
no_pointers <- function() {
  return(data.frame(
    file = character(0),
    line = integer(0),
    text = character(0),
    place = character(0),
    targets = I(list())
  ))
}

# The key of the full label `label` of cross_references(): that of display_numbering for a
# table and a figure, so "Fig. 1" and "Figure 1" are one. Another label is its own key.
target_key <- function(label) {
  if (grepl("^Supplement\\w+ (Note|Methods) ", label)) {
    return(label)
  }
  return(display_hit_keys(label))
}

# The sentences of the paragraph `p` that can hold a pointer. The label of a caption is no
# pointer. An abbreviation such as "Fig." ends no sentence.
pointer_sentences <- function(p) {
  caption <- read_caption(p)
  if (isTRUE(caption$plain) || grepl(xref_sm_re, p)) {
    return(character(0))
  }
  p <- squeeze_space(gsub(emptied_line, "", p, fixed = TRUE))
  end <- paste0(
    "(?<=[.!?]|[.!?][)\"\u201d\\]*])",
    "(?<!\\bFig\\.)(?<!\\bFigs\\.)(?<!\\bfig\\.)(?<!\\bfigs\\.)",
    "(?<!\\be\\.g\\.)(?<!\\bi\\.e\\.)(?<!\\bcf\\.)(?<!\\bvs\\.)",
    "\\s+(?=[(\"\u201c\\[*]*\\p{Lu})"
  )
  return(strsplit(xref_searched(p, caption), end, perl = TRUE)[[1]])
}

# The sentence `s` with each pointer in a form that display_citations() reads: "ED Fig. 1" is
# "Extended Data Fig. 1", "Figs 1 and 2" is "Figs. 1 and 2", "Tables S1 to S3" is "Tables
# S1-S3", and "Table S1 and S2" is "Tables S1 and S2".
plain_pointers <- function(s) {
  s <- gsub("[*]|__", "", s)
  s <- gsub("\\bED (?=(?:Figs?|Tables?)\\b)", "Extended Data ", s, perl = TRUE)
  s <- gsub("\\b([Ff]igs) (?=S?[0-9])", "\\1. ", s, perl = TRUE)
  s <- gsub(
    "(Table|Figure) (?=S[0-9]+ (?:and|&) S[0-9])",
    "\\1s ",
    s,
    perl = TRUE
  )
  s <- gsub("Fig\\. (?=S[0-9]+ (?:and|&) S[0-9])", "Figs. ", s, perl = TRUE)
  several <- "((?:[Ff]igures|[Ff]igs\\.|[Tt]ables) [^.;()]*?S?[0-9]) to (?=S?[0-9])"
  return(gsub(several, "\\1-", s, perl = TRUE))
}

# The rows of draft_pointers() for the sentence `s`.
sentence_pointers <- function(s, file, line) {
  s <- plain_pointers(s)
  hits <- display_citations(s)
  # display_citations() reads no Supplementary Note and no Supplementary Methods.
  other <- regmatches(s, gregexpr(xref_ptr_re, s, perl = TRUE))[[1]]
  other <- other[grepl("^Supplement\\w+ (Notes?|Methods) ", other)]
  targets <- c(lapply(hits, display_hit_keys), lapply(other, xref_expand))
  # "Figs. 1a and 1b" name one figure.
  targets <- lapply(targets, unique)
  hits <- c(hits, other)
  # A renumbering changes the numbers of the pointers and no other number.
  same <- s
  for (h in hits) {
    same <- sub(h, gsub("S?[0-9]+", "#", h), same, fixed = TRUE)
  }
  return(lapply(seq_along(hits), function(j) {
    return(data.frame(
      file = file,
      line = line,
      text = hits[j],
      place = paste(basename(file), j, same, sep = "\r"),
      targets = I(list(targets[[j]]))
    ))
  }))
}

# The pointers of `new` that name another display than in `old`, two values of
# draft_pointers():
# - moved, a data.frame of `file` and `detail`. `old_key` is the draft before.
# - compared, the number of pointers that it compared, and all, that of the pointers of `new`.
# - new, the targets with another title that is_moved() does not explain. The display can be
#   the same one with other words in its title, so this is no finding.
#
# A sentence that a draft has more than once is compared when each of its copies in that draft
# has the same targets. Else nothing tells which one is which. Not compared is also a list or
# a range with another number of targets, because its author changed it. Nor is a pointer to a
# display without a title in one draft, or with a title that one draft has twice in the same
# series. A figure and a table can have the same title.
moved_pointers <- function(old, new, old_key) {
  was <- series_titles(old$titles)
  now <- series_titles(new$titles)
  twice <- c(was[duplicated(was)], now[duplicated(now)])
  was <- was[!was %in% twice]
  now <- now[!now %in% twice]
  a <- old$pointers
  b <- new$pointers
  at <- match(b$place, a$place)
  both <- which(b$place %in% one_target(a) & b$place %in% one_target(b))
  both <- both[lengths(b$targets[both]) == lengths(a$targets[at[both]])]
  titled <- vapply(
    both,
    function(i) {
      return(
        all(a$targets[[at[i]]] %in% names(was)) &&
          all(b$targets[[i]] %in% names(now))
      )
    },
    logical(1)
  )
  both <- both[titled]
  detail <- file <- fresh <- character(0)
  for (i in both) {
    pairs <- changed_targets(a$targets[[at[i]]], b$targets[[i]], was, now)
    moved <- is_moved(pairs, was, now)
    fresh <- c(fresh, target_label(pairs$now[!moved]))
    pairs <- pairs[moved, , drop = FALSE]
    file <- c(file, rep(b$file[i], nrow(pairs)))
    detail <- c(
      detail,
      paste0(
        b$file[i],
        ":",
        b$line[i],
        ": \"",
        b$text[i],
        "\" points to ",
        titled_target(pairs$now, new$titles),
        ". The same sentence of ",
        old_key,
        " points to ",
        titled_target(pairs$was, old$titles),
        recycle0 = TRUE
      )
    )
  }
  return(list(
    moved = data.frame(file = file, detail = detail),
    compared = length(both),
    all = nrow(b),
    new = unique(fresh)
  ))
}

# The titles `titles` of draft_pointers(), each with its series, such as "tab", in front. So the
# title of a figure is never equal to that of a table.
series_titles <- function(titles) {
  series <- sub("(_| [0-9]).*$", "", names(titles))
  return(stats::setNames(paste(series, titles), names(titles)))
}

# The places of the pointers `x` of draft_pointers() whose copies all have the same targets,
# in any order.
one_target <- function(x) {
  targets <- vapply(
    x$targets,
    function(keys) return(paste(sort(keys), collapse = " ")),
    character(1)
  )
  every <- unique(data.frame(place = x$place, targets = targets))$place
  return(setdiff(every, every[duplicated(every)]))
}

# The targets of one pointer whose title changed: a data.frame with the key `was` of the draft
# before, one of `a`, and the key `now`, one of `b`. `old` and `new` are the values of
# series_titles() for the two drafts. A list is a set of displays, so a title that both have does not count, whatever its
# place in the list.
changed_targets <- function(a, b, old, new) {
  return(data.frame(
    was = a[!old[a] %in% new[b]],
    now = b[!new[b] %in% old[a]]
  ))
}

# TRUE for each row of `pairs`, a value of changed_targets(), whose pointer stayed behind or
# went to a wrong number: the old title has another number now, or the new title had another
# one. When both displays kept their numbers, the author gave the pointer another display.
is_moved <- function(pairs, old, new) {
  # TRUE for each key of `x` whose title has another number in `y`.
  moved <- function(key, x, y) {
    number <- names(y)[match(x[key], y)]
    return(!is.na(number) & number != key)
  }
  return(moved(pairs$was, old, new) | moved(pairs$now, new, old))
}

# The label of each key `key`, such as "Table S2".
target_label <- function(key) {
  is_display <- grepl("^(fig|tab)_", key)
  return(ifelse(is_display, display_label(key), key))
}

# The label of each key `key` with its title in `titles`, such as `Table S2 "Rates by week"`.
titled_target <- function(key, titles) {
  title <- unname(titles[key])
  return(paste(
    target_label(key),
    encodeString(title, quote = "\""),
    recycle0 = TRUE
  ))
}
