# The rule display_numbering, a function of the shape of the argument fn of
# checkit::rule(). The numbered figures and tables of the outputs, of the
# manuscript and of its citations agree.
#
# A key names one numbered item: fig_1, fig_s1, fig_ed1, tab_1, tab_s1 or
# tab_ed1. Its series is the key without the number: fig_, fig_s, fig_ed,
# tab_, tab_s or tab_ed. The series ed is Extended Data. The patterns of
# the output names and display_kind() are in copy_outputs.R.

# The names of a sheet of tables.xlsx and of data_behind_figures.xlsx.
display_table_sheet_pattern <- "^tab_(s|ed)?[1-9][0-9]*_[a-z0-9_]*[a-z0-9]$"
display_figure_sheet_pattern <- "^fig_(s|ed)?[1-9][0-9]*_"

# A citation: an optional "Supplementary" or "Extended Data", the word, and
# a number or a range, such as "Figure 2", "Tables 1-3", "Supplementary
# Figure 1" or "Extended Data Fig. 4". After
# the plural word, a list follows the Oxford comma: two items, "Figures 1
# and 2", or three or more, "Figures 1, 2, and 3". A list without the Oxford
# comma, "Figures 1, 2 and 3", counts too, and display_oxford_rows() fails
# it. A comma after one item ends the citation, so "Figures 1 and 2, 25 and
# 30 persons" cites Figures 1 and 2 only. A number is not followed by % or a
# decimal part. display_citations() leaves out the matches that are counts.
display_number <- "S?[0-9]+[A-Za-z]?(?![0-9]|\\s*%|[.,][0-9])"
display_range_part <- paste0("\\s*[-\u2013\u2014]\\s*", display_number)
display_item <- paste0(display_number, "(?:", display_range_part, ")?")
display_comma_items <- paste0("(?:\\s*,\\s*", display_item, ")+")
display_list_part <- paste0(
  "(?:",
  display_comma_items,
  "\\s*,\\s*(?:and\\s+|&\\s*)",
  display_item,
  "|",
  display_comma_items,
  "(?:\\s+and\\s+|\\s*&\\s*)",
  display_item,
  "|",
  "(?:\\s+and\\s+|\\s*&\\s*)",
  display_item,
  ")?"
)
display_extended <- "[Ee]xtended\\s+[Dd]ata"
display_supplementary <- paste0(
  "(?:([Ss]upplement(?:ary|al)|",
  display_extended,
  ")\\s+)?"
)
display_cite_pattern <- paste0(
  "\\b",
  display_supplementary,
  "(?:",
  "(?:[Ff]igures|[Ff]igs\\.|[Tt]ables)\\s+",
  display_item,
  display_list_part,
  "|",
  "(?:[Ff]igure|[Ff]ig\\.?|[Tt]able)\\s+",
  display_item,
  ")\\b"
)
# The extensions of a workbook. A workbook holds the tables or the data of the figures, so
# each one has its own name.
display_book_pattern <- "\\.(xls[xmb]?|xlt[xm]?|ods)$"

# The rule display_numbering. It checks the names of the outputs of the
# newest label, of each label of handover_needs() and of the analysis version
# of the manuscript. It checks the manuscript of the newest draft when there
# is one, against the outputs of the analysis version of that manuscript, or
# of the newest label when its draft key does not match `draft_pattern`.
# - `versions` and `version_pattern` select the newest label (D4).
# - `outputs`: the output folders, as templates with {version} and the
#   glob *. A file of `files$entries` under one of them is an output file.
# - `match_order`: the folders that the manuscript is matched against, in
#   order, as templates. The first that exists wins. An element that ends
#   in * is a glob on the folders of the output files, and gives the first
#   such folder in radix order. With none, the first element wins.
# - `manual`, `manual_pattern`, `si_pattern`, `built_md` and `rendered`
#   select the manuscript, see manuscript_files().
# - `drafts` and `draft_pattern` select the newest draft folder, and
#   `blocks_values` is the values file, see handover_needs().
# Without a label, {version} stays in the folders, and there is no output
# file.
#
# An absent output folder gives a FAIL when a values file, a draft folder or
# a manuscript file needs it. A newest draft folder without a manuscript file
# gives one FAIL, and the rule then reads no text of an older draft. With no finding, no output file and no manuscript file, the
# rule gives one SKIP row.
#
# Open choice: with output files, no draft and no manuscript file, the rule
# gives PASS, because it checked the names.
rule_display_numbering <- function(
  path,
  files,
  versions = "results/*",
  version_pattern = "^(v[0-9]{3})$",
  outputs = "results/{version}/output",
  match_order = "results/{version}/output",
  manual = "manuscript/manual",
  manual_pattern = "^(v[0-9]{3}_m[0-9]{2})_[A-Z]{2,4}[0-9]?(_si)?\\.docx$",
  si_pattern = "_si\\.docx$",
  built_md = "^manuscript/built/(v[0-9]{3}_m[0-9]{2})/(resources/)?[^/]+\\.md$",
  rendered = TRUE,
  blocks_values = "results/{version}/blocks.qs2",
  drafts = "manuscript/built/*",
  draft_pattern = "^(v[0-9]{3})_m[0-9]{2}$"
) {
  entries <- scope_entries(files)
  entries <- entries[!dir.exists(file.path(path, entries))]
  version <- newest_label(path, versions, version_pattern)
  needs <- handover_needs(
    path,
    versions,
    version_pattern,
    blocks_values,
    drafts,
    draft_pattern
  )
  manuscript <- manuscript_files(
    path,
    files,
    manual,
    manual_pattern,
    si_pattern,
    built_md,
    rendered
  )
  no_manuscript <- no_manuscript_rows(
    "display_numbering",
    manuscript,
    newest_draft(path, drafts, draft_pattern),
    manual_pattern,
    built_md
  )
  # `manuscript` can be the files of an older draft, whose text does not count.
  if (nrow(no_manuscript) > 0) {
    manuscript <- character(0)
  }
  own <- manuscript_analysis(
    manuscript,
    manual_pattern,
    built_md,
    draft_pattern
  )
  outs <- do.call(
    rbind,
    lapply(unique(c(version, needs$label, own)), function(l) {
      return(display_output_files(entries, l, outputs))
    })
  )
  outs <- outs[!duplicated(outs$file), , drop = FALSE]
  folder <- display_match_folder(
    path,
    outs,
    if (is.na(own)) version else own,
    match_order
  )
  found <- list(
    display_name_rows(outs),
    display_workbook_rows(path, outs),
    display_figure_data_rows(path, outs),
    no_manuscript,
    display_absent_rows(path, needs, outputs, manuscript, folder)
  )
  if (length(manuscript) > 0) {
    text <- display_manuscript_text(path, manuscript)
    found <- c(
      found,
      list(
        text$rows,
        display_order_rows(text$cites),
        display_caption_order_rows(text$captions),
        display_caption_rows(text$cites, text$captions),
        display_match_rows(path, outs, text, manuscript[1], folder)
      )
    )
  }
  found <- display_bind(found)
  if (nrow(found) > 0) {
    return(found)
  }
  if (nrow(outs) == 0 && length(manuscript) == 0) {
    return(display_finding(
      "SKIP",
      "",
      "there is no output file and no manuscript file, so nothing to check"
    ))
  }
  return(display_row_pass(length(manuscript) > 0, folder))
}

# The FAIL rows of the absent output folders: the folders of the templates
# `outputs` for each label of `needs`, the value of handover_needs(), and the
# folder `folder` that the files `manuscript` match. A label needs one folder
# of `outputs`. `folder` gives no row of its own when `needs` names it, or
# when it still holds {version} and `needs` has a row.
display_absent_rows <- function(path, needs, outputs, manuscript, folder) {
  wanted <- vapply(
    needs$label,
    function(l) return(paste(fill_template(outputs, l), collapse = " or ")),
    character(1),
    USE.NAMES = FALSE
  )
  gone <- vapply(
    needs$label,
    function(l) {
      hit <- glob_in(path, fill_template(outputs, l))
      return(!any(dir.exists(hit)))
    },
    logical(1)
  )
  file <- wanted[gone]
  by <- needs$by[gone]
  folder <- sub("/$", "", folder)
  named <- folder %in%
    wanted ||
    (grepl("{version}", folder, fixed = TRUE) && nrow(needs) > 0)
  if (
    length(manuscript) > 0 && !named && !dir.exists(file.path(path, folder))
  ) {
    file <- c(file, folder)
    by <- c(by, manuscript[1])
  }
  return(needed_rows("display_numbering", file, by))
}

# The PASS row. It names the output folder that the manuscript matched, or
# says that there is no manuscript.
display_row_pass <- function(has_manuscript, folder) {
  names <- paste(
    "every output name has a number or is a nonum_ file that is no workbook,",
    "every sheet name has a number"
  )
  detail <- if (has_manuscript) {
    paste0(
      names,
      ", the manuscript cites each series in the order 1, 2, 3, the captions ",
      "of each file have that order, and its items are the numbered items of ",
      folder
    )
  } else {
    paste0(names, ", and there is no manuscript to match")
  }
  return(display_finding("PASS", "", detail))
}

display_row <- function(path, detail) {
  return(display_finding("FAIL", path, detail))
}

# The findings of display_numbering with the status `status`, one row for
# each element of `path`.
display_finding <- function(status, path, detail) {
  return(data.frame(
    rule = rep("display_numbering", length(path)),
    status = rep(status, length(path)),
    path = path,
    detail = detail
  ))
}

# The findings of the list `rows` in one data.frame.
display_bind <- function(rows) {
  if (length(rows) == 0) {
    return(display_row(character(0), character(0)))
  }
  return(do.call(rbind, unname(rows)))
}

# The files of `files` in the output folders `outputs` of the label
# `version`, as a data.frame: `file`, its path; `folder`, its output folder
# with a / at the end; and `name`, its name without fake_prefix. No file when
# `version` is NA.
display_output_files <- function(files, version, outputs) {
  pattern <- paste0(
    "^(",
    paste(glob_regex(fill_template(outputs, version)), collapse = "|"),
    ")/"
  )
  out <- if (is.na(version)) character(0) else files[grepl(pattern, files)]
  folder <- regmatches(out, regexpr(pattern, out))
  name <- without_fake(basename(out))
  return(data.frame(file = out, folder = folder, name = name))
}

# TRUE for each file of `outputs` that has a note <stem>_external.txt beside it: the
# image of an external().
is_external_image <- function(outputs) {
  note <- paste0(
    outputs$folder,
    tools::file_path_sans_ext(outputs$name),
    "_external.txt"
  )
  return(note %in% paste0(outputs$folder, outputs$name))
}

# The regex of each glob `x` of a path: * is any part of one name, ? one
# character of a name, and the other characters stand for themselves.
glob_regex <- function(x) {
  x <- gsub("([.+^$(){}|\\[\\]\\\\])", "\\\\\\1", x, perl = TRUE)
  x <- gsub("*", "[^/]*", x, fixed = TRUE)
  return(gsub("?", "[^/]", x, fixed = TRUE))
}

# The output folder that the manuscript matches, with a / at the end: the
# first element of `match_order` that exists, see rule_display_numbering().
# A template without * exists when the folder exists on disk. A template
# that ends in * gives the first folder of the output files `outputs` in
# radix order that it matches, so with no output file it cannot win. With
# no element that wins, the first element wins.
display_match_folder <- function(path, outputs, version, match_order) {
  folders <- if (is.na(version)) {
    match_order
  } else {
    fill_template(match_order, version)
  }
  first <- paste0(sub("\\*$", "", folders[1]), "/")
  found <- sort(unique(outputs$folder), method = "radix")
  for (f in folders) {
    if (!endsWith(f, "*")) {
      if (dir.exists(file.path(path, f))) {
        return(paste0(f, "/"))
      }
      next
    }
    hit <- found[grepl(paste0("^", glob_regex(f), "/$"), found)]
    if (length(hit) > 0) {
      return(hit[1])
    }
  }
  return(first)
}

# The key of each name `x` that starts with a key, such as fig_1 of
# fig_1_gap.png or of the sheet fig_1_cutoffs, and fig_ed4 of fig_ed4_x.pdf.
display_key <- function(x) {
  return(sub("^((fig|tab)_(s|ed)?[0-9]+)(_.*)?$", "\\1", x))
}

display_name_rows <- function(outputs) {
  kind <- display_kind(outputs$name)
  is_table <- kind == "table_file" |
    (kind == "table_image" & !is_external_image(outputs))
  table_file <- outputs$file[is_table]
  unknown <- outputs$file[kind == "unknown"]
  is_book <- grepl(display_book_pattern, outputs$name, ignore.case = TRUE)
  book <- outputs$file[kind == "nonum" & is_book]
  return(rbind(
    display_row(
      book,
      paste0(
        book,
        ": a workbook MUST be tables.xlsx or data_behind_figures.xlsx, and a ",
        "workbook nonum_ belongs to no figure and no table",
        recycle0 = TRUE
      )
    ),
    display_row(
      table_file,
      paste0(
        table_file,
        ": a numbered table MUST be a sheet tab_N_<name>, tab_sN_<name> or ",
        "tab_edN_<name> of tables.xlsx, or an item tab_N_<name>_external.txt",
        recycle0 = TRUE
      )
    ),
    display_row(
      unknown,
      paste0(
        unknown,
        ": an output name MUST start with fig_N_, fig_sN_, fig_edN_ or ",
        "nonum_, end with _external.txt after tab_N_, tab_sN_ or tab_edN_, ",
        "or be tables.xlsx or data_behind_figures.xlsx",
        recycle0 = TRUE
      )
    )
  ))
}

# The sheet names of the .xlsx file `file`, from xl/workbook.xml, or NULL
# when the file is not a zip file with xl/workbook.xml.
xlsx_sheets <- function(file) {
  tmp <- tempfile("writeit_xlsx")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  got <- suppressWarnings(tryCatch(
    utils::unzip(file, files = "xl/workbook.xml", exdir = tmp),
    error = function(e) return(character(0))
  ))
  xml_file <- file.path(tmp, "xl", "workbook.xml")
  if (length(got) == 0 || !file.exists(xml_file)) {
    return(NULL)
  }
  xml <- paste(
    readLines(xml_file, warn = FALSE, encoding = "UTF-8"),
    collapse = "\n"
  )
  tags <- regmatches(
    xml,
    gregexpr("<([A-Za-z0-9]+:)?sheet\\s[^>]*>", xml, perl = TRUE)
  )[[1]]
  names <- sub("^.*\\sname=([\"'])(.*?)\\1.*$", "\\2", tags, perl = TRUE)
  return(xml_decode(names))
}

# The sheets of each tables.xlsx and data_behind_figures.xlsx of
# `outputs`, as a data.frame: `file`, `kind` and `sheet`. A file whose sheets
# R cannot read gives one row with the sheet NA.
display_sheets <- function(path, outputs) {
  kind <- display_kind(outputs$name)
  books <- outputs[kind %in% c("tables", "figure_data"), , drop = FALSE]
  rows <- lapply(seq_len(nrow(books)), function(i) {
    sheets <- xlsx_sheets(file.path(path, books$file[i]))
    if (is.null(sheets)) {
      sheets <- NA_character_
    }
    return(data.frame(
      file = rep(books$file[i], length(sheets)),
      folder = rep(books$folder[i], length(sheets)),
      kind = rep(display_kind(books$name[i]), length(sheets)),
      sheet = sheets
    ))
  })
  return(do.call(
    rbind,
    c(
      list(data.frame(
        file = character(0),
        folder = character(0),
        kind = character(0),
        sheet = character(0)
      )),
      rows
    )
  ))
}

display_workbook_rows <- function(path, outputs) {
  s <- display_sheets(path, outputs)
  unread <- s[is.na(s$sheet), , drop = FALSE]
  s <- s[!is.na(s$sheet), , drop = FALSE]
  wanted <- ifelse(
    s$kind == "tables",
    display_table_sheet_pattern,
    display_figure_sheet_pattern
  )
  good <- vapply(
    seq_len(nrow(s)),
    function(i) {
      return(grepl(wanted[i], s$sheet[i]))
    },
    logical(1)
  )
  bad <- s[!good, , drop = FALSE]
  return(rbind(
    display_row(
      unread$file,
      paste0(
        unread$file,
        ": R cannot read its sheet names, because it is not a zip file ",
        "with xl/workbook.xml",
        recycle0 = TRUE
      )
    ),
    display_row(
      bad$file,
      paste0(
        bad$file,
        ": the sheet \"",
        bad$sheet,
        "\" MUST be named ",
        ifelse(
          bad$kind == "tables",
          "tab_N_<name>, tab_sN_<name> or tab_edN_<name>",
          "fig_N_<name>, fig_sN_<name> or fig_edN_<name>"
        ),
        recycle0 = TRUE
      )
    )
  ))
}

# Each numbered figure file other than an external item and its image has a sheet of its
# number in data_behind_figures.xlsx of its folder. Each sheet fig_N_ has a
# figure file of its number in that folder.
display_figure_data_rows <- function(path, outputs) {
  kind <- display_kind(outputs$name)
  s <- display_sheets(path, outputs)
  s <- s[s$kind == "figure_data" & !is.na(s$sheet), , drop = FALSE]
  s <- s[grepl(display_figure_sheet_pattern, s$sheet), , drop = FALSE]
  sheet_key <- paste(s$folder, display_key(s$sheet))
  figures <- outputs[
    kind == "figure" & !is_external_image(outputs),
    ,
    drop = FALSE
  ]
  key <- paste(figures$folder, display_key(figures$name))
  first <- !duplicated(key) & !key %in% sheet_key
  missing <- figures[first, , drop = FALSE]
  with_book <- outputs$folder[kind == "figure_data"]
  where <- ifelse(
    missing$folder %in% with_book,
    paste0(": data_behind_figures.xlsx of ", missing$folder, " has no sheet "),
    paste0(
      ": ",
      missing$folder,
      " has no data_behind_figures.xlsx with a sheet "
    )
  )
  is_fig <- kind %in% c("figure", "external") & startsWith(outputs$name, "fig_")
  file_key <- paste(outputs$folder[is_fig], display_key(outputs$name[is_fig]))
  orphan <- s[!duplicated(sheet_key) & !sheet_key %in% file_key, , drop = FALSE]
  return(rbind(
    display_row(
      missing$file,
      paste0(
        missing$file,
        where,
        display_key(missing$name),
        "_<name> with the data of the figure",
        recycle0 = TRUE
      )
    ),
    display_row(
      orphan$file,
      paste0(
        orphan$file,
        ": the sheet ",
        orphan$sheet,
        " has no figure file ",
        display_key(orphan$sheet),
        "_<name> in ",
        orphan$folder,
        recycle0 = TRUE
      )
    )
  ))
}

# The paragraphs of the manuscript file `file` in `path`, or NULL when R
# cannot read it. A .docx paragraph is a paragraph of docx_lines(). An .md
# paragraph is that of paragraph_texts().
display_paragraphs <- function(path, file) {
  full <- file.path(path, file)
  if (grepl("\\.docx$", file)) {
    lines <- tryCatch(docx_lines(full), error = function(e) return(NULL))
    return(lines$text)
  }
  return(unname(paragraph_texts(manuscript_lines(full))))
}

# The citations of the text `x`: the matches of display_cite_pattern without the counts
# of a title page, such as "Tables 2 (limit 3); figures 4".
# - A match before "(limit" is no citation, also with Markdown emphasis between them.
#   "[limit of detection ...]" after a match is a note, and the match is a citation.
# - A match whose words have no capital letter is a citation only inside a bracket, such
#   as "(see figure 1)". The capital MAY be that of "Supplementary table 2".
# - A plural in small letters with one number is a count, such as "Supplementary tables 4".
display_citations <- function(x) {
  at <- gregexpr(display_cite_pattern, x, perl = TRUE)[[1]]
  hits <- regmatches(x, list(at))[[1]]
  if (length(hits) == 0) {
    return(hits)
  }
  after <- substring(x, at + attr(at, "match.length"))
  limit <- grepl(
    "^[*_]*\\s*[*_]*\\(limit\\b",
    after,
    ignore.case = TRUE,
    perl = TRUE
  )
  words <- sub("\\s+S?[0-9].*$", "", hits)
  one_number <- "\\s+S?[0-9]+[A-Za-z]?$"
  count <- grepl(paste0("(^|\\s)(figures|figs\\.|tables)", one_number), hits)
  before <- substring(x, 1, at - 1)
  inside <- vapply(before, in_bracket, logical(1), USE.NAMES = FALSE)
  return(hits[!limit & !count & (grepl("[A-Z]", words) | inside)])
}

# TRUE when a bracket ( or [ of the text `x` is still open at its end. A closing bracket
# without an open one, such as that of "a)", counts for nothing.
in_bracket <- function(x) {
  marks <- regmatches(x, gregexpr("[][()]", x))[[1]]
  open <- 0
  for (m in marks) {
    open <- if (m %in% c("(", "[")) open + 1 else max(0, open - 1)
  }
  return(open > 0)
}

# The keys of the citations of the text `x`, in their order. A list gives
# each number, and a range gives each number from its first to its last. An
# Extended Data citation gives keys of the series ed, also for a number
# with S.
display_cited_keys <- function(x) {
  return(unlist(lapply(display_citations(x), display_hit_keys)))
}

display_hit_keys <- function(hit) {
  supplementary <- grepl("^[Ss]upplement(ary|al)\\s", hit)
  extended <- grepl(paste0("^", display_extended, "\\s"), hit)
  hit <- sub("^[Ss]upplement(ary|al)\\s+", "", hit)
  hit <- sub(paste0("^", display_extended, "\\s+"), "", hit)
  series <- if (grepl("^[Tt]", hit)) "tab_" else "fig_"
  list_part <- sub("^[A-Za-z]+\\.?\\s+", "", hit, perl = TRUE)
  tokens <- regmatches(
    list_part,
    gregexpr("S?[0-9]+|[-\u2013\u2014]", list_part, perl = TRUE)
  )[[1]]
  dash <- grepl("^[-\u2013\u2014]$", tokens)
  out <- character(0)
  i <- 1
  while (i <= length(tokens)) {
    keys <- if (dash[i]) character(0) else tokens[i]
    if (!dash[i] && i + 2 <= length(tokens) && dash[i + 1] && !dash[i + 2]) {
      keys <- display_range(tokens[i], tokens[i + 2])
      i <- i + 2
    }
    out <- c(out, keys)
    i <- i + 1
  }
  supplement <- supplementary | startsWith(out, "S")
  # Each number has its own kind, such as those of "Figures 1 and S2".
  kind <- c("", "s", "ed")[1 + pmax(supplement, 2 * extended)]
  return(paste0(
    series,
    kind,
    as.integer(sub("^S", "", out))
  ))
}

# The numbers of the range from `a` to `b`, such as S1 to S3. The S of `a`
# holds for the range. A range that goes down is its two ends.
display_range <- function(a, b) {
  s <- if (startsWith(a, "S")) "S" else ""
  from <- as.integer(sub("^S", "", a))
  to <- as.integer(sub("^S", "", b))
  if (to <= from) {
    return(c(a, paste0(s, to)))
  }
  return(paste0(s, seq(from, to)))
}

# The citations and the captions of the manuscript files `manuscript`:
# `cites`, a data.frame of `file` and `key`, without the key of the caption
# of its own paragraph; `captions`, a data.frame of `file` and `key`; and
# `rows`, a finding for each file that R cannot read.
display_manuscript_text <- function(path, manuscript) {
  cites <- list()
  captions <- list()
  oxford <- list()
  unread <- character(0)
  for (f in manuscript) {
    paragraphs <- display_paragraphs(path, f)
    if (is.null(paragraphs)) {
      unread <- c(unread, f)
      next
    }
    for (p in paragraphs) {
      caption <- read_caption(p)
      body <- if (is.null(caption)) p else caption$rest
      keys <- setdiff(display_cited_keys(body), caption$key)
      oxford[[length(oxford) + 1]] <- display_oxford_rows(f, body)
      cites[[length(cites) + 1]] <- data.frame(
        file = rep(f, length(keys)),
        key = keys
      )
      if (!is.null(caption)) {
        captions[[length(captions) + 1]] <- data.frame(
          file = f,
          key = caption$key
        )
      }
    }
  }
  empty <- data.frame(file = character(0), key = character(0))
  return(list(
    cites = do.call(rbind, c(list(empty), cites)),
    captions = do.call(rbind, c(list(empty), captions)),
    rows = rbind(
      display_row(
        unread,
        paste0(
          unread,
          ": R cannot read its citations, because it is not a .docx file ",
          "with word/document.xml",
          recycle0 = TRUE
        )
      ),
      display_bind(oxford)
    )
  ))
}

# A finding of the file `file` for each list of the text `x` without the
# Oxford comma, such as "Figures 1, 2 and 3". Such a list has a comma, and
# no comma before its last "and" or "&".
display_oxford_rows <- function(file, x) {
  hits <- display_citations(x)
  bad <- hits[grepl(",", hits) & !grepl(",\\s*(and\\s|&)", hits, perl = TRUE)]
  fixed <- sub(
    "\\s*(and|&)\\s*(?=[^,]*$)",
    ", \\1 ",
    bad,
    perl = TRUE
  )
  return(display_row(
    rep(file, length(bad)),
    paste0(
      file,
      ": the list \"",
      bad,
      "\" MUST use the Oxford comma: \"",
      fixed,
      "\"",
      recycle0 = TRUE
    )
  ))
}

# "Figure 1", "Figure S1", "Extended Data Figure 1", "Table 1", "Table S1"
# or "Extended Data Table 1" for each key `key`.
display_label <- function(key) {
  word <- ifelse(startsWith(key, "fig_"), "Figure ", "Table ")
  extended <- grepl("^(fig|tab)_ed", key)
  word <- ifelse(extended, paste0("Extended Data ", word), word)
  number <- sub("^(fig|tab)_(ed)?", "", key)
  return(paste0(word, toupper(number)))
}

# In each file, the captions of each series come in the order 1, 2, 3, ... A caption that comes
# again right after itself is that of a continued display. A list of captions MAY stand beside
# the displays, and wrong_captions() reads both apart.
#
# A gap is no fault here, because a figure of the main text needs no caption. The rows of the
# citations and of the outputs find a display that is not there.
display_caption_order_rows <- function(captions) {
  series <- sub("[0-9]+$", "", captions$key)
  place <- paste(captions$file, series, sep = "\r")
  rows <- lapply(unique(place), function(p) {
    file <- captions$file[place == p][1]
    s <- series[place == p][1]
    n <- wrong_captions(
      as.integer(sub("^.*_(s|ed)?", "", captions$key[place == p]))
    )
    if (is.null(n)) {
      return(display_row(character(0), character(0)))
    }
    at <- which(n != sort(n))[1]
    return(display_row(
      file,
      paste0(
        file,
        ": the captions of ",
        display_series_name(s),
        " come in the order ",
        paste(display_label(paste0(s, n)), collapse = ", "),
        ". They MUST come in the order 1, 2, 3, ..., and ",
        display_label(paste0(s, n[at])),
        " stands in the place of ",
        display_label(paste0(s, sort(n)[at]))
      )
    ))
  })
  return(display_bind(rows))
}

# The numbers of the captions of one series that are out of order, or NULL. `n` holds the
# number of each caption of a file.
wrong_captions <- function(n) {
  if (is.unsorted(unique(n))) {
    return(unique(n))
  }
  if (captions_in_order(n)) {
    return(NULL)
  }
  every <- seq_along(unique(n))
  if (identical(n[every], unique(sort(n)))) {
    return(wrong_captions(n[-every]))
  }
  rest <- unique(n[-seq_len(rising_length(n))])
  return(if (is.unsorted(rest)) rest else n[c(TRUE, diff(n) != 0)])
}

# TRUE when the captions `n` are those of the displays in order, with a list of captions
# beside them or without one. The displays go up, and a continued display has its number
# again. A list has each number once and goes up. A list with every number can stand before
# or after the displays, and one with some of them only before.
captions_in_order <- function(n) {
  if (!is.unsorted(n)) {
    return(TRUE)
  }
  if (is.unsorted(unique(n))) {
    return(FALSE)
  }
  all <- unique(sort(n))
  before <- seq_len(length(n) - length(all))
  return(
    (identical(n[seq_along(all)], all) &&
      captions_in_order(n[-seq_along(all)])) ||
      (identical(n[-before], all) && captions_in_order(n[before])) ||
      !is.unsorted(n[-seq_len(rising_length(n))])
  )
}

# The number of elements at the start of `n` that each are larger than the one before.
rising_length <- function(n) {
  return(c(which(diff(n) <= 0), length(n))[1])
}

# In each series, the first citations come in the order 1, 2, 3, ... with
# no gap.
display_order_rows <- function(cites) {
  first <- cites[!duplicated(cites$key), , drop = FALSE]
  series <- sub("[0-9]+$", "", first$key)
  rows <- lapply(unique(series), function(s) {
    these <- first[series == s, , drop = FALSE]
    n <- as.integer(sub("^.*_(s|ed)?", "", these$key))
    wrong <- which(n != seq_along(n))
    if (length(wrong) == 0) {
      return(display_row(character(0), character(0)))
    }
    return(display_row(
      these$file[wrong[1]],
      paste0(
        these$file[wrong[1]],
        ": the first citations of ",
        display_series_name(s),
        " come in the order ",
        paste(display_label(these$key), collapse = ", "),
        ". They MUST come in the order 1, 2, 3, ... with no gap, so ",
        display_label(these$key[wrong[1]]),
        " MUST be ",
        display_label(paste0(s, wrong[1]))
      )
    ))
  })
  return(display_bind(rows))
}

display_series_name <- function(s) {
  names <- c(
    fig_ = "the figures",
    fig_s = "the supplementary figures",
    fig_ed = "the Extended Data figures",
    tab_ = "the tables",
    tab_s = "the supplementary tables",
    tab_ed = "the Extended Data tables"
  )
  return(unname(names[s]))
}

# Each item with a caption is cited outside its own caption.
display_caption_rows <- function(cites, captions) {
  bad <- captions[!captions$key %in% cites$key, , drop = FALSE]
  bad <- bad[!duplicated(bad$key), , drop = FALSE]
  return(display_row(
    bad$file,
    paste0(
      bad$file,
      ": ",
      display_label(bad$key),
      " has a caption, but the text cites it nowhere outside its caption",
      recycle0 = TRUE
    )
  ))
}

# The numbered items of the output folder `folder`: the figure files, the
# sheets tab_ of tables.xlsx and the external items. A data.frame of `file`
# and `key`.
display_output_items <- function(path, outputs, folder) {
  real <- outputs[outputs$folder == folder, , drop = FALSE]
  kind <- display_kind(real$name)
  numbered <- real[kind %in% c("figure", "external"), , drop = FALSE]
  s <- display_sheets(path, real)
  s <- s[
    s$kind == "tables" & grepl(display_table_sheet_pattern, s$sheet),
    ,
    drop = FALSE
  ]
  return(rbind(
    data.frame(file = numbered$file, key = display_key(numbered$name)),
    data.frame(file = s$file, key = display_key(s$sheet))
  ))
}

# Each numbered item of the output folder `folder` is an item of the
# manuscript, and each item of the manuscript is a numbered item of that
# folder. `main` is the first file of the manuscript.
display_match_rows <- function(path, outputs, text, main, folder) {
  items <- display_output_items(path, outputs, folder)
  items <- items[!duplicated(items$key), , drop = FALSE]
  wanted <- rbind(text$cites, text$captions)
  wanted <- wanted[!duplicated(wanted$key), , drop = FALSE]
  extra <- items[!items$key %in% wanted$key, , drop = FALSE]
  lost <- wanted[!wanted$key %in% items$key, , drop = FALSE]
  return(rbind(
    display_row(
      extra$file,
      paste0(
        extra$file,
        ": ",
        display_label(extra$key),
        " of the output is not in the manuscript ",
        main,
        recycle0 = TRUE
      )
    ),
    display_row(
      lost$file,
      paste0(
        lost$file,
        ": ",
        display_label(lost$key),
        " of the manuscript has no ",
        display_item_names(lost$key),
        " in ",
        folder,
        recycle0 = TRUE
      )
    )
  ))
}

# The output names that hold the item of each key `key`.
display_item_names <- function(key) {
  return(ifelse(
    startsWith(key, "fig_"),
    paste0("figure file ", key, "_<name>"),
    paste0(
      "sheet ",
      key,
      "_<name> of tables.xlsx or file ",
      key,
      "_<name>_external.txt"
    )
  ))
}
