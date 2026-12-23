# The text of a manuscript for make_checklists() and the manuscript rules:
# the manuscript files of a draft, their lines, their sections and the
# normalised text.

# The pattern of the name of an output file of make_checklists().
checklist_file_pattern <- "^checklist_.*\\.md$"

# The names of the Word files of make_checklists().
checklist_docx_pattern <- "^checklist_.*\\.docx$"

# The manuscript files of make_checklists(): `manuscript`, checked, or each
# .md file of the folder `built` of `home` without the checklist files and
# without the output copies of render_built(). With `rendered = TRUE`, only each
# file <stem>.md with a file <stem>.qmd in `built` counts. The other .md
# files there are notes.
checklist_manuscript_files <- function(
  home,
  built,
  manuscript,
  rendered = FALSE
) {
  if (!is.null(manuscript)) {
    if (!is_nonempty_string(manuscript)) {
      stop(
        "`manuscript` must be NULL or one path of a .md or a .docx file.",
        call. = FALSE
      )
    }
    if (
      grepl(checklist_file_pattern, basename(manuscript), ignore.case = TRUE)
    ) {
      stop(
        "`manuscript` is ",
        manuscript,
        ", a file checklist_*.md that ",
        "writeit::make_checklists()",
        " writes. Give the manuscript itself.",
        call. = FALSE
      )
    }
    if (!grepl("\\.(md|docx)$", manuscript, ignore.case = TRUE)) {
      stop("`manuscript` must be a .md or a .docx file.", call. = FALSE)
    }
    if (!file.exists(manuscript) || dir.exists(manuscript)) {
      stop("There is no file ", manuscript, ".", call. = FALSE)
    }
    return(manuscript)
  }
  folder <- file.path(home, built)
  names <- if (dir.exists(folder)) {
    list.files(folder, pattern = "\\.md$")
  } else {
    character(0)
  }
  names <- names[!grepl(checklist_file_pattern, names, ignore.case = TRUE)]
  names <- names[!is_output_name(names)]
  names <- names[!dir.exists(file.path(folder, names))]
  if (rendered) {
    listed <- file.path(folder, list.files(folder))
    listed <- listed[!dir.exists(listed)]
    names <- names[has_qmd(file.path(folder, names), listed)]
  }
  if (length(names) == 0 && rendered) {
    stop(
      "There is no rendered .md file in ",
      folder,
      ", a file <stem>.md with a file <stem>.qmd, other than ",
      "checklist_*.md. Render the manuscript with ",
      "writeit::render_built()",
      ", or give it as `manuscript`.",
      call. = FALSE
    )
  }
  if (length(names) == 0) {
    stop(
      "There is no .md file in ",
      folder,
      " other than checklist_*.md. Build the manuscript there, or give it ",
      "as `manuscript`.",
      call. = FALSE
    )
  }
  return(file.path(folder, sort(names, method = "radix")))
}

# TRUE for each .md path of `md` whose folder holds a file <stem>.qmd, among
# the paths `files`, with any case of the extension .qmd. Both MUST spell the
# folder in one way. dirname() would change the spelling: it expands ~, and on
# Windows it turns each backslash into a slash.
has_qmd <- function(md, files) {
  qmd <- files[grepl("\\.qmd$", files, ignore.case = TRUE)]
  stems <- sub("\\.qmd$", "", qmd, ignore.case = TRUE)
  return(sub("\\.md$", "", md) %in% stems)
}

# The normalised text of the files `files`, for the search of
# make_checklists(): `full`, all files joined line by line, and `sections`,
# a data.frame with `heading`, `place` of section_places(), `text` and `captions`, a list
# with the keys of its captions, one row per section of each file.
manuscript_text <- function(files) {
  sections <- do.call(
    rbind,
    lapply(files, function(f) {
      docx <- grepl("\\.docx$", f, ignore.case = TRUE)
      lines <- if (docx) docx_lines(f) else md_lines(f)
      out <- text_sections(lines$text, lines$heading, basename(f))
      out$file <- rep(f, nrow(out))
      out$captions <- lapply(
        strsplit(out$raw, "\n", fixed = TRUE),
        section_captions,
        docx = docx
      )
      return(out)
    })
  )
  return(list(
    full = norm_text(paste(sections$raw, collapse = "\n")),
    sections = data.frame(
      heading = norm_text(sections$heading),
      place = section_places(sections, files),
      text = norm_text(sections$raw),
      captions = I(sections$captions)
    )
  ))
}

# The name of each section of `sections` in a file for a journal, without the name of a file:
# its heading, such as "Methods", and in another file than the main one of `files`, the stem
# of the file in front, such as "supplement: Methods". A stem that ends in _si, such as
# "manuscript_si", is a "supplement", as for the rule no_list_lines. The text before the first
# heading is "manuscript" or that name. The main file is manuscript.*, or else the first one.
section_places <- function(sections, files) {
  stems <- sub("\\.(md|docx)$", "", basename(files), ignore.case = TRUE)
  main <- match("manuscript", tolower(stems), nomatch = 1L)
  stems[endsWith(stems, "_si")] <- "supplement"
  file <- match(sections$file, files)
  other <- file != main
  first <- !duplicated(file) & sections$heading == basename(sections$file)
  heading <- norm_text(sections$heading)
  out <- ifelse(other, paste0(stems[file], ": ", heading), heading)
  out[first] <- ifelse(other, stems[file], "manuscript")[first]
  return(out)
}

# The keys, such as "fig_1", of the captions in the lines `x` of one section. In a .docx
# file, each line is a paragraph.
section_captions <- function(x, docx) {
  paragraphs <- if (docx) x else paragraph_texts(x)
  keys <- lapply(paragraphs, function(p) return(read_caption(p)$key))
  return(as.character(unlist(keys)))
}

# The lines of the .md file `file` without its Word comments and tracked deletions. Each
# rule on the text of a manuscript reads an .md file through this function. A line
# keeps its number.
manuscript_lines <- function(file) {
  return(without_comments(readLines(file, warn = FALSE, encoding = "UTF-8")))
}

# The classes of the spans of Pandoc that hold no text of the manuscript, and of those
# whose tags alone go. The text that a comment is attached to stands after the span
# comment-start, so it stays.
dropped_spans <- c("comment-start", "comment-end", "deletion")
opened_spans <- c("insertion", "paragraph-insertion", "paragraph-deletion")

# What a line holds that was only a part of a comment. It is not blank, because a
# blank line ends a paragraph. norm_text() and text_clean() remove it as a tag.
emptied_line <- "<span></span>"

# The lines `x` of an .md file without the spans of dropped_spans, and without the tags of
# opened_spans. A span MAY run over lines and hold other spans. A span without its end
# stays, and so does each line of a code block.
without_comments <- function(x) {
  if (!any(grepl("comment-|deletion|insertion", x))) {
    return(x)
  }
  fence <- grepl("^ {0,3}(```|~~~)", x)
  code <- cumsum(fence) %% 2 == 1 | fence
  lines <- x
  lines[code] <- ""
  text <- paste(lines, collapse = "\n")
  cut <- span_cuts(text)
  if (nrow(cut) == 0) {
    return(x)
  }
  chars <- strsplit(text, "", fixed = TRUE)[[1]]
  gone <- rep(FALSE, length(chars))
  for (i in seq_len(nrow(cut))) {
    gone[seq(cut$from[i], cut$to[i])] <- TRUE
  }
  line <- cumsum(c(TRUE, chars == "\n"))[seq_along(chars)]
  touched <- seq_along(x) %in% line[gone]
  keep <- !gone & chars != "\n"
  left <- vapply(
    split(chars[keep], factor(line[keep], levels = seq_along(x))),
    paste,
    character(1),
    collapse = "",
    USE.NAMES = FALSE
  )
  left[!nzchar(trimws(left))] <- emptied_line
  x[touched] <- left[touched]
  return(x)
}

# TRUE for each line of `x`, a value of manuscript_lines(), that is the first one with text
# of its paragraph, or blank after a blank line. A heading ends a paragraph too.
starts_paragraph <- function(x) {
  blank <- !nzchar(trimws(x)) | grepl("^ {0,3}#{1,6}( |\t|$)", x)
  start <- rep(TRUE, length(x))
  for (i in seq_along(x)[-1]) {
    start[i] <- blank[i - 1] || (x[i - 1] == emptied_line && start[i - 1])
  }
  return(start)
}

# The characters of `text` that without_comments() removes, as a data.frame with `from`
# and `to`, one row for each span of dropped_spans and each tag of opened_spans.
span_cuts <- function(text) {
  at <- gregexpr("<span\\b[^>]*>|</span\\s*>", text, perl = TRUE)[[1]]
  tags <- regmatches(text, list(at))[[1]]
  end <- at + attr(at, "match.length") - 1
  class <- ifelse(
    grepl("\\sclass\\s*=\\s*\"", tags),
    sub("(?s)^.*\\sclass\\s*=\\s*\"([^\"]*)\".*$", "\\1", tags, perl = TRUE),
    ""
  )
  has <- function(i, classes) {
    return(any(strsplit(class[i], "\\s+")[[1]] %in% classes))
  }
  from <- to <- integer(0)
  open <- integer(0)
  for (i in seq_along(tags)) {
    if (!startsWith(tags[i], "</")) {
      open <- c(open, i)
      next
    }
    if (length(open) == 0) {
      next
    }
    first <- open[length(open)]
    open <- open[-length(open)]
    if (has(first, dropped_spans)) {
      from <- c(from, at[first])
      to <- c(to, end[i])
    } else if (has(first, opened_spans)) {
      from <- c(from, at[first], at[i])
      to <- c(to, end[first], end[i])
    }
  }
  return(data.frame(from = from, to = to))
}

# A block of Pandoc attributes at the end of a heading, such as "{#tbl-rates}", "{-}" and
# "{#a .b width=\"5 cm\"}": braces that hold only #id, .class, key=value and "-". Other
# braces are text, such as "{survival}", "{0, 1}" and "{#1,#2}". The pattern agrees with
# Pandoc 3.10:
# - An id holds letters, digits, "_", ":", "." and "-". A class and a key start with a
#   letter.
# - A value is in quotes, or holds no white space and no "}" without a backslash.
# - Pandoc reads each part as far as it goes and never goes back. So "++" ends the pattern.
attributes_pattern <- local({
  name <- "\\p{L}[\\p{L}\\p{N}_:.-]*"
  value <- paste0(
    "(?:\"(?:\\\\.|[^\"\\\\])*\"|'(?:\\\\.|[^'\\\\])*'|",
    "(?:\\\\.|[^\\s}\\\\])*)"
  )
  id <- "#[\\p{L}\\p{N}_:.-]+"
  one <- paste0("(?:", id, "|\\.", name, "|", name, "=", value, "|-)")
  paste0("\\s*\\{\\s*(?:", one, "\\s*)++\\}\\s*$")
})

# The heading text `x` without its block of attributes.
without_attributes <- function(x) {
  return(sub(attributes_pattern, "", x, perl = TRUE))
}

# The lines of the .md file `file`: `text`; `heading`, the text of the
# heading of each line that is a heading and NA for the others; and
# `level`, the number of # of each heading, 1 to 6, and NA for the others.
md_lines <- function(file) {
  text <- manuscript_lines(file)
  fence <- grepl("^ {0,3}(```|~~~)", text)
  inside <- (cumsum(fence) %% 2 == 1) | fence
  is_heading <- !inside & grepl("^ {0,3}#{1,6}( |\t|$)", text)
  heading <- rep(NA_character_, length(text))
  h <- sub("^ {0,3}#{1,6}", "", text[is_heading])
  h <- sub("[ \t]+#+[ \t]*$", "", h)
  h <- without_attributes(h)
  heading[is_heading] <- trimws(h)
  level <- rep(NA_integer_, length(text))
  level[is_heading] <- nchar(sub("^ {0,3}(#{1,6}).*$", "\\1", text[is_heading]))
  return(list(text = text, heading = heading, level = level))
}

# The paragraphs of the .docx file `file` as lines: `text`, the contents of
# the runs <w:t> of each paragraph <w:p> joined with no space, and
# `heading`, that text for a paragraph whose style starts with Heading and
# NA for the others; and `level`, N of the style Heading N or HeadingN, 1 to
# 6, and NA for the others. A style such as HeadingTitle gives a heading
# with the level NA. Each pattern has (?s), so that `.` matches a newline:
# the XML of a paragraph MAY span lines, as in a pretty-printed
# document.xml. The text of a tracked deletion <w:del> and of the old place
# of moved text <w:moveFrom> is not read, also when it is in <w:t>. A comment is in
# word/comments.xml, so it is not read.
docx_lines <- function(file) {
  tmp <- tempfile("writeit_docx")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  got <- suppressWarnings(tryCatch(
    utils::unzip(file, files = "word/document.xml", exdir = tmp),
    error = function(e) return(character(0))
  ))
  xml_file <- file.path(tmp, "word", "document.xml")
  if (length(got) == 0 || !file.exists(xml_file)) {
    stop(file, " is not a .docx file with word/document.xml.", call. = FALSE)
  }
  xml <- paste(
    readLines(xml_file, warn = FALSE, encoding = "UTF-8"),
    collapse = "\n"
  )
  # A self-closing <w:del/> marks a deleted paragraph mark, and holds no text.
  xml <- gsub(
    "(?s)<w:(del|moveFrom)(\\s[^>]*[^/>])?>.*?</w:\\1>",
    "",
    xml,
    perl = TRUE
  )
  paragraphs <- regmatches(
    xml,
    gregexpr("(?s)<w:p(\\s[^>]*)?(/>|>.*?</w:p>)", xml, perl = TRUE)
  )[[1]]
  text <- vapply(
    paragraphs,
    function(p) {
      runs <- regmatches(
        p,
        gregexpr("(?s)<w:t(\\s[^>]*)?>.*?</w:t>", p, perl = TRUE)
      )[[1]]
      runs <- sub("(?s)^<w:t(\\s[^>]*)?>", "", runs, perl = TRUE)
      runs <- sub("</w:t>$", "", runs)
      return(xml_decode(paste(runs, collapse = "")))
    },
    character(1),
    USE.NAMES = FALSE
  )
  is_heading <- grepl(
    "(?s)<w:pStyle\\s+w:val=[\"']Heading",
    paragraphs,
    perl = TRUE
  )
  heading <- ifelse(is_heading, text, NA_character_)
  level_pattern <- "(?s)^.*?<w:pStyle\\s+w:val=[\"']Heading ?([1-6])[\"'].*$"
  has_level <- grepl(level_pattern, paragraphs, perl = TRUE)
  level <- rep(NA_integer_, length(paragraphs))
  level[has_level] <- as.integer(
    sub(level_pattern, "\\1", paragraphs[has_level], perl = TRUE)
  )
  return(list(text = text, heading = heading, level = level))
}

# The text `x` of an XML element with its five entities and its character
# references decoded. &amp; goes last, so "&amp;lt;" gives "&lt;".
xml_decode <- function(x) {
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  x <- gsub("&quot;", "\"", x, fixed = TRUE)
  x <- gsub("&apos;", "'", x, fixed = TRUE)
  pattern <- "&#([0-9]+|x[0-9A-Fa-f]+);"
  refs <- regmatches(x, gregexpr(pattern, x))
  regmatches(x, gregexpr(pattern, x)) <- lapply(refs, function(r) {
    hex <- startsWith(r, "&#x")
    num <- ifelse(hex, substr(r, 4, nchar(r) - 1), substr(r, 3, nchar(r) - 1))
    code <- ifelse(hex, strtoi(num, 16L), strtoi(num, 10L))
    return(vapply(code, intToUtf8, character(1)))
  })
  x <- gsub("&amp;", "&", x, fixed = TRUE)
  return(x)
}

# The sections of the lines `text` of one file: a data.frame with `heading`
# and `raw`, the lines of the section joined by "\n". A heading line starts
# a section and is part of it. The lines before the first heading are a
# section with the heading `first`.
text_sections <- function(text, heading, first) {
  if (length(text) == 0) {
    return(data.frame(heading = character(0), raw = character(0)))
  }
  starts <- !is.na(heading)
  group <- cumsum(starts)
  labels <- c(first, heading[starts])
  raw <- vapply(
    split(text, group),
    paste,
    character(1),
    collapse = "\n",
    USE.NAMES = FALSE
  )
  return(data.frame(heading = labels[sort(unique(group)) + 1], raw = raw))
}

# The visible text `x` normalised for the search of make_checklists(), in the 7
# steps of ?make_checklists. A protected `<` starts no tag, so "p \\< 0.001 and x > y" keeps
# its text.
norm_text <- function(x) {
  x <- protect_signs(enc2utf8(x), "\\\\[!-/:-@\\[-`{-~]")
  # The stars go before the tags, because "<" and ">" count beside a star.
  x <- without_stars(x)
  x <- gsub("<br\\s*/?>", " ", x, perl = TRUE)
  x <- gsub("</?[A-Za-z][A-Za-z0-9]*(\\s[^<>]*)?/?>", "", x, perl = TRUE)
  x <- gsub("&nbsp;", " ", x, fixed = TRUE)
  return(squeeze_space(restore_signs(decode_signs(x))))
}

# The strings `x` with the signs for "&lt;", "&gt;" and "&amp;". "&amp;" is last, so "&amp;lt;"
# gives "&lt;" and not "<".
decode_signs <- function(x) {
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  return(gsub("&amp;", "&", x, fixed = TRUE))
}

# The strings `x` of norm_text() without the stars that are marks for bold and italic. A mark
# stays in one line, and in one cell of a table. In a rendered .md, "^" and "~" are signs:
# Pandoc writes <sup> and <sub>.
without_stars <- function(x) {
  for (i in grep("*", x, fixed = TRUE)) {
    # A sign with a backslash is protected here, so each "|" of a table ends a cell.
    parts <- strsplit(x[i], "(?=\n)|(?<=\n)", perl = TRUE)[[1]]
    parts <- unlist(lapply(parts, function(line) {
      if (!startsWith(line, "|")) {
        return(line)
      }
      return(strsplit(line, "(?<=[|])", perl = TRUE)[[1]])
    }))
    at <- grep("*", parts, fixed = TRUE)
    parts[at] <- vapply(
      strsplit(parts[at], ""),
      function(chars) {
        return(paste(chars[!star_marks(chars)$mark], collapse = ""))
      },
      character(1)
    )
    x[i] <- paste(parts, collapse = "")
  }
  return(x)
}

# The strings `x` with one space for each run of white space, and none at the ends.
squeeze_space <- function(x) {
  return(trimws(gsub("[\\s\u00a0\u2009]+", " ", x, perl = TRUE)))
}
