# The words of a rendered .md file, line by line, for the rule document_sections.

# The headings whose section is the reference list, as heading_key() gives them.
reference_headings <- paste0(
  "^((supplementary|supplemental|additional) )?",
  "(references?|reference list|bibliography|literature cited|works cited)$"
)

# The words of the .md file `file`, as a list with one element for each line:
# - heading, level: as md_lines() gives them, without an open note in the heading. A line
#   without text after the steps below is no heading, such as one in a comment or a <div> that
#   does not count.
# - raw_level: the level as md_lines() gives it, also of a line without text. The title of a
#   draft is found by it, because the title can be only an open note.
# - words: the counted words, also those of the reference list.
# - text: the words that are no words of a heading. A footnote on a heading is text.
# - ref: TRUE for each line of the reference list, which runs from its heading to the
#   next heading, or is the <div id="refs"> of Pandoc.
#
# These have no words: a caption, a table, a note of word_table(), an image, a code block, a
# comment, a display formula and an open note of the author. The text of a footnote
# counts on the line of its mark, so it is in the section that a reader finds it in. A
# heading with the form of a caption is a heading.
counted_lines <- function(file) {
  md <- md_lines(file)
  x <- gsub("\u00a0", " ", md$text, fixed = TRUE)
  x[in_fence(x) | in_indented_code(x)] <- ""
  x <- blank_matches(x, commented_text)
  x <- blank_matches(x, "(?s)<!--.*?-->")
  x <- blank_elements(x, "custom-style=\"(Note|Table Note|[^\"]*Caption)\"")
  x <- blank_matches(x, open_note)
  refs <- nzchar(x) & !nzchar(blank_elements(x, "\\sid=\"refs\""))
  x <- blank_matches(x, "(?s)<table\\b.*?</table\\s*>")
  x <- blank_matches(x, display_math)
  x <- without_images(x)
  x[grepl("^\\s*[|]", x) | grepl(only_tags, x)] <- ""
  # After the steps above, so a footnote of a text that does not count has no mark.
  notes <- with_footnotes(x)
  x <- notes$x
  is_heading <- !is.na(md$level) & !refs & nzchar(heading_text(x))
  heading <- ifelse(is_heading, heading_text(x), NA_character_)
  x[in_caption(x) & !is_heading] <- ""
  key <- heading_key(heading)
  first <- cummax(ifelse(is_heading, seq_along(key), 0L))
  under <- first > 0 & grepl(reference_headings, key[pmax(first, 1L)])
  words <- word_counts(x)
  below <- word_counts(notes$below)
  return(list(
    heading = heading,
    level = ifelse(is_heading, md$level, NA_integer_),
    raw_level = md$level,
    words = words + below,
    text = ifelse(is_heading, 0L, words) + below,
    ref = refs | under
  ))
}

# A line with nothing but HTML tags. An address such as <https://example.org> is text.
only_tags <- "^\\s*(</?[A-Za-z][A-Za-z0-9-]*(\\s[^<>]*)?/?>\\s*)+$"

# The caption or the note of word_table() between its two comments.
commented_text <- "(?s)<!-- table (caption|note) -->.*?<!-- end -->"

# A display formula, and a formula in the text, as Pandoc reads them.
display_math <- "(?<!\\\\)\\$\\$(?:(?!\\n\\s*\\n)[\\s\\S])*?\\$\\$"
inline_math <- "(?<![\\\\$])\\$(?=\\S)[^$\\n]*?(?<=\\S)\\$(?!\\d)"

# An open note without the style Note, "[NOTE: ...]" or "[VERIFY ...]". Pandoc writes a
# backslash before each bracket. The note can hold a link or the mark of a footnote.
open_note <- paste0(
  "\\\\?\\[(?:NOTE:|VERIFY\\b)",
  "(?:(?!\\n\\s*\\n)(?:\\[[^\\[\\]]*\\]|[^\\[\\]]))*\\]"
)

# TRUE for each line of `x` in a code block between two fences, and for the fences.
in_fence <- function(x) {
  fence <- grepl("^\\s*(```|~~~)", x)
  return(fence | cumsum(fence) %% 2 == 1)
}

# TRUE for each line of `x` in an indented code block. Pandoc writes a code block without a
# language so. An indented line of a list or of a footnote is text.
in_indented_code <- function(x) {
  blank <- !nzchar(trimws(x))
  after_blank <- c(TRUE, blank)
  deep <- !blank & grepl("^( {4}|\t)", x)
  item <- grepl("^\\s*([-*+]|[0-9]+[.)]|\\[\\^[^]]+\\]:)(\\s|$)", x)
  code <- rep(FALSE, length(x))
  # A line at the margin that is no item ends a list.
  margin <- !blank & !item & !grepl("^\\s", x)
  in_list <- FALSE
  for (i in which(!blank)) {
    in_list <- item[i] && !deep[i] || in_list && !margin[i]
    code[i] <- deep[i] && !in_list && (after_blank[i] || code[i - 1])
  }
  return(code)
}

# The lines `x` with the text of each footnote in place of its first mark, and without the
# other marks and the definitions. The text of a footnote on a heading is no part of it, so
# `below` holds it, on the same line. A list with `x` and `below`.
with_footnotes <- function(x) {
  start <- grepl("^\\[\\^[^]\\s]+\\]:", x, perl = TRUE)
  inside <- in_footnote(x, start)
  notes <- split(x[inside], cumsum(start)[inside])
  x[inside] <- ""
  below <- rep("", length(x))
  for (note in notes) {
    mark <- sub("^(\\[\\^[^]]+\\]):.*$", "\\1", note[1])
    note[1] <- sub("^\\[\\^[^]]+\\]:", "", note[1])
    text <- paste(c("", trimws(note), ""), collapse = " ")
    # No line has the mark of a footnote in a text that does not count.
    at <- grep(mark, x, fixed = TRUE)[1]
    if (!is.na(at) && grepl(heading_mark, x[at])) {
      below[at] <- paste0(below[at], text)
    } else if (!is.na(at)) {
      regmatches(x[at], regexpr(mark, x[at], fixed = TRUE)) <- text
    }
  }
  x <- gsub("(?<!\\\\)\\[\\^[^]\\s]+\\]", "", x, perl = TRUE)
  return(list(x = x, below = below))
}

# TRUE for each line of `x` in the definition of a footnote: from its first line, TRUE in
# `start`, to the next line at the margin.
in_footnote <- function(x, start) {
  more <- !nzchar(trimws(x)) | grepl("^( {4}|\t)", x)
  for (i in seq_along(x)[-1]) {
    start[i] <- start[i] || (start[i - 1] && more[i])
  }
  return(start)
}

# TRUE for each line of `x` in a paragraph that read_caption() reads as a caption.
in_caption <- function(x) {
  id <- paragraph_ids(x)
  caption <- vapply(
    paragraph_texts(x),
    function(p) return(!is.null(read_caption(p))),
    logical(1)
  )
  return(as.character(id) %in% names(caption)[caption])
}

# The lines `x` without each match of the regex `pattern`, which can go over lines. A line
# keeps its number.
blank_matches <- function(x, pattern) {
  if (length(x) == 0) {
    return(x)
  }
  text <- paste(x, collapse = "\n")
  at <- gregexpr(pattern, text, perl = TRUE)
  regmatches(text, at) <- lapply(regmatches(text, at), function(hits) {
    return(gsub("[^\n]", "", hits))
  })
  return(split_lines(text, length(x)))
}

# The `n` lines of `text`. strsplit() leaves out an empty last line.
split_lines <- function(text, n) {
  return(strsplit(paste0(text, "\n."), "\n", fixed = TRUE)[[1]][seq_len(n)])
}

# The lines `x` without each element <div> or <span> whose start tag matches the regex
# `attribute`. An element can hold others and go over lines. One without its end stays.
blank_elements <- function(x, attribute) {
  text <- paste(x, collapse = "\n")
  at <- gregexpr("</?(div|span)\\b[^>]*>", text, perl = TRUE)[[1]]
  tags <- regmatches(text, list(at))[[1]]
  end <- at + attr(at, "match.length") - 1L
  name <- sub("^</?(div|span).*$", "\\1", gsub("\n", " ", tags, fixed = TRUE))
  open <- integer(0)
  for (i in seq_along(tags)) {
    if (!startsWith(tags[i], "</")) {
      open <- c(open, i)
      next
    }
    first <- utils::tail(open[name[open] == name[i]], 1)
    if (length(first) == 0) {
      next
    }
    open <- open[open < first]
    if (grepl(attribute, tags[first], perl = TRUE)) {
      cut <- substr(text, at[first], end[i])
      # The text keeps its length, so each later position holds.
      substr(text, at[first], end[i]) <- gsub("[^\n]", "\r", cut)
    }
  }
  text <- gsub("[ ]?\r+[ ]?", " ", text)
  x <- split_lines(text, length(x))
  x[!nzchar(trimws(x))] <- ""
  return(x)
}

# The number of words of each line of `x`. A word is a run of characters without white space
# that holds a letter or a digit. The mark of a heading or of a list is no word, a link
# counts with its text, and a formula is one word.
word_counts <- function(x) {
  is_heading <- grepl(heading_mark, x)
  x[!is_heading] <- sub("^(\\s*([-*+]|[0-9]+[.)]|>)\\s+)+", "", x[!is_heading])
  x[is_heading] <- heading_text(x[is_heading])
  x <- gsub(link_pattern, "\\1", x, perl = TRUE)
  x <- gsub(inline_math, "x", x, perl = TRUE)
  # A superscript that stands alone is the mark of a note.
  x <- gsub("(?<=\\s|^)<sup>[^<]*</sup>(?=\\s|$)", "", x, perl = TRUE)
  tokens <- strsplit(norm_text(x), " ", fixed = TRUE)
  return(vapply(
    tokens,
    function(t) return(sum(grepl("[\\p{L}\\p{N}]", t, perl = TRUE))),
    integer(1)
  ))
}

# The start of a heading, and the text of the lines `x` of headings without it and without
# its attributes.
heading_mark <- "^ {0,3}#{1,6}( |\t|$)"
heading_text <- function(x) {
  x <- sub("[ \t]+#+[ \t]*$", "", sub(heading_mark, "", x))
  return(trimws(without_attributes(x)))
}

# A link "[text](address)" of Pandoc, with its text as the first group.
link_pattern <- paste0(
  "(?<!\\\\)\\[((?:[^\\[\\]]|\\[[^\\[\\]]*\\])*)\\]",
  "\\((?:[^()\\s]|\\([^()]*\\))*(?:\\s+\"[^\"]*\")?\\)"
)

# The headings `x` as document_sections compares them: without a number in front, such as
# that of "3 Outcomes" and "2.1 Data", without emphasis and marks, with single spaces and in
# small letters. "30-day mortality" keeps its number. NA stays NA.
heading_key <- function(x) {
  key <- gsub("\\[\\^[^]]+\\]", "", as.character(x))
  key <- gsub(link_pattern, "\\1", key, perl = TRUE)
  key <- squeeze_space(gsub("[*_`]", "", norm_text(key)))
  key <- sub("^[0-9]+([.][0-9]+)*[.)]?\\s+", "", key)
  key <- tolower(key)
  key[is.na(x)] <- NA_character_
  return(key)
}
