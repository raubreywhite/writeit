# The one reader of the captions of tables and figures. cross_references(),
# display_numbering and make_checklists() use it, so a line is a caption for all of them or
# for none.

# A caption: a paragraph that starts with a label and has a title after it. The label is an
# optional "Supplementary", "Supplemental" or "Extended Data", then "Table", "Figure" or
# "Fig.", a number, and a full stop or a colon. It MAY be in emphasis, in a heading or in
# the text of an image, such as "**Figure 2.** The gap" and "![Figure 2. The gap](a.png)".
#
# "Fig." and the delimiter "|" need one of these, or a word in front, such as
# "**Fig. 4 | Title.**". So "Fig. 1. x" and "Figure 1 | x" are none.
#
# The groups are the start, the emphasis, the word in front, the kind, the number, the
# delimiter and the rest.
caption_pattern <- paste0(
  "^(#+ *|!\\[ *|<img> *)?([*_]{0,3})",
  "([Ss]upplement(?:ary|al) |[Ee]xtended [Dd]ata )?",
  "(Table|Figure|Fig\\.) (S?[0-9]+)[*_]{0,3} *([.:|])(?![0-9])(.*)$"
)

# The text `x` for caption_pattern. An image with a width is a tag <img> in an .md file, and
# its caption is the text alt.
caption_text <- function(x) {
  x <- gsub("\\s+", " ", trimws(gsub(emptied_line, "", x, fixed = TRUE)))
  return(sub("^<img(?=\\s)[^>]*?\\salt=\"", "<img> ", x, perl = TRUE))
}

# The caption that starts the paragraph `p`, or NULL. A list with
# - key: the key of its item, such as "fig_1", "tab_s1" or "fig_ed4".
# - label: the label as a pointer of cross_references() names it: "Table S1" and "Figure S1"
#   with an S, else "Supplementary Table 1", "Supplementary Fig. 1", "Extended Data Fig. 4",
#   "Fig. 4", "Table 1" or "Figure 1".
# - title: the first sentence after the label, or the whole rest of a heading without its
#   attributes.
# - rest: all text after the label.
# - plain: TRUE without a start, emphasis and a word in front.
read_caption <- function(p) {
  m <- regmatches(
    caption_text(p),
    regexec(caption_pattern, caption_text(p), perl = TRUE)
  )[[1]]
  if (length(m) == 0) {
    return(NULL)
  }
  plain <- !nzchar(paste0(m[2], m[3], m[4]))
  title <- caption_title(m[8], m[2])
  if ((plain && (m[5] == "Fig." || m[7] == "|")) || !has_title_text(title)) {
    return(NULL)
  }
  label <- caption_label(m[4], m[5], m[6])
  return(list(
    key = display_hit_keys(label),
    label = label,
    title = title,
    rest = m[8],
    plain = plain
  ))
}

# The title in the text `rest` after the label of a caption with the start `start`.
caption_title <- function(rest, start) {
  if (startsWith(start, "!")) {
    rest <- sub("\\]\\(.*$", "", rest)
  } else if (startsWith(start, "<")) {
    rest <- sub("\".*$", "", rest)
  } else if (startsWith(start, "#")) {
    rest <- without_attributes(rest)
  }
  title <- trimws(gsub("[*]|__", "", rest))
  if (startsWith(start, "#")) {
    return(title)
  }
  return(sub("\\.( .*)?$", "", title))
}

# TRUE for each title of `x` that holds more than white space and punctuation.
has_title_text <- function(x) {
  return(grepl("[^[:space:][:punct:]]", x))
}

# The label of a caption from its word in front, its kind and its number.
caption_label <- function(front, kind, number) {
  if (grepl("^[Ee]", front)) {
    kind <- paste("Extended Data", sub("^Figure$", "Fig.", kind))
    return(paste(kind, sub("^S", "", number)))
  }
  if (startsWith(number, "S")) {
    kind <- sub("^Fig\\.$", "Figure", kind)
  } else if (nzchar(front)) {
    kind <- paste("Supplementary", sub("^Figure$", "Fig.", kind))
  }
  return(paste(kind, number))
}

# The number of the paragraph of each line of `x`, a value of manuscript_lines(). A heading,
# a line of a table and a caption such as "**Fig. 4 | Title.**" start a paragraph without a
# blank line before them.
paragraph_ids <- function(x) {
  start <- starts_paragraph(x) |
    grepl("^ {0,3}#{1,6}( |\t|$)", x) |
    startsWith(x, "|") |
    grepl("^\\*\\*(Extended Data )?(Fig\\.|Table) [0-9]+ *\\|", x)
  return(cumsum(start))
}

# The text of each paragraph of the lines `x` of an .md file, joined by spaces, named by the
# number of paragraph_ids().
paragraph_texts <- function(x) {
  id <- paragraph_ids(x)
  x[x == emptied_line] <- ""
  return(vapply(
    split(x, id),
    function(p) return(paste(p[nzchar(trimws(p))], collapse = " ")),
    character(1)
  ))
}
