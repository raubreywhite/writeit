# The texts of a rendered .docx that a reader does not see. Pandoc makes them from the code of
# the draft, so they can hold the words of a comment or of a tracked deletion, a path or a key
# of the header. finish_docx() gives them visible text only.

# The parts `parts` of a .docx with visible text in each hidden place. `body` is the body of
# word/document.xml, which changes in place, and `styles` the document of the styles. The
# headers and the footers come from reference.docx, and they can hold a path or a link too.
hide_texts <- function(parts, body, styles) {
  parts <- hide_properties(parts, body, styles)
  other <- grep(
    "^word/(footnotes|endnotes|comments|(header|footer)[^/]*)[.]xml$",
    names(parts),
    value = TRUE
  )
  read <- lapply(parts[other], xml2::read_xml)
  nodes <- c(list(body), unname(read))
  gone <- gone_texts(nodes, read[["word/comments.xml"]])
  names <- hide_bookmarks(nodes, styles)
  for (node in nodes) {
    hide_pictures(node, gone)
    follow_links(node, names)
  }
  parts[other] <- lapply(read, xml_bytes)
  return(parts)
}

# What a reader MUST NOT find in a hidden place: the text of each paragraph of a comment in
# `comments`, and that of each tracked deletion and old place of moved text in `nodes`. A list
# with the runs of each text. Pandoc writes a formula in another way elsewhere, and it is no
# run. A run without a letter and a digit, such as a comma, does not count.
gone_texts <- function(nodes, comments) {
  runs <- function(place) {
    text <- xml2::xml_text(xml2::xml_find_all(place, ".//w:t | .//w:delText"))
    return(grep(
      "[\\p{L}\\p{N}]",
      squeeze_space(text),
      value = TRUE,
      perl = TRUE
    ))
  }
  places <- lapply(nodes, xml2::xml_find_all, ".//w:del | .//w:moveFrom")
  if (!is.null(comments)) {
    places <- c(places, list(xml2::xml_find_all(comments, ".//w:p")))
  }
  texts <- do.call(c, lapply(places, function(x) return(lapply(x, runs))))
  return(unique(Filter(length, texts)))
}

# The ids of the paragraph styles of `styles` whose name matches `pattern`, as style_key()
# gives it. A style that is not in the file has the id of Pandoc.
style_ids <- function(styles, ids, pattern) {
  nodes <- paragraph_styles(styles)
  known <- xml2::xml_attr(nodes, "styleId")
  name <- xml2::xml_attr(xml2::xml_find_first(nodes, "w:name"), "val")
  absent <- setdiff(ids, known)
  return(c(
    known[grepl(pattern, style_key(name))],
    absent[grepl(pattern, style_key(absent))]
  ))
}

# The value of w:pStyle of the paragraph at `path` from each node of `nodes`, by default the
# node itself. NA without one. A set of nodes that starts with an absent one loses the
# namespaces of xml2, so the path goes from the nodes to the style in one step.
paragraph_style <- function(nodes, path = "self::*") {
  style <- xml2::xml_find_first(nodes, paste0(path, "/w:pPr/w:pStyle"))
  return(xml2::xml_attr(style, "val"))
}

# The properties ------------------------------------------------------------------

# The properties that hold no text of the draft, so they stay as they are.
kept_properties <- c(
  "lastModifiedBy",
  "revision",
  "created",
  "modified",
  "language"
)

# The parts `parts` with the title and the authors that `body` shows in docProps/core.xml, with
# no other text of the header there, and with no property of its own.
hide_properties <- function(parts, body, styles) {
  core <- "docProps/core.xml"
  if (!is.null(parts[[core]])) {
    x <- xml2::read_xml(parts[[core]])
    paragraphs <- xml2::xml_find_all(body, ".//w:p")
    style <- paragraph_style(paragraphs)
    shown <- function(pattern) {
      at <- which(style %in% style_ids(styles, unique(style), pattern))
      return(vapply(paragraphs[at], visible_text, character(1)))
    }
    text <- list(
      title = paste(shown("^title$"), collapse = " "),
      creator = paste(shown("^author$"), collapse = "; ")
    )
    for (node in xml2::xml_children(x)) {
      name <- xml2::xml_name(node)
      if (!name %in% kept_properties) {
        xml2::xml_text(node) <- if (is.null(text[[name]])) "" else text[[name]]
      }
    }
    parts[[core]] <- xml_bytes(x)
  }
  custom <- "docProps/custom.xml"
  if (!is.null(parts[[custom]])) {
    x <- xml2::read_xml(parts[[custom]])
    xml2::xml_remove(xml2::xml_children(x))
    parts[[custom]] <- xml_bytes(x)
  }
  return(parts)
}

# The figures ---------------------------------------------------------------------

# The name of a picture of the draft, whose path is "../<name>". The rule image_paths reads it
# with the name of the file.
draft_image <- "Image of the draft"

# The name of a file with an ending at the end of a text, with its folders in front.
file_at_end <- "^(?:.*[/\\\\])?([^/\\\\]*[.][A-Za-z0-9]{2,5})$"

# Gives each picture of `node` an alternative text without a word of `gone`, the value of
# gone_texts(), no title, and the name of its file without the folder.
hide_pictures <- function(node, gone) {
  picked <- function(name) {
    return(xml2::xml_find_all(node, paste0(".//*[local-name()='", name, "']")))
  }
  for (place in picked("docPr")) {
    caption <- figure_caption(xml2::xml_find_first(place, "ancestor::w:p[1]"))
    given <- xml2::xml_attr(place, "descr", default = "")
    picture <- xml2::xml_find_first(place, "..//*[local-name()='cNvPr']")
    path <- xml2::xml_attr(picture, "descr", default = "")
    text <- alternative_text(given, caption, gone, path)
    xml2::xml_set_attr(place, "descr", text)
    name <- xml2::xml_attr(place, "name", default = "")
    xml2::xml_set_attr(
      place,
      "name",
      sub(file_at_end, "\\1", name, perl = TRUE)
    )
    xml2::xml_set_attr(place, "title", NULL)
  }
  for (place in picked("cNvPr")) {
    hide_picture_path(place, gone)
    xml2::xml_set_attr(place, "title", NULL)
  }
  return(invisible(NULL))
}

# The label in front of a visible caption: "Figure 1. ", "Supplementary Fig. S1 | ", that of
# Quarto, "Figure 1: ", and that of a part of a figure, "(a) ".
figure_label <- paste0(
  "^(?:(?:(?:Supplement(?:ary|al)|Extended Data) )?(?:Figure|Fig[.]?) ",
  "[A-Z]{0,2}[0-9]+(?:[.][0-9]+)*[A-Za-z]? ?[.:|] ?|[(][a-z0-9]{1,3}[)] )"
)

# The alternative text of a figure with the visible caption `caption`, "" for none. Pandoc
# makes the text `given` from the caption, with or without its label. Word MAY copy `path`, the
# path beside the picture. An author wrote any other one, so it stays, also with the name of a
# file, unless it has a text of `gone`.
alternative_text <- function(given, caption, gone, path = "") {
  is_path <- identical(given, path) && grepl(file_at_end, path, perl = TRUE)
  given <- squeeze_space(given)
  title <- sub(figure_label, "", caption, ignore.case = TRUE, perl = TRUE)
  if (is_path || given %in% c("", caption, title) || has_gone(given, gone)) {
    return(caption)
  }
  return(given)
}

# TRUE when the text `x` holds each run of a text of `gone`, in any case.
has_gone <- function(x, gone) {
  found <- vapply(
    gone,
    function(runs) {
      return(all(vapply(tolower(runs), grepl, NA, tolower(x), fixed = TRUE)))
    },
    logical(1)
  )
  return(any(found))
}

# Leaves in the element `place`, a pic:cNvPr, the name of the file without its folders. Pandoc
# writes the path in descr. A logo of reference.docx can have a text there, which stays when it
# has no folder and no text of `gone`.
hide_picture_path <- function(place, gone) {
  path <- xml2::xml_attr(place, "descr", default = "")
  name <- xml2::xml_attr(place, "name", default = "")
  is_file <- grepl(file_at_end, path, perl = TRUE)
  if (grepl("^[.][.]/[^/\\\\]+$", path)) {
    name <- draft_image
  }
  descr <- if (is_file) {
    sub(file_at_end, "\\1", path, perl = TRUE)
  } else if (grepl("[/\\\\]", path) || has_gone(path, gone)) {
    ""
  } else {
    path
  }
  xml2::xml_set_attr(place, "descr", descr)
  xml2::xml_set_attr(place, "name", sub(file_at_end, "\\1", name, perl = TRUE))
  return(invisible(NULL))
}

# The visible caption of the figure in the paragraph `paragraph`, or "". It is the next
# paragraph, or the only caption of the cell in which Quarto puts a figure.
figure_caption <- function(paragraph) {
  if (is_absent(paragraph)) {
    return("")
  }
  is_caption <- "[w:pPr/w:pStyle/@w:val='ImageCaption']"
  below <- xml2::xml_find_first(paragraph, "following-sibling::*[1][self::w:p]")
  if (!is_absent(below)) {
    text <- visible_text(below)
    styled <- !is_absent(xml2::xml_find_first(
      below,
      paste0("self::w:p", is_caption)
    ))
    key <- read_caption(text)$key
    if (styled || (!is.null(key) && startsWith(key, "fig"))) {
      return(text)
    }
  }
  in_cell <- xml2::xml_find_all(
    paragraph,
    paste0("parent::w:tc/w:p", is_caption)
  )
  return(if (length(in_cell) == 1) visible_text(in_cell[[1]]) else "")
}

# The bookmarks --------------------------------------------------------------------

# Gives the bookmark of each heading of `nodes` with a comment or a tracked change a neutral
# name, because Pandoc makes the name from all words of the heading. Each other bookmark keeps
# its name, and none of them has a new name, in any case. The value has the new names, named by
# the old ones.
hide_bookmarks <- function(nodes, styles) {
  below <- paste0(
    "following-sibling::*[not(self::w:bookmarkStart or self::w:bookmarkEnd)]",
    "[1]"
  )
  around <- "ancestor::w:p[1]"
  hidden <- paste0(
    "//*[self::w:commentRangeStart or self::w:commentReference or self::w:del ",
    "or self::w:moveFrom]"
  )
  all <- lapply(nodes, xml2::xml_find_all, ".//w:bookmarkStart")
  headings <- lapply(all, function(marks) {
    renamed <- lapply(c(below, around), function(path) {
      style <- paragraph_style(marks, path)
      ids <- style_ids(styles, unique(style), "^heading[0-9]*$")
      has <- xml2::xml_find_first(marks, paste0(path, hidden))
      return(style %in% ids & !is.na(xml2::xml_name(has)))
    })
    return(as.list(marks[which(renamed[[1]] | renamed[[2]])]))
  })
  headings <- do.call(c, headings)
  name_of <- function(mark) return(xml2::xml_attr(mark, "name", default = ""))
  taken <- tolower(unlist(lapply(all, name_of)))
  old <- vapply(headings, name_of, character(1))
  new <- paste0("writeit_heading_", seq_len(length(old) + length(taken)))
  new <- utils::head(setdiff(new, taken), length(old))
  for (i in seq_along(old)) {
    xml2::xml_set_attr(headings[[i]], "w:name", new[i])
  }
  return(stats::setNames(new, old))
}

# Gives each link of `node` to a bookmark of `names`, the value of hide_bookmarks(), its new
# name: a w:hyperlink, and a field code such as "REF x", which can stand in more than one run.
follow_links <- function(node, names) {
  if (length(names) == 0) {
    return(invisible(NULL))
  }
  for (link in xml2::xml_find_all(node, ".//w:hyperlink[@w:anchor]")) {
    new <- names[xml2::xml_attr(link, "anchor")]
    if (!is.na(new)) {
      xml2::xml_set_attr(link, "w:anchor", unname(new))
    }
  }
  for (field in xml2::xml_find_all(node, ".//w:fldSimple[@w:instr]")) {
    code <- followed_code(xml2::xml_attr(field, "instr"), names)
    xml2::xml_set_attr(field, "w:instr", code)
  }
  runs <- xml2::xml_find_all(node, ".//w:instrText")
  # The runs of one code have the same number of field signs before them.
  field <- vapply(
    runs,
    function(run) {
      return(xml2::xml_find_num(run, "count(preceding::w:fldChar)"))
    },
    numeric(1)
  )
  for (one in unique(field)) {
    parts <- runs[field == one]
    code <- paste(xml2::xml_text(parts), collapse = "")
    new <- followed_code(code, names)
    if (!identical(new, code)) {
      xml2::xml_text(parts) <- c(new, rep("", length(parts) - 1))
      xml2::xml_set_attr(parts, "xml:space", "preserve")
    }
  }
  return(invisible(NULL))
}

# A word of a field code: a switch such as "\l", a text in quotation marks, or another word.
field_word <- "\\\\[A-Za-z*#@!]|\"(?:\\\\.|[^\"\\\\])*\"|[^\\s\"\\\\]+"

# The switches of a field code that have a value after them.
switches_with_value <- c("\\l", "\\o", "\\t", "\\d", "\\*", "\\#", "\\@")

# The field code `code` with the new name of a bookmark of `names` when it points to that
# bookmark in this document.
followed_code <- function(code, names) {
  at <- gregexpr(field_word, code, perl = TRUE)[[1]]
  words <- regmatches(code, list(at))[[1]]
  place <- bookmark_word(words)
  if (is.na(place)) {
    return(code)
  }
  old <- gsub("^\"|\"$", "", words[place])
  new <- names[match(tolower(old), tolower(names(names)))]
  if (is.na(new)) {
    return(code)
  }
  end <- at[place] + nchar(words[place]) - 1
  return(styles_splice(
    code,
    at[place],
    end,
    sub(old, new, words[place], fixed = TRUE)
  ))
}

# The number of the word of `words`, those of a field code, that is a bookmark of this
# document, or NA. REF, PAGEREF and NOTEREF have it as their first value. HYPERLINK has it
# after the switch \l. With a file or an address too, the bookmark is in another document.
bookmark_word <- function(words) {
  kind <- toupper(words[1])
  if (!kind %in% c("REF", "PAGEREF", "NOTEREF", "HYPERLINK")) {
    return(NA_integer_)
  }
  before <- c("", tolower(words[-length(words)]))
  is_target <- seq_along(words) > 1 &
    !startsWith(words, "\\") &
    !before %in% switches_with_value &
    words != "\"\""
  if (kind != "HYPERLINK") {
    return(which(is_target)[1])
  }
  return(if (any(is_target)) NA_integer_ else which(before == "\\l")[1])
}
