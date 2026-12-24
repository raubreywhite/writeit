# The layout of a rendered .docx for finish_docx(): the headers and footers of its sections,
# the line numbers and the line spacing.

# The Word file that has double spacing and line numbers. Each other one has neither.
manuscript_docx <- "manuscript.docx"

# The children of w:sectPr and of w:pPr in the order of the schema of Word.
section_order <- c(
  "headerReference",
  "footerReference",
  "footnotePr",
  "endnotePr",
  "type",
  "pgSz",
  "pgMar",
  "paperSrc",
  "pgBorders",
  "lnNumType",
  "pgNumType",
  "cols",
  "formProt",
  "vAlign",
  "noEndnote",
  "titlePg"
)
before_spacing <- c(
  "pStyle",
  "keepNext",
  "keepLines",
  "pageBreakBefore",
  "framePr",
  "widowControl",
  "numPr",
  "suppressLineNumbers",
  "pBdr",
  "shd",
  "tabs",
  "suppressAutoHyphens",
  "kinsoku",
  "wordWrap",
  "overflowPunct",
  "topLinePunct",
  "autoSpaceDE",
  "autoSpaceDN",
  "bidi",
  "adjustRightInd",
  "snapToGrid"
)

# The bytes of the XML document `x`.
xml_bytes <- function(x) {
  file <- tempfile(fileext = ".xml")
  on.exit(unlink(file), add = TRUE)
  xml2::write_xml(x, file, options = "as_xml")
  return(readBin(file, "raw", file.size(file)))
}

# Adds `child`, a node or the name of a new one, to `parent`, after each child of `parent`
# with a name of `before`. `...` are the attributes of a new one.
add_after <- function(parent, child, before, ...) {
  at <- sum(xml2::xml_name(xml2::xml_children(parent)) %in% before)
  xml2::xml_add_child(parent, child, ..., .where = at)
  return(invisible(NULL))
}

# Headers and footers ------------------------------------------------------------

# Gives each section of `body` without a header and a footer those of the last section, which
# are those of the reference document. Quarto gives the last section alone these. The format
# of the page numbers goes with them. A first page of its own and a first page number belong
# to the start of the document, so they move from the last section to the first.
share_headers <- function(body) {
  sections <- section_nodes(body)
  last <- sections[[length(sections)]]
  path <- "w:headerReference | w:footerReference"
  shared <- xml2::xml_find_all(last, path)
  numbers <- xml2::xml_find_first(last, "w:pgNumType")
  bare <- vapply(
    sections,
    function(s) return(length(xml2::xml_find_all(s, path)) == 0),
    logical(1)
  )
  # The last section keeps its own, also when it has none.
  bare[length(bare)] <- FALSE
  for (i in which(bare)) {
    section <- sections[[i]]
    for (reference in rev(shared)) {
      xml2::xml_add_child(section, reference, .where = 0)
    }
    given <- xml2::xml_find_first(section, "w:pgNumType")
    if (!is_absent(numbers) && is_absent(given)) {
      add_section_child(section, numbers)
      if (i > 1) {
        without_start(xml2::xml_find_first(section, "w:pgNumType"))
      }
    }
  }
  if (bare[1]) {
    start_once(sections[[1]], last)
  }
  return(invisible(NULL))
}

# Moves the first page of its own of the section `last` to the section `first`, and removes the
# first page number of `last`, which `first` has by now.
start_once <- function(first, last) {
  if (is_on(last, "w:titlePg") && !is_on(first, "w:titlePg")) {
    xml2::xml_remove(xml2::xml_find_all(first, "w:titlePg"))
    add_section_child(first, xml2::xml_find_first(last, "w:titlePg"))
  }
  xml2::xml_remove(xml2::xml_find_all(last, "w:titlePg"))
  numbers <- xml2::xml_find_first(last, "w:pgNumType")
  if (!is_absent(numbers)) {
    without_start(numbers)
  }
  return(invisible(NULL))
}

# Removes the first page number of the node `numbers`, a w:pgNumType. xml2 removes an
# attribute with a prefix only when it gets the namespaces.
without_start <- function(numbers) {
  xml2::xml_set_attr(numbers, "w:start", NULL, ns = xml2::xml_ns(numbers))
  return(invisible(NULL))
}

is_absent <- function(node) {
  return(inherits(node, "xml_missing"))
}

# Adds the child `child`, a node or a name, to the section `section`, at its place in
# section_order.
add_section_child <- function(section, child, ...) {
  tag <- if (is.character(child)) {
    sub("^w:", "", child)
  } else {
    xml2::xml_name(child)
  }
  before <- section_order[seq_len(match(tag, section_order) - 1)]
  return(add_after(section, child, before, ...))
}

# Line numbers -------------------------------------------------------------------

# Numbers the lines of each section of `body` through the whole document, or removes each
# line number when `numbered` is FALSE.
number_lines <- function(body, numbered) {
  for (section in section_nodes(body)) {
    xml2::xml_remove(xml2::xml_find_all(section, "w:lnNumType"))
    if (numbered) {
      add_section_child(
        section,
        "w:lnNumType",
        "w:countBy" = "1",
        "w:restart" = "continuous"
      )
    }
  }
  return(invisible(NULL))
}

# Line spacing -------------------------------------------------------------------

# The names of the paragraph styles with single spacing in a manuscript, and those with
# double spacing, as style_key() gives them. Another style takes the spacing of the style
# that it is based on, and else double spacing.
single_styles <- paste0(
  "^(heading[0-9]*|title|subtitle|author|date|abstracttitle|toc[0-9]*|tocheading|",
  "caption|tablecaption|imagecaption|figure|captionedfigure|tablenote|header|footer|",
  "footnotetext|footnoteblocktext|endnotetext|sourcecode|annotationtext|balloontext)$"
)
double_styles <- paste0(
  "^(normal|bodytext|firstparagraph|compact|abstract|blocktext|quote|bibliography|",
  "definition|definitionterm|listparagraph)$"
)

# The names or the ids `x` of styles in one form. Word keeps the English name of a style of
# its own in each language, such as "heading 1", and translates its id.
style_key <- function(x) {
  return(gsub("[ _-]", "", tolower(x)))
}

# The nodes of the paragraph styles of the document `styles`.
paragraph_styles <- function(styles) {
  return(xml2::xml_find_all(
    styles,
    "//w:style[@w:type='paragraph' or not(@w:type)]"
  ))
}

# TRUE for each paragraph style of `styles` with double spacing in a manuscript, named by id.
double_spaced <- function(styles) {
  nodes <- paragraph_styles(styles)
  value <- function(tag) {
    return(xml2::xml_attr(
      xml2::xml_find_first(nodes, paste0("w:", tag)),
      "val"
    ))
  }
  id <- xml2::xml_attr(nodes, "styleId")
  name <- style_key(value("name"))
  own <- ifelse(
    grepl(single_styles, name),
    FALSE,
    ifelse(grepl(double_styles, name), TRUE, NA)
  )
  out <- inherited(own, nodes)
  out[is.na(out)] <- TRUE
  return(out)
}

# The values `own` of the styles `nodes`, all of one type, named by the id of the style. NA takes
# the value of the style that it is based on, and stays NA when none of them has one.
inherited <- function(own, nodes) {
  parent <- style_parents(nodes)
  # Each round reads the parent of the parent. No chain is longer than the number of styles.
  for (i in seq_along(parent)) {
    open <- is.na(own) & !is.na(parent)
    if (!any(open)) {
      break
    }
    own[open] <- own[parent[open]]
  }
  return(stats::setNames(own, xml2::xml_attr(nodes, "styleId")))
}

# The place in the styles `nodes` of the style that each one is based on, or NA. A style without
# an id is the parent of none.
style_parents <- function(nodes) {
  based_on <- xml2::xml_attr(xml2::xml_find_first(nodes, "w:basedOn"), "val")
  id <- xml2::xml_attr(nodes, "styleId")
  return(match(based_on, id, incomparables = NA))
}

# Gives each paragraph style of `styles` its line spacing: double for those of
# double_spaced() in a manuscript, and else single. So a paragraph that a coauthor adds has it
# too. The room before and after a paragraph stays.
space_styles <- function(styles, manuscript) {
  double <- double_spaced(styles) & manuscript
  nodes <- paragraph_styles(styles)
  for (i in seq_along(nodes)) {
    properties <- xml2::xml_find_first(nodes[[i]], "w:pPr")
    if (is_absent(properties)) {
      after <- c(
        "name",
        "aliases",
        "basedOn",
        "next",
        "link",
        "autoRedefine",
        "hidden",
        "uiPriority",
        "semiHidden",
        "unhideWhenUsed",
        "qFormat",
        "locked",
        "personal",
        "personalCompose",
        "personalReply",
        "rsid"
      )
      add_after(nodes[[i]], "w:pPr", after)
      properties <- xml2::xml_find_first(nodes[[i]], "w:pPr")
    }
    set_line(properties, double[[i]])
  }
  return(invisible(NULL))
}

# Gives the paragraph properties `properties` double or single line spacing.
set_line <- function(properties, double) {
  spacing <- xml2::xml_find_first(properties, "w:spacing")
  if (is_absent(spacing)) {
    add_after(properties, "w:spacing", before_spacing)
    spacing <- xml2::xml_find_first(properties, "w:spacing")
  }
  xml2::xml_set_attr(spacing, "w:line", if (double) "480" else "240")
  xml2::xml_set_attr(spacing, "w:lineRule", "auto")
  return(invisible(NULL))
}

# Gives single spacing to each paragraph of the manuscript `body` whose style in `styles`
# cannot do it:
# - an image without text, which can have the style of the body text.
# - a cell of a frame of Quarto, such as a callout. word_table() sets its own cells.
# - a caption or a heading whose style is not in the file.
space_paragraphs <- function(body, styles) {
  set <- function(paragraphs) {
    for (p in paragraphs) {
      if (is_absent(xml2::xml_find_first(p, "w:pPr"))) {
        xml2::xml_add_child(p, "w:pPr", .where = 0)
      }
      set_line(xml2::xml_find_first(p, "w:pPr"), FALSE)
    }
    return(invisible(NULL))
  }
  images <- xml2::xml_find_all(body, ".//w:p[.//w:drawing or .//w:pict]")
  set(images[!nzchar(vapply(images, node_text, character(1)))])
  set(xml2::xml_find_all(
    body,
    paste0(
      ".//w:tbl[not(w:tblPr/w:tblDescription/@w:val='",
      table_mark,
      "')]//w:p"
    )
  ))
  styled <- xml2::xml_find_all(body, ".//w:p[w:pPr/w:pStyle]")
  id <- xml2::xml_attr(xml2::xml_find_first(styled, "w:pPr/w:pStyle"), "val")
  known <- xml2::xml_attr(paragraph_styles(styles), "styleId")
  set(styled[!id %in% known & grepl(single_styles, style_key(id))])
  return(invisible(NULL))
}
