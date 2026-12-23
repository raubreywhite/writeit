# The Word files of render_built() and make_checklists(): the XML of a table of word_table(),
# and finish_docx(), which reads a rendered .docx, checks its tables and completes its
# sections.

# The value of w:tblDescription in each table of word_table(). finish_docx() finds them by it.
table_mark <- "writeit::word_table"

# The children of each property element of a table that writeit writes, in the order of the
# schema of Word. Word can refuse a file with another order.
property_order <- list(
  tblPr = c(
    "tblW",
    "tblInd",
    "tblLayout",
    "tblCellMar",
    "tblDescription"
  ),
  tblCellMar = c("top", "left", "bottom", "right"),
  trPr = c("cantSplit", "tblHeader"),
  tcPr = c("tcW", "gridSpan", "vMerge", "tcBorders", "shd", "vAlign"),
  tcBorders = c("top", "left", "bottom", "right"),
  pPr = c("keepNext", "suppressAutoHyphens", "spacing", "ind", "jc", "rPr"),
  rPr = c("b", "bCs", "i", "iCs", "sz", "szCs", "highlight", "vertAlign")
)

# The property element `tag` with the children `...`, each an element as a string or NULL,
# named by its tag. They go in the order of the schema.
properties <- function(tag, ...) {
  children <- list(...)
  children <- children[!vapply(children, is.null, logical(1))]
  at <- match(names(children), property_order[[tag]])
  stopifnot(!anyNA(at))
  inside <- paste(unlist(children[order(at)]), collapse = "")
  return(paste0("<w:", tag, ">", inside, "</w:", tag, ">"))
}

# An empty element `tag` of Word with the attributes `...`, named without the prefix.
element <- function(tag, ...) {
  attributes <- list(...)
  # A plain sprintf("%s", 1e5) gives "1e+05".
  value <- vapply(
    attributes,
    function(x) {
      return(if (is.numeric(x)) sprintf("%d", as.integer(x)) else x)
    },
    character(1)
  )
  text <- paste0(" w:", names(attributes), "=\"", value, "\"", recycle0 = TRUE)
  return(paste0("<w:", tag, paste(text, collapse = ""), "/>"))
}

# The text `x` for an element or an attribute of XML.
xml_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  return(gsub("\"", "&quot;", x, fixed = TRUE))
}

# The look -----------------------------------------------------------------------

# The shade of the header and of an upper group, and that of a group of the lowest level.
header_shade <- "DFEBF1"
group_shade <- "EDF3F6"
# The rules in eighths of a point: 1 pt, and the thin rule under a spanner.
full_rule <- 8L
thin_rule <- 4L
# A table with this number of rows or fewer stays on one page.
kept_rows <- 12L

# The lines of Markdown with the Word table `tab` of table_parts() in a room of `room` twips.
# `left` TRUE puts each column on the left.
word_lines <- function(tab, room, landscape = FALSE, left = FALSE) {
  after <- if (is.null(tab$note)) space_paragraph
  table <- c(
    "```{=openxml}",
    table_xml(tab, room, landscape, left),
    after,
    "```"
  )
  lines <- c(
    if (!is.null(tab$caption)) {
      c(styled_lines("Table Caption", tab$caption), "")
    },
    table,
    if (!is.null(tab$note)) {
      c("", styled_lines("Table Note", note_lines(tab$note)))
    }
  )
  if (landscape) {
    lines <- c("::: landscape", "", lines, "", ":::")
  }
  return(lines)
}

# The paragraphs `lines` in the paragraph style `style`.
styled_lines <- function(style, lines) {
  return(c(paste0("::: {custom-style=\"", style, "\"}"), lines, ":::"))
}

# An empty paragraph of 6 pt after a table without a note. Without a paragraph between them,
# Word joins two tables.
space_paragraph <- paste0(
  "<w:p>",
  properties(
    "pPr",
    spacing = element(
      "spacing",
      before = 0,
      after = 0,
      line = 120,
      lineRule = "exact"
    ),
    ind = element("ind", left = 0, right = 0, firstLine = 0),
    rPr = properties(
      "rPr",
      sz = element("sz", val = 2),
      szCs = element("szCs", val = 2)
    )
  ),
  "</w:p>"
)

# The lines with the element w:tbl of the table `tab`.
table_xml <- function(tab, room, landscape = FALSE, left = FALSE) {
  level <- as.integer(rowSums(array(nzchar(tab$groups), dim(tab$groups))))
  got <- table_widths(tab, room, level, landscape)
  tab$widths <- got$widths
  tab$size <- got$size
  tab$jc <- ifelse(!left & right_columns(tab), "right", "left")
  head <- header_rows(tab)
  side <- function(tag, w) return(element(tag, w = w, type = "dxa"))
  return(c(
    "<w:tbl>",
    properties(
      "tblPr",
      tblW = side("tblW", sum(tab$widths)),
      tblInd = side("tblInd", 0),
      tblLayout = element("tblLayout", type = "fixed"),
      tblCellMar = properties(
        "tblCellMar",
        top = side("top", 40),
        left = side("left", cell_side),
        bottom = side("bottom", 40),
        right = side("right", cell_side)
      ),
      tblDescription = element("tblDescription", val = table_mark)
    ),
    paste0(
      "<w:tblGrid>",
      paste(
        vapply(
          tab$widths,
          function(w) return(element("gridCol", w = w)),
          character(1)
        ),
        collapse = ""
      ),
      "</w:tblGrid>"
    ),
    head,
    body_rows(tab, level),
    "</w:tbl>"
  ))
}

# A row w:tr with the cells `cells`.
row_xml <- function(cells, header = FALSE) {
  return(paste0(
    "<w:tr>",
    properties(
      "trPr",
      cantSplit = element("cantSplit"),
      tblHeader = if (header) element("tblHeader")
    ),
    paste(cells, collapse = ""),
    "</w:tr>"
  ))
}

# A cell w:tc with the lines `lines` of cell_lines(), over `span` columns with the width
# `width` together. `merge` is "restart", "continue" or NULL. `top` and `bottom` are its
# rules. Each cell gives all four borders, so
# another table style shows no grid.
cell_xml <- function(
  lines,
  width,
  size,
  jc = "left",
  span = 1L,
  merge = NULL,
  top = 0L,
  bottom = 0L,
  shade = NULL,
  indent = 0L,
  keep = FALSE
) {
  border <- function(tag, rule) {
    if (rule == 0) {
      return(element(tag, val = "nil"))
    }
    return(element(tag, val = "single", sz = rule, space = 0, color = "000000"))
  }
  value <- value_lines(lines)
  paragraphs <- Map(
    paragraph_xml,
    lines,
    value,
    MoreArgs = list(size = size, jc = jc, indent = indent, keep = keep)
  )
  return(paste0(
    "<w:tc>",
    properties(
      "tcPr",
      tcW = element("tcW", w = width, type = "dxa"),
      gridSpan = if (span > 1) element("gridSpan", val = span),
      vMerge = if (!is.null(merge)) element("vMerge", val = merge),
      tcBorders = properties(
        "tcBorders",
        top = border("top", top),
        left = border("left", 0),
        bottom = border("bottom", bottom),
        right = border("right", 0)
      ),
      shd = if (!is.null(shade)) {
        element("shd", val = "clear", color = "auto", fill = shade)
      },
      vAlign = element("vAlign", val = "center")
    ),
    paste(unlist(paragraphs), collapse = ""),
    "</w:tc>"
  ))
}

# The paragraph of one line `line` of a cell. Word does not break a value: its spaces are
# no-break spaces. A dash and a slash stay as they are, because a hidden joiner after them
# breaks a search. Instead, the line of a value MAY use value_slack of the room beside the
# text, so a font that is a little wider than Arial gives a tight cell.
paragraph_xml <- function(line, value, size, jc, indent, keep) {
  line <- unbroken_line(line, value)
  into <- if (value) -value_slack else 0L
  size <- 2 * size
  runs <- vapply(
    seq_along(line$text),
    function(i) {
      return(paste0(
        "<w:r>",
        run_properties(
          line$bold[i],
          line$italic[i],
          line$script[i],
          size,
          line$mark[i]
        ),
        "<w:t xml:space=\"preserve\">",
        xml_escape(line$text[i]),
        "</w:t></w:r>"
      ))
    },
    character(1)
  )
  return(paste0(
    "<w:p>",
    properties(
      "pPr",
      keepNext = if (keep) element("keepNext"),
      suppressAutoHyphens = element("suppressAutoHyphens"),
      spacing = element(
        "spacing",
        before = 0,
        after = 0,
        line = 240,
        lineRule = "auto"
      ),
      ind = element(
        "ind",
        left = if (jc == "right") into else indent,
        right = if (jc == "left") into else 0,
        firstLine = 0
      ),
      jc = element("jc", val = jc),
      rPr = run_properties(FALSE, FALSE, "", size)
    ),
    paste(runs, collapse = ""),
    "</w:p>"
  ))
}

# The element w:rPr of a run with the size `size` in half points. `mark` TRUE is a yellow
# highlight.
run_properties <- function(bold, italic, script, size, mark = FALSE) {
  return(properties(
    "rPr",
    b = if (bold) element("b"),
    bCs = if (bold) element("bCs"),
    i = if (italic) element("i"),
    iCs = if (italic) element("iCs"),
    sz = element("sz", val = size),
    szCs = element("szCs", val = size),
    highlight = if (mark) element("highlight", val = "yellow"),
    vertAlign = if (nzchar(script)) element("vertAlign", val = script)
  ))
}

# The line `line` of cell_lines() with a no-break space for each space where Word MUST NOT
# break: each one of a value, apart from that before a p-value, and that of "95% CI".
unbroken_line <- function(line, value) {
  text <- paste(line$text, collapse = "")
  chars <- strsplit(text, "")[[1]]
  chars[chars %in% c(" ", "\u2009") & !break_spaces(text, value)] <- "\u00a0"
  run <- rep(seq_along(line$text), nchar(line$text))
  line$text <- vapply(
    split(chars, factor(run, seq_along(line$text))),
    paste,
    character(1),
    collapse = "",
    USE.NAMES = FALSE
  )
  return(line)
}

# The header rows of the table `tab` with its widths: one row, or two with spanners.
header_rows <- function(tab) {
  n <- length(tab$head)
  at <- function(i, ...) {
    return(cell_xml(
      cell_lines(tab$head[i], bold = TRUE),
      tab$widths[i],
      tab$size,
      jc = tab$jc[i],
      shade = header_shade,
      keep = TRUE,
      ...
    ))
  }
  if (all(tab$over == 0)) {
    cells <- vapply(
      seq_len(n),
      at,
      character(1),
      top = full_rule,
      bottom = full_rule
    )
    return(row_xml(cells, header = TRUE))
  }
  upper <- character(0)
  lower <- character(0)
  for (i in seq_len(n)) {
    s <- tab$over[i]
    if (s == 0) {
      # Word takes the lower rule of a merged cell from its first cell, and other programs
      # from the last one. So both have it.
      upper <- c(
        upper,
        at(i, merge = "restart", top = full_rule, bottom = full_rule)
      )
      lower <- c(
        lower,
        cell_xml(
          cell_lines(""),
          tab$widths[i],
          tab$size,
          jc = tab$jc[i],
          merge = "continue",
          bottom = full_rule,
          shade = header_shade,
          keep = TRUE
        )
      )
      next
    }
    lower <- c(lower, at(i, top = thin_rule, bottom = full_rule))
    if (i == match(s, tab$over)) {
      upper <- c(
        upper,
        cell_xml(
          cell_lines(tab$spanners[s], bold = TRUE),
          sum(tab$widths[tab$over == s]),
          tab$size,
          jc = "center",
          span = sum(tab$over == s),
          top = full_rule,
          bottom = thin_rule,
          shade = header_shade,
          keep = TRUE
        )
      )
    }
  }
  return(c(row_xml(upper, header = TRUE), row_xml(lower, header = TRUE)))
}

# The rows below the header of the table `tab` with its widths, with a row for each new
# group. `level` is the level of the group of each row.
body_rows <- function(tab, level) {
  n <- length(tab$head)
  rows <- nrow(tab$cells)
  out <- character(0)
  # The rule above the first row is that of the header.
  top <- full_rule
  for (r in seq_len(rows)) {
    for (k in new_groups(tab$groups, r)) {
      cell <- cell_xml(
        cell_lines(tab$groups[r, k], bold = TRUE),
        sum(tab$widths),
        tab$size,
        span = n,
        top = top,
        shade = if (k < ncol(tab$groups)) header_shade else group_shade,
        indent = (k - 1L) * group_indent,
        keep = TRUE
      )
      out <- c(out, row_xml(cell))
      top <- 0L
    }
    cells <- vapply(
      seq_len(n),
      function(j) {
        return(cell_xml(
          cell_lines(tab$cells[r, j], bold = tab$bold[r]),
          tab$widths[j],
          tab$size,
          jc = tab$jc[j],
          top = top,
          bottom = if (r == rows) full_rule else 0L,
          indent = if (j == 1) level[r] * group_indent else 0L,
          keep = rows <= kept_rows && r < rows
        ))
      },
      character(1)
    )
    out <- c(out, row_xml(cells))
    top <- 0L
  }
  return(out)
}

# The levels of the matrix `groups` that start a new group at the row `r`.
new_groups <- function(groups, r) {
  levels <- seq_len(ncol(groups))
  changed <- vapply(
    levels,
    function(k) {
      return(
        r == 1 || !identical(groups[r, seq_len(k)], groups[r - 1, seq_len(k)])
      )
    },
    logical(1)
  )
  return(levels[changed & nzchar(groups[r, ])])
}

# The rendered file --------------------------------------------------------------

# Completes the .docx `docx` in its place, and checks its tables:
# - each section gets the page of `reference`, a reference document, where it gives none.
# - each caption of a table of word_table() stays with it, and its visible text is the title of
#   the table.
# - the style Table Note is there.
# - each section has the header and the footer of the last one, where it has none.
# - the places that a reader does not see hold only visible text, see hide_texts().
# - each page has its number, see number_pages().
# - manuscript_docx has double spacing and line numbers, and each other file has neither.
# Stops on a table that word_table() did not write, and on one whose place or width is wrong.
# `name` is the file in a message.
finish_docx <- function(docx, reference, name = basename(docx)) {
  folder <- tempfile("finish_docx")
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  names <- zip::zip_list(docx)$filename
  names <- names[!grepl("/$", names)]
  parts <- styles_read_parts(docx, names, file.path(folder, "in"))
  document <- xml2::read_xml(parts[["word/document.xml"]])
  body <- xml2::xml_find_first(document, "w:body")
  page <- reference_page(reference)
  drop_empty_sections(body, page)
  fill_sections(body, page)
  share_headers(body)
  parts <- number_pages(parts, body)
  check_tables(body, name)
  keep_captions(body)
  title_tables(body)
  styles <- xml2::read_xml(parts[["word/styles.xml"]])
  parts <- hide_texts(parts, body, styles)
  manuscript <- identical(name, manuscript_docx)
  number_lines(body, manuscript)
  styles <- with_table_note(styles_text(parts[["word/styles.xml"]]))
  styles <- xml2::read_xml(charToRaw(enc2utf8(styles)))
  space_styles(styles, manuscript)
  if (manuscript) {
    space_paragraphs(body, styles)
  }
  parts[["word/document.xml"]] <- xml_bytes(document)
  parts[["word/styles.xml"]] <- xml_bytes(styles)
  styles_write_docx(parts, docx, file.path(folder, "out"))
  return(invisible(docx))
}

# The nodes w:sectPr of the sections of `node`, in order, without the old ones of a tracked
# change.
section_nodes <- function(node) {
  return(xml2::xml_find_all(
    node,
    ".//w:sectPr[not(ancestor::w:sectPrChange)]"
  ))
}

# TRUE when the section `section` is a landscape page as the Div `landscape` of Quarto
# writes it, which is A4 for each reference document.
is_quarto_landscape <- function(section) {
  size <- xml2::xml_find_first(section, "w:pgSz")
  given <- node_attributes(size, c("w", "h", "orient"))
  return(identical(given, c("16838", "11906", "landscape")))
}

# TRUE when `node` is a paragraph that holds a section break and no text.
is_break_only <- function(node) {
  return(
    identical(xml2::xml_name(node), "p") &&
      length(xml2::xml_find_all(node, "w:pPr/w:sectPr")) > 0 &&
      length(xml2::xml_find_all(node, "*[not(self::w:pPr)]")) == 0
  )
}

# Removes each section of `body` that Quarto wrote and that holds nothing. The Div
# `landscape` ends the section before it with a paragraph, so two of them in a row have an
# empty page between them. One at the start or at the end of a draft gives an empty page too.
drop_empty_sections <- function(body, page) {
  children <- content_nodes(body)
  empty <- vapply(
    children,
    function(node) {
      return(
        is_break_only(node) &&
          length(xml2::xml_find_all(node, "w:pPr/w:sectPr/*")) == 0
      )
    },
    logical(1)
  )
  ends <- vapply(children, is_break_only, logical(1))
  starts <- c(TRUE, ends[-length(ends)])
  for (i in which(empty & starts)) {
    xml2::xml_remove(children[[i]])
  }
  children <- content_nodes(body)
  n <- length(children)
  if (n < 3 || !identical(xml2::xml_name(children[[n]]), "sectPr")) {
    return(invisible(NULL))
  }
  last <- xml2::xml_find_first(children[[n - 1]], "w:pPr/w:sectPr")
  if (is_break_only(children[[n - 1]]) && is_quarto_landscape(last)) {
    set_page(children[[n]], landscape_page(page), "landscape")
    xml2::xml_remove(children[[n - 1]])
  }
  return(invisible(NULL))
}

# The children of `body` that can be on a page, and its last section.
content_nodes <- function(body) {
  return(xml2::xml_find_all(
    body,
    "*[not(self::w:bookmarkStart or self::w:bookmarkEnd)]"
  ))
}

# Gives each section of `body` the size and the margins of `page` where it has none, and
# each landscape page of Quarto the size of `page`.
fill_sections <- function(body, page) {
  if (length(xml2::xml_find_all(body, "w:sectPr")) == 0) {
    xml2::xml_add_child(body, "w:sectPr")
  }
  for (section in section_nodes(body)) {
    size <- xml2::xml_find_first(section, "w:pgSz")
    orient <- xml2::xml_attr(size, "orient")
    base <- if (identical(orient, "landscape")) landscape_page(page) else page
    if (!is_quarto_landscape(section)) {
      base <- section_page(section, base)
    }
    if (is.na(orient) && base$size[["w"]] > base$size[["h"]]) {
      orient <- "landscape"
    }
    set_page(section, base, orient)
  }
  return(invisible(NULL))
}

# Writes the page `page` into the section `section`. The elements before w:pgSz are those of
# the schema.
set_page <- function(section, page, orient = NA) {
  before <- paste0(
    "w:",
    c("headerReference", "footerReference", "footnotePr", "endnotePr", "type")
  )
  size <- xml2::xml_find_first(section, "w:pgSz")
  if (inherits(size, "xml_missing")) {
    count <- length(xml2::xml_find_all(
      section,
      paste(before, collapse = " | ")
    ))
    xml2::xml_add_child(section, "w:pgSz", .where = count)
    size <- xml2::xml_find_first(section, "w:pgSz")
  }
  margins <- xml2::xml_find_first(section, "w:pgMar")
  if (inherits(margins, "xml_missing")) {
    xml2::xml_add_sibling(size, "w:pgMar")
    margins <- xml2::xml_find_first(section, "w:pgMar")
  }
  for (n in names(page$size)) {
    xml2::xml_set_attr(
      size,
      paste0("w:", n),
      sprintf("%d", as.integer(page$size[[n]]))
    )
  }
  if (!is.na(orient)) {
    xml2::xml_set_attr(size, "w:orient", orient)
  }
  for (n in names(page$margins)) {
    value <- sprintf("%d", as.integer(page$margins[[n]]))
    xml2::xml_set_attr(margins, paste0("w:", n), value)
  }
  return(invisible(NULL))
}

# Stops on the first table of `body` that is no frame of Quarto and that word_table() did not
# write in this place with this width.
check_tables <- function(body, name) {
  tables <- xml2::xml_find_all(body, ".//w:tbl")
  own <- vapply(tables, is_own_table, logical(1))
  # The own tables come first: one inside the float of a chunk then gets its own message.
  for (i in which(own)) {
    check_own_table(tables[[i]], i, name)
  }
  for (i in which(!own)) {
    if (!is_callout(tables[[i]]) && !is_image_frame(tables[[i]])) {
      stop(
        docx_table(tables[[i]], i, name),
        " does not come from writeit::word_table(). Write each table of a draft ",
        "with word_table() in an R chunk, also a table that is Markdown now or ",
        "that comes from knitr::kable() or another package.",
        call. = FALSE
      )
    }
  }
  return(invisible(NULL))
}

is_own_table <- function(table) {
  mark <- xml2::xml_find_first(table, "w:tblPr/w:tblDescription")
  return(identical(xml2::xml_attr(mark, "val"), table_mark))
}

# Stops unless the table `table` of word_table() stands directly in the body, outside a
# list, and fills the text width of its section.
check_own_table <- function(table, i, name) {
  near <- c(
    "preceding-sibling::*[1][self::w:p][w:pPr/w:pStyle/@w:val='TableCaption']",
    "following-sibling::*[1][self::w:p][w:pPr/w:pStyle/@w:val='TableNote']"
  )
  in_list <- xml2::xml_find_all(
    table,
    paste0(near, "/w:pPr/w:numPr", collapse = " | ")
  )
  where <- if (!identical(xml2::xml_name(xml2::xml_parent(table)), "body")) {
    "in a callout, a layout or a float, such as a chunk whose label starts with tbl-"
  } else if (length(in_list) > 0) {
    "in a list"
  }
  if (!is.null(where)) {
    stop(
      docx_table(table, i, name),
      " is ",
      where,
      ". Put its chunk outside, directly in the text, without a label tbl-.",
      call. = FALSE
    )
  }
  section <- xml2::xml_find_first(
    table,
    "(following-sibling::w:p/w:pPr/w:sectPr | following-sibling::w:sectPr)[1]"
  )
  room <- page_room(section_page(section, a4_page))
  width <- xml2::xml_attr(xml2::xml_find_first(table, "w:tblPr/w:tblW"), "w")
  if (as.integer(width) != room) {
    cm <- sprintf("%.1f cm", c(as.integer(width), room) / twips_per_cm)
    stop(
      docx_table(table, i, name),
      " has a width of ",
      cm[1],
      ", and the text of its page has ",
      cm[2],
      ". Give word_table() landscape = TRUE for a landscape page, and do not put it ",
      "in ::: landscape. The page comes from reference.docx beside the .qmd file.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# TRUE when `table` has the style Table and no header row of its own, as each frame of Quarto
# and each Markdown table without a header.
has_frame_form <- function(table) {
  style <- xml2::xml_find_first(table, "w:tblPr/w:tblStyle")
  return(
    identical(xml2::xml_attr(style, "val"), "Table") &&
      !is_on(table, "w:tr/w:trPr/w:tblHeader")
  )
}

# TRUE when `table` is the frame of a callout of Quarto: it has borders of its own, of which
# the left one is a bar of 3 pt. It has at most a title and a content row, and its only second
# column is that of the icon.
is_callout <- function(table) {
  bar <- xml2::xml_find_first(table, "w:tblPr/w:tblBorders/w:left")
  rows <- xml2::xml_find_all(table, "w:tr")
  return(
    has_frame_form(table) &&
      identical(xml2::xml_attr(bar, "sz"), "24") &&
      length(xml2::xml_find_all(table, "w:tblGrid/w:gridCol")) <= 1 &&
      length(rows) <= 2 &&
      all(vapply(rows, text_cells, integer(1)) <= 1)
  )
}

# The number of the cells of the row `row` with text.
text_cells <- function(row) {
  text <- lapply(xml2::xml_find_all(row, "w:tc"), node_text)
  return(sum(nzchar(as.character(text))))
}

# TRUE when `table` is a frame of Quarto that holds only images: a figure with a label, or a
# layout of figures. Each paragraph of its own with text is a caption. A table inside it is
# checked by itself.
is_image_frame <- function(table) {
  if (!has_frame_form(table)) {
    return(FALSE)
  }
  images <- xml2::xml_find_all(table, ".//w:drawing | .//w:pict")
  # Quarto writes a caption with two elements w:pPr.
  other <- xml2::xml_find_all(
    table,
    "w:tr/w:tc//w:p[not(w:pPr/w:pStyle/@w:val='ImageCaption')]"
  )
  text <- vapply(other, node_text, character(1))
  return(length(images) > 0 && !any(nzchar(text)))
}

# The text of the node `node` without the white space at its ends.
node_text <- function(node) {
  text <- xml2::xml_text(xml2::xml_find_all(node, ".//w:t"))
  return(gsub(
    "^[\\s\u00a0]+|[\\s\u00a0]+$",
    "",
    paste(text, collapse = ""),
    perl = TRUE
  ))
}

# The table `table`, number `i` of the file `name`, in a message: its caption, or else its
# number and its first text.
docx_table <- function(table, i, name) {
  caption <- text_above(table)
  if (nzchar(caption)) {
    return(paste0(table_label(caption), " of ", name))
  }
  first <- substr(node_text(table), 1, 40)
  return(paste0(
    "Table number ",
    i,
    " of ",
    name,
    ", which starts with ",
    encodeString(first, quote = "\""),
    ","
  ))
}

# The text of the paragraph directly above the table `table` when it is a caption, and else "".
text_above <- function(table) {
  above <- xml2::xml_find_first(table, "preceding-sibling::*[1][self::w:p]")
  if (inherits(above, "xml_missing")) {
    return("")
  }
  text <- visible_text(above)
  styles <- xml2::xml_attr(xml2::xml_find_all(above, "w:pPr/w:pStyle"), "val")
  is_caption <- any(styles %in% c("TableCaption", "ImageCaption")) ||
    !is.null(read_caption(text))
  return(if (is_caption) text else "")
}

# The text of the node `node` that Word shows: no tracked deletion, no old place of moved
# text, no field code and no hidden text. The text of a comment is in another file.
visible_text <- function(node) {
  named <- function(x) return(paste0("local-name()='", x, "'"))
  gone <- paste0(
    "not(ancestor::*[",
    paste(named(c("del", "moveFrom", "Fallback")), collapse = " or "),
    "])"
  )
  shown <- xml2::xml_find_all(
    node,
    paste0(
      ".//*[(",
      named("t"),
      " or (parent::w:r and (self::w:tab or self::w:ptab or self::w:br or self::w:cr ",
      "or self::w:noBreakHyphen))) and ",
      gone,
      "]"
    )
  )
  hidden <- xml2::xml_find_first(shown, "ancestor::w:r[1]/w:rPr/w:vanish")
  shown <- shown[!switched_on(hidden)]
  text <- xml2::xml_text(shown)
  text[xml2::xml_name(shown) %in% c("tab", "ptab", "br", "cr")] <- " "
  text[xml2::xml_name(shown) == "noBreakHyphen"] <- "-"
  return(squeeze_space(paste(text, collapse = "")))
}

# Gives each table of word_table() in `body` its title, which a screen reader reads: the
# visible text of the caption above it. The caption in the code can hold the text of a Word
# comment, which would stay in the title after a person deletes the comment.
title_tables <- function(body) {
  marks <- xml2::xml_find_all(
    body,
    paste0(
      "w:tbl/w:tblPr/w:tblDescription[@w:val='",
      table_mark,
      "']"
    )
  )
  # A title that Quarto or Pandoc gives comes from the code too.
  xml2::xml_remove(xml2::xml_find_all(body, ".//w:tblPr/w:tblCaption"))
  above <- "../../preceding-sibling::*[1][self::w:p][w:pPr/w:pStyle/@w:val='TableCaption']"
  for (mark in marks) {
    caption <- xml2::xml_find_first(mark, above)
    text <- if (is_absent(caption)) "" else visible_text(caption)
    if (nzchar(text)) {
      xml2::xml_add_sibling(
        mark,
        "w:tblCaption",
        "w:val" = text,
        .where = "before"
      )
    }
  }
  return(invisible(NULL))
}

# Sets keepNext on the caption directly above each table of word_table(), because a style
# Table Caption of a coauthor MAY not have it.
keep_captions <- function(body) {
  above <- xml2::xml_find_all(
    body,
    paste0(
      "w:tbl[w:tblPr/w:tblDescription/@w:val='",
      table_mark,
      "']/preceding-sibling::*[1][self::w:p]/w:pPr[w:pStyle/@w:val='TableCaption']"
    )
  )
  for (properties in above) {
    if (!is_on(properties, "w:keepNext")) {
      xml2::xml_remove(xml2::xml_find_all(properties, "w:keepNext"))
      style <- xml2::xml_find_first(properties, "w:pStyle")
      xml2::xml_add_sibling(style, "w:keepNext")
    }
  }
  return(invisible(NULL))
}
