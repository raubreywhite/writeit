# The displays of a .docx: each table and each figure with its caption and its note.
# finish_docx() keeps the parts of a display on one page, and starts a display that directly
# follows another one on a new page. The rule word_pages reads the displays here too.

# The styles that Pandoc and word_table() give a caption and a note.
caption_styles <- c("TableCaption", "ImageCaption")
note_style <- "TableNote"

# The content of a paragraph that is no text and no image, and that a reader sees.
other_content <- paste0(
  "self::w:p//*[local-name()='oMath' or local-name()='footnoteReference' or ",
  "local-name()='endnoteReference' or local-name()='sym' or local-name()='instrText' or ",
  "local-name()='fldSimple']"
)

# The nodes of the body between paragraphs that nobody sees, such as the end of a comment.
marker_pattern <- "Range(Start|End)$|^perm(Start|End)$|^proofErr$"

# What each child of `body` is: a data.frame with
# - `kind`: "table", "image", "caption", "note", "empty" or "other". A frame of Quarto that
#   holds only images is an image, and a callout is "other".
# - `named`: TRUE for a caption with a label such as "Table 1.", and for a frame with one.
# - `series`: "fig" or "tab". For a caption, its label decides, and else its style. An image is
#   "tab" when its file is the image of a table, such as tab_1_flow.png.
# - `side`: "below" for a caption in the style of a figure, which stands below its image,
#   "above" for one in the style of a table, and "" for one without such a style.
# - `opens` and `ends`: TRUE when a new page starts at the node, and after it. `paged` holds the
#   ids of the styles that start a new page.
display_nodes <- function(children, paged) {
  kind <- node_kinds(children)
  style <- node_styles(children)
  side <- ifelse(style %in% "ImageCaption", "below", "")
  side[style %in% "TableCaption"] <- "above"
  series <- rep("", length(kind))
  is_caption <- kind == "caption"
  series[is_caption] <- vapply(
    children[is_caption],
    label_series,
    character(1)
  )
  # Here a series comes from a label only.
  named <- nzchar(series)
  series[is_caption & !named & side == "below"] <- "fig"
  series[is_caption & !named & side == "above"] <- "tab"
  frames <- which(kind == "image" & xml2::xml_name(children) == "tbl")
  for (i in frames) {
    inside <- xml2::xml_find_all(children[[i]], ".//w:p")
    named[i] <- any(nzchar(vapply(inside, label_series, character(1))))
  }
  series[kind == "table"] <- "tab"
  images <- which(kind == "image")
  series[images] <- vapply(children[images], image_series, character(1))
  opens <- style %in%
    paged |
    switched_on(xml2::xml_find_first(
      children,
      "self::w:p/w:pPr/w:pageBreakBefore"
    ))
  ends <- logical(length(kind))
  breaks <- which(has_node(
    children,
    "self::w:p//w:br[@w:type='page'] | self::w:p/w:pPr/w:sectPr"
  ))
  for (i in breaks) {
    opens[i] <- opens[i] || opens_page(children[[i]])
    ends[i] <- ends_page(children[[i]])
  }
  return(data.frame(
    kind = kind,
    named = named,
    series = series,
    side = side,
    opens = opens,
    ends = ends
  ))
}

# TRUE for each node of `nodes` with a node at `path`. One call for all nodes, because each call
# of xml2 reads the namespaces of the whole document.
has_node <- function(nodes, path) {
  return(!is.na(xml2::xml_name(xml2::xml_find_first(nodes, path))))
}

# The style of each paragraph of `children`, or NA.
node_styles <- function(children) {
  return(xml2::xml_attr(
    xml2::xml_find_first(children, "self::w:p/w:pPr/w:pStyle"),
    "val"
  ))
}

# "tab" when each picture of `node` is the image of a table by the name of its file, else "fig".
image_series <- function(node) {
  pictures <- xml2::xml_find_all(
    node,
    ".//*[local-name()='pic']//*[local-name()='cNvPr']"
  )
  file <- without_fake(basename(xml2::xml_attr(
    pictures,
    "descr",
    default = ""
  )))
  is_table <- grepl(display_table_file_pattern, file)
  return(if (length(file) > 0 && all(is_table)) "tab" else "fig")
}

# "tab" or "fig" when the text of the paragraph `node` starts with a label such as "Table 1.",
# and else "".
label_series <- function(node) {
  key <- read_caption(visible_text(node))$key
  return(if (is.null(key)) "" else substr(key[1], 1, 3))
}

# The characters without ink that XPath does not take for white space.
blank_characters <- paste0(
  "\u00a0\u00ad\u2000\u2001\u2002\u2003\u2004\u2005\u2006\u2007\u2008\u2009\u200a",
  "\u200b\u202f\u205f\u2060\u3000\ufeff"
)

# The kind of each child of the body `children`, see display_nodes().
node_kinds <- function(children) {
  name <- xml2::xml_name(children)
  style <- node_styles(children)
  text <- has_node(
    children,
    paste0(
      "self::w:p//w:t[normalize-space(translate(string(), '",
      blank_characters,
      "', ''))]"
    )
  )
  images <- has_node(
    children,
    "self::w:p//*[self::w:drawing or self::w:pict or self::w:object]"
  )
  other <- has_node(children, other_content)
  # Only a text with one of these words can have a label.
  labelled <- text & grepl("Table|Fig", xml2::xml_text(children))
  labelled[labelled] <- nzchar(vapply(
    children[labelled],
    label_series,
    character(1)
  ))
  out <- ifelse(grepl(marker_pattern, name), "empty", "other")
  is_p <- name == "p"
  out[is_p & !text & !images & !other] <- "empty"
  out[is_p & !text & images] <- "image"
  only_text <- is_p & text & !images
  out[only_text & (style %in% caption_styles | labelled)] <- "caption"
  out[only_text & style %in% note_style] <- "note"
  for (i in which(name == "tbl")) {
    out[i] <- if (is_own_table(children[[i]])) {
      "table"
    } else if (is_callout(children[[i]])) {
      "other"
    } else if (is_image_frame(children[[i]])) {
      "image"
    } else {
      "table"
    }
  }
  return(out)
}

# TRUE when the paragraph `node` has a page break before its text and its images.
opens_page <- function(node) {
  return(isTRUE(utils::head(page_breaks(node), 1)))
}

# TRUE when a new page starts after the paragraph `node`. It then has a page break after its
# text and its images, or a section break before a section that starts a page.
ends_page <- function(node) {
  if (isTRUE(utils::tail(page_breaks(node), 1))) {
    return(TRUE)
  }
  if (is_absent(xml2::xml_find_first(node, "self::w:p/w:pPr/w:sectPr"))) {
    return(FALSE)
  }
  following <- xml2::xml_find_first(
    node,
    "(following-sibling::w:p/w:pPr/w:sectPr | following-sibling::w:sectPr)[1]"
  )
  type <- xml2::xml_attr(xml2::xml_find_first(following, "w:type"), "val")
  return(!type %in% c("continuous", "nextColumn"))
}

# TRUE for each page break of the paragraph `node`, and FALSE for each text and each image, in
# their order.
page_breaks <- function(node) {
  found <- xml2::xml_find_all(
    node,
    paste0(
      "self::w:p//*[self::w:br[@w:type='page'] or self::w:t[string()] or ",
      "self::w:drawing or self::w:pict or self::w:object]"
    )
  )
  return(xml2::xml_name(found) == "br")
}

# The ids of the paragraph styles of `styles` that start a new page, by themselves or by the
# style that they are based on.
paged_styles <- function(styles) {
  nodes <- paragraph_styles(styles)
  switches <- xml2::xml_find_first(nodes, "w:pPr/w:pageBreakBefore")
  own <- ifelse(is.na(xml2::xml_name(switches)), NA, switched_on(switches))
  return(names(which(inherited(own, nodes))))
}

# The display of each row of `nodes`, a value of display_nodes(): its number, or 0 for a node
# that belongs to none. An empty paragraph inside a display belongs to it.
#
# Images that directly follow each other are one display, unless both have a caption. A caption
# that no table and no image takes, such as that of a list of legends, is a text.
display_ids <- function(nodes) {
  id <- integer(nrow(nodes))
  content <- which(nodes$kind != "empty")
  row <- nodes[content, ]
  taken <- taken_captions(row)
  is_body <- row$kind %in% c("table", "image")
  captioned <- row$named | seq_along(content) %in% taken
  own <- integer(length(content))
  # `open` is TRUE when the display before has a caption.
  open <- FALSE
  for (i in which(is_body)) {
    joins <- follows_image(row, i) && !(open && captioned[i])
    own[i] <- max(own) + !joins
    open <- captioned[i] || (joins && open)
  }
  own[taken > 0] <- own[taken[taken > 0]]
  for (i in which(row$kind == "note")) {
    own[i] <- c(0L, own)[i]
  }
  id[content] <- own
  for (k in setdiff(unique(id), 0L)) {
    id[seq(min(which(id == k)), max(which(id == k)))] <- k
  }
  return(id)
}

# TRUE when the node `i` of `row` is an image directly after an image of its series.
follows_image <- function(row, i) {
  two <- row[c(max(i - 1L, 1L), i), ]
  return(i > 1 && all(two$kind == "image") && two$series[1] == two$series[2])
}

# The table or the image that takes each caption of `row`, the rows of display_nodes() without
# the empty ones: its place in `row`, or 0.
#
# The caption in the style of a figure is that of the image directly above it, and the one in
# the style of a table is that of the table directly below it. The other captions are taken in
# one pass from the top. A display takes the caption of its own series directly above it, when
# no earlier display took it, and else the one directly below it.
taken_captions <- function(row) {
  out <- integer(nrow(row))
  first <- caption_starts(row)
  bodies <- which(row$kind %in% c("table", "image") & !row$named)
  for (styled in c(TRUE, FALSE)) {
    for (body in setdiff(bodies, out)) {
      at <- free_caption(row, body, first, out, styled)
      out[first == at] <- body
    }
  }
  return(out)
}

# The first paragraph of the caption of each caption of `row`, which MAY have more than one, and
# else the place itself.
caption_starts <- function(row) {
  at <- seq_len(nrow(row))
  is_caption <- row$kind == "caption"
  more <- is_caption &
    !row$named &
    c(FALSE, is_caption)[at] &
    row$side == c("", row$side)[at]
  return(cummax(ifelse(more, 0L, at)))
}

# The caption that the table or the image `body` of `row` takes: the one directly above it, or
# else the one directly below it, or 0. `out` holds the captions that are taken. `styled` is
# TRUE for the captions whose style tells their side.
free_caption <- function(row, body, first, out, styled) {
  # 0 is no place of `row`.
  at <- c(c(0L, first)[body], body + 1L)
  side <- c("above", "below")
  # Pandoc puts a caption in the style of a figure below its own image, whatever its label.
  own <- row$series[replace(at, at == 0, NA)] == row$series[body] |
    (styled & side == "below" & row$kind[body] == "image")
  free <- which(row$kind == "caption" & out == 0)
  wanted <- if (styled) side else ""
  fits <- vapply(
    seq_along(at),
    function(k) {
      return(
        at[k] %in% free && own[k] && row$side[at[k]] == rep_len(wanted, 2)[k]
      )
    },
    logical(1)
  )
  return(c(at[fits], 0L)[[1]])
}

# The displays of `body` that directly follow another one: a data.frame with one row for each,
# `before` and `after`, the numbers of the two displays, `from`, the last node of the first
# one, `to`, the first node of the second one, and `broken`, TRUE when a new page starts
# between them. `id` is the value of display_ids() for `nodes`.
following_displays <- function(nodes, id) {
  count <- max(0L, id)
  first <- match(seq_len(count), id)
  last <- vapply(
    seq_len(count),
    function(k) return(max(which(id == k))),
    integer(1)
  )
  out <- data.frame(
    before = seq_len(max(0L, count - 1L)),
    after = seq_len(max(0L, count - 1L)) + 1L,
    from = last[-count],
    to = first[-1]
  )
  between <- Map(seq, out$from, out$to)
  touch <- vapply(
    between,
    function(at) {
      return(all(nodes$kind[at[-c(1, length(at))]] == "empty"))
    },
    logical(1)
  )
  out$broken <- vapply(
    between,
    function(at) {
      return(any(nodes$opens[at[-1]], nodes$ends[at[-length(at)]]))
    },
    logical(1)
  )
  return(out[as.logical(touch), , drop = FALSE])
}

# Keeps the parts of each display of `body` on one page, and starts each display that directly
# follows another one on a new page. `styles` is the document of the styles.
arrange_displays <- function(body, styles) {
  children <- content_nodes(body)
  nodes <- display_nodes(children, paged_styles(styles))
  id <- display_ids(nodes)
  for (k in setdiff(unique(id), 0L)) {
    for (i in utils::head(which(id == k), -1)) {
      keep_with_next(children[[i]])
    }
  }
  shrink_breaks(children, id, nodes$kind)
  pairs <- following_displays(nodes, id)
  pairs <- pairs[!pairs$broken, ]
  for (r in seq_len(nrow(pairs))) {
    between <- seq_len(pairs$to[r] - pairs$from[r] - 1L) + pairs$from[r]
    break_before(children[[pairs$to[r]]], as.list(children[between]))
  }
  return(invisible(NULL))
}

# Keeps the node `node` on the page of the node after it: a paragraph, or the last row of a
# table.
keep_with_next <- function(node) {
  paragraphs <- xml2::xml_find_all(node, "self::w:p | w:tr[last()]//w:p")
  for (p in paragraphs) {
    switch_on(p, "keepNext")
  }
  return(invisible(NULL))
}

# Makes each paragraph of `children` that holds only a section break as low as Word allows, and
# removes the empty paragraphs between a display and such a break. On a full page, a paragraph
# of a normal height would go to a page of its own. `id` and `kind` are those of the nodes.
shrink_breaks <- function(children, id, kind) {
  for (i in which(vapply(children, is_break_only, logical(1)))) {
    lowest_line(children[[i]])
    before <- which(seq_along(kind) < i & kind != "empty")
    last <- if (length(before) > 0) max(before) else 0L
    if (last > 0 && id[last] > 0) {
      for (p in as.list(children[seq_len(i - last - 1L) + last])) {
        remove_empty(p, children[[i]])
      }
    }
  }
  return(invisible(NULL))
}

# Gives the paragraph `p` a line of 1 pt without room around it.
lowest_line <- function(p) {
  properties <- xml2::xml_find_first(p, "w:pPr")
  set_line(properties, FALSE)
  spacing <- xml2::xml_find_first(properties, "w:spacing")
  values <- c(before = "0", after = "0", line = "20", lineRule = "exact")
  for (n in names(values)) {
    xml2::xml_set_attr(spacing, paste0("w:", n), values[[n]])
  }
  return(invisible(NULL))
}

# Removes the empty paragraph `p`. Its bookmarks and its comments go to the paragraph `to`. A
# paragraph with a section break or a tracked deletion stays.
remove_empty <- function(p, to) {
  if (
    xml2::xml_name(p) != "p" ||
      length(xml2::xml_find_all(p, "w:pPr/w:sectPr | .//w:delText")) > 0
  ) {
    return(invisible(NULL))
  }
  kept <- xml2::xml_find_all(
    p,
    paste0(
      "w:bookmarkStart | w:bookmarkEnd | w:commentRangeStart | w:commentRangeEnd | ",
      "w:r[w:commentReference]"
    )
  )
  for (node in rev(as.list(kept))) {
    add_after(to, node, "pPr")
  }
  xml2::xml_remove(p)
  return(invisible(NULL))
}

# Starts a new page at the node `node`, the first one of a display. `empty` holds the empty
# paragraphs before it. They go, because one that has no room on the full page before would
# give a blank page. Two tables need a paragraph between them, or Word joins them. So before a
# table without a caption, an empty paragraph starts the page.
break_before <- function(node, empty) {
  if (xml2::xml_name(node) != "p") {
    xml2::xml_add_sibling(node, "w:p", .where = "before")
    space <- xml2::xml_find_first(node, "preceding-sibling::*[1]")
    xml2::xml_add_child(space, "w:pPr")
    lowest_line(space)
    node <- space
  }
  for (p in empty) {
    remove_empty(p, node)
  }
  return(switch_on(node, "pageBreakBefore"))
}

# Turns the switch `tag`, such as "keepNext", of the paragraph `p` on.
switch_on <- function(p, tag) {
  path <- paste0("w:pPr/w:", tag)
  if (is_on(p, path)) {
    return(invisible(NULL))
  }
  xml2::xml_remove(xml2::xml_find_all(p, path))
  if (is_absent(xml2::xml_find_first(p, "w:pPr"))) {
    xml2::xml_add_child(p, "w:pPr", .where = 0)
  }
  before <- before_spacing[seq_len(match(tag, before_spacing) - 1L)]
  return(add_after(xml2::xml_find_first(p, "w:pPr"), paste0("w:", tag), before))
}
