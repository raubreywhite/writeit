# The place of each word of a .docx on its pages, for the rule word_pages. pdftotext gives the
# words of a PDF in the order of the document, with their boxes. The text of each paragraph and
# of each cell is found there again.

# The pages and the words of the PDF `pdf`: `pages` with `width` and `height`, and `words` with
# `page`, `left`, `top`, `right`, `bottom` and `text`, in points from the upper left corner.
# Stops when the list of the words is not whole.
pdf_words <- function(pdf, folder, seconds) {
  file <- file.path(folder, "words.html")
  # With -raw, the words have the order of the document, and those of a cell stay together.
  run_program(
    "pdftotext",
    c("-bbox -raw -enc UTF-8", shQuote(pdf), shQuote(file)),
    seconds,
    file.path(folder, "pdftotext.txt")
  )
  lines <- if (file.exists(file)) {
    readLines(file, warn = FALSE, encoding = "UTF-8")
  }
  if (!any(grepl("</html>", lines, fixed = TRUE))) {
    stop("pdftotext gave no whole list of the words", call. = FALSE)
  }
  number <- function(x, name) {
    return(as.numeric(sub(
      paste0("^.*\\b", name, "=\"(-?[0-9.]+)\".*$"),
      "\\1",
      x
    )))
  }
  is_page <- grepl("^\\s*<page ", lines)
  is_word <- grepl("^\\s*<word .*</word>$", lines)
  page <- lines[is_page]
  word <- lines[is_word]
  return(list(
    pages = data.frame(
      width = number(page, "width"),
      height = number(page, "height")
    ),
    words = in_line_order(data.frame(
      page = cumsum(is_page)[is_word],
      left = number(word, "xMin"),
      top = number(word, "yMin"),
      right = number(word, "xMax"),
      bottom = number(word, "yMax"),
      text = xml_decode(sub("^\\s*<word [^>]*>(.*)</word>$", "\\1", word))
    ))
  ))
}

# The words `words` with those of one line from left to right. LibreOffice writes the characters
# that it takes from another font, such as a minus sign, after the rest of the line.
in_line_order <- function(words) {
  line <- cumsum(c(TRUE, next_line(words))[seq_len(nrow(words))])
  words <- words[order(line, words$left), ]
  rownames(words) <- NULL
  return(words)
}

# TRUE for each word of `words` from the second one that stands on another line than the word
# before it.
next_line <- function(words) {
  n <- nrow(words)
  middle <- (words$top + words$bottom) / 2
  height <- pmax(words$bottom - words$top, 1)
  # A superscript is higher by less than half of a line.
  return(
    words$page[-1] != words$page[-n] |
      abs(middle[-1] - middle[-n]) > 0.6 * pmax(height[-1], height[-n])
  )
}

# TRUE for each character of `x` that is white space or a soft hyphen.
is_space <- function(x) {
  return(grepl("[\\s\\p{Z}\u00ad\u200b\u2060]", x, perl = TRUE))
}

# The text units of `body`: each paragraph with text, also in a cell. A data.frame with
# - `id`: its number, see number_paragraphs().
# - `text`: what Word shows, with each space as it is.
# - `display`: the number of its display, or 0. `follows` is TRUE when that display directly
#   follows another one.
# - `table`: the number of its table for a cell, or 0, and `column`, its column in a message.
# - `cell`: the number of its cell in the table, and `at`, the number of its column. 0 outside.
# - `name`: its table, its figure or its first words in a message, and `where`, the same with
#   its column.
# - `margins`: the margins of its page in points.
body_units <- function(body, styles) {
  number_paragraphs(body)
  children <- content_nodes(body)
  nodes <- display_nodes(children, paged_styles(styles))
  id <- display_ids(nodes)
  follows <- following_displays(nodes, id)$after
  margins <- node_margins(body, children)
  tables <- cumsum(nodes$kind == "table") * (nodes$kind == "table")
  units <- lapply(seq_along(children), function(i) {
    cells <- if (tables[i] > 0) {
      table_units(children[[i]])
    } else {
      p <- paragraph_units(children[[i]])
      p$cell <- rep(0L, nrow(p))
      p$at <- rep(0L, nrow(p))
      p$column <- rep("", nrow(p))
      p
    }
    cells <- cells[nzchar(squeeze_space(cells$text)), ]
    cells$child <- rep(i, nrow(cells))
    return(cells)
  })
  units <- do.call(rbind, units)
  units$display <- id[units$child]
  units$follows <- units$display %in% follows
  units$table <- tables[units$child]
  units$margins <- margins[units$child]
  units$name <- unit_names(units)
  units$where <- ifelse(
    nzchar(units$column),
    paste0(units$name, ", ", units$column),
    units$name
  )
  return(units)
}

# The attribute that holds the number of a paragraph.
paragraph_number <- "writeit"

# Numbers each paragraph of `body` in its order, and returns the paragraphs.
number_paragraphs <- function(body) {
  p <- xml2::xml_find_all(body, ".//w:p")
  xml2::xml_set_attr(p, paragraph_number, as.character(seq_along(p)))
  return(p)
}

# The paragraphs in `node`, or `node` itself: a data.frame with `id` and `text`. A formula is no
# text here, because the PDF does not have its signs as words. One of them could then take the
# place of a page number.
paragraph_units <- function(node) {
  p <- xml2::xml_find_all(node, "self::w:p | .//w:p")
  return(data.frame(
    id = as.integer(xml2::xml_attr(p, paragraph_number)),
    text = vapply(
      p,
      visible_text,
      character(1),
      squeeze = FALSE,
      formulas = FALSE
    )
  ))
}

# The name of each unit of `units` in a message.
unit_names <- function(units) {
  names <- paste0(
    "the paragraph ",
    encodeString(substr(squeeze_space(units$text), 1, 40), quote = "\""),
    recycle0 = TRUE
  )
  for (k in setdiff(unique(units$display), 0L)) {
    own <- which(units$display == k)
    labels <- lapply(units$text[own[units$table[own] == 0]], function(x) {
      return(read_caption(x)$label)
    })
    label <- unlist(labels)[1]
    if (is.null(label) || is.na(label)) {
      number <- max(units$table[own])
      label <- if (number > 0) {
        paste("table number", number, "of the file, without a label,")
      } else {
        "a figure without a label"
      }
    }
    names[own] <- label
  }
  bare <- units$display == 0 & units$table > 0
  names[bare] <- paste("table number", units$table[bare], "of the file")
  return(names)
}

# The cells of the table `table`: a data.frame with `id`, `text`, `cell`, `at` and
# `column`, one row for each
# paragraph of a cell, row by row.
table_units <- function(table) {
  rows <- xml2::xml_find_all(table, "w:tr")
  cells <- lapply(seq_along(rows), function(r) {
    tc <- xml2::xml_find_all(rows[[r]], "w:tc")
    span <- xml2::xml_attr(xml2::xml_find_first(tc, "w:tcPr/w:gridSpan"), "val")
    span <- ifelse(grepl("^[1-9][0-9]*$", span), span, "1")
    span <- as.integer(span)
    to <- cumsum(span)
    text <- lapply(tc, paragraph_units)
    each <- rep(seq_along(tc), vapply(text, nrow, integer(1)))
    text <- do.call(rbind, c(list(paragraph_units(table)[0, ]), text))
    text$row <- rep(r, length(each))
    text$tc <- each
    text$from <- (to - span + 1L)[each]
    text$to <- to[each]
    return(text)
  })
  cells <- do.call(rbind, cells)
  if (is.null(cells) || nrow(cells) == 0) {
    return(data.frame(
      id = integer(0),
      text = character(0),
      cell = integer(0),
      at = integer(0),
      column = character(0)
    ))
  }
  head <- vapply(
    rows,
    function(row) return(is_on(row, "w:trPr/w:tblHeader")),
    logical(1)
  )
  head <- if (any(head)) which(head) else 1L
  cells$shown <- squeeze_space(cells$text)
  heads <- cells[cells$row %in% head & nzchar(cells$shown), ]
  cells$column <- vapply(
    seq_len(nrow(cells)),
    function(i) {
      over <- heads$from <= cells$from[i] & heads$to >= cells$from[i]
      if (!any(over)) {
        return(paste("column", cells$from[i]))
      }
      name <- paste(heads$shown[over], collapse = ": ")
      return(paste("column", encodeString(name, quote = "\"")))
    },
    character(1)
  )
  place <- paste(cells$row, cells$tc)
  cells$cell <- match(place, unique(place))
  cells$at <- cells$from
  return(cells[c("id", "text", "cell", "at", "column")])
}

# The margins of the page of each child `children` of `body`, in points: a list of vectors with
# "left", "right", "top" and "bottom".
node_margins <- function(body, children) {
  sections <- section_nodes(body)
  each <- lapply(sections, function(section) {
    page <- section_page(section, a4_page)
    side <- abs(page$margins) / 20
    return(c(
      left = side[["left"]] + side[["gutter"]],
      right = side[["right"]],
      top = side[["top"]],
      bottom = side[["bottom"]]
    ))
  })
  ends <- vapply(
    children,
    function(node) {
      return(length(xml2::xml_find_all(node, "self::w:p/w:pPr/w:sectPr")) > 0)
    },
    logical(1)
  )
  # A section ends with the paragraph that holds it.
  at <- 1L + cumsum(ends) - ends
  return(each[pmin(at, length(each))])
}

# The numbers of characters that find the text of a unit again after a gap, and the number of
# characters after the last place in which they are looked for. A page has fewer than the first
# one. A short key finds a text before a footnote mark, and only near the last place. The last
# room is for one word after a footnote mark or the number of a list.
key_lengths <- c(15L, 8L)
key_rooms <- c(6000L, 500L, 10L)

# The units `units` with `place`: a list with the word of `words` that holds each character of
# the text, without the white space, or NA for a character that no page shows.
#
# The words have the order of the units. Between two units there can be more, such as the header
# of a table on its next page, a page number, the number of a list or a footnote. So a unit that
# does not start at the last place is looked for by its first characters. The rest of a unit at
# the end of a page is looked for in the same way. The characters of the units after it help a short one.
place_units <- function(units, words) {
  page <- text_codes(words$text)
  own <- text_codes(units$text)
  at <- 1L
  i <- 1L
  place <- rep(NA_integer_, length(own$code))
  ends <- cumsum(tabulate(own$from, nrow(units)))
  while (i <= length(own$code)) {
    end <- ends[own$from[i]]
    n <- shared_length(own$code, i, end, page$code, at)
    if (i + n <= end) {
      found <- find_unit(own, i, page$code, at)
      if (is.na(found)) {
        # The rest of the unit is on the next page, or no page shows it.
        n <- if (n > 0 && ends_word(page$from, at + n - 1L)) n else 0L
      } else {
        at <- found
        n <- shared_length(own$code, i, end, page$code, at)
      }
    }
    if (n > 0) {
      place[seq(i, i + n - 1L)] <- page$from[seq(at, at + n - 1L)]
      at <- at + n
      i <- i + n
    } else {
      i <- i + 1L
    }
  }
  units$place <- unname(split(place, factor(own$from, seq_len(nrow(units)))))
  return(units)
}

# The characters of the texts `x` without white space: `code`, the code point of each one in
# small letters, `from`, the text that holds it, and `word_end`, the last place of its word.
text_codes <- function(x) {
  chars <- strsplit(enc2utf8(x), "")
  from <- rep(seq_along(x), lengths(chars))
  chars <- as.character(unlist(chars))
  keep <- !is_space(chars)
  code <- utf8ToInt(paste(tolower(chars[keep]), collapse = ""))
  # A hyphen that does not break is a hyphen in one of the two only.
  code[code == 0x2011] <- 0x2dL
  # A new word starts after a space and in a new text.
  word <- cumsum(
    !keep | c(TRUE, from[-1] != from[-length(from)])[seq_along(from)]
  )
  word <- word[keep]
  return(list(
    code = code,
    from = from[keep],
    word_end = rev(cummin(rev(ifelse(
      c(word[-1] != word[-length(word)], TRUE)[seq_along(word)],
      seq_along(word),
      length(word)
    ))))
  ))
}

# The number of codes that `a`, from `i` to `end`, and `b`, from `j`, have in common.
shared_length <- function(a, i, end, b, j) {
  n <- min(end - i, length(b) - j) + 1L
  if (n < 1) {
    return(0L)
  }
  differs <- which(a[seq(i, i + n - 1L)] != b[seq(j, j + n - 1L)])
  return(if (length(differs) > 0) differs[1] - 1L else n)
}

# The first place in `b` from `j` with the text `own`, a value of text_codes(), from `i`, or NA.
# The last key is the word at `i`, when it has three characters or more.
find_unit <- function(own, i, b, j) {
  a <- own$code
  last <- c(i + key_lengths - 1L, own$word_end[i])
  for (k in seq_along(last)) {
    key <- a[seq(i, min(last[k], length(a)))]
    if (k == 3 && length(key) < 3) {
      break
    }
    found <- find_codes(key, b, j, key_rooms[k])
    if (!is.na(found)) {
      return(found)
    }
  }
  return(NA_integer_)
}

# The first place of the codes `key` in `codes`, at most `room` places after `from`, or NA.
find_codes <- function(key, codes, from, room) {
  last <- min(length(codes) - length(key) + 1L, from + room)
  if (from > last) {
    return(NA_integer_)
  }
  at <- seq(from, last)
  for (k in seq_along(key)) {
    at <- at[codes[at + k - 1L] == key[k]]
  }
  return(at[1])
}

# TRUE when the word of the character `i` ends with it. `from` holds the word of each one.
ends_word <- function(from, i) {
  return(i == length(from) || from[i] != from[i + 1L])
}
