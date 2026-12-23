# The widths of the columns of word_table(): the page, the width of a text, the parts of a
# cell that never break, and the share of each column.

# A length in inches is 1440 twips, the unit of Word.
twips_per_inch <- 1440
twips_per_cm <- twips_per_inch / 2.54

# The room beside the text of a cell, in twips: 5 pt on the left and 5 pt on the right.
cell_side <- 100L
# The part of this room that the line of a value MAY use: 3 pt.
value_slack <- 60L
# The indent of a row for each level of a group: 9 pt.
group_indent <- 180L

# The page ----------------------------------------------------------------------

# A4 with margins of 2.54 cm, in twips. The names are those of the attributes of w:pgSz and
# w:pgMar.
a4_page <- list(
  size = c(w = 11906, h = 16838),
  margins = c(
    top = 1440,
    right = 1440,
    bottom = 1440,
    left = 1440,
    header = 720,
    footer = 720,
    gutter = 0
  )
)

# The page of the last section of the reference document `file`, with the value of a4_page
# for each one that the file does not give. All of it without the file.
reference_page <- function(file) {
  if (!file.exists(file)) {
    return(a4_page)
  }
  folder <- tempfile("reference")
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  parts <- tryCatch(
    styles_read_parts(file, "word/document.xml", folder),
    error = function(e) {
      stop(
        file,
        " is not a .docx file with word/document.xml.",
        call. = FALSE
      )
    }
  )
  sections <- section_nodes(read_word_part(parts[[1]], "word/document.xml"))
  if (length(sections) == 0) {
    return(a4_page)
  }
  return(section_page(sections[[length(sections)]], a4_page))
}

# The page of the section `section`, a node w:sectPr, with the values of `page` for each one
# that it does not give.
section_page <- function(section, page) {
  size <- given_lengths(section, "pgSz", names(page$size))
  margins <- given_lengths(section, "pgMar", names(page$margins))
  page$size[!is.na(size)] <- size[!is.na(size)]
  page$margins[!is.na(margins)] <- margins[!is.na(margins)]
  return(page)
}

# The attributes `names` of the node `node`, with NA for an absent one.
node_attributes <- function(node, names) {
  return(vapply(
    names,
    function(n) return(xml2::xml_attr(node, n)),
    character(1),
    USE.NAMES = FALSE
  ))
}

# The attributes `names` of the child `child` of `section`, as whole twips. NA for each one
# that is absent.
given_lengths <- function(section, child, names) {
  node <- xml2::xml_find_first(section, paste0("w:", child))
  if (inherits(node, "xml_missing")) {
    return(stats::setNames(rep(NA_real_, length(names)), names))
  }
  value <- node_attributes(node, names)
  # Word MAY give a unit, such as "2.54cm". A number alone is in twips.
  pattern <- "^(-?[0-9]+(?:[.][0-9]+)?)(mm|cm|in|pt|pc|pi)?$"
  value[!grepl(pattern, value, perl = TRUE)] <- NA
  unit <- sub(pattern, "\\2", value, perl = TRUE)
  twips <- c(
    mm = twips_per_cm / 10,
    cm = twips_per_cm,
    "in" = twips_per_inch,
    pt = 20,
    pc = 240,
    pi = 240
  )[unit]
  twips[is.na(twips)] <- 1
  number <- as.numeric(sub(pattern, "\\1", value, perl = TRUE))
  return(stats::setNames(round(number * twips), names))
}

# The page `page` as a landscape page: the longer side is its width. The margins stay.
landscape_page <- function(page) {
  page$size[] <- sort(page$size, decreasing = TRUE)
  return(page)
}

# The text width of the page `page` in twips.
page_room <- function(page, landscape = FALSE) {
  if (landscape) {
    page <- landscape_page(page)
  }
  sides <- sum(page$margins[c("left", "right", "gutter")])
  return(as.integer(page$size[["w"]] - sides))
}

# The width of a text ------------------------------------------------------------

# The characters outside ASCII with a stand-in: each character of a string has the character of
# the same place in the next string. A stand-in is at least as wide in Arial, regular
# and bold. A letter with an accent has its own letter, apart from a small i, which is
# narrower than its accent.
width_stand_ins <- local({
  # The names of an argument would lose these characters in the C locale.
  pairs <- c(
    "\u00a0\u2009\u202f\u2002\u2007\u2008",
    "   000",
    "\u2010\u2011\u2012\u2013\u2212\u00b1\u00d7\u00f7",
    "0000++++",
    "\u2264\u2265\u2248\u2260",
    "====",
    "\u00b2\u00b3\u00b9\u2070\u2074\u2075\u2076\u2077\u2078\u2079",
    "0000000000",
    "\u2080\u2081\u2082\u2083\u2084\u2085\u2086\u2087\u2088\u2089",
    "0000000000",
    "\u2020\u2021\u00a7\u00b6\u00b0\u00b7\u2022",
    "0000000",
    "\u2018\u2019\u201c\u201d",
    "\"\"00",
    "\u20ac\u00a3\u00a5\u00aa\u00ba\u00b5",
    "00000w",
    "\u00c0\u00c1\u00c2\u00c3\u00c4\u00c5\u00c7",
    "AAAAAAC",
    "\u00c8\u00c9\u00ca\u00cb\u00cc\u00cd\u00ce\u00cf\u00d1",
    "EEEErrrrN",
    "\u00d2\u00d3\u00d4\u00d5\u00d6\u00d8",
    "OOOOOO",
    "\u00d9\u00da\u00db\u00dc\u00dd",
    "UUUUY",
    "\u00e0\u00e1\u00e2\u00e3\u00e4\u00e5\u00e7",
    "aaaaaac",
    "\u00e8\u00e9\u00ea\u00eb\u00ec\u00ed\u00ee\u00ef\u00f1",
    "eeeerrrrn",
    "\u00f2\u00f3\u00f4\u00f5\u00f6\u00f8",
    "ooooow",
    "\u00f9\u00fa\u00fb\u00fc\u00fd\u00ff\u00df",
    "uuuuyyw",
    "\u0160\u0161\u017d\u017e",
    "SsZz",
    "\u03b1\u03b2\u03b3\u03b4\u03b5\u03b6\u03b7\u03b8",
    "mmmmmmmm",
    "\u03b9\u03ba\u03bb\u03bc\u03bd\u03be\u03bf\u03c0",
    "mmmmmmmm",
    "\u03c1\u03c2\u03c3\u03c4\u03c5\u03c6\u03c7\u03c8\u03c9",
    "mmmmmmmmm"
  )
  chars <- function(x) return(unlist(strsplit(x, ""), use.names = FALSE))
  is_from <- rep(c(TRUE, FALSE), length(pairs) / 2)
  stats::setNames(chars(pairs[!is_from]), chars(pairs[is_from]))
})

# The stand-in of a character without an own one, wider than an em dash and a CJK letter.
wide_stand_in <- "WW"

# The characters without a width: accents that join a letter, the soft hyphen and the
# joiners.
no_width_pattern <- "[\u0300-\u036f\u00ad\u200b-\u200d\u2060\ufeff]"

# The strings `x` with an ASCII stand-in for each other character. So the width depends on no
# locale and on no font of the computer.
ascii_stand_ins <- function(x) {
  x <- enc2utf8(x)
  other <- grepl("[^\\x01-\\x7F]", x, perl = TRUE)
  x[other] <- vapply(
    strsplit(gsub(no_width_pattern, "", x[other], perl = TRUE), ""),
    function(chars) {
      code <- vapply(chars, utf8ToInt, integer(1))
      out <- unname(width_stand_ins[chars])
      out[is.na(out)] <- wide_stand_in
      out[code < 128] <- chars[code < 128]
      return(paste(out, collapse = ""))
    },
    character(1)
  )
  return(x)
}

# The width of each string of `text` in inches at 1 pt, in Helvetica, whose widths are those
# of Arial, with 5% more. A superscript and a subscript have 65% of the size. The devices of
# the user are the same after it.
text_inches <- function(text, bold, script) {
  text <- ascii_stand_ins(text)
  before <- grDevices::dev.cur()
  size <- 10
  grDevices::pdf(
    NULL,
    family = "Helvetica",
    pointsize = size,
    encoding = "ISOLatin1.enc",
    useKerning = FALSE
  )
  own <- grDevices::dev.cur()
  on.exit({
    grDevices::dev.off(own)
    if (before %in% grDevices::dev.list()) {
      grDevices::dev.set(before)
    }
  })
  out <- numeric(length(text))
  for (font in unique(bold)) {
    at <- bold == font
    out[at] <- graphics::strwidth(
      text[at],
      units = "inches",
      cex = 1,
      font = if (font) 2 else 1
    )
  }
  return(1.05 * out / size * ifelse(nzchar(script), 0.65, 1))
}

# The values ---------------------------------------------------------------------

# The words that a value MAY hold.
value_words <- "(?<![\\p{L}\\p{N}])(?:to|of|in|per|CI|CrI|p|q)(?![\\p{L}\\p{N}])"

# The letters X of a placeholder for a number that is not there yet, such as "XX%" and "X.XX". They
# count as a digit. The X of a word or of a label such as "X1" does not.
placeholder <- "(?<!\\p{L})X+(?![\\p{L}\\p{N}])"

# TRUE for each string of `x` that is a value: a number, an interval, a count with its
# percentage or a p-value. `x` holds no superscript, see value_text().
is_value <- function(x) {
  x <- trimws(gsub("[\u00a0\u2009\u202f]", " ", enc2utf8(x), perl = TRUE))
  x <- gsub(placeholder, "0", x, perl = TRUE)
  # The marks of a footnote, of which two are letters of Unicode.
  x <- gsub("[\u00aa\u00ba]", "", x, perl = TRUE)
  starts <- grepl(
    "^[-+0-9.(\\[<>~\u2010-\u2013\u2212\u2264\u2265\u2248\u00b1]",
    x,
    perl = TRUE
  )
  p_value <- grepl("^[pqPQ] ?[=<>\u2264] ?[.0-9]", x, perl = TRUE)
  x <- sub("^[PQ](?= ?[=<>\u2264])", "p", x, perl = TRUE)
  letters <- grepl("\\p{L}", gsub(value_words, "", x, perl = TRUE), perl = TRUE)
  return((starts | p_value) & grepl("[0-9]", x) & !letters)
}

# The cells without an estimate that count for a numeric column as a value does.
no_estimate <- c("Reference", "Ref.", "NA", "\u2013", "-", "\u2212")

# The text of the lines `lines` of cell_lines() without its superscripts, for is_value().
value_text <- function(lines) {
  return(trimws(paste(
    vapply(
      lines,
      function(line) {
        keep <- line$script != "superscript"
        return(paste(line$text[keep], collapse = ""))
      },
      character(1)
    ),
    collapse = " "
  )))
}

# TRUE for each column of the character matrix `cells` with a value, where more than half of
# the cells with text are values or in no_estimate.
numeric_columns <- function(cells) {
  return(vapply(
    seq_len(ncol(cells)),
    function(j) {
      text <- vapply(
        cells[, j],
        function(x) return(value_text(cell_lines(x))),
        character(1)
      )
      value <- is_value(text)
      counts <- (value | text %in% no_estimate)[nzchar(text)]
      return(any(value) && mean(counts) > 0.5)
    },
    logical(1)
  ))
}

# TRUE for each column of the table `tab` of table_parts() that is on the right. The first
# column of a table with groups is on the left, because its indent shows the group.
right_columns <- function(tab) {
  right <- numeric_columns(tab$cells)
  right[1] <- right[1] && ncol(tab$groups) == 0
  return(right)
}

# The place in a value where a line MAY break: the space between a comma or a semicolon and
# its p-value.
value_break <- "(?<=[,;]) (?=[pqPQ][ \u00a0]?[=<>\u2264])"

# The space before the sign, and that before the number, in a bracket such as "(n = 1,509)".
count_space <- local({
  start <- "[(\\[][nNpqPQ]"
  space <- "[ \u00a0\u2009]"
  sign <- "[=<>~\u2248\u2264\u2265]"
  number <- "[-+\u2212]?[.0-9X]"
  paste0(
    c(
      paste0("(?<=", start, ")", space, sign, space, "?", number),
      paste0("(?<=", start, sign, ")", space, number),
      paste0("(?<=", start, space, sign, ")", space, number)
    ),
    collapse = "|"
  )
})

# The signs of the mark of a footnote after a number.
mark_signs_pattern <- "[*#\u2020\u2021\u00a7\u00b6\u00aa\u00ba]"

# An estimate and its interval in brackets, such as "1.21 (1.05 to 1.40)", "1.21(CI 1.05, 1.40)"
# and "-0.4 [95% CI -1.2 to 0.4]".
# - A number has digits or a placeholder. A comma without a space after it is a part of the
#   number, so "12 (4,1%)" and "1 (1,234)" hold no interval.
# - Each part takes all that it can and gives nothing back, or has a largest length. So the
#   time of a match grows with the length of the text.
estimate_interval <- local({
  space <- "[ \u00a0\u2009\u202f]"
  dash <- "[-\u2010-\u2013\u2212]"
  part <- paste0("(?:[0-9]++|", placeholder, ")")
  number <- paste0(
    "(?:[+]|",
    dash,
    ")?(?:(?:[0-9]{1,3}(?:",
    space,
    "[0-9]{3}(?![0-9])){1,3}+|",
    part,
    ")(?:,",
    part,
    ")*+)?(?:[.]",
    part,
    ")?+(?<=[0-9X])(?:",
    space,
    "?%)?+"
  )
  label <- paste0(
    "(?:[0-9.]++",
    space,
    "?%",
    space,
    "?)?+Cr?I[:,]?",
    space,
    "?"
  )
  between <- paste0(
    "(?:",
    space,
    "to",
    space,
    "|",
    space,
    "?",
    dash,
    space,
    "?|",
    space,
    "?[,;]",
    space,
    ")"
  )
  paste0(
    # Not inside a word or a range, such as "X1", "v1.2", "B-12" and "18-24".
    "(?<![\\p{L}\\p{N}.,])(?<![\\p{L}\\p{N}]",
    dash,
    ")",
    number,
    mark_signs_pattern,
    "*+",
    space,
    "?[(\\[](?:",
    label,
    ")?+",
    number,
    between,
    number,
    "[)\\]]"
  )
})

# The places in another text where a line MAY break: each space, apart from those of an
# estimate_interval and of count_space, and that of a label such as "95% CI" and "90% CrI". An
# opening bracket before the label is a part of its word. A label before the estimate, such as
# "HR", can break off.
text_break <- paste0(
  estimate_interval,
  "(*SKIP)(*FAIL)|(?!",
  count_space,
  ")(?:(?<![0-9]%)[ \u2009]|",
  "[ \u2009](?!Cr?I(?![\\p{L}\\p{N}])))"
)

# TRUE for each line of the cell with the lines `lines` that is a value, or a part of one.
value_lines <- function(lines) {
  whole <- is_value(value_text(lines))
  return(vapply(
    lines,
    function(line) return(whole || is_value(value_text(list(line)))),
    logical(1)
  ))
}

# TRUE for each character of the line `line` of cell_lines() that is a space where Word MAY
# break. `value` TRUE is a value. In another text, each sign of a superscript counts as the mark
# of a footnote, so "1.2^a^ (0.9 to 1.5)" has an estimate and "1a (1 to 3)" has none.
break_spaces <- function(line, value) {
  text <- line$text
  mark <- !value & line$script == "superscript"
  text[mark] <- gsub("[^ \u00a0\u2009]", "\u2020", text[mark], perl = TRUE)
  text <- paste(text, collapse = "")
  at <- gregexpr(if (value) value_break else text_break, text, perl = TRUE)[[1]]
  return(seq_len(nchar(text)) %in% at)
}

# The pieces of the line `line` of cell_lines(), as such a line with the element `part`. A
# piece is a run between two places where Word MAY break. The pieces of one word, or of one
# value, have one number in `part`, and a space at a break has NA.
line_pieces <- function(line, value) {
  text <- paste(line$text, collapse = "")
  chars <- strsplit(text, "")[[1]]
  space <- break_spaces(line, value)
  run <- rep(seq_along(line$text), nchar(line$text))
  part <- cumsum(space)
  id <- paste(run, part, space)
  id <- factor(id, unique(id))
  first <- !duplicated(id)
  return(list(
    text = vapply(split(chars, id), paste, character(1), collapse = ""),
    bold = line$bold[run[first]],
    italic = line$italic[run[first]],
    script = line$script[run[first]],
    part = ifelse(space[first], NA, part[first])
  ))
}

# The widths of the columns ------------------------------------------------------

# The width in twips at 1 pt that each cell of `cells`, a list of cell_lines(), needs: a
# data.frame with `least`, that of its longest part that does not break, and `full`, that of
# its longest line.
cell_needs <- function(cells) {
  lines <- unlist(cells, recursive = FALSE)
  value <- unlist(lapply(cells, value_lines))
  pieces <- Map(line_pieces, lines, value)
  line <- rep(
    seq_along(lines),
    lengths(lapply(pieces, function(p) return(p$text)))
  )
  pick <- function(field) {
    return(unlist(
      lapply(pieces, function(p) return(p[[field]])),
      use.names = FALSE
    ))
  }
  width <- twips_per_inch *
    text_inches(
      as.character(pick("text")),
      as.logical(pick("bold")),
      as.character(pick("script"))
    )
  part <- pick("part")
  most <- function(x, by, n) {
    out <- numeric(n)
    got <- tapply(x, by, max)
    out[as.integer(names(got))] <- got
    return(out)
  }
  of_part <- rowsum(width[!is.na(part)], paste(line, part)[!is.na(part)])
  part_line <- as.integer(sub(" .*$", "", rownames(of_part)))
  full <- rowsum(width, line)
  cell <- rep(seq_along(cells), lengths(cells))
  n <- length(lines)
  least <- most(as.vector(of_part), part_line, n)
  full <- most(as.vector(full), as.integer(rownames(full)), n)
  return(data.frame(
    least = most(least, cell, length(cells)),
    full = most(full, cell, length(cells))
  ))
}

# The widths of the columns of the table `tab` of table_parts() in a room of `room` twips: a
# list with `widths`, whole twips that add up to `room`, and `size`, 9 or 8 pt. `level` is
# the level of the group of each row. `landscape` TRUE is a table on a landscape page.
table_widths <- function(tab, room, level, landscape = FALSE) {
  n <- length(tab$head)
  rows <- nrow(tab$cells)
  body <- Map(cell_lines, tab$cells, rep(tab$bold, n))
  cells <- c(
    lapply(tab$head, cell_lines, bold = TRUE),
    lapply(tab$spanners, cell_lines, bold = TRUE),
    unname(body)
  )
  needs <- cell_needs(cells)
  column <- c(
    seq_len(n),
    rep(NA, length(tab$spanners)),
    rep(seq_len(n), each = rows)
  )
  indent <- numeric(length(cells))
  indent[n + length(tab$spanners) + seq_len(rows)] <- level * group_indent
  spanner <- needs[n + seq_along(tab$spanners), , drop = FALSE]
  for (size in c(9, 8)) {
    twips <- ceiling(needs * size) + 2 * cell_side + indent
    of_column <- function(x) return(as.vector(tapply(x, column, max)))
    least <- of_column(twips$least)
    over <- ceiling(spanner * size) + 2 * cell_side
    least <- wide_enough(least, tab$over, over$least)
    if (sum(least) <= room) {
      is_body <- seq_along(cells) > n + length(tab$spanners)
      rows_full <- pmax(least, of_column(ifelse(is_body, twips$full, 0)))
      full <- pmax(rows_full, of_column(twips$full))
      full <- wide_enough(full, tab$over, over$full)
      widths <- share_room(least, list(rows_full, full), room)
      return(list(widths = widths, size = size))
    }
  }
  return(stop_too_wide(tab, least, room, landscape))
}

# The widths `x` of the columns, where the columns of each spanner grow equally until they
# hold the width `needed` of that spanner, and no more. `over` gives the spanner of each
# column. All widths are whole twips.
wide_enough <- function(x, over, needed) {
  for (i in seq_along(needed)) {
    at <- which(over == i)
    lack <- max(0, needed[i] - sum(x[at]))
    more <- seq_along(at) <= lack %% length(at)
    x[at] <- x[at] + lack %/% length(at) + more
  }
  return(x)
}

# The room `room` for the columns, in whole twips. Each column has its width `least`. The
# rest goes to the widths of each element of `wanted` in turn: to the columns that need more
# for it, in proportion to what each lacks. What is left goes to all columns equally.
share_room <- function(least, wanted, room) {
  exact <- least
  for (goal in wanted) {
    lack <- pmax(goal - exact, 0)
    if (sum(lack) > 0) {
      exact <- exact + lack * min(1, (room - sum(exact)) / sum(lack))
    }
  }
  exact <- exact + (room - sum(exact)) / length(least)
  # The twips that the rounding leaves go to the columns that lost most. The sum of exact
  # widths has a rounding error of its own.
  out <- floor(exact + 1e-6)
  left <- round(room - sum(out))
  up <- utils::head(order(out - exact), left)
  out[up] <- out[up] + 1
  return(as.integer(out))
}

# Stops for the table `tab`, whose columns need the widths `least` at 8 pt in the room
# `room`.
stop_too_wide <- function(tab, least, room, landscape) {
  cm <- function(x) return(sprintf("%.1f cm", x / twips_per_cm))
  stop(
    tab$label,
    " is too wide: at 8 pt it needs ",
    cm(sum(least)),
    ", and the page has ",
    cm(room),
    ". Its widest column is \"",
    cell_plain(tab$head[which.max(least)]),
    "\", with ",
    cm(max(least)),
    ". ",
    if (!landscape) "Give landscape = TRUE, or make ",
    if (landscape) "Make ",
    "the text of a column shorter.",
    call. = FALSE
  )
}
