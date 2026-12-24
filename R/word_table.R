# word_table(): a finished Word table, and the same cells as a Markdown table. The widths
# are in table_widths.R, and the XML of Word is in table_docx.R.

#' Write a table for a manuscript
#'
#' `word_table()` writes a finished Word table when Quarto or R Markdown renders a `.docx`.
#' For each other format, and at the console, it writes a Markdown table of the same cells.
#'
#' @param x A data.frame with text in each column, or the name of the [table_sheet()] of a
#'   block, such as `"tab_1_weekly"`.
#' @param caption `NULL`, or one string: the caption above the table, such as
#'   `"**Table 1.** Weekly rates."`.
#' @param note `NULL`, or a character vector: the paragraphs below the table.
#' @param group `NULL`, or one or two names of columns of `x`: the group of each row. The
#'   first name is the upper level.
#' @param spanners `NULL`, or a named list, such as
#'   `list("6 weeks" = c("Mean", "P"))`. Each name is a header cell over the columns that its
#'   element gives. An element holds names of columns or numbers of columns of `x`.
#' @param bold `NULL`, or the numbers of the rows of `x` that are bold.
#' @param landscape `TRUE` puts the caption, the table and the note on a landscape page in
#'   Word.
#' @param path,blocks_file,formatters_file,results_file,blocks_only As in [txt()]. Give
#'   `path` and `blocks_file` when `x` is a name, and only then.
#' @details
#' **The cells.** Format each number first: `word_table()` stops on a column that is neither
#' character nor factor. `NA` is an empty cell. With a name, the block gives the raw value
#' and its formatter gives the data.frame. `word_table()` then stops where [txt()] stops, for
#' example when the results changed after [make_blocks()].
#'
#' **Text in the cells and in the header.** These signs are markup, and nothing else is:
#' - `**bold**`, `*italic*`, `^superscript^` and `~subscript~`. A superscript and a
#'   subscript hold no space.
#' - `[text]{.mark}`: a yellow highlight, such as for the placeholder `[XX%]{.mark}`.
#' - `<br>`: a new line.
#' - A backslash before `*`, `^`, `~`, `<br>` or the `[` of a highlight: the sign itself.
#'
#' Stars have their partner as in CommonMark, and within one cell or name. A sign without a
#' partner, such as the `*` of `14.2*`, is text. The caption and the note
#' go through Pandoc, so they hold each inline markup of Pandoc. A backslash at the end of a
#' line of the caption gives a new line.
#'
#' **Groups.** Each new value of `group` gives a row over the full width, and the column
#' leaves the table. The rows of a group MUST be next to each other. A row whose group is
#' `NA` or `""` stands outside the groups, such as a total. With two levels, a row with an
#' empty lower group stands directly in its upper group.
#'
#' **Columns with one name.** Two columns can have the same name under different spanners.
#' Give the numbers of such columns in `spanners`, such as
#' `list("6 weeks" = 2:3, "6 months" = 4:5)`. The columns of a spanner MUST be next to each
#' other.
#'
#' **Widths in Word.** The table fills the text width of the page. `reference.docx` in the
#' working directory gives the page, and without it the page is A4 with margins of 2.54 cm.
#' A value, such as `1.23 (0.98 to 1.54)`, `1 in 25` or `XX (XX to XX)`, stays on one line, and so does each word and each
#' label such as `95% CI` and `(n = 1,509)`. In a cell with other text, write an interval with
#' `to` and a negative number with the minus sign U+2212, as in `HR 1.21 (1.05 to 1.40)`. Then
#' no line breaks inside the interval. After a dash or a hyphen, a line can break. All
#' of this holds for a font that is no wider than Arial, such as Calibri, Aptos or Times New Roman.
#' The spare room goes first to the columns whose body cells still wrap, then to those whose
#' header still wraps, and then to all columns equally. So a long header wraps before a row
#' does.
#'
#' The text has 9 pt. A table that does not fit gets 8 pt, and else `word_table()` stops
#' and names the widest column.
#'
#' **Alignment.** A column with a value is on the right when more than half of its cells with
#' text count. A value counts, and so do `Reference`, `Ref.`, `NA`, `-` and an en dash.
#' Another text of that column, such as `Not estimable`, is then on the right too. The first
#' column of a table with groups stays on the left, so that its indent shows the group.
#'
#' **The Markdown table.** The columns of `group` are its first columns. The name of a
#' spanner is in the name of the column, such as `6 weeks: Mean`.
#'
#' Write `word_table()` in a chunk of its own, not in a list, a callout or a chunk whose
#' label starts with `tbl-`. [render_built()] stops on a table in such a place.
#' @return An object of the class `knitr_kable`, a character vector of lines. knitr writes
#'   the lines into the document, and the console shows them.
#' @examples
#' rates <- data.frame(
#'   Set = c("Women", "Women", "Men", NA),
#'   Outcome = c("Low mood", "Poor sleep", "Low mood", "All"),
#'   `n (%)` = c("12 (4.1)", "30 (10.2)", "9 (3.8)", "51 (6.1)"),
#'   P = c("0.21", "<0.001", "0.48^a^", ""),
#'   check.names = FALSE
#' )
#' word_table(
#'   rates,
#'   caption = "**Table 1.** Made-up rates.",
#'   note = "^a^ Exact test.",
#'   group = "Set",
#'   spanners = list("6 weeks" = c("n (%)", "P"))
#' )
#' @family blocks
#' @export
word_table <- function(
  x,
  caption = NULL,
  note = NULL,
  group = NULL,
  spanners = NULL,
  bold = NULL,
  landscape = FALSE,
  path,
  blocks_file,
  formatters_file = NULL,
  results_file = NULL,
  blocks_only = FALSE
) {
  name <- NULL
  if (is_one_string(x)) {
    if (missing(path) || missing(blocks_file)) {
      stop(
        "`x` is the name of a table, so word_table() needs `path` and ",
        "`blocks_file`.",
        call. = FALSE
      )
    }
    name <- x
    x <- named_table(
      x,
      path,
      blocks_file,
      formatters_file,
      results_file,
      blocks_only
    )
  }
  if (!is.logical(landscape) || length(landscape) != 1 || is.na(landscape)) {
    stop("`landscape` must be TRUE or FALSE.", call. = FALSE)
  }
  tab <- table_parts(x, caption, note, group, spanners, bold, name)
  lines <- if (identical(knitr::pandoc_to(), "docx")) {
    stop_in_list(tab)
    page <- reference_page("reference.docx")
    word_lines(tab, page_room(page, landscape), landscape)
  } else {
    markdown_lines(tab, marked = !is.null(knitr::pandoc_to()))
  }
  return(structure(lines, format = "pipe", class = "knitr_kable"))
}

# The formatted data.frame of the block with the table_sheet() `name`. The other arguments
# are those of txt().
named_table <- function(
  name,
  path,
  blocks_file,
  formatters_file,
  results_file,
  blocks_only
) {
  problem <- table_name_problem(name)
  if (!is.null(problem)) {
    stop("The table \"", name, "\" ", problem, ".", call. = FALSE)
  }
  tables <- declared_tables(checked_shape(blocks_file)$elements)
  block <- names(tables)[tables == name]
  if (length(block) != 1) {
    stop(
      if (length(block) == 0) "No block" else "More than one block",
      " has the table \"",
      name,
      "\" in ",
      blocks_file,
      ". Its tables are ",
      names_text(unname(tables)),
      ". A block declares one with table = writeit::table_sheet().",
      call. = FALSE
    )
  }
  got <- read_block(
    block,
    path,
    blocks_file,
    formatters_file,
    results_file,
    blocks_only
  )
  return(table_value(block, name, got$format, got$value, got$formatters))
}

# Stops when the chunk that makes the table `tab` is indented, so it is in a list. Pandoc
# writes such a table beside the list, and the .docx does not show where it was.
stop_in_list <- function(tab) {
  if (nzchar(paste(knitr::opts_current$get("indent"), collapse = ""))) {
    stop(
      tab$label,
      " is in a list. Put the chunk outside the list, without spaces before it.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# The parts of a table, checked:
# - head: the names of its columns, without those of `group`.
# - cells: a character matrix with the same columns. An empty cell is "".
# - groups: a character matrix with one column for each name of `group`. "" is no group.
# - over: for each column, the number of its spanner, or 0.
# - spanners: the names of the spanners.
# - bold: TRUE for each bold row.
# - caption, note: as in word_table().
# - label: the table in a message, such as "The table \"Table 1. Rates\"".
table_parts <- function(x, caption, note, group, spanners, bold, name = NULL) {
  caption <- unix_lines(caption)
  note <- unix_lines(note)
  check_table_text(caption, note)
  label <- table_label(caption, name)
  cells <- table_cells(x, label)
  groups <- group_columns(cells, group, label)
  own <- setdiff(seq_len(ncol(cells)), groups)
  if (nrow(cells) == 0 || length(own) == 0) {
    stop(
      label,
      " is empty: it has ",
      nrow(cells),
      " rows and ",
      length(own),
      " columns beside the groups.",
      call. = FALSE
    )
  }
  over <- spanner_columns(colnames(cells), spanners, groups, label)[own]
  check_column_names(colnames(cells)[own], over, names(spanners), label)
  group_cells <- unname(cells[, groups, drop = FALSE])
  check_groups(group_cells, label)
  return(list(
    head = colnames(cells)[own],
    cells = unname(cells[, own, drop = FALSE]),
    group_names = colnames(cells)[groups],
    groups = group_cells,
    over = over,
    spanners = enc2utf8(as.character(names(spanners))),
    bold = bold_rows(bold, nrow(cells), label),
    caption = if (!is.null(caption)) caption_lines(caption),
    note = if (!is.null(note)) enc2utf8(note),
    label = label
  ))
}

# The text `x` with the line ends of Unix. A file from Windows can have "\\r\\n".
unix_lines <- function(x) {
  return(if (is.character(x)) gsub("\r\n?", "\n", x) else x)
}

# The caption `caption` as lines. A line end is a space, apart from a hard line break of
# Pandoc: a backslash or two spaces before the line end. Each line but the last one then ends
# with a backslash.
caption_lines <- function(caption) {
  hard <- "(?<!\\\\)((?:\\\\\\\\)*)(?:\\\\|  +)\n\\s*"
  caption <- gsub(hard, "\\1\u2028", enc2utf8(caption), perl = TRUE)
  caption <- gsub("\\s*\n\\s*", " ", caption, perl = TRUE)
  lines <- strsplit(caption, "\u2028", fixed = TRUE)[[1]]
  n <- length(lines)
  return(paste0(lines, rep(c("\\", ""), c(n - 1, 1))))
}

# The table with the caption `caption` and the name `name` in a message. Of a caption with a
# number, it takes the label and the title.
table_label <- function(caption, name = NULL) {
  if (!is.null(caption)) {
    caption <- paste(sub("\\\\$", "", caption_lines(caption)), collapse = " ")
    got <- read_caption(caption)
    name <- if (is.null(got)) {
      cell_plain(caption)
    } else {
      paste0(got$label, ". ", got$title)
    }
  }
  if (is.null(name)) {
    return("The table")
  }
  return(paste0("The table ", encodeString(name, quote = "\"")))
}

# Stops unless `caption` is NULL or one paragraph, and `note` is NULL or holds paragraphs.
check_table_text <- function(caption, note) {
  if (
    !is.null(caption) &&
      (!is_nonempty_string(caption) || grepl("\n\\s*\n", caption))
  ) {
    stop("`caption` must be NULL or one string, one paragraph.", call. = FALSE)
  }
  if (
    !is.null(note) &&
      (!is.character(note) || length(note) == 0 || !all(grepl("\\S", note)))
  ) {
    stop(
      "`note` must be NULL or strings, one for each paragraph.",
      call. = FALSE
    )
  }
  # table_parts() makes one line of a caption over lines. A note goes to Pandoc as it is.
  text <- gsub("\n", " ", c(caption, note), fixed = TRUE)
  bad <- grepl(control_pattern, text, perl = TRUE)
  if (any(bad)) {
    stop(
      "`caption` or `note` has a control character in the text ",
      encodeString(text[bad][1], quote = "\""),
      ".",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# A character that a table cannot hold: a control character, a character that XML does not
# allow, and one that this file uses for itself.
control_pattern <- "[\\x01-\\x1F\\x7F\u2028\u2029\ufffe\uffff\ue021-\ue07e]"

# The cells of the data.frame `x` as a character matrix with the names of its columns. Stops
# on a column that is no text, and on a control character.
table_cells <- function(x, label) {
  if (!is.data.frame(x)) {
    stop(
      "`x` must be a data.frame, or one string, the name of a table.",
      call. = FALSE
    )
  }
  head <- enc2utf8(names(x))
  out <- matrix("", nrow(x), length(x), dimnames = list(NULL, head))
  for (j in seq_along(x)) {
    column <- x[[j]]
    if (!is.character(column) && !is.factor(column)) {
      stop(
        label,
        ": the column \"",
        head[j],
        "\" has the class ",
        class(column)[1],
        ". Format it as text first, for example with sprintf().",
        call. = FALSE
      )
    }
    column <- enc2utf8(as.character(column))
    column[is.na(column)] <- ""
    out[, j] <- column
  }
  bad <- grepl(control_pattern, c(head, out), perl = TRUE)
  if (any(bad)) {
    stop(
      label,
      " has a control character, such as a tab or a line end, in the text ",
      encodeString(c(head, out)[bad][1], quote = "\""),
      ". Write <br> for a new line.",
      call. = FALSE
    )
  }
  return(out)
}

# The numbers of the columns `group` of the matrix `cells`.
group_columns <- function(cells, group, label) {
  if (is.null(group)) {
    return(integer(0))
  }
  if (!is.character(group) || !length(group) %in% 1:2 || anyDuplicated(group)) {
    stop("`group` must be one or two names of columns.", call. = FALSE)
  }
  for (g in group) {
    if (sum(colnames(cells) == g) != 1) {
      stop(
        label,
        " has ",
        sum(colnames(cells) == g),
        " columns \"",
        g,
        "\", and `group` needs one.",
        call. = FALSE
      )
    }
  }
  return(match(group, colnames(cells)))
}

# For each column of the names `head`, the number of its spanner in `spanners`, or 0. The
# columns `groups` have none, and they are not between two columns of the table.
spanner_columns <- function(head, spanners, groups, label) {
  over <- integer(length(head))
  check_spanners(spanners)
  shown <- setdiff(seq_along(head), groups)
  for (i in seq_along(spanners)) {
    about <- paste0(label, ": the spanner \"", names(spanners)[i], "\" ")
    at <- spanned_columns(spanners[[i]], head, about)
    if (any(at %in% groups)) {
      stop(about, "holds a column of `group`.", call. = FALSE)
    }
    if (any(over[at] > 0)) {
      stop(
        about,
        "holds the column \"",
        head[at[over[at] > 0][1]],
        "\", which another spanner holds.",
        call. = FALSE
      )
    }
    place <- sort(match(at, shown))
    if (any(diff(place) != 1)) {
      stop(
        about,
        "holds columns that are not next to each other.",
        call. = FALSE
      )
    }
    over[at] <- i
  }
  return(over)
}

# Stops unless `spanners` is NULL or a list whose names can be header cells.
check_spanners <- function(spanners) {
  if (is.null(spanners)) {
    return(invisible(NULL))
  }
  if (!is.list(spanners) || !is_named(spanners)) {
    stop(
      "`spanners` must be a named list, such as ",
      "list(\"6 weeks\" = c(\"Mean\", \"P\")).",
      call. = FALSE
    )
  }
  if (any(grepl(control_pattern, names(spanners), perl = TRUE))) {
    stop("A name of `spanners` has a control character.", call. = FALSE)
  }
  return(invisible(NULL))
}

# TRUE when each element of the list `x` has a name.
is_named <- function(x) {
  return(
    length(x) > 0 &&
      !is.null(names(x)) &&
      !anyNA(names(x)) &&
      all(nzchar(trimws(names(x))))
  )
}

# The numbers of the columns `columns`, names or numbers, of the names `head`. `about`
# starts a message.
spanned_columns <- function(columns, head, about) {
  if (is.character(columns) && length(columns) > 0) {
    return(columns_by_name(columns, head, about))
  }
  numbers <- is.numeric(columns) && length(columns) > 0
  if (
    !numbers || !all(columns %in% seq_along(head)) || anyDuplicated(columns)
  ) {
    stop(
      about,
      "needs names of columns, or different numbers of columns from 1 to ",
      length(head),
      ".",
      call. = FALSE
    )
  }
  return(as.integer(columns))
}

# spanned_columns() for names of columns.
columns_by_name <- function(columns, head, about) {
  for (name in columns) {
    n <- sum(head == name)
    if (n == 1 && sum(columns == name) == 1) {
      next
    }
    stop(
      about,
      "names the column \"",
      name,
      if (n == 0) {
        "\", which is not there."
      } else if (n == 1) {
        "\" twice."
      } else {
        "\", and more than one column has this name. Give their numbers."
      },
      call. = FALSE
    )
  }
  return(match(columns, head))
}

# Stops when two columns `head` have one name and one spanner.
check_column_names <- function(head, over, spanners, label) {
  full <- paste(c("", spanners)[over + 1], head, sep = "\r")
  twice <- duplicated(full)
  if (any(twice)) {
    stop(
      label,
      " has two columns \"",
      head[twice][1],
      "\". Put each under a spanner of its own, or give them two names.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# Stops unless the rows of each group of the matrix `groups` are next to each other.
check_groups <- function(groups, label) {
  if (ncol(groups) == 0) {
    return(invisible(NULL))
  }
  upper <- groups[, 1]
  keys <- list(upper)
  if (ncol(groups) == 2) {
    lower <- groups[, 2]
    lone <- which(!nzchar(upper) & nzchar(lower))
    if (length(lone) > 0) {
      stop(
        label,
        ": row ",
        lone[1],
        " has the lower group \"",
        lower[lone[1]],
        "\" and no upper group.",
        call. = FALSE
      )
    }
    keys[[2]] <- ifelse(nzchar(lower), paste(upper, lower, sep = "\r"), "")
  }
  for (key in keys) {
    starts <- key[c(TRUE, key[-1] != key[-length(key)])]
    again <- starts[duplicated(starts) & nzchar(starts)]
    if (length(again) > 0) {
      stop(
        label,
        ": the rows of the group \"",
        sub("^.*\r", "", again[1]),
        "\" are not next to each other. Sort the rows first.",
        call. = FALSE
      )
    }
  }
  return(invisible(NULL))
}

# TRUE for each of the `n` rows that `bold` names.
bold_rows <- function(bold, n, label) {
  if (is.null(bold)) {
    return(rep(FALSE, n))
  }
  if (!is.numeric(bold) || !all(bold %in% seq_len(n))) {
    stop(
      label,
      ": `bold` must be numbers of rows from 1 to ",
      n,
      ".",
      call. = FALSE
    )
  }
  return(seq_len(n) %in% bold)
}

# The text of a cell -------------------------------------------------------------

# A character that a backslash protects has this place in the private use area of Unicode
# until the marks are read.
protected_from <- 0xE000L

# The strings `x` with each match of `pattern`, a backslash and one ASCII character, as the
# protected character.
protect_signs <- function(x, pattern) {
  at <- gregexpr(pattern, x, perl = TRUE)
  regmatches(x, at) <- lapply(regmatches(x, at), function(m) {
    code <- vapply(substring(m, 2, 2), utf8ToInt, integer(1))
    return(vapply(protected_from + code, intToUtf8, character(1)))
  })
  return(x)
}

# The strings `x` with each protected character as itself.
restore_signs <- function(x) {
  at <- gregexpr("[\uE021-\uE07E]", enc2utf8(x), perl = TRUE)
  regmatches(x, at) <- lapply(regmatches(x, at), function(m) {
    code <- vapply(m, utf8ToInt, integer(1))
    return(vapply(code - protected_from, intToUtf8, character(1)))
  })
  return(x)
}

# A line break in the characters of a cell. It counts as a space, so no mark opens before it.
cell_break <- "\u2028"

# The pattern of a space and of a punctuation mark beside a run of stars. A protected sign is
# a punctuation mark.
space_pattern <- "[\\s\u00a0\u2028]"
punctuation_pattern <- "[\\p{P}\\p{S}\ue021-\ue07e]"

# The pattern of a superscript or a subscript with its two signs.
script_pattern <- paste0(
  "\\^[^\\s\u00a0\u2028^]+\\^|",
  "~[^\\s\u00a0\u2028~]+~"
)

# The runs of stars in the characters `chars`, with the scope `scope` of each character: a
# data.frame with the first and the last star that is no mark yet, `from` and `to`, the
# number of stars `count`, and whether the run can open and close, as in CommonMark.
star_runs <- function(chars, scope) {
  star <- chars == "*"
  run <- cumsum(!star | c(TRUE, scope[-1] != scope[-length(scope)]))
  # A character that is no star starts a run too, and the stars after it belong to it.
  at <- split(which(star), run[star])
  from <- vapply(at, min, integer(1), USE.NAMES = FALSE)
  to <- vapply(at, max, integer(1), USE.NAMES = FALSE)
  padded <- c(" ", chars, " ")
  before <- padded[from]
  after <- padded[to + 2L]
  is <- function(x, pattern) return(grepl(pattern, x, perl = TRUE))
  free <- function(near, far) {
    beside <- is(far, space_pattern) | is(far, punctuation_pattern)
    return(!is(near, space_pattern) & (!is(near, punctuation_pattern) | beside))
  }
  return(data.frame(
    from = from,
    to = to,
    count = to - from + 1L,
    opens = free(after, before),
    closes = free(before, after),
    scope = scope[from]
  ))
}

# The marks of the stars in the characters `chars`, read as CommonMark reads them: a list
# with TRUE for each character that is `bold`, `italic`, or a star that is a `mark`. A pair
# has both stars in one scope of `scope`. Each other star is a sign.
star_marks <- function(chars, scope = integer(length(chars))) {
  none <- logical(length(chars))
  out <- list(bold = none, italic = none, mark = none)
  if (!any(chars == "*")) {
    return(out)
  }
  runs <- star_runs(chars, scope)
  i <- 2L
  while (i <= nrow(runs)) {
    j <- star_opener(runs, i)
    if (is.na(j)) {
      i <- i + 1L
      next
    }
    n <- if (min(stars_left(runs)[c(i, j)]) >= 2) 2L else 1L
    kind <- if (n == 2) "bold" else "italic"
    out[[kind]][seq(runs$to[j] + 1L, runs$from[i] - 1L)] <- TRUE
    ends <- c(
      seq(runs$to[j] - n + 1L, runs$to[j]),
      seq_len(n) - 1L + runs$from[i]
    )
    out$mark[ends] <- TRUE
    runs$to[j] <- runs$to[j] - n
    runs$from[i] <- runs$from[i] + n
    # The runs between the two hold signs only.
    between <- seq_len(nrow(runs)) > j & seq_len(nrow(runs)) < i
    runs$opens[between] <- FALSE
    if (stars_left(runs)[i] == 0) {
      i <- i + 1L
    }
  }
  return(out)
}

# The number of stars of each run of `runs` that are no marks yet.
stars_left <- function(runs) {
  return(runs$to - runs$from + 1L)
}

# The number of the run of `runs` that opens the mark which the run `i` closes, or NA. When
# one of the two can both open and close, their counts MUST NOT add up to a multiple of 3,
# apart from two multiples of 3.
star_opener <- function(runs, i) {
  if (!runs$closes[i]) {
    return(NA_integer_)
  }
  both <- runs$opens & runs$closes
  sum_of_3 <- (runs$count + runs$count[i]) %% 3 == 0
  threes <- runs$count %% 3 == 0 & runs$count[i] %% 3 == 0
  ok <- runs$opens &
    runs$scope == runs$scope[i] &
    stars_left(runs) > 0 &
    seq_len(nrow(runs)) < i &
    !((both | both[i]) & sum_of_3 & !threes)
  return(if (any(ok)) max(which(ok)) else NA_integer_)
}

# The end of a highlight, as Pandoc writes it: "[XX%]{.mark}".
mark_end <- "]{.mark}"

# The highlights in the characters `chars`: a data.frame with the first bracket `from` and the
# second one `to`, one row for each. A closing bracket belongs to the last open one.
mark_spans <- function(chars) {
  from <- to <- open <- integer(0)
  signs <- strsplit(mark_end, "")[[1]]
  for (i in which(chars %in% c("[", "]"))) {
    if (chars[i] == "[") {
      open <- c(open, i)
      next
    }
    if (length(open) == 0) {
      next
    }
    if (identical(chars[seq_along(signs) + i - 1L], signs)) {
      from <- c(from, open[length(open)])
      to <- c(to, i)
    }
    open <- open[-length(open)]
  }
  # The outer one of two comes first.
  return(data.frame(from = from, to = to)[order(from), ])
}

# The characters of the cell text `x` without its marks: a data.frame with one row for each
# character, `char`, `bold`, `italic`, `script`, which is "", "superscript" or "subscript",
# and `mark`, TRUE in a highlight. A new line is cell_break. With `bold`, each character is
# bold.
cell_chars <- function(x, bold = FALSE) {
  x <- protect_signs(enc2utf8(x), paste0("\\\\", sign_pattern))
  x <- gsub("<br\\s*/?>", cell_break, x, perl = TRUE)
  chars <- strsplit(x, "")[[1]]
  script <- rep("", length(chars))
  scope <- integer(length(chars))
  sign <- logical(length(chars))
  mark <- logical(length(chars))
  spans <- mark_spans(chars)
  for (k in seq_len(nrow(spans))) {
    inside <- seq_len(spans$to[k] - spans$from[k] - 1L) + spans$from[k]
    mark[inside] <- TRUE
    # A pair of signs is in one highlight.
    scope[inside] <- k
    sign[c(spans$from[k], seq_len(nchar(mark_end)) + spans$to[k] - 1L)] <- TRUE
  }
  hits <- gregexpr(script_pattern, x, perl = TRUE)[[1]]
  for (k in seq_along(hits)[hits > 0]) {
    from <- hits[k]
    to <- from + attr(hits, "match.length")[k] - 1L
    if (scope[from] != scope[to] || any(sign[c(from, to)])) {
      next
    }
    script[seq(from, to)] <- if (chars[from] == "^") {
      "superscript"
    } else {
      "subscript"
    }
    inside <- seq(from + 1L, to - 1L)
    scope[inside] <- scope[inside] + k * (nrow(spans) + 1L)
    sign[c(from, to)] <- TRUE
  }
  stars <- star_marks(chars, scope)
  left <- !stars$mark & !sign
  return(data.frame(
    char = restore_signs(chars[left]),
    bold = stars$bold[left] | bold,
    italic = stars$italic[left],
    script = script[left],
    mark = mark[left]
  ))
}

# A sign that a backslash makes a text: one of a mark, or the bracket of a highlight.
sign_pattern <- "(?:[*^~]|<(?=br\\s*/?>)|\\[(?=.*\\]\\{\\.mark\\}))"

# The visible texts `x` as cell texts: a backslash before each sign that could be a mark.
literal_cell <- function(x) {
  return(gsub(paste0("(", sign_pattern, ")"), "\\\\\\1", x, perl = TRUE))
}

# The runs of the characters `chars` of cell_chars(): a list of vectors with one element for
# each run, `text`, `bold`, `italic`, `script` and `mark`.
char_runs <- function(chars) {
  look <- paste(chars$bold, chars$italic, chars$script, chars$mark)
  first <- c(TRUE, look[-1] != look[-length(look)])[seq_along(look)]
  text <- vapply(
    split(chars$char, cumsum(first)),
    paste,
    character(1),
    collapse = "",
    USE.NAMES = FALSE
  )
  return(list(
    text = text,
    bold = chars$bold[first],
    italic = chars$italic[first],
    script = chars$script[first],
    mark = chars$mark[first]
  ))
}

# The lines of the cell text `x`, each a value of char_runs(). An empty cell has one line
# without a run. With `bold`, each run is bold.
cell_lines <- function(x, bold = FALSE) {
  chars <- cell_chars(x, bold)
  ends <- chars$char == cell_break
  line <- cumsum(ends)
  return(lapply(seq(0, sum(ends)), function(i) {
    return(char_runs(chars[!ends & line == i, ]))
  }))
}

# The text of the cell `x` without its marks, with a space for each new line.
cell_plain <- function(x) {
  lines <- vapply(
    cell_lines(enc2utf8(x)),
    function(line) return(paste(line$text, collapse = "")),
    character(1)
  )
  return(paste(lines, collapse = " "))
}

# The Markdown copy --------------------------------------------------------------

# The lines of the Markdown copy of the table `tab` of table_parts(): the caption, a pipe
# table and the note. With `marked`, for a render, a comment stands around the caption and the
# note, so the rule document_sections knows them in the .md.
markdown_lines <- function(tab, marked = FALSE) {
  # The marks of a spanner and of a column are read apart, as in Word.
  read <- function(x) return(vapply(x, cell_markdown, character(1)))
  over <- c("", paste0(read(tab$spanners), ": ", recycle0 = TRUE))[tab$over + 1]
  head <- c(read(tab$group_names), paste0(over, read(tab$head)))
  cells <- cbind(tab$groups, tab$cells)
  bold <- which(tab$bold)
  line <- function(x) return(paste0("| ", paste(x, collapse = " | "), " |"))
  shown <- array(vapply(cells, cell_markdown, character(1)), dim(cells))
  shown[bold, ] <- vapply(
    cells[bold, ],
    cell_markdown,
    character(1),
    bold = TRUE
  )
  right <- c(rep(FALSE, ncol(tab$groups)), right_columns(tab))
  put <- function(what, lines) {
    if (!marked) {
      return(lines)
    }
    return(c(paste0("<!-- ", what, " -->"), "", lines, "", "<!-- end -->"))
  }
  return(c(
    if (!is.null(tab$caption)) c(put("table caption", tab$caption), ""),
    line(head),
    line(ifelse(right, "---:", ":---")),
    apply(shown, 1, line),
    if (!is.null(tab$note)) c("", put("table note", note_lines(tab$note)))
  ))
}

# The paragraphs `note` with a blank line between them.
note_lines <- function(note) {
  return(utils::head(as.vector(rbind(note, "")), -1))
}

# The cell text `x` as Markdown that Pandoc reads as the same text with the same marks. With
# `bold`, all of it is bold.
cell_markdown <- function(x, bold = FALSE) {
  chars <- cell_chars(trimws(x), bold)
  # The mark that changes less often is the outer one, so fewer stars touch.
  marks <- c("bold", "italic")
  changes <- vapply(
    marks,
    function(m) return(sum(chars[[m]][-1] != chars[[m]][-nrow(chars)])),
    integer(1)
  )
  # A highlight is the outermost, because no pair of stars crosses its end.
  return(marked_chars(chars, c("mark", marks[order(changes)])))
}

# The signs of each mark in Markdown.
mark_signs <- list(
  bold = c("**", "**"),
  italic = c("*", "*"),
  mark = c("[", mark_end)
)

# The characters `chars` of cell_chars() as Markdown with the marks `marks`, names of
# mark_signs, of which the first is the outer one.
marked_chars <- function(chars, marks) {
  if (length(marks) == 0) {
    return(script_markdown(char_runs(chars)))
  }
  on <- chars[[marks[1]]]
  parts <- vapply(
    split(chars, cumsum(c(TRUE, on[-1] != on[-length(on)])[seq_along(on)])),
    function(p) {
      text <- marked_chars(p, marks[-1])
      if (!p[[marks[1]]][1]) {
        return(text)
      }
      return(marked_text(text, mark_signs[[marks[1]]]))
    },
    character(1)
  )
  # Between two marks that touch, an empty span keeps their stars apart.
  left <- parts[-length(parts)]
  touch <- endsWith(left, "*") &
    !endsWith(left, "\\*") &
    startsWith(parts[-1], "*")
  between <- c(ifelse(touch, empty_span, ""), "")[seq_along(parts)]
  return(paste0(parts, between, collapse = ""))
}

# An empty span of Pandoc, which leaves nothing in the document.
empty_span <- "[]{}"

# The Markdown `x` between the two signs `signs`. A space at an end of it goes outside,
# because no mark of Pandoc starts or ends with one.
marked_text <- function(x, signs) {
  inside <- trimws(x, whitespace = "(?:[ \t]|<br>)")
  if (!nzchar(inside)) {
    return(x)
  }
  at <- regexpr(inside, x, fixed = TRUE)
  return(paste0(
    substr(x, 1, at - 1),
    signs[1],
    inside,
    signs[2],
    substring(x, at + nchar(inside))
  ))
}

# The runs `runs` of char_runs() as Markdown, without the marks for bold and italic.
script_markdown <- function(runs) {
  parts <- vapply(
    seq_along(runs$text),
    function(i) {
      text <- markdown_text(runs$text[i])
      tag <- c(superscript = "sup", subscript = "sub")[runs$script[i]]
      if (is.na(tag)) {
        return(text)
      }
      if (reads_twice(runs$text[i])) {
        return(paste0("<", tag, ">", text, "</", tag, ">"))
      }
      sign <- if (tag == "sup") "^" else "~"
      return(paste0(sign, text, sign))
    },
    character(1)
  )
  return(paste(parts, collapse = ""))
}

# TRUE when Pandoc changes the text `x` between "^" or "~" although each of its signs has a
# backslash, because it reads that text twice. A lone star stays.
reads_twice <- function(x) {
  other <- gsub("*", "", x, fixed = TRUE)
  return(markdown_text(other) != other || grepl("\\*[^*]+\\*", x))
}

# The text `x` with a backslash before each sign that Pandoc reads as markup.
markdown_text <- function(x) {
  # When Pandoc writes an .md, it drops the punctuation mark after a backslash of the text.
  # An empty span between the two keeps it. Its place is that of a character which no cell
  # has.
  x <- gsub("\\\\(?=[\\p{P}\\p{S}])", "\\\\\u2029", enc2utf8(x), perl = TRUE)
  x <- gsub("([][\\\\`*_{}<>^~$@|&\"'])", "\\\\\\1", x, perl = TRUE)
  # Pandoc makes a dash of "--" and one character of "...".
  x <- gsub("(?<=-)-", "\\\\-", x, perl = TRUE)
  x <- gsub("...", "\\...", x, fixed = TRUE)
  x <- gsub("\u2029", empty_span, x, fixed = TRUE)
  return(gsub(cell_break, "<br>", x, fixed = TRUE))
}
