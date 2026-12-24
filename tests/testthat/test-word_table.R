# word_table(): its arguments, the Markdown copy, the XML for Word, and what a render does
# with its tables.

# The arguments ------------------------------------------------------------------

test_that("word_table() stops on a column that is no text, and takes a factor and NA", {
  expect_error(
    word_table(data.frame(A = "x", N = 1.5)),
    "The table: the column \"N\" has the class numeric. Format it as text first",
    fixed = TRUE
  )
  got <- word_table(data.frame(A = factor(c("x", NA))))
  expect_identical(as.character(got)[3:4], c("| x |", "|  |"))
  node <- word_node(data.frame(A = factor(c("x", NA))))
  expect_identical(word_cells(node), list("A", "x", ""))
  expect_error(
    word_table(1),
    "`x` must be a data.frame, or one string",
    fixed = TRUE
  )
})

test_that("word_table() stops on an empty table", {
  expect_error(
    word_table(data.frame(A = character(0))),
    "is empty: it has 0 rows and 1 columns",
    fixed = TRUE
  )
  expect_error(
    word_table(data.frame(A = "x"), group = "A"),
    "is empty: it has 1 rows and 0 columns",
    fixed = TRUE
  )
})

test_that("word_table() stops on a control character", {
  for (x in list(
    data.frame(A = "a\tb"),
    data.frame(A = "a\nb"),
    data.frame(`A\n` = "a", check.names = FALSE)
  )) {
    expect_error(word_table(x), "has a control character", fixed = TRUE)
  }
  expect_error(
    word_table(data.frame(A = "a"), spanners = list("S\n" = "A")),
    "control character",
    fixed = TRUE
  )
})

test_that("word_table() stops on a caption, a note, a bold row or landscape of another form", {
  x <- data.frame(A = "a")
  expect_error(
    word_table(x, caption = "a\n\nb"),
    "`caption` must be NULL or one",
    fixed = TRUE
  )
  expect_error(
    word_table(x, caption = c("a", "b")),
    "`caption` must be",
    fixed = TRUE
  )
  message <- "`caption` or `note` has a control character"
  for (bad in c("a\001b", "a\tb")) {
    expect_error(word_table(x, caption = bad), message, fixed = TRUE)
    expect_error(word_table(x, note = c("a", bad)), message, fixed = TRUE)
  }
  # A line end in the caption is a space.
  expect_identical(as.character(word_table(x, caption = "a\n b"))[1], "a b")
  expect_error(
    word_table(x, note = ""),
    "`note` must be NULL or strings",
    fixed = TRUE
  )
  expect_error(
    word_table(x, bold = 2),
    "`bold` must be numbers of rows from 1 to 1",
    fixed = TRUE
  )
  expect_error(
    word_table(x, landscape = NA),
    "`landscape` must be TRUE or FALSE",
    fixed = TRUE
  )
})

test_that("word_table() stops when the rows of a group are apart, and a lower group can come again under another upper group", {
  x <- data.frame(U = c("a", "a", "b", "b"), L = c("w", "m", "w", "m"), V = "1")
  expect_no_error(word_table(x, group = c("U", "L")))
  expect_error(
    word_table(x, group = "L"),
    "the rows of the group \"w\" are not next to each other",
    fixed = TRUE
  )
  x$U <- "a"
  expect_error(
    word_table(x, group = c("U", "L")),
    "the rows of the group \"w\" are not next to each other",
    fixed = TRUE
  )
  # A row without a group between two rows of one group parts them.
  y <- data.frame(G = c("a", NA, "a"), V = "1")
  expect_error(word_table(y, group = "G"), "the group \"a\"", fixed = TRUE)
  z <- data.frame(U = c("a", ""), L = c("", "w"), V = "1")
  expect_error(
    word_table(z, group = c("U", "L")),
    "row 2 has the lower group \"w\" and no upper group",
    fixed = TRUE
  )
  expect_error(word_table(y, group = "H"), "has 0 columns \"H\"", fixed = TRUE)
  expect_error(
    word_table(y, group = c("G", "G")),
    "`group` must be one or two names",
    fixed = TRUE
  )
})

test_that("word_table() stops on a spanner whose columns are absent, apart or in another spanner", {
  x <- data.frame(A = "a", B = "b", G = "g", C = "c")
  expect_no_error(word_table(x, spanners = list(S = c("A", "B"))))
  # The column of the group leaves the table, so B and C are next to each other.
  expect_no_error(word_table(x, group = "G", spanners = list(S = c("B", "C"))))
  stops <- function(spanners, message, ...) {
    return(expect_error(
      word_table(x, spanners = spanners, ...),
      message,
      fixed = TRUE
    ))
  }
  stops(list(S = "D"), "names the column \"D\", which is not there")
  stops(list(S = c("A", "C")), "holds columns that are not next to each other")
  stops(
    list(S = "A", T = c("A", "B")),
    "holds the column \"A\", which another spanner holds"
  )
  stops(list(S = "G"), "holds a column of `group`", group = "G")
  stops(
    list(S = 5),
    "needs names of columns, or different numbers of columns from 1 to 4"
  )
  stops(list(S = c("A", "A")), "names the column \"A\" twice")
  stops(list("A"), "`spanners` must be a named list")
})

test_that("two columns can have one name under different spanners, by number, and not under one", {
  x <- stats::setNames(data.frame("a", "1", "2"), c("Item", "EPDS", "EPDS"))
  got <- word_table(x, spanners = list("6 weeks" = 2, "6 months" = 3))
  expect_identical(
    as.character(got)[1],
    "| Item | 6 weeks: EPDS | 6 months: EPDS |"
  )
  expect_error(word_table(x), "has two columns \"EPDS\"", fixed = TRUE)
  expect_error(
    word_table(x, spanners = list(S = 2:3)),
    "has two columns \"EPDS\"",
    fixed = TRUE
  )
  expect_error(
    word_table(x, spanners = list(S = "EPDS")),
    "more than one column has this name. Give their numbers",
    fixed = TRUE
  )
  node <- word_node(x, spanners = list("6 weeks" = 2, "6 months" = 3))
  expect_identical(
    word_cells(node)[1:2],
    list(c("Item", "6 weeks", "6 months"), c("", "EPDS", "EPDS"))
  )
})

# A table of a block --------------------------------------------------------------

# word_table() on the table tab_1_weekly of the project `home`.
project_table <- function(home, ...) {
  return(word_table(
    "tab_1_weekly",
    path = file.path(home, "results/v001/blocks.qs2"),
    blocks_file = file.path(home, "manuscript/blocks.R"),
    ...
  ))
}

test_that("a table by name is that of its block and formatter, and stops as txt() does when the results changed", {
  home <- withr::local_tempdir()
  write_path_sources(home)
  write_path_results(home)
  make_path_blocks(home)
  expect_identical(
    as.character(project_table(home))[c(1, 3)],
    c("| Week | Mean |", "| 1 | 1.00 (95% CI 0.50 to 3.50) |")
  )
  # The message names the table when it has no caption.
  change_file(home, "manuscript/formatters.R", "as.character(x$week)", "x$week")
  expect_error(
    project_table(home),
    "The table \"tab_1_weekly\": the column \"Week\"",
    fixed = TRUE
  )
  write_path_results(home, est = 0.5)
  old <- function(code) return(conditionMessage(expect_error(code)))
  expect_identical(
    old(project_table(home)),
    old(txt(
      "slope",
      path = file.path(home, "results/v001/blocks.qs2"),
      blocks_file = file.path(home, "manuscript/blocks.R")
    ))
  )
})

test_that("a table by name needs path and blocks_file, a block with this table, and a data.frame", {
  home <- withr::local_tempdir()
  write_path_sources(home)
  write_path_results(home)
  make_path_blocks(home)
  file <- file.path(home, "manuscript/blocks.R")
  path <- file.path(home, "results/v001/blocks.qs2")
  expect_error(
    word_table("tab_1_weekly"),
    "needs `path` and `blocks_file`",
    fixed = TRUE
  )
  expect_error(
    word_table("tab_2_weekly", path = path, blocks_file = file),
    "No block has the table \"tab_2_weekly\" in ",
    fixed = TRUE
  )
  change_file(
    home,
    "manuscript/blocks.R",
    "format = \"weekly\"",
    "format = \"ci\""
  )
  expect_error(
    project_table(home),
    "needs a formatter that returns a data.frame",
    fixed = TRUE
  )
})

test_that("a table by name is the one of its block, when two blocks have a table", {
  home <- withr::local_tempdir()
  write_path_sources(home)
  other <- c(
    "blocks <- list(",
    "  first = writeit::block(function(results) return(results$weekly[3:2, ]),",
    "    format = \"weekly\", table = writeit::table_sheet(\"tab_2_weekly\")),"
  )
  write_lines(home, "manuscript/blocks.R", c(other, path_blocks[-1]))
  write_path_results(home)
  make_path_blocks(home)
  weeks <- function(name) {
    got <- word_table(
      name,
      path = file.path(home, "results/v001/blocks.qs2"),
      blocks_file = file.path(home, "manuscript/blocks.R")
    )
    return(as.character(got)[-(1:2)])
  }
  row <- function(week) {
    return(sprintf("| %d | %d.00 (95%% CI 0.50 to 3.50) |", week, week))
  }
  expect_identical(weeks("tab_1_weekly"), row(1:3))
  expect_identical(weeks("tab_2_weekly"), row(3:2))
})

test_that("two blocks that swap their table names make a draft old", {
  home <- withr::local_tempdir()
  code <- function(first, second) {
    one <- function(name, table) {
      return(paste0(
        "  ",
        name,
        " = writeit::block(\n",
        "    function(results) return(results$weekly),\n",
        "    format = \"weekly\",\n",
        "    table = writeit::table_sheet(\"",
        table,
        "\")\n  )"
      ))
    }
    return(c(
      "blocks <- list(",
      paste0(one("a", first), ","),
      one("b", second),
      ")"
    ))
  }
  write_path_sources(home)
  write_path_results(home)
  digest <- function(first, second) {
    write_lines(home, "manuscript/blocks.R", code(first, second))
    make_path_blocks(home)
    return(rendered_record(
      home,
      "manuscript/blocks.R",
      "results/v001/blocks.qs2",
      NULL
    ))
  }
  now <- digest("tab_1_weekly", "tab_2_weekly")
  swapped <- digest("tab_2_weekly", "tab_1_weekly")
  expect_false(now[["code"]] == swapped[["code"]])
  expect_identical(now[["numbers"]], swapped[["numbers"]])
  expect_identical(digest("tab_1_weekly", "tab_2_weekly"), now)
})

test_that("two tables swap their numbers, and each old word_table() call stops", {
  home <- withr::local_tempdir()
  write_path_sources(home)
  code <- function(first, second) {
    one <- function(name, rows, table) {
      return(paste0(
        name,
        " = writeit::block(function(results) return(results$weekly[",
        rows,
        ", ]), format = \"weekly\", table = writeit::table_sheet(\"",
        table,
        "\"))"
      ))
    }
    return(paste0(
      "blocks <- list(",
      one("a", "1:2", first),
      ", ",
      one("b", "3", second),
      ")"
    ))
  }
  weeks <- function(name) {
    got <- word_table(
      name,
      path = file.path(home, "results/v001/blocks.qs2"),
      blocks_file = file.path(home, "manuscript/blocks.R")
    )
    return(length(got) - 2L)
  }
  write_lines(home, "manuscript/blocks.R", code("tab_1_early", "tab_2_late"))
  write_path_results(home)
  make_path_blocks(home)
  expect_identical(weeks("tab_1_early"), 2L)
  expect_identical(weeks("tab_2_late"), 1L)
  # The swap needs no new values.
  write_lines(home, "manuscript/blocks.R", code("tab_2_early", "tab_1_late"))
  for (old in c("tab_1_early", "tab_2_late")) {
    expect_error_full(
      weeks(old),
      paste0(
        "No block has the table \"",
        old,
        "\" in ",
        file.path(home, "manuscript/blocks.R"),
        ". Its tables are \"tab_2_early\", \"tab_1_late\". A block declares one ",
        "with table = writeit::table_sheet()."
      )
    )
  }
  expect_identical(weeks("tab_2_early"), 2L)
  # A number alone names no table, in a call and in blocks.R.
  form <- paste(
    "must be tab_N_<name>, tab_sN_<name> or tab_edN_<name>, such as",
    "tab_1_weekly, with lower-case letters, digits and _ only"
  )
  expect_error_full(weeks("tab_1"), paste0("The table \"tab_1\" ", form, "."))
  write_lines(home, "manuscript/blocks.R", code("tab_1", "tab_2_late"))
  expect_error(
    weeks("tab_2_late"),
    paste0(
      "blocks.R:1: the element \"a\" of blocks: the name of its table ",
      form
    ),
    fixed = TRUE
  )
})

# The text of the cells -----------------------------------------------------------

test_that("the marks of a cell are bold, italic, superscript and subscript, and a sign without a partner is text", {
  runs <- function(x) return(cell_lines(x)[[1]])
  expect_identical(
    runs("a **b** *c* ***d*** e^f^ H~2~O"),
    list(
      text = c("a ", "b", " ", "c", " ", "d", " e", "f", " H", "2", "O"),
      bold = c(FALSE, TRUE, FALSE, FALSE, FALSE, TRUE, rep(FALSE, 5)),
      italic = c(rep(FALSE, 3), TRUE, FALSE, TRUE, rep(FALSE, 5)),
      script = c(rep("", 7), "superscript", "", "subscript", ""),
      mark = rep(FALSE, 11)
    )
  )
  signs <- c(
    "14.2*",
    "14.2* (8.5*)",
    "14.2*, 3.1*",
    "0.01**, 0.03**",
    "~12 to ~15",
    "2 * 3 * 4",
    "a^b",
    "<i>x</i> _y_ [z](w) `v` &amp;",
    "a\\b"
  )
  for (x in signs) {
    expect_identical(runs(x)$text, x, info = x)
  }
  expect_identical(
    cell_plain("\\*a\\* \\^b\\^ \\~c\\~ \\<br>"),
    "*a* ^b^ ~c~ <br>"
  )
  expect_identical(runs("0.04^*^")$text, c("0.04", "*"))
  expect_identical(
    lengths(lapply(cell_lines("a<br>**b<br/>c**"), function(l) return(l$bold))),
    c(1L, 1L, 1L)
  )
  expect_identical(cell_plain("a<br>**b<br />c**"), "a b c")
})

test_that("Pandoc reads the Markdown copy as the text and the marks of the cells", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  cells <- c(
    "a **b** *c* ***d***",
    "93^a^ H~2~O",
    "14.2*, 3.1*",
    "0.04^*^",
    "A|B & C < D",
    "\"q\" 'r' -- ... --- $x$ @y #z",
    "<i>x</i> _y_ [z](w) `v` &amp; a\\b \\*",
    "~12 to ~15",
    paste0("1.23 (0.98", chr(0x2013), "1.54)", chr(0x2020)),
    "https://example.org",
    "\\(x\\) \\, y",
    "z^'^ z~\"~",
    "1.2*<br>3.4*",
    "*i***b**"
  )
  folder <- withr::local_tempdir()
  md <- file.path(folder, "in.md")
  writeLines(
    enc2utf8(as.character(word_table(data.frame(A = cells)))),
    md,
    useBytes = TRUE
  )
  rmarkdown::pandoc_convert(
    md,
    to = "html",
    from = "markdown",
    output = "out.html",
    wd = folder
  )
  html <- xml2::read_html(file.path(folder, "out.html"), encoding = "UTF-8")
  breaks <- xml2::xml_find_all(html, "//br")
  xml2::xml_text(breaks) <- rep(" ", length(breaks))
  got <- xml2::xml_text(xml2::xml_find_all(html, "//tbody/tr/td"))
  expect_identical(
    # Pandoc breaks a long line of HTML, on Windows with "\r\n".
    gsub(paste0("\r?\n|", chr(0xa0)), " ", got),
    vapply(cells, cell_plain, character(1), USE.NAMES = FALSE)
  )
  marks <- function(tag) {
    return(xml2::xml_text(xml2::xml_find_all(html, paste0("//td//", tag))))
  }
  expect_identical(marks("strong"), c("b", "d", "b"))
  expect_identical(marks("em"), c("c", "d", "i"))
  expect_identical(marks("sup"), c("a", "*", "'"))
  expect_identical(marks("sub"), c("2", "\""))
  # The rendered .md keeps each cell too.
  rmarkdown::pandoc_convert(
    md,
    to = "gfm",
    from = "markdown",
    output = "out.md",
    wd = folder
  )
  text <- norm_text(paste(
    readLines(file.path(folder, "out.md"), encoding = "UTF-8"),
    collapse = "\n"
  ))
  for (cell in cells) {
    expect_true(string_found(cell, text), info = cell)
  }
})

test_that("the package exports word_table()", {
  ns <- readLines(system.file("NAMESPACE", package = "writeit"))
  expect_true("export(word_table)" %in% ns)
})

test_that("the marks of a spanner and of a column are read apart, in Word and in the Markdown copy", {
  x <- stats::setNames(data.frame("a", "12", "13"), c("Set*", "Mean*", "**P**"))
  spanners <- list("*Rate" = 2:3)
  got <- as.character(word_table(x, spanners = spanners))
  expect_identical(got[1], "| Set\\* | \\*Rate: Mean\\* | \\*Rate: **P** |")
  expect_identical(
    word_cells(word_node(x, spanners = spanners))[1:2],
    list(c("Set*", "*Rate"), c("", "Mean*", "P"))
  )
  # The name of a group column too.
  names(x)[1] <- "*G"
  got <- as.character(word_table(x, spanners = spanners, group = "*G"))
  expect_identical(got[1], "| \\*G | \\*Rate: Mean\\* | \\*Rate: **P** |")
})

test_that("stars are read as CommonMark reads them, and a new line does not hold a mark open", {
  runs <- function(x) {
    got <- cell_lines(x)[[1]]
    look <- paste0(ifelse(got$bold, "b", ""), ifelse(got$italic, "i", ""))
    return(paste0(look, "<", got$text, ">", collapse = ""))
  }
  expect_identical(runs("**a *b***"), "b<a >bi<b>")
  expect_identical(runs("***a** b*"), "bi<a>i< b>")
  expect_identical(runs("**a***b*"), "b<a>i<b>")
  expect_identical(runs("****a*"), "<***>i<a>")
  expect_identical(runs("*a**b**c*"), "i<a>bi<b>i<c>")
  expect_identical(cell_plain("1.2*<br>3.4*"), "1.2* 3.4*")
  expect_identical(cell_markdown("1.2*<br>3.4*"), "1.2\\*<br>3.4\\*")
  # Two marks that touch.
  expect_identical(cell_markdown("**a***b*"), "**a**[]{}*b*")
})

# The Markdown copy ----------------------------------------------------------------

test_that("outside a render, word_table() gives the caption, one line for each row and the note", {
  got <- word_table(
    small_table(),
    caption = "**Table 1.** Rates. More.",
    note = c("One.", "Two."),
    group = "Set",
    spanners = list("6 weeks" = c("N", "P")),
    bold = 4
  )
  expect_s3_class(got, "knitr_kable")
  expect_identical(
    as.character(got),
    c(
      "**Table 1.** Rates. More.",
      "",
      "| Set | Outcome | 6 weeks: N | 6 weeks: P |",
      "| :--- | :--- | ---: | ---: |",
      "| Women | Low mood | 12 (4.1) | 0.21 |",
      "| Women | Poor sleep | 30 (10.2) | \\<0.001 |",
      "| Men | Low mood | 9 (3.8) | Reference |",
      "|  | **All** | **51 (6.1)** |  |",
      "",
      "One.",
      "",
      "Two."
    )
  )
  expect_identical(read_caption(as.character(got)[1])$title, "Rates")
  expect_output(print(got), "| Women | Low mood |", fixed = TRUE)
  # Another format than docx has the same table, with a comment around its caption and its note.
  local_mocked_bindings(
    pandoc_to = function(...) return("html"),
    .package = "knitr"
  )
  expect_identical(
    word_table(small_table(), landscape = TRUE),
    word_table(small_table())
  )
  marked <- word_table(
    small_table(),
    caption = "Rates.",
    note = c("One.", "Two.")
  )
  expect_identical(
    grep("^[|]", as.character(marked), value = TRUE, invert = TRUE),
    c(
      "<!-- table caption -->",
      "",
      "Rates.",
      "",
      "<!-- end -->",
      "",
      "",
      "<!-- table note -->",
      "",
      "One.",
      "",
      "Two.",
      "",
      "<!-- end -->"
    )
  )
})

test_that("a bold row with a bold part is bold once", {
  expect_identical(cell_markdown("a **b** c", bold = TRUE), "**a b c**")
  expect_identical(cell_markdown(" a ", bold = TRUE), "**a**")
  expect_identical(cell_markdown("", bold = TRUE), "")
})

# The look in Word ------------------------------------------------------------------

test_that("each property of a Word table is in the order of the schema", {
  x <- small_table()
  x$P[1] <- "***0.21***^a^"
  node <- word_node(
    x,
    caption = "A",
    group = "Set",
    spanners = list(S = c("N", "P"))
  )
  styles <- xml2::read_xml(sub(
    "<w:style ",
    "<w:style xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\" ",
    styles_table_note,
    fixed = TRUE
  ))
  for (tag in names(word_schema)) {
    found <- c(
      xml2::xml_find_all(node, paste0(".//w:", tag)),
      xml2::xml_find_all(styles, paste0(".//w:", tag))
    )
    expect_gt(length(found), 0)
  }
  expect_schema_order(node)
  expect_schema_order(styles)
})

test_that("a Word table has the header, the shades, the rules and the sizes of the look", {
  node <- word_node(
    small_table(),
    group = "Set",
    spanners = list("6 weeks" = c("N", "P")),
    bold = 4
  )
  # Two header rows, two groups with their rows, and the total.
  expect_identical(
    word_cells(node),
    list(
      c("Outcome", "6 weeks"),
      c("", "N", "P"),
      "Women",
      c("Low mood", "12 (4.1)", "0.21"),
      c("Poor sleep", "30 (10.2)", "<0.001"),
      "Men",
      c("Low mood", "9 (3.8)", "Reference"),
      c("All", "51 (6.1)", "")
    )
  )
  row <- function(i, path, attr = "val") {
    return(word_attr(node, sprintf("w:tr[%d]%s", i, path), attr))
  }
  fill <- "/w:tc/w:tcPr/w:shd"
  expect_identical(
    unlist(lapply(1:8, row, fill, "fill")),
    c(rep("DFEBF1", 5), "EDF3F6", "EDF3F6")
  )
  expect_identical(unique(word_attr(node, ".//w:sz")), "18")
  expect_identical(
    length(xml2::xml_find_all(node, "w:tr/w:trPr/w:tblHeader")),
    2L
  )
  expect_identical(
    length(xml2::xml_find_all(node, "w:tr/w:trPr/w:cantSplit")),
    8L
  )
  # The bold runs: the header, the groups and the last row.
  bold <- xml2::xml_text(xml2::xml_find_all(node, ".//w:r[w:rPr/w:b]"))
  expect_identical(
    gsub(chr(0xa0), " ", bold, fixed = TRUE),
    c("Outcome", "6 weeks", "N", "P", "Women", "Men", "All", "51 (6.1)")
  )
  # The rules: 1 pt above the header, below it and below the last row, and a thin one under
  # the spanner.
  edge <- function(i, side) {
    return(row(i, paste0("/w:tc/w:tcPr/w:tcBorders/w:", side), "sz"))
  }
  expect_identical(edge(1, "top"), c("8", "8"))
  expect_identical(edge(1, "bottom"), c("8", "4"))
  expect_identical(edge(2, "top"), c(NA, "4", "4"))
  expect_identical(edge(2, "bottom"), c("8", "8", "8"))
  expect_identical(edge(3, "top"), "8")
  for (i in 3:7) {
    expect_true(all(is.na(edge(i, "bottom"))))
  }
  expect_true(all(is.na(unlist(lapply(4:8, edge, "top")))))
  expect_identical(edge(8, "bottom"), c("8", "8", "8"))
  expect_identical(
    unique(word_attr(node, ".//w:tcBorders/w:left | .//w:tcBorders/w:right")),
    "nil"
  )
  # The padding of a cell is 5 pt and 2 pt, and its text is in the middle.
  margin <- function(side) {
    return(word_attr(node, paste0("w:tblPr/w:tblCellMar/w:", side), "w"))
  }
  expect_identical(
    vapply(c("left", "right", "top", "bottom"), margin, "", USE.NAMES = FALSE),
    c("100", "100", "40", "40")
  )
  expect_identical(unique(word_attr(node, ".//w:vAlign")), "center")
  # The numeric columns are on the right with their header, and the spanner is in the middle.
  expect_identical(row(1, "/w:tc/w:p/w:pPr/w:jc"), c("left", "center"))
  expect_identical(row(2, "/w:tc/w:p/w:pPr/w:jc"), c("left", "right", "right"))
  expect_identical(row(4, "/w:tc/w:p/w:pPr/w:jc"), c("left", "right", "right"))
  expect_identical(row(3, "/w:tc/w:p/w:pPr/w:jc"), "left")
})

test_that("each paragraph of a cell gives its own spacing and indent", {
  node <- word_node(small_table(), group = "Set")
  paragraphs <- xml2::xml_find_all(node, ".//w:p")
  spacing <- xml2::xml_find_all(node, ".//w:p/w:pPr/w:spacing")
  expect_identical(length(spacing), length(paragraphs))
  for (attr in list(
    c("before", "0"),
    c("after", "0"),
    c("line", "240"),
    c("lineRule", "auto")
  )) {
    got <- unique(xml2::xml_attr(spacing, attr[1]))
    expect_identical(got, attr[2], info = attr[1])
  }
  indent <- xml2::xml_find_all(node, ".//w:p/w:pPr/w:ind")
  expect_identical(length(indent), length(paragraphs))
  expect_identical(unique(xml2::xml_attr(indent, "firstLine")), "0")
})

test_that("the header cell of a column without a spanner is merged over both header rows", {
  node <- word_node(
    data.frame(A = "a", B = "b", C = "c"),
    spanners = list(S = "B")
  )
  merge <- function(row, column) {
    path <- sprintf("w:tr[%d]/w:tc[%d]/w:tcPr/w:vMerge", row, column)
    return(word_attr(node, path))
  }
  for (column in c(1, 3)) {
    expect_identical(
      merge(1, column),
      "restart",
      info = paste("column", column)
    )
    expect_identical(
      merge(2, column),
      "continue",
      info = paste("column", column)
    )
  }
  expect_identical(merge(1, 2), character(0))
  expect_identical(merge(2, 2), character(0))
})

test_that("a table that fits at 8 pt only has 8 pt in each run and each paragraph mark", {
  wide <- strrep("0", 44)
  x <- data.frame(G = "Group", A = c(wide, "1^a^"), B = c(wide, ""))
  node <- word_node(x, group = "G", spanners = list(S = "B"))
  rows <- c(
    "header" = 1,
    "second header" = 2,
    "group" = 3,
    "body" = 4,
    "superscript" = 5
  )
  for (name in names(rows)) {
    row <- xml2::xml_find_first(node, sprintf("w:tr[%d]", rows[[name]]))
    runs <- xml2::xml_find_all(row, ".//w:r")
    marks <- xml2::xml_find_all(row, ".//w:p")
    expect_gt(length(runs), 0)
    for (tag in c("w:sz", "w:szCs")) {
      size <- function(nodes, path) {
        found <- xml2::xml_find_first(nodes, paste0(path, tag))
        return(unique(xml2::xml_attr(found, "val")))
      }
      expect_identical(
        size(runs, "w:rPr/"),
        "16",
        info = paste(name, "run", tag)
      )
      expect_identical(
        size(marks, "w:pPr/w:rPr/"),
        "16",
        info = paste(name, "paragraph mark", tag)
      )
    }
  }
  script <- "w:tr[5]//w:r[w:rPr/w:vertAlign]"
  expect_identical(word_attr(node, paste0(script, "/w:rPr/w:sz")), "16")
})

test_that("one header row without spanners has both rules, and one column has no grid span", {
  node <- word_node(data.frame(A = "x"))
  expect_identical(
    word_attr(
      node,
      "w:tr[1]/w:tc/w:tcPr/w:tcBorders/w:*[self::w:top or self::w:bottom]",
      "sz"
    ),
    c("8", "8")
  )
  expect_identical(
    length(xml2::xml_find_all(node, ".//w:gridSpan | .//w:vMerge")),
    0L
  )
  expect_identical(word_cells(node), list("A", "x"))
  expect_identical(grid_widths(node), 9026L)
})

test_that("the rows of a group are indented by its level, and a total without a group is not", {
  x <- data.frame(
    U = c("a", "a", "a", "", "b"),
    L = c("w", "m", "", "", "w"),
    V = c("one", "two", "three", "four", "five")
  )
  node <- word_node(x, group = c("U", "L"))
  first <- word_attr(node, "w:tr/w:tc[1]/w:p/w:pPr/w:ind", "left")
  text <- vapply(word_cells(node), function(r) return(r[1]), "")
  expect_identical(
    text,
    c("V", "a", "w", "one", "m", "two", "three", "four", "b", "w", "five")
  )
  expect_identical(
    first,
    c("0", "0", "180", "360", "180", "360", "180", "0", "0", "180", "360")
  )
  fill <- word_attr(node, "w:tr/w:tc[1]/w:tcPr[w:shd]/w:shd", "fill")
  expect_identical(
    fill,
    c("DFEBF1", "DFEBF1", "EDF3F6", "EDF3F6", "DFEBF1", "EDF3F6")
  )
})

test_that("a lower group has a row again when only its upper group is new", {
  x <- data.frame(U = c("a", "b"), L = "w", V = c("1", "2"))
  first <- vapply(
    word_cells(word_node(x, group = c("U", "L"))),
    function(r) return(r[1]),
    ""
  )
  expect_identical(first, c("V", "a", "w", "1", "b", "w", "2"))
})

test_that("the first column of a table with groups is on the left, so a number in it shows the indent", {
  x <- data.frame(G = c("a", NA), N = c("12", "13"), P = c("1", "2"))
  node <- word_node(x, group = "G")
  first <- "w:tr/w:tc[1]/w:p/w:pPr/"
  expect_identical(word_attr(node, paste0(first, "w:jc")), rep("left", 4))
  expect_identical(
    word_attr(node, paste0(first, "w:ind"), "left"),
    c("0", "0", "180", "0")
  )
  expect_identical(
    word_attr(node, "w:tr/w:tc[2]/w:p/w:pPr/w:jc"),
    rep("right", 3)
  )
  expect_identical(
    as.character(word_table(x, group = "G"))[2],
    "| :--- | :--- | ---: |"
  )
  expect_identical(
    word_attr(word_node(x[-1]), paste0(first, "w:jc")),
    rep("right", 3)
  )
})

test_that("the grid, the cells and the table have the same widths, and each row has each column", {
  node <- word_node(
    small_table(),
    group = "Set",
    spanners = list("6 weeks" = c("N", "P"))
  )
  grid <- grid_widths(node)
  expect_identical(sum(grid), 9026L)
  expect_identical(word_attr(node, "w:tblPr/w:tblW", "w"), "9026")
  expect_identical(word_attr(node, "w:tblPr/w:tblLayout", "type"), "fixed")
  for (row in xml2::xml_find_all(node, "w:tr")) {
    cells <- xml2::xml_find_all(row, "w:tc")
    span <- as.integer(xml2::xml_attr(
      xml2::xml_find_first(cells, "w:tcPr/w:gridSpan"),
      "val"
    ))
    span[is.na(span)] <- 1L
    expect_identical(sum(span), length(grid))
    ends <- cumsum(span)
    width <- as.integer(xml2::xml_attr(
      xml2::xml_find_first(cells, "w:tcPr/w:tcW"),
      "w"
    ))
    expect_identical(width, diff(c(0L, cumsum(grid)[ends])))
    # Each cell ends with a paragraph.
    expect_identical(
      xml2::xml_name(xml2::xml_find_first(cells, "*[last()]")),
      rep("p", length(cells))
    )
  }
  # The merged cell below the header has one empty paragraph.
  merged <- xml2::xml_find_all(
    node,
    ".//w:tc[w:tcPr/w:vMerge/@w:val='continue']"
  )
  expect_identical(length(merged), 1L)
  expect_identical(length(xml2::xml_find_all(merged, "w:p")), 1L)
  expect_identical(length(xml2::xml_find_all(merged, "w:p/w:r")), 0L)
})

test_that("the header and the groups stay with the next row, and so do 12 rows and not 13", {
  kept <- function(rows) {
    x <- data.frame(G = "a", V = rep("1", rows))
    node <- word_node(x, group = "G")
    return(vapply(
      xml2::xml_find_all(node, "w:tr"),
      function(r) {
        return(length(xml2::xml_find_all(r, "w:tc/w:p/w:pPr/w:keepNext")) > 0)
      },
      logical(1)
    ))
  }
  expect_identical(kept(12), c(rep(TRUE, 13), FALSE))
  expect_identical(kept(13), c(TRUE, TRUE, rep(FALSE, 13)))
})

test_that("each body row of a table of 12 rows stays with the next one, apart from the last, and none does in a table of 13 rows", {
  kept <- function(rows) {
    node <- word_node(data.frame(A = rep("1", rows), B = "x"))
    path <- "w:tr[not(w:trPr/w:tblHeader)]"
    return(vapply(
      xml2::xml_find_all(node, path),
      function(r) {
        return(length(xml2::xml_find_all(r, "w:tc/w:p/w:pPr/w:keepNext")))
      },
      integer(1)
    ))
  }
  expect_identical(kept(12), c(rep(2L, 11), 0L))
  expect_identical(kept(13), rep(0L, 13))
})

test_that("bold, italic, superscript and subscript are properties of a run in Word", {
  node <- word_node(data.frame(A = "a **b** *c* ***d*** e^f^ H~2~O"))
  runs <- function(property) {
    path <- paste0("w:tr[2]//w:r[w:rPr/", property, "]/w:t")
    return(xml2::xml_text(xml2::xml_find_all(node, path)))
  }
  expect_identical(runs("w:b"), c("b", "d"))
  expect_identical(runs("w:i"), c("c", "d"))
  expect_identical(runs("w:vertAlign[@w:val='superscript']"), "f")
  expect_identical(runs("w:vertAlign[@w:val='subscript']"), "2")
})

test_that("the header, the groups and the rows of `bold` are bold in Word, and no other row is", {
  node <- word_node(
    data.frame(G = c("g", "g"), A = c("a", "b"), B = c("c", "d")),
    group = "G",
    spanners = list(S = "B"),
    bold = 2
  )
  row <- function(i) {
    path <- paste0("w:tr[", i, "]//w:r[w:rPr/w:b and w:rPr/w:bCs]")
    return(xml2::xml_text(xml2::xml_find_all(node, path)))
  }
  expect_identical(row(1), c("A", "S"))
  expect_identical(row(2), "B")
  expect_identical(row(3), "g")
  expect_identical(row(4), character(0))
  expect_identical(row(5), c("b", "d"))
})

test_that("the text of a cell is escaped, and a new line is a new paragraph", {
  node <- word_node(data.frame(A = c("a & b < c | \"d\"", "x<br>y^2^")))
  expect_identical(word_cells(node)[[2]], "a & b < c | \"d\"")
  lines <- xml2::xml_find_all(node, "w:tr[3]/w:tc/w:p")
  expect_identical(xml2::xml_text(lines), c("x", "y2"))
  expect_identical(word_attr(node, ".//w:vertAlign"), "superscript")
})

test_that("a value has no-break spaces and the room of its padding, and its dash stays", {
  en <- chr(0x2013)
  value <- paste0("1.23 (0.98", en, "1.54), p = 0.07")
  node <- word_node(data.frame(
    A = c(value, "-0.4 (-0.9 to 0.1)"),
    B = c("6 weeks", "1.2 (0.9)")
  ))
  nb <- chr(0xa0)
  text <- xml2::xml_text(xml2::xml_find_all(node, "w:tr[position() > 1]/w:tc"))
  expect_identical(
    text,
    c(
      paste0("1.23", nb, "(0.98", en, "1.54), p", nb, "=", nb, "0.07"),
      "6 weeks",
      gsub(" ", nb, "-0.4 (-0.9 to 0.1)", fixed = TRUE),
      gsub(" ", nb, "1.2 (0.9)", fixed = TRUE)
    )
  )
  ind <- function(side) {
    return(word_attr(node, "w:tr[position() > 1]/w:tc/w:p/w:pPr/w:ind", side))
  }
  expect_identical(ind("left"), c("-60", "0", "-60", "0"))
  expect_identical(ind("right"), c("0", "0", "0", "-60"))
})

test_that("a text cell of a numeric column is on the right with its header, and a column of a checklist is not", {
  x <- data.frame(A = c("1.2 (0.9 to 1.4)", "Not estimable", "Reference"))
  jc <- "w:tr/w:tc/w:p/w:pPr/w:jc"
  expect_identical(word_attr(word_node(x), jc), rep("right", 4))
  expect_identical(as.character(word_table(x))[2], "| ---: |")
  left <- word_lines(
    table_parts(x, NULL, NULL, NULL, NULL, NULL),
    9026,
    left = TRUE
  )
  expect_identical(word_attr(tbl_node(left), jc), rep("left", 4))
})

test_that("Word cannot break 95% CI in a header, a spanner, a group and a text", {
  nb <- chr(0xa0)
  x <- data.frame(G = "All 95% CI", A = "The (95% CrI)", B = "1")
  names(x)[3] <- "Rate (95% CI)"
  node <- word_node(x, group = "G", spanners = list("With 90% CI" = 2:3))
  expect_identical(
    xml2::xml_text(xml2::xml_find_all(node, "w:tr/w:tc")),
    c(
      paste0("With 90%", nb, "CI"),
      "A",
      paste0("Rate (95%", nb, "CI)"),
      paste0("All 95%", nb, "CI"),
      paste0("The (95%", nb, "CrI)"),
      "1"
    )
  )
})

test_that("the lines for Word hold the caption, the table with its mark, and the note or 6 pt", {
  x <- data.frame(A = "x")
  lines <- word_table_docx(
    x,
    caption = "**Table 1.** A \"b\".",
    note = c("One.", "Two.")
  )
  expect_identical(
    lines[1:4],
    c(
      "::: {custom-style=\"Table Caption\"}",
      "**Table 1.** A \"b\".",
      ":::",
      ""
    )
  )
  expect_identical(
    utils::tail(lines, 6),
    c("", "::: {custom-style=\"Table Note\"}", "One.", "", "Two.", ":::")
  )
  node <- tbl_node(lines)
  # finish_docx() gives the title, from the visible caption.
  expect_identical(word_attr(node, "w:tblPr/w:tblCaption"), character(0))
  expect_identical(
    word_attr(node, "w:tblPr/w:tblDescription"),
    "writeit::word_table"
  )
  expect_false(space_paragraph %in% lines)
  expect_identical(
    utils::tail(word_table_docx(x), 2),
    c(space_paragraph, "```")
  )
  expect_match(
    space_paragraph,
    "w:line=\"120\" w:lineRule=\"exact\"",
    fixed = TRUE
  )
  wide <- word_table_docx(x, landscape = TRUE)
  expect_identical(wide[c(1, length(wide))], c("::: landscape", ":::"))
  expect_identical(grid_widths(tbl_node(wide)), 13958L)
})

test_that("word_table() takes the page of reference.docx in the working directory, and stops with the caption when it is too narrow", {
  wd <- withr::local_tempdir()
  write_docx_body(
    wd,
    "reference.docx",
    "<w:p/><w:sectPr><w:pgSz w:w=\"5000\" w:h=\"9000\"/></w:sectPr>"
  )
  expect_identical(grid_widths(word_node(data.frame(A = "x"), wd = wd)), 2120L)
  wide <- data.frame(A = strrep("0", 50))
  expect_error(
    word_table_docx(wide, caption = "**Table 2.** B.", wd = wd),
    "The table \"Table 2. B\" is too wide",
    fixed = TRUE
  )
  expect_no_error(word_table_docx(wide, wd = wd, landscape = TRUE))
})

test_that("word_table() stops in an indented chunk of a list", {
  knitr::opts_current$set(indent = "   ")
  withr::defer(knitr::opts_current$restore())
  expect_error(
    word_table_docx(data.frame(A = "x")),
    "is in a list",
    fixed = TRUE
  )
  expect_no_error(word_table(data.frame(A = "x")))
})

# The logical cells of word_table(x, group, spanners), read from its arguments alone.
logical_cells <- function(x, group = NULL, spanners = NULL) {
  own <- setdiff(seq_along(x), match(group, names(x)))
  upper <- names(x)[own]
  lower <- character(0)
  for (name in names(spanners)) {
    at <- match(spanners[[name]], own)
    lower <- c(lower, upper[at])
    upper[at] <- c(name, rep(NA, length(at) - 1))
  }
  out <- c(upper[!is.na(upper)], lower)
  before <- ""
  for (r in seq_len(nrow(x))) {
    now <- as.character(unlist(x[r, group]))
    now[is.na(now)] <- ""
    new <- vapply(
      seq_along(now),
      function(k) return(!identical(now[seq_len(k)], before[seq_len(k)])),
      logical(1)
    )
    out <- c(out, now[new & nzchar(now)], as.character(unlist(x[r, own])))
    before <- now
  }
  out[is.na(out)] <- ""
  return(vapply(out, cell_plain, character(1), USE.NAMES = FALSE))
}

# Expects each piece of a cell of `node` that does not break to fit in its cell. A
# superscript is narrower than this measure, so the cells with one are left out.
expect_pieces_fit <- function(node, info) {
  path <- "w:tr[count(w:tc) > 1]/w:tc[w:p/w:r and not(.//w:vertAlign)]"
  for (cell in xml2::xml_find_all(node, path)) {
    lines <- xml2::xml_text(xml2::xml_find_all(cell, "w:p"))
    words <- unlist(strsplit(lines, " ", fixed = TRUE))
    bold <- rep(length(xml2::xml_find_all(cell, ".//w:b")) > 0, length(words))
    size <- as.numeric(word_attr(cell, "w:p[1]/w:pPr/w:rPr/w:sz")) / 2
    needed <- max(text_inches(words, bold, rep("", length(words)))) *
      size *
      1440
    indent <- max(0, as.numeric(word_attr(cell, "w:p[1]/w:pPr/w:ind", "left")))
    width <- as.numeric(word_attr(cell, "w:tcPr/w:tcW", "w"))
    expect_lte(
      needed + indent + 2 * cell_side,
      width,
      label = paste(info, lines[1])
    )
  }
  return(invisible(NULL))
}

test_that("a fixed set of tables keeps the schema and the widths, and Pandoc reads each cell of the Word file in order", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  minus <- chr(0x2212)
  texts <- c(
    "A|B & C < D",
    "H~2~O *x* **y**",
    "x<b> 3",
    "one<br>two",
    "14.2* (1.1)",
    "^^x^^ ~~s~~"
  )
  sets <- list(
    list(x = data.frame(A = "x")),
    list(
      x = data.frame(
        A = texts,
        B = c("1", "", NA, "p < 0.001", "93^a^", "Not estimable")
      )
    ),
    list(
      x = stats::setNames(
        data.frame(
          c("a", "a", "b", NA),
          c("w", "", "w", NA),
          c("1", "2", "3", "4"),
          "1.2",
          "2.3",
          "x"
        ),
        c("U", "L", "Item", "EPDS", "EPDS", "Text")
      ),
      group = c("U", "L"),
      spanners = list("6 weeks" = 4, "Incomprehensibilities" = 5:6)
    ),
    list(
      x = data.frame(
        G = c(rep("Women & men", 14), ""),
        A = "Worse health over the last year",
        B = paste0(minus, "1.0 (", minus, "6.4 to 4.6)"),
        C = "1.23 (0.98 to 1.54), p = 0.07"
      ),
      group = "G",
      bold = 15
    ),
    list(
      x = stats::setNames(
        as.data.frame(matrix("1.23 (0.98 to 1.54)", 2, 7)),
        paste("Ratio (95% CI)", 1:7)
      ),
      spanners = list(One = 1:3, Two = 5:7),
      landscape = TRUE
    )
  )
  lines <- character(0)
  for (i in seq_along(sets)) {
    got <- do.call(word_table_docx, sets[[i]])
    node <- tbl_node(got)
    room <- if (isTRUE(sets[[i]]$landscape)) 13958L else 9026L
    expect_schema_order(node, info = paste("table", i))
    expect_identical(sum(grid_widths(node)), room, info = paste("table", i))
    expect_pieces_fit(node, paste("table", i))
    lines <- c(lines, got[!got %in% c("::: landscape", ":::")], "", "Text.", "")
  }
  folder <- withr::local_tempdir()
  md <- file.path(folder, "in.md")
  writeLines(enc2utf8(lines), md, useBytes = TRUE)
  docx <- file.path(folder, "out.docx")
  rmarkdown::pandoc_convert(md, to = "docx", from = "markdown", output = docx)
  expected <- lapply(sets, function(s) {
    return(logical_cells(s$x, s$group, s$spanners))
  })
  expect_identical(pandoc_cells(docx), expected)
})

test_that("a line end of Windows is one of Unix in a note, two of them end a paragraph, and in a cell or a header it stops", {
  x <- data.frame(A = "x")
  lines <- or_message(as.character(word_table(x, note = "One\r\ntwo.")))
  expect_identical(utils::tail(lines, 1), "One\ntwo.")
  expect_identical(
    or_message(word_table_docx(x, note = "One\r\ntwo.")),
    word_table_docx(x, note = "One\ntwo.")
  )
  expect_error(
    word_table(x, caption = "One\r\n\r\nTwo"),
    "one paragraph",
    fixed = TRUE
  )
  head <- stats::setNames(x, "A\r\nB")
  for (bad in list(data.frame(A = "x\r\ny"), head)) {
    expect_error(word_table(bad), "Write <br> for a new line.", fixed = TRUE)
  }
})

# A highlight -----------------------------------------------------------------------

# The highlighted text and the whole text of the cell `x`.
highlight <- function(x) {
  chars <- cell_chars(x)
  return(c(
    paste(chars$char[chars$mark], collapse = ""),
    paste(chars$char, collapse = "")
  ))
}

test_that("[text]{.mark} in a cell is a highlight, also with other marks inside and outside it", {
  cases <- list(
    "[XX%]{.mark}" = c("XX%", "XX%"),
    "a [b]{.mark} c [d]{.mark}" = c("bd", "a b c d"),
    "[a **b**^c^]{.mark}" = c("a bc", "a bc"),
    "**a [b]{.mark}**" = c("b", "a b"),
    "12^[a]{.mark}^" = c("a", "12a"),
    "[a [b]{.mark} c]{.mark}" = c("a b c", "a b c"),
    "[a [b]{.mark}" = c("b", "[a b"),
    "[[XX]]{.mark}" = c("[XX]", "[XX]"),
    # A sign without its partner is text.
    "[a]" = c("", "[a]"),
    "a]{.mark}" = c("", "a]{.mark}"),
    "[a]{.other}" = c("", "[a]{.other}"),
    "\\[a]{.mark}" = c("", "[a]{.mark}"),
    "*a [b*]{.mark}" = c("b*", "*a b*"),
    "^a[b^]{.mark}" = c("b^", "^ab^")
  )
  for (text in names(cases)) {
    expect_identical(highlight(text), cases[[text]], info = text)
  }
  expect_identical(cell_plain(literal_cell("[a]{.mark}")), "[a]{.mark}")
})

test_that("a highlight is w:highlight in Word, in a cell, a header, a spanner and a group", {
  x <- data.frame(
    G = "[g]{.mark}",
    A = "1 [XX%]{.mark}",
    B = "[**b**^c^]{.mark}"
  )
  names(x)[2] <- "[Head]{.mark} x"
  node <- word_node(x, group = "G", spanners = list("[Over]{.mark}" = 2))
  runs <- xml2::xml_find_all(node, ".//w:r[w:rPr/w:highlight]")
  expect_identical(
    xml2::xml_text(runs),
    c("Over", "Head", "g", "XX%", "b", "c")
  )
  expect_identical(unique(word_attr(node, ".//w:highlight")), "yellow")
  expect_schema_order(node)
})

test_that("a highlight stays as it is in the Markdown copy", {
  cases <- c(
    "[XX%]{.mark}" = "[XX%]{.mark}",
    "1 [XX (XX to XX)]{.mark}^a^" = "1 [XX (XX to XX)]{.mark}^a^",
    "**a [b]{.mark}**" = "**a** [**b**]{.mark}",
    "[a^b^ *c*]{.mark}" = "[a^b^ *c*]{.mark}",
    "\\[c]{.mark}" = "\\[c\\]\\{.mark\\}"
  )
  for (text in names(cases)) {
    expect_identical(cell_markdown(text), cases[[text]], info = text)
  }
  # Pandoc finds the same highlight in the copy.
  skip_if_not(has_pandoc(), "Pandoc is not there")
  for (text in c(
    names(cases),
    "[a [b]{.mark} c]{.mark}",
    "*a [b*]{.mark}",
    "[one<br>two]{.mark}"
  )) {
    md <- withr::local_tempfile(fileext = ".md")
    html <- withr::local_tempfile(fileext = ".html")
    writeLines(enc2utf8(cell_markdown(text)), md, useBytes = TRUE)
    rmarkdown::pandoc_convert(
      normalizePath(md),
      to = "html",
      from = "markdown",
      output = html
    )
    marks <- xml2::xml_find_all(xml2::read_html(html), "//mark")
    got <- gsub("\\s", "", paste(xml2::xml_text(marks), collapse = ""))
    expect_identical(
      got,
      gsub("[\\s\u2028]", "", highlight(text)[1], perl = TRUE),
      info = text
    )
  }
  x <- data.frame(A = "1 [XX%]{.mark}")
  names(x) <- "[Head]{.mark}"
  lines <- as.character(word_table(x))
  expect_identical(lines[c(1, 3)], c("| [Head]{.mark} |", "| 1 [XX%]{.mark} |"))
})

# The caption -------------------------------------------------------------------------

test_that("a hard line break in a caption stays, and another line end is a space", {
  x <- data.frame(A = "x")
  cases <- list(
    "One\\\nTwo" = c("One\\", "Two"),
    "One  \nTwo" = c("One\\", "Two"),
    "One\\\n  Two\\\nThree" = c("One\\", "Two\\", "Three"),
    "One\nTwo" = "One Two",
    # The line ends of Windows and of an old Mac.
    "One\\\r\nTwo" = c("One\\", "Two"),
    "One  \r\nTwo" = c("One\\", "Two"),
    "One\r\nTwo" = "One Two",
    "One\\\rTwo" = c("One\\", "Two"),
    # Two backslashes are one sign, and no line break.
    "One\\\\\nTwo" = "One\\\\ Two"
  )
  for (caption in names(cases)) {
    lines <- cases[[caption]]
    expect_identical(
      utils::head(
        or_message(as.character(word_table(x, caption = caption))),
        length(lines) + 1
      ),
      c(lines, ""),
      info = caption
    )
    expect_identical(
      or_message(word_table_docx(x, caption = caption))[seq_along(lines) + 1],
      lines,
      info = caption
    )
  }
  expect_identical(
    table_label("**Table 1.** One\\\nTwo"),
    "The table \"Table 1. One Two\""
  )
})
