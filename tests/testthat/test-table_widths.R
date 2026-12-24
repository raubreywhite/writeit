# The page, the width of a text, the values, and the widths of the columns.

# The least and the full width of the text `x` in a cell, in twips at 9 pt without the sides.
need <- function(x, bold = FALSE) {
  return(ceiling(cell_needs(list(cell_lines(x, bold = bold))) * 9))
}

widths_of <- function(x, room, ...) {
  tab <- table_parts(x, NULL, NULL, NULL, NULL, NULL)
  return(table_widths(tab, room, integer(nrow(x)), ...))
}

test_that("reference_page() gives A4 with 2.54 cm without a file, and without a value in the file", {
  folder <- withr::local_tempdir()
  file <- file.path(folder, "reference.docx")
  expect_identical(page_room(reference_page(file)), 9026L)
  expect_identical(page_room(reference_page(file), landscape = TRUE), 13958L)
  write_docx_body(folder, "reference.docx", "<w:p/><w:sectPr/>")
  expect_identical(reference_page(file), a4_page)
})

test_that("reference_page() takes the last section, and A4 for each value that it lacks", {
  folder <- withr::local_tempdir()
  write_docx_body(
    folder,
    "reference.docx",
    paste0(
      "<w:p><w:pPr><w:sectPr><w:pgSz w:w=\"5000\" w:h=\"5000\"/></w:sectPr></w:pPr></w:p>",
      "<w:sectPr><w:pgSz w:w=\"12240\" w:h=\"15840\"/>",
      "<w:pgMar w:left=\"1000\" w:gutter=\"100\"/></w:sectPr>"
    )
  )
  page <- reference_page(file.path(folder, "reference.docx"))
  expect_identical(page$size, c(w = 12240, h = 15840))
  expect_identical(page_room(page), 9700L)
  expect_identical(page_room(page, landscape = TRUE), 13300L)
  writeLines("x", file.path(folder, "text.docx"))
  expect_error(
    reference_page(file.path(folder, "text.docx")),
    "text.docx is not a .docx file",
    fixed = TRUE
  )
})

test_that("DESCRIPTION imports graphics", {
  imports <- utils::packageDescription("writeit")$Imports
  expect_match(imports, "(^|[\\s,])graphics([\\s,]|$)", perl = TRUE)
})

test_that("text_inches() leaves the devices of the user as they were, also after an error", {
  withr::defer(grDevices::graphics.off())
  grDevices::graphics.off()
  text_inches("a", FALSE, "")
  expect_null(grDevices::dev.list())
  # After dev.off(), R takes the next device, here the first. So the second one is current.
  grDevices::pdf(NULL)
  grDevices::pdf(NULL)
  mine <- grDevices::dev.cur()
  before <- grDevices::dev.list()
  text_inches("a", FALSE, "")
  expect_identical(grDevices::dev.cur(), mine)
  expect_identical(grDevices::dev.list(), before)
  local_mocked_bindings(
    strwidth = function(...) stop("no width"),
    .package = "graphics"
  )
  expect_error(text_inches("a", FALSE, ""), "no width")
  expect_identical(grDevices::dev.cur(), mine)
  expect_identical(grDevices::dev.list(), before)
})

test_that("a text has the width of Helvetica with 5% more, bold in bold, and a superscript at 65%", {
  # The digit 0 has 556 thousandths of the size in Helvetica, also in bold.
  expect_equal(
    text_inches("0000", FALSE, ""),
    1.05 * 4 * 0.556 / 72,
    tolerance = 1e-6
  )
  expect_equal(
    text_inches("0000", FALSE, "superscript"),
    0.65 * text_inches("0000", FALSE, ""),
    tolerance = 1e-6
  )
  # The letter a has 556, and k has 500 and 556 in bold.
  expect_equal(
    text_inches("kk", TRUE, ""),
    1.05 * 2 * 0.556 / 72,
    tolerance = 1e-6
  )
})

test_that("each character outside ASCII has a stand-in that is at least as wide", {
  # The widths in thousandths of the size are those of Arial.
  wide <- c(584, 556, 549, 584, 333, 576, 556, 525, 556)
  names(wide) <- vapply(
    c(0x2212, 0x2013, 0x2265, 0xd7, 0xb2, 0x3b2, 0x2020, 0x3c7, 0xe9),
    intToUtf8,
    character(1)
  )
  got <- text_inches(names(wide), FALSE, "") * 72 / 1.05 * 1000
  for (i in seq_along(wide)) {
    expect_gte(
      got[i],
      wide[[i]] - 0.5,
      label = sprintf("U+%04X", utf8ToInt(names(wide)[i]))
    )
  }
  # A CJK letter has 1000 and no stand-in of its own.
  expect_gt(text_inches(chr(0x4e2d), FALSE, "") * 72, 1)
  # An accent that joins a letter has no width.
  expect_identical(ascii_stand_ins(paste0("e", chr(0x301))), "e")
  expect_true(all(
    width_stand_ins %in% c(" ", strsplit(rawToChar(as.raw(33:126)), "")[[1]])
  ))
  expect_false(anyNA(names(width_stand_ins)))
})

test_that("the C locale and UTF-8 give equal widths and equal tables", {
  local_writeit_library()
  libs <- strsplit(Sys.getenv("R_LIBS"), .Platform$path.sep, fixed = TRUE)[[1]]
  signs <- chr(0x2212, 0x2013, 0x2265, 0xd7, 0xb2, 0x3b2, 0x2020, 0x3c7, 0xe9)
  x <- data.frame(
    A = c(signs, "text"),
    B = paste0(
      chr(0x2212),
      "1.0 (",
      chr(0x2212),
      "6.4",
      chr(0x2013),
      "4.6)",
      c(chr(0x2020), "")
    )
  )
  run <- function(locale) {
    return(callr::r(
      function(x) {
        tab <- utils::getFromNamespace("table_parts", "writeit")(
          x,
          NULL,
          NULL,
          NULL,
          NULL,
          NULL
        )
        return(list(
          Sys.getlocale("LC_CTYPE"),
          utils::getFromNamespace("word_lines", "writeit")(tab, 9026),
          as.character(writeit::word_table(x))
        ))
      },
      list(x),
      env = c(LC_ALL = locale),
      libpath = unique(c(libs, .libPaths()))
    ))
  }
  plain <- run("C")
  expect_identical(plain[[1]], "C")
  tab <- table_parts(x, NULL, NULL, NULL, NULL, NULL)
  expect_identical(plain[[2]], word_lines(tab, 9026))
  expect_identical(plain[[3]], as.character(word_table(x)))
  expect_true(grepl(signs, plain[[3]][3], fixed = TRUE))
})

test_that("is_value() takes numbers, intervals, counts and p-values, and no label", {
  en <- chr(0x2013)
  minus <- chr(0x2212)
  dagger <- chr(0x2020)
  values <- c(
    "123 (45.6%)",
    "30.7 (4.8)",
    "<0.001",
    "p < 0.001",
    paste0("1.23 (0.98", en, "1.54)", dagger),
    "93/372 (25.0)",
    "14.2* (8.5 to 19.9)",
    "93% / 95%",
    "12 of 40",
    paste0("1.23 (0.98", en, "1.54), p = 0.07"),
    paste0(minus, "0.4 [95% CrI ", minus, "1.2 to 0.4]"),
    paste0(chr(0x2265), "3"),
    paste0(chr(0x2248), "3"),
    "~12",
    "+1.2",
    "3 per 100",
    paste0("p ", chr(0x2264), " 0.05"),
    "P=0.03"
  )
  expect_identical(values[!is_value(values)], character(0))
  labels <- c(
    "1a",
    paste0("18", en, "29 years"),
    "6 weeks",
    "2 or more",
    "Reference",
    "-",
    "",
    "p-value",
    "Total 12",
    "(none)",
    "(-)",
    "/ 12",
    "* 12"
  )
  expect_identical(labels[is_value(labels)], character(0))
  # A letter is a mark only as a superscript.
  expect_true(is_value(value_text(cell_lines("93^a^"))))
  expect_false(is_value(value_text(cell_lines("93a"))))
})

test_that("a q-value is a value, alone and after an interval, and a line breaks before q only", {
  both <- "1.2 (0.9 to 1.5), q = 0.04"
  for (value in c("q = 0.03", "q < 0.001", "Q = 0.03", both)) {
    expect_true(is_value(value), info = value)
  }
  expect_false(is_value("q-value 0.03"))
  # The first part with its comma is the longest one that does not break.
  expect_identical(need(both)$least, need("1.2 (0.9 to 1.5),")$full)
  expect_lt(need(both)$least, need(both)$full)
  line <- unbroken_line(cell_lines(both)[[1]], TRUE)
  nb <- chr(0xa0)
  expect_identical(
    paste(line$text, collapse = ""),
    paste0("1.2", nb, "(0.9", nb, "to", nb, "1.5), q", nb, "=", nb, "0.04")
  )
})

test_that("a column is numeric with values, empty cells and the words for no estimate, and with one value at least", {
  numeric <- function(...) return(numeric_columns(cbind(c(...))))
  expect_true(numeric("1.2", "", "Reference", "Ref.", "NA", chr(0x2013), "-"))
  # Each word counts by itself: two of three cells are more than half.
  for (word in c("Reference", "Ref.", "NA", chr(0x2013), "-")) {
    expect_true(numeric("1.2", word, "Too few"), info = word)
  }
  expect_false(numeric("Reference", "", "-"))
  # More than half of the cells with text count, and an empty cell does not.
  expect_true(numeric("1.2", "Reference", "Not estimable", ""))
  expect_false(numeric("1.2", "Not estimable", "", ""))
  expect_false(numeric("1.2", "Not estimable", "Too few", "Reference"))
  expect_true(numeric("93^a^", "12"))
})

test_that("a value does not break, but after a comma or a semicolon before its p-value, and a text breaks at spaces only", {
  value <- "1.23 (0.98 to 1.54)"
  expect_identical(need(value)$least, need(value)$full)
  both <- need(paste0(value, ", p = 0.07"))
  expect_identical(both$least, need(paste0(value, ","))$full)
  expect_lt(both$least, both$full)
  expect_identical(
    need(paste0(value, "; p = 0.07"))$least,
    need(paste0(value, ";"))$full
  )
  # The longest word is the least width of a text, also with a hyphen in it.
  expect_identical(need("a well-being score")$least, need("well-being")$full)
  # A value in a text column stays whole too.
  expect_gt(need(value)$least, need("Not estimable")$least)
  # Each line of a cell counts by itself.
  expect_identical(need("12<br>1,234")$full, need("1,234")$full)
  expect_identical(
    need("Rate<br>1.2 (0.9 to 1.4)")$least,
    need("1.2 (0.9 to 1.4)")$full
  )
})

test_that("an estimate and its interval stay together after a label, and the label can break off", {
  nb <- chr(0xa0)
  for (value in c(
    paste0("1.21 (1.05", chr(0x2013), "1.40)"),
    "1.21 (1.05 to 1.40)",
    "2 (1, 3)",
    "1.21* (95% CI 1.05 to 1.40)",
    paste0(chr(0x2212), "0.4 [95% CrI ", chr(0x2212), "1.2 to 0.4]"),
    "X.XX (X.XX to X.XX)"
  )) {
    whole <- need(value)$full
    for (cell in c("HR %s", "aHR = %s", "HR %s at 6 weeks", "RR 0.9 (0.8 to 1.0); HR %s, p = 0.03")) {
      cell <- sub("%s", value, cell, fixed = TRUE)
      got <- unbroken_line(cell_lines(cell)[[1]], FALSE)
      text <- paste(got$text, collapse = "")
      # The spaces around the value stay, so the label can break off.
      expect_match(
        text,
        paste0(" ", gsub(" ", nb, value, fixed = TRUE)),
        fixed = TRUE,
        info = cell
      )
      # The width of the column agrees with the break.
      expect_gte(need(cell)$least, whole)
      expect_lt(need(cell)$least, need(cell)$full)
    }
    expect_identical(need(paste("HR", value))$least, whole)
  }
})

# Expects a line of the cell `parts`, joined by "|", to break at each "|" and nowhere else. The
# column is then as wide as its widest part.
expect_breaks <- function(parts) {
  cell <- gsub("|", " ", parts, fixed = TRUE)
  parts <- strsplit(parts, "|", fixed = TRUE)[[1]]
  line <- cell_lines(cell)[[1]]
  expect_false(value_lines(list(line)), info = cell)
  got <- paste(unbroken_line(line, FALSE)$text, collapse = "")
  visible <- vapply(
    parts,
    function(p) return(paste(cell_lines(p)[[1]]$text, collapse = "")),
    character(1)
  )
  wanted <- paste(gsub(" ", chr(0xa0), visible, fixed = TRUE), collapse = " ")
  expect_identical(got, wanted, info = cell)
  widest <- max(vapply(parts, function(p) return(need(p)$full), numeric(1)))
  expect_identical(need(cell)$least, widest, info = cell)
}

test_that("the label in the bracket and the space before it are optional", {
  expect_breaks("HR|1.21 (CI 1.05 to 1.40)")
  expect_breaks("HR|1.21 (CrI 1.05 to 1.40)")
  expect_breaks("HR|1.21 (95% CI 1.05 to 1.40)")
  expect_breaks("HR|1.21 [95 % CrI: 1.05; 1.40]")
  expect_breaks("HR|1.21(1.05 to 1.40)")
  expect_breaks("HR|1.21(95% CI 1.05 to 1.40)")
})

test_that("between the two numbers stands to, a dash, or a comma or a semicolon with a space after it", {
  dash <- chr(0x2013)
  minus <- chr(0x2212)
  expect_breaks("HR|1.21 (1.05 to 1.40)")
  expect_breaks("HR|1.21 (1.05 - 1.40)")
  expect_breaks("HR|1.21 (1.05-1.40)")
  expect_breaks(paste0("HR|", minus, "0.4 (", minus, "1.2 ", dash, " ", minus, "0.1)"))
  expect_breaks("HR|1.21 (1.05, 1.40)")
  expect_breaks("HR|1.21 (1.05; 1.40)")
  # A comma without a space is a part of one number.
  expect_breaks("Women|12|(4,1%)")
  expect_breaks("Group|1|(1,234)")
  expect_breaks("HR|1.21|(1.05,1.40)")
  expect_breaks("HR|1,21 (1,05 to 1,40)")
  expect_breaks("Cost|1,234 (1,000 to 2,000)")
  expect_breaks("Cost|1 234 (1 000 to 2 000)")
  expect_breaks("Cost|1 234,50 (1 100,00 to 1 400,00)")
  expect_breaks("HR|1,21 (1,05 ; 1,40)")
  expect_breaks("Share|4.1% (3.0% to 5.2%)")
  expect_breaks("Share|4.1 % (3.0 % to 5.2 %)")
  expect_breaks("Rate|.5 (.4 to .6)")
})

test_that("a number has digits or a placeholder, and a label or a range is no estimate", {
  expect_breaks("HR|X.XX (X.XX to X.XX)")
  expect_breaks("HR|0.XX (0.XX to 0.XX)")
  expect_breaks("Model|X1|(1|to|3)")
  expect_breaks("Model|XX1|(1|to|3)")
  expect_breaks("Version|v1.2|(3|to|4)")
  expect_breaks("Vitamin|B-12|(1|to|3)")
  expect_breaks("Aged|18-24|(1|to|3)")
  expect_breaks("Women|12|(4.1%)")
  expect_breaks("Table|1|(a|to|b)")
  # A letter is the mark of a footnote only as a superscript.
  expect_breaks("HR|1.2^a^ (0.9 to 1.5)")
  expect_breaks("HR|1.2* (0.9 to 1.5)")
  expect_breaks("Group|1a|(1|to|3)")
})

test_that("each form of a number, with each separator and each label, breaks only after HR", {
  minus <- chr(0x2212)
  numbers <- list(
    plain = c("2", "1", "3"),
    point = c("1.21", "1.05", "1.40"),
    point_only = c(".5", ".4", ".6"),
    comma = c("1,21", "1,05", "1,40"),
    thousands_comma = c("1,234", "1,000", "2,000"),
    thousands_comma_point = c("1,234.5", "1,000.0", "2,000.5"),
    thousands_space = c("1 234", "1 100", "12 400"),
    thousands_space_point = c("1 234.50", "1 100.00", "1 400.00"),
    thousands_space_comma = c("1 234,50", "1 100,00", "1 400,00"),
    millions_space = c("1 234 567", "1 100 000", "1 400 000"),
    hyphen_sign = c("-0.4", "-1.2", "-0.1"),
    minus_sign = paste0(minus, c("0,4", "1,2", "0,1")),
    plus_sign = c("+0.4", "+0.1", "+1.2"),
    percent = c("4.1%", "3.0%", "5.2%"),
    percent_space = c("4,1 %", "3,0 %", "5,2 %"),
    placeholder = c("XX", "XX", "XX"),
    placeholder_point = c("X.XX", "X.XX", "X.XX"),
    placeholder_comma = c("X,XX%", "X,XX%", "X,XX%")
  )
  dashes <- c("-", vapply(c(0x2010:0x2013, 0x2212), chr, character(1)))
  # The rule excludes a comma and a semicolon without a space after it: a comma is then a
  # part of the number.
  excluded <- c(",", ";", " ,", " ;")
  separators <- c(
    " to ",
    dashes,
    paste0(" ", dashes, " "),
    ", ",
    "; ",
    " , ",
    " ; ",
    excluded
  )
  labels <- c("", "CI ", "CrI ", "95% CI ", "95% CrI ", "95 % CI ", "95% CI: ", "95% CrI, ")
  cells <- expand.grid(
    number = names(numbers),
    separator = separators,
    label = labels,
    bracket = c(" (", "(", " ["),
    stringsAsFactors = FALSE
  )
  part <- function(i) {
    return(vapply(numbers[cells$number], `[`, character(1), i, USE.NAMES = FALSE))
  }
  value <- paste0(
    part(1),
    cells$bracket,
    cells$label,
    part(2),
    cells$separator,
    part(3),
    ifelse(cells$bracket == " [", "]", ")")
  )
  # 18 forms, 21 separators, 8 labels and 3 brackets.
  expect_length(unique(value), 9072)
  whole <- vapply(
    value,
    function(x) {
      line <- unbroken_line(cell_lines(paste("HR", x))[[1]], FALSE)
      text <- paste(line$text, collapse = "")
      return(text == paste("HR", gsub(" ", chr(0xa0), x, fixed = TRUE)))
    },
    logical(1),
    USE.NAMES = FALSE
  )
  wide <- function(x) return(ceiling(cell_needs(lapply(x, cell_lines)) * 9))
  joined <- !cells$separator %in% excluded
  expect_identical(value[joined & !whole], character(0))
  # Such a cell has another break, or no space that could be one.
  expect_identical(value[!joined & whole & grepl(" ", value, fixed = TRUE)], character(0))
  # The column has the width of the whole value.
  expect_identical(
    wide(paste("HR", value[joined]))$least,
    wide(value[joined])$full
  )
  expect_identical(c(sum(joined), sum(!joined)), c(7344L, 1728L))
})

test_that("the time to find an estimate grows with the length of the text", {
  for (sep in c(",", ", ", " ", "-")) {
    list <- paste0("Group 1 (", paste(seq_len(64000), collapse = sep), " and others)")
    # Milliseconds. A time that grows with the square of the length is some seconds here.
    time <- system.time(at <- regexpr(estimate_interval, list, perl = TRUE))
    expect_identical(as.integer(at), -1L, info = sep)
    expect_lt(time[["elapsed"]], 1)
  }
})

test_that("95% CI, 90% CI and 95% CrI stay together with an opening bracket in a header and in a text", {
  for (label in c("95% CI", "90% CI", "95% CrI", "[95% CI", "97.5% CI")) {
    expect_identical(
      need(paste0("Rate (", label, ")"))$least,
      need(paste0("(", label, ")"))$full
    )
  }
  expect_identical(need("Rate (95% **CI**)")$least, need("(95% **CI**)")$full)
  # Another word after a percentage can go to the next line, and so can another CI.
  expect_identical(need("Up 95% CIRCA")$least, need("CIRCA")$full)
  expect_identical(need("The CI")$least, need("The")$full)
  # The label is the least width of its column.
  x <- data.frame(A = "0", B = "1")
  names(x)[2] <- "O (95% CI)"
  room <- need("A", TRUE)$least + need("(95% CI)", TRUE)$full + 4 * cell_side
  expect_identical(widths_of(x, room)$size, 9)
  expect_identical(widths_of(x, room - 1)$size, 8)
})

test_that("bold and superscripts count in the width of a cell", {
  expect_gt(need("kkkk", bold = TRUE)$full, need("kkkk")$full)
  expect_identical(need("**kkkk**")$full, need("kkkk", bold = TRUE)$full)
  expect_lt(need("0^00^")$full, need("000")$full)
  expect_gt(need("0^00^")$full, need("0")$full)
})

test_that("the widths fill the room exactly, with the rest first for the text that wraps, and then for all equally", {
  long <- paste(rep("word", 40), collapse = " ")
  x <- data.frame(A = long, B = "1.2 (0.9 to 1.4)", C = paste(long, long))
  got <- widths_of(x, 9026)
  expect_identical(sum(got$widths), 9026L)
  expect_identical(got$size, 9)
  side <- 2 * cell_side
  expect_equal(got$widths[2], need(x$B)$least + side, tolerance = 1e-3)
  # The two texts share the rest in proportion to what each lacks.
  least <- need(x$A)$least
  lack <- c(need(x$A)$full, need(x$C)$full) - least
  more <- got$widths[c(1, 3)] - least - side
  expect_equal(more[1] / more[2], lack[1] / lack[2], tolerance = 0.01)
  # Without a text that wraps, each column gets the same.
  y <- data.frame(A = "0", B = "00000")
  wide <- widths_of(y, 9027)$widths
  expect_identical(sum(wide), 9027L)
  expect_lte(
    abs((wide[1] - need("A", TRUE)$full) - (wide[2] - need("00000")$full)),
    1
  )
  expect_identical(widths_of(data.frame(A = "x"), 9026)$widths, 9026L)
})

test_that("share_room() gives whole twips that add up and are at least the least widths", {
  for (room in 1000:1010) {
    got <- share_room(c(100, 200, 300), list(c(900, 250, 700)), room)
    expect_identical(sum(got), room)
    expect_true(all(got >= c(100, 200, 300)))
  }
  # 50 twips are free, and the first column lacks 50.
  expect_identical(share_room(c(100, 100), list(c(150, 100)), 250), c(150L, 100L))
  expect_identical(share_room(c(100, 100), list(c(150, 100)), 270), c(160L, 110L))
})

test_that("the columns below a spanner get exactly what it lacks, so a table that fits exactly stays at 9 pt", {
  expect_identical(
    wide_enough(c(100, 100, 50), c(1L, 1L, 0L), 201),
    c(101, 100, 50)
  )
  expect_identical(wide_enough(c(10, 20, 30), c(1L, 1L, 1L), 68), c(13, 23, 32))
  expect_identical(wide_enough(c(100, 100), c(1L, 1L), 150), c(100, 100))
  x <- data.frame(A = "1", B = "1", C = "1")
  for (spanner in c(
    "Incomprehensibility",
    "Incomprehensibilities",
    "Uncharacteristically"
  )) {
    tab <- table_parts(
      x,
      NULL,
      NULL,
      NULL,
      stats::setNames(list(1:3), spanner),
      NULL
    )
    room <- need(spanner, TRUE)$least + 2 * cell_side
    expect_identical(table_widths(tab, room, 0L)$size, 9, info = spanner)
    expect_identical(table_widths(tab, room - 1, 0L)$size, 8, info = spanner)
  }
})

test_that("the columns below a spanner grow equally until its longest word fits, and a group row does not count", {
  x <- data.frame(A = c("1", "2"), B = c("1", "2"), C = c("x", "y"))
  spanner <- "Incomprehensibilities"
  tab <- table_parts(
    x,
    NULL,
    NULL,
    NULL,
    stats::setNames(list(c("A", "B")), spanner),
    NULL
  )
  room <- need(spanner, TRUE)$least +
    2 * cell_side +
    need("C", TRUE)$least +
    2 * cell_side
  got <- table_widths(tab, room, c(0L, 0L))
  expect_identical(got$size, 9)
  expect_lte(abs(got$widths[1] - got$widths[2]), 1L)
  expect_gte(sum(got$widths[1:2]), need(spanner, TRUE)$least + 2 * cell_side)
  # The text of another column does not take the room of the spanner.
  x$C <- paste(rep("word", 40), collapse = " ")
  tab <- table_parts(
    x,
    NULL,
    NULL,
    NULL,
    stats::setNames(list(1:2), spanner),
    NULL
  )
  got <- table_widths(tab, room + need("word")$least, c(0L, 0L))
  expect_identical(got$size, 9)
  expect_gte(sum(got$widths[1:2]), need(spanner, TRUE)$least + 2 * cell_side)
  # The same text as the name of a group wraps in the row, so the table needs no room for it.
  y <- data.frame(G = "Incomprehensibilities", A = "1")
  tab <- table_parts(y, NULL, NULL, "G", NULL, NULL)
  expect_identical(table_widths(tab, need(y$G)$least - 50, 1L)$size, 9)
  tab <- table_parts(
    transform(y, G = strrep("W", 60)),
    NULL,
    NULL,
    "G",
    NULL,
    NULL
  )
  expect_identical(table_widths(tab, 1000, 1L)$widths, 1000L)
})

test_that("the indent of a group is a part of the first column", {
  x <- data.frame(G = "a", A = "Unbreakable", B = "1")
  tab <- table_parts(x, NULL, NULL, "G", NULL, NULL)
  room <- 2 * need("Unbreakable")$least
  # Two levels take 18 pt, and the first column lacks nothing.
  more <- table_widths(tab, room, 2L)$widths -
    table_widths(tab, room, 0L)$widths
  expect_equal(more, c(180, -180), tolerance = 0.01)
})

test_that("a table that is too wide gets 8 pt, and else stops with the column, the widths and the repairs", {
  x <- data.frame(A = strrep("0", 40), Wide = strrep("0", 60))
  nine <- need(x$A)$least + need(x$Wide)$least + 4 * cell_side
  expect_identical(widths_of(x, nine)$size, 9)
  expect_identical(widths_of(x, nine - 1)$size, 8)
  tab <- table_parts(x, "**Table 4.** Rates. More.", NULL, NULL, NULL, NULL)
  text <- expect_error(table_widths(tab, 6000, 0L))
  for (part in c(
    "The table \"Table 4. Rates\" is too wide: ",
    "at 8 pt it needs 17.2 cm, ",
    "and the page has 10.6 cm. ",
    "Its widest column is \"Wide\", ",
    "with 10.2 cm. ",
    "Give landscape = TRUE, ",
    "or make the text of a column shorter."
  )) {
    expect_match(conditionMessage(text), part, fixed = TRUE)
  }
  named <- table_parts(x, NULL, NULL, NULL, NULL, NULL, name = "tab_1_x")
  expect_error(
    table_widths(named, 6000, 0L),
    "The table \"tab_1_x\" is too wide",
    fixed = TRUE
  )
  wide <- expect_error(table_widths(tab, 6000, 0L, landscape = TRUE))
  expect_match(
    conditionMessage(wide),
    "with 10.2 cm. Make the text of a column shorter.",
    fixed = TRUE
  )
})

test_that("the word in and a placeholder of capital X belong to a value, and a word or a label with X does not", {
  for (value in c("1 in 25", "XX%", "XX (XX to XX)", "X.XX", "X", "p = 0.XXX", "XX/XX (XX.X)", "1,XXX")) {
    expect_true(is_value(value), info = value)
  }
  for (label in c("Born in 25", "in", "XXL", "X1", "TAX", "Xanax", "x", "xx%", "X-ray")) {
    expect_false(is_value(label), info = label)
  }
  expect_identical(need("1 in 25")$least, need("1 in 25")$full)
  expect_true(numeric_columns(cbind(c("[XX%]{.mark}", "[XX (XX to XX)]{.mark}"))))
})

test_that("a bracket with n, N, p or q, a sign and a number stays together", {
  dash <- chr(0x2264)
  for (label in c(
    c("(n = 1,509)", "(N = 1,509)", "(p = 0.03)", "(q = 0.03)", "[n = 12]"),
    c("(n= 1,509)", "(n =1,509)", "(n=1,509)", "(p < 0.001)", "(n = XX)", paste("(p", dash, "0.05)"))
  )) {
    for (bold in c(FALSE, TRUE)) {
      text <- need(paste("A b", label), bold)
      expect_identical(text$least, need(label, bold)$full, info = paste(label, bold))
      expect_gt(text$full, text$least)
    }
    line <- unbroken_line(cell_lines(paste("A b", label))[[1]], FALSE)
    wanted <- paste("A b", gsub(" ", chr(0xa0), label, fixed = TRUE))
    expect_identical(paste(line$text, collapse = ""), wanted, info = label)
  }
  # Another bracket breaks at its spaces.
  for (label in c("(m = 1,509)", "(men = 1,509)", "(n is 1,509)", "(n = many)")) {
    expect_lt(need(label)$least, need(label)$full)
  }
})

test_that("the spare room goes to the rows first, then to the headers, and then to all columns equally", {
  body <- c("Poor general health", "Low mood today", "Very poor sleep")
  x <- as.data.frame(rep(list(body), 6))
  names(x) <- paste(c("First", "Second", "Third", "Fourth", "Fifth", "Sixth"), "header with six words here")
  side <- 2 * cell_side
  rows <- max(need(body)$full) + side
  heads <- vapply(names(x), function(h) return(need(h, TRUE)$full + side), 1)
  room <- 6 * ceiling(rows) + 60
  got <- widths_of(x, room)
  expect_identical(got$size, 9)
  # No body cell wraps, and each header does.
  expect_true(all(got$widths >= rows))
  expect_true(all(got$widths < heads))
  # One long header beside short labels does not take their room.
  y <- data.frame(A = body, B = "1")
  names(y)[2] <- paste(rep("word", 30), collapse = " ")
  got <- widths_of(y, 3000)$widths
  expect_gte(got[1], rows)
  expect_equal(got[1], rows, tolerance = 0.01)
  # After the rows, the header that wraps gets the rest, and then each column the same.
  names(y)[2] <- "Two more words"
  all <- widths_of(y, 9026)$widths
  wants <- c(rows, need(names(y)[2], TRUE)$full + side)
  expect_lte(abs((all[1] - wants[1]) - (all[2] - wants[2])), 2)
  got <- widths_of(y, ceiling(sum(wants)) - 40)$widths
  expect_gte(got[1], rows)
  expect_gt(got[2], need("words", TRUE)$full + side + 100)
})

test_that("share_room() gives each goal in turn what it lacks, in proportion", {
  goals <- list(c(200, 100, 160), c(200, 400, 160))
  expect_identical(share_room(c(100, 100, 100), goals, 380), c(150L, 100L, 130L))
  expect_identical(share_room(c(100, 100, 100), goals, 460), c(200L, 100L, 160L))
  expect_identical(share_room(c(100, 100, 100), goals, 560), c(200L, 200L, 160L))
  expect_identical(share_room(c(100, 100, 100), goals, 790), c(210L, 410L, 170L))
})
