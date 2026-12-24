# The rules word_pages and word_pages_font, on pages that LibreOffice shows, and on made-up
# places of words where no program is needed. The order of the tests is that of the faults.

page_draft <- "manuscript/built/v001_m01"
page_break <- "<w:p><w:r><w:br w:type=\"page\"/></w:r></w:p>"
quarto_portrait_end <- "<w:p><w:pPr><w:sectPr></w:sectPr></w:pPr></w:p>"
quarto_landscape_end <- paste0(
  "<w:p><w:pPr><w:sectPr><w:pgSz w:h=\"11906\" w:w=\"16838\" ",
  "w:orient=\"landscape\"/></w:sectPr></w:pPr></w:p>"
)

# A project whose newest draft has the file manuscript.docx with the lines `lines`.
page_project <- function(lines, ..., env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  write_lines(home, file.path(page_draft, "resources/manuscript.qmd"), "Text.")
  page_docx(file.path(home, page_draft, "manuscript.docx"), lines, ...)
  return(home)
}
page_file <- function(home) {
  return(file.path(home, page_draft, "manuscript.docx"))
}
page_rows <- function(home, rule = rule_word_pages, ...) {
  return(rule(home, checkit::default_scope(home), ...))
}
# The details of the FAIL rows of `found`, without the file and without what they say on the
# font.
page_faults <- function(found) {
  detail <- found$detail[found$status == "FAIL"]
  detail <- sub("[.] LibreOffice used .*$", "", detail)
  return(sub("^[^:]*: ", "", detail))
}
expect_pages <- function(home, faults) {
  return(expect_identical(page_faults(page_rows(home)), faults))
}

# The .docx `file` with a column `column` of `cm` cm in its first table.
narrow_column <- function(file, column, cm) {
  return(change_part(file, "word/document.xml", function(x) {
    document <- xml2::read_xml(x)
    table <- xml2::xml_find_first(document, "//w:tbl")
    width <- sprintf("%d", as.integer(cm * twips_per_cm))
    grid <- xml2::xml_find_all(table, "w:tblGrid/w:gridCol")
    xml2::xml_set_attr(grid[[column]], "w:w", width)
    cells <- xml2::xml_find_all(
      table,
      paste0("w:tr/w:tc[", column, "]/w:tcPr/w:tcW")
    )
    xml2::xml_set_attr(cells, "w:w", width)
    return(as.character(document))
  }))
}

count_table <- function() {
  x <- data.frame(Group = c("Exposed", "Unexposed"), Count = c("1565", "22"))
  tab <- table_parts(x, "**Table 1.** Made up.", NULL, NULL, NULL, NULL)
  return(c("Text.", "", word_lines(tab, page_room(a4_page)), "", "Text."))
}

test_that("a count column of 0.25 cm fails with the file, the page, the table and the column, and the width of word_table() passes", {
  skip_without_pages()
  home <- page_project(count_table())
  expect_pages(home, character(0))
  narrow_column(page_file(home), 2, 0.25)
  found <- page_rows(home)
  expect_identical(found$path, file.path(page_draft, "manuscript.docx"))
  expect_true(startsWith(
    found$detail,
    paste0(
      page_draft,
      "/manuscript.docx: page 1, Table 1, column \"Count\": a number is split over lines: ",
      "1565 over 4 lines, 22 over 2 lines"
    )
  ))
})

test_that("a long table with a table after it on its last page fails, and the file of finish_docx() passes", {
  skip_without_pages()
  lines <- c(table_lines(rows = 60), table_lines("**Table 2.** More."))
  expect_pages(
    page_project(lines, finish = FALSE),
    "page 2: Table 2 directly follows Table 1 on the same page"
  )
  home <- page_project(lines)
  expect_pages(home, character(0))
  expect_match(page_rows(home)$detail, "^pages read: 3 of manuscript.docx")
})

# A table with seven columns of confidence intervals.
wide_table <- function(landscape) {
  x <- as.data.frame(matrix("1.21 (1.05 to 1.40)", 2, 7))
  names(x) <- paste("Model", 1:7)
  x <- cbind(Outcome = c("Low mood", "Poor sleep"), x)
  tab <- table_parts(x, "**Table 1.** Made up.", NULL, NULL, NULL, NULL)
  lines <- word_lines(tab, page_room(a4_page, landscape = TRUE), landscape)
  return(c("Text.", "", lines, "", "Text."))
}

test_that("a wide table with confidence intervals fails on a portrait page, and passes on a landscape one", {
  skip_without_pages()
  home <- page_project(wide_table(FALSE), finish = FALSE)
  faults <- page_faults(page_rows(home))
  # One finding for each column that has words between the margin and the edge of the paper.
  expect_length(faults, 3)
  expect_match(
    faults,
    "^page 1, Table 1, column \"Model [345]\": outside the margins of the page: \""
  )
  expect_identical(anyDuplicated(sub(": outside.*$", "", faults)), 0L)
  # Quarto makes the landscape page from the Div, and Pandoc alone does not.
  lines <- wide_table(TRUE)
  section <- function(x) return(c("```{=openxml}", x, "```", ""))
  lines[lines == "::: landscape"] <- paste(
    section(quarto_portrait_end),
    collapse = "\n"
  )
  lines[lines == ":::"] <- paste(section(quarto_landscape_end), collapse = "\n")
  expect_pages(page_project(lines), character(0))
})

test_that("two images with one caption are one display, and the figure after them fails on their page", {
  skip_without_pages()
  lines <- c(
    "Text.",
    "",
    "![](a.png){width=1in}",
    figure_lines("Figure 1. Two images.", "1in"),
    figure_lines("Figure 2. One image.", "1in"),
    "Text."
  )
  expect_pages(
    page_project(lines, finish = FALSE),
    "page 1: Figure 2 directly follows Figure 1 on the same page"
  )
  home <- page_project(lines)
  expect_pages(home, character(0))
  words <- docx_words(page_file(home))$words
  expect_identical(words$page[words$text == "Figure"], c(1L, 2L))
})

test_that("a change between portrait and landscape with an empty page fails, and without it passes", {
  skip_without_pages()
  raw <- function(x) return(c("", "```{=openxml}", x, "```", ""))
  empty <- c(
    "Text.",
    raw(c(quarto_landscape_end, quarto_portrait_end)),
    "Text."
  )
  home <- page_project(empty, finish = FALSE)
  expect_pages(home, "page 2 is blank")
  good <- c(
    "Text.",
    raw(quarto_portrait_end),
    "Wide.",
    raw(quarto_landscape_end),
    "Text."
  )
  home <- page_project(good)
  expect_pages(home, character(0))
  pages <- docx_words(page_file(home))$pages
  expect_identical(pages$width > pages$height, c(FALSE, TRUE, FALSE))
})

test_that("a footer and the line numbers of a manuscript are no text of a page", {
  skip_without_pages()
  # The second page has only its footer and, without the change of the copy, a line number.
  home <- page_project(c(
    "Text.",
    "",
    "```{=openxml}",
    rep(page_break, 2),
    "```",
    "",
    "Text."
  ))
  expect_pages(home, "page 2 is blank")
  # A high footer pushes the text up.
  change_part(page_file(home), "word/footer1.xml", function(x) {
    lines <- strrep(w_par("A line of the footer."), 9)
    return(sub("(<w:ftr[^>]*>)", paste0("\\1", lines), x))
  })
  expect_pages(home, "page 2 is blank")
})

test_that("a finding in a font that is not here goes to word_pages_font, and one in a font of the same widths stays", {
  skip_without_pages()
  lines <- c(
    count_table(),
    table_lines("**Table 2.** One."),
    table_lines("**Table 3.** Two.")
  )
  home <- page_project(lines, font = "No Such Font", finish = FALSE)
  narrow_column(page_file(home), 2, 0.25)
  found <- page_rows(home)
  # The missing page break is no matter of the font.
  expect_pages(
    home,
    "page 1: Table 3 directly follows Table 2 on the same page"
  )
  expect_match(found$detail, "LibreOffice used .* in place of No Such Font$")
  other <- page_rows(home, rule_word_pages_font)
  expect_match(
    page_faults(other),
    "^page 1, Table 1, column \"Count\": a number is split"
  )
  expect_match(other$detail, "LibreOffice used .* in place of No Such Font$")

  home <- page_project(count_table())
  narrow_column(page_file(home), 2, 0.25)
  expect_identical(page_rows(home, rule_word_pages_font)$status, "PASS")
  expect_length(page_faults(page_rows(home)), 1)
})

test_that("a font that is missing elsewhere changes no finding, and a substitute that the file has too is found", {
  skip_without_pages()
  # The heading alone has a missing font. The table and the text have Arial.
  lines <- c(
    "# Heading",
    "",
    count_table(),
    "```{=openxml}",
    rep(page_break, 2),
    "```",
    "",
    "Text."
  )
  home <- page_project(lines)
  own_font <- function(id, font) {
    return(paste0(
      "<w:style w:type=\"paragraph\" w:styleId=\"",
      id,
      "\"><w:name w:val=\"",
      id,
      "\"/><w:rPr><w:rFonts w:ascii=\"",
      font,
      "\" w:hAnsi=\"",
      font,
      "\"/></w:rPr></w:style></w:styles>"
    ))
  }
  change_part(page_file(home), "word/styles.xml", function(x) {
    x <- gsub("w:styleId=\"Heading1\"", "w:styleId=\"Old\"", x)
    return(sub("</w:styles>", own_font("Heading1", "No Such Font"), x))
  })
  narrow_column(page_file(home), 2, 0.25)
  faults <- page_faults(page_rows(home))
  expect_length(faults, 2)
  expect_match(faults[1], "a number is split over lines")
  expect_identical(faults[2], "page 2 is blank")
  expect_identical(page_rows(home, rule_word_pages_font)$status, "PASS")

  # The font that LibreOffice takes for a missing one, here as the font of a paragraph.
  folder <- withr::local_tempdir()
  probe <- page_docx(
    file.path(folder, "a.docx"),
    "Text.",
    font = "No Such Font"
  )
  docx <- read_docx(probe, folder)
  taken <- pdf_fonts(write_pdf(docx, folder, 120), folder, 1, 120)
  taken <- gsub("(?<=[a-z])(?=[A-Z])", " ", taken[1], perl = TRUE)
  lines <- c(
    "::: {custom-style=\"Taken\"}",
    "A paragraph.",
    ":::",
    "",
    count_table()
  )
  home <- page_project(lines, font = "No Such Font")
  change_part(page_file(home), "word/styles.xml", function(x) {
    x <- gsub("w:styleId=\"Taken\"", "w:styleId=\"Old\"", x)
    return(sub("</w:styles>", own_font("Taken", taken), x))
  })
  narrow_column(page_file(home), 2, 0.25)
  expect_length(page_faults(page_rows(home)), 0)
  found <- page_rows(home, rule_word_pages_font)
  expect_match(page_faults(found), "a number is split over lines")
  expect_match(
    found$detail,
    paste0("in place of No Such Font, probably with .*", gsub(" ", "", taken))
  )
})

test_that("a number with no-break spaces that breaks between its groups fails", {
  skip_without_pages()
  x <- data.frame(Group = "Exposed", Count = "12 565 345")
  tab <- table_parts(x, "**Table 1.** Made up.", NULL, NULL, NULL, NULL)
  home <- page_project(word_lines(tab, page_room(a4_page)))
  expect_pages(home, character(0))
  narrow_column(page_file(home), 2, 0.7)
  expect_pages(
    home,
    "page 1, Table 1, column \"Count\": a number is split over lines: 12 565 345 over 2 lines"
  )
})

test_that("a sign from another font, a superscript and a space in a number do not split it", {
  skip_without_pages()
  minus <- chr(0x2212)
  x <- data.frame(
    A = c("12^a^", "1 565"),
    B = paste0(
      minus,
      c("1.23", "0.50"),
      " (",
      minus,
      "2.34 to ",
      chr(0x2265),
      "0.12)"
    )
  )
  tab <- table_parts(x, "**Table 1.** Made up.", NULL, NULL, NULL, NULL)
  home <- page_project(
    word_lines(tab, page_room(a4_page)),
    font = "No Such Font"
  )
  found <- page_rows(home)
  expect_identical(found$status, "PASS")
  expect_no_match(found$detail, "no page shows")
  expect_no_match(found$detail, "Findings left")
})

# The sweep ------------------------------------------------------------------------

# A page with a gap of `n` lines, the display `lines` and a text.
swept <- function(n, lines) {
  gap <- paste0(
    "<w:p><w:pPr><w:pageBreakBefore/></w:pPr><w:r><w:t>Top.</w:t></w:r></w:p>",
    "<w:p><w:pPr><w:spacing w:before=\"0\" w:after=\"0\" w:line=\"",
    n * 290 + 20,
    "\" w:lineRule=\"exact\"/></w:pPr></w:p>"
  )
  return(c("```{=openxml}", gap, "```", "", lines, "End."))
}

test_that("at 45 places on the page, no caption and no note leaves its display", {
  skip_without_pages()
  places <- 0:44
  # "@" is the place.
  kinds <- list(
    figure = figure_lines("Capfigure@."),
    shared = c("", "![](a.png){width=2in}", figure_lines("Capshared@.")),
    short = table_lines("Capshort@.", 3, "Noteshort@."),
    long = table_lines("Caplong@.", 14, "Notelong@.")
  )
  lines <- lapply(kinds, function(kind) {
    return(lapply(places, function(n) return(swept(n, gsub("@", n, kind)))))
  })
  file <- file.path(withr::local_tempdir(), "a.docx")
  page_docx(file, unlist(lines))
  words <- docx_words(file)$words
  at <- function(what, kind) {
    found <- match(paste0(what, kind, places, "."), words$text)
    expect_false(anyNA(found))
    return(found)
  }
  for (kind in c("figure", "shared")) {
    # The last image is 2 inches high, and the upper margin is 72 points.
    expect_identical(
      sum(words$top[at("Cap", kind)] < 72 + 144),
      0L,
      info = kind
    )
  }
  for (kind in c("short", "long")) {
    cap <- at("Cap", kind)
    expect_identical(
      sum(words$page[cap] != words$page[cap + 1]),
      0L,
      info = kind
    )
    note <- at("Note", kind)
    expect_identical(
      sum(words$page[note] != words$page[note - 1]),
      0L,
      info = kind
    )
  }
})

test_that("at 45 places on the page, a table after a table starts a page, and no page is blank", {
  skip_without_pages()
  first <- table_lines()
  second <- list(
    table_lines("**Table 2.** More."),
    figure_lines("Figure 1. One.")
  )
  lines <- lapply(0:44, function(n) {
    return(swept(n, c(first, second[[n %% 2 + 1]])))
  })
  home <- page_project(unlist(lines))
  expect_pages(home, character(0))
})

# Without a program ----------------------------------------------------------------

test_that("on a full page, a white paragraph and a section break after a table give no blank page", {
  skip_without_pages()
  # The table ends at each height of the last lines of the page.
  gap <- function(n) {
    return(paste0(
      "<w:p><w:pPr><w:pageBreakBefore/><w:spacing w:before=\"0\" w:after=\"0\" w:line=\"",
      12700 + n * 25,
      "\" w:lineRule=\"exact\"/></w:pPr><w:r><w:t>Top.</w:t></w:r></w:p>"
    ))
  }
  raw <- function(x) return(c("", "```{=openxml}", x, "```", ""))
  white <- "<w:p><w:r><w:t xml:space=\"preserve\">&#160;</w:t></w:r></w:p>"
  table <- table_lines(NULL, rows = 2)
  figure <- figure_lines("Figure 1. One.", "1in")
  for (between in c(white, quarto_portrait_end)) {
    lines <- lapply(0:15, function(n) {
      return(c(raw(gap(n)), table, raw(between), figure, "End.", ""))
    })
    expect_pages(page_project(unlist(lines)), character(0))
  }
})

test_that("a figure with its caption as a text stays with it, and a table without a caption goes to the next page", {
  skip_without_pages()
  lines <- c(
    "Text.",
    "",
    "![](a.png){width=1in}",
    "",
    "Figure 1. Made up.",
    table_lines(NULL, rows = 2),
    "Text."
  )
  home <- page_project(lines)
  words <- docx_words(page_file(home))$words
  expect_identical(words$page[words$text == "Figure"], 1L)
  expect_identical(unique(words$page[words$text == "Row"]), 2L)
})

test_that("a figure without a caption gets a page of its own", {
  skip_without_pages()
  lines <- c(table_lines(rows = 2), "![](a.png){width=1in}", "", "End.")
  home <- page_project(lines)
  words <- docx_words(page_file(home))$words
  expect_identical(words$page[words$text == "End."], 2L)
  # The image, 1 inch high, is above the text.
  expect_gt(words$top[words$text == "End."], 72 + 72)
})

test_that("without a program the two rules give SKIP with its name, and never PASS", {
  home <- withr::local_tempdir()
  write_lines(home, file.path(page_draft, "resources/manuscript.qmd"), "Text.")
  write_docx_body(
    home,
    file.path(page_draft, "manuscript.docx"),
    w_par("Text.")
  )
  bin <- withr::local_tempdir()
  for (name in setdiff(page_programs, c("soffice", "pdffonts"))) {
    write_lines(bin, name, "#!/bin/sh")
    Sys.chmod(file.path(bin, name), "755")
  }
  skip_on_os("windows")
  withr::local_envvar(PATH = bin)
  for (rule in list(rule_word_pages, rule_word_pages_font)) {
    found <- page_rows(home, rule)
    expect_identical(found$status, "SKIP")
    expect_match(
      found$detail,
      "because soffice and pdffonts are not on the PATH",
      fixed = TRUE
    )
  }
})

test_that("a file with an image alone, a formula and a list is read to its end", {
  skip_without_pages()
  home <- page_project("![](a.png){width=2in}")
  expect_match(page_rows(home)$detail, "^pages read: 1 of manuscript.docx")
  lines <- c(
    "$x^2 + y_1$ and text.",
    "",
    "1. One item",
    "2. Two[^1] items",
    "",
    "[^1]: A note."
  )
  home <- page_project(c(lines, count_table()))
  found <- page_rows(home)
  expect_identical(found$status, "PASS")
  expect_no_match(found$detail, "no page shows")
})

# Puts programs before those of the PATH. Each element of `...` is named by its program and
# holds the lines of a shell script. "@" is the real program with its arguments, and $l the last
# argument.
local_programs <- function(..., env = parent.frame()) {
  bin <- withr::local_tempdir(.local_envir = env)
  scripts <- list(...)
  for (name in names(scripts)) {
    real <- paste(shQuote(Sys.which(name)), "\"$@\"")
    lines <- gsub("@", real, scripts[[name]], fixed = TRUE)
    write_lines(bin, name, c("#!/bin/sh", "for a; do l=$a; done", lines))
    Sys.chmod(file.path(bin, name), "755")
  }
  path <- paste(bin, Sys.getenv("PATH"), sep = ":")
  withr::local_envvar(PATH = path, .local_envir = env)
  return(invisible(bin))
}

test_that("a program that fails, gives nothing or gives a part of a page gives SKIP with the reason in both rules", {
  skip_on_os("windows")
  skip_without_pages()
  # The second page is blank, and the count is split.
  home <- page_project(c(
    count_table(),
    "```{=openxml}",
    rep(page_break, 2),
    "```",
    "",
    "Text."
  ))
  narrow_column(page_file(home), 2, 0.25)
  drop_words <- "sed -i -e '/>[0-9]*<.word>/d' -e '/>[A-Z][a-z]*</d' $l"
  cases <- list(
    list(list(soffice = "exit 1"), "soffice ended with the status 1"),
    list(list(soffice = "exit 0"), "soffice gave no PDF"),
    list(list(soffice = c("@", "exit 77")), "soffice ended with the status 77"),
    list(
      list(pdftotext = c("@", "exit 3")),
      "pdftotext ended with the status 3"
    ),
    list(
      list(pdftotext = "exit 0"),
      "pdftotext gave no whole list of the words"
    ),
    list(
      list(pdftotext = c("@", "head -c 900 $l > $l.x", "mv $l.x $l")),
      "pdftotext gave no whole list of the words"
    ),
    list(
      list(pdftotext = c("@", drop_words)),
      "no page shows most of the cells of Table 1"
    ),
    list(
      list(pdftotext = c("@", "sed -i '/<word /d' $l")),
      "no page shows most of the paragraphs and the cells of Table 1"
    ),
    list(list(pdffonts = "exit 2"), "pdffonts ended with the status 2"),
    list(list(pdffonts = "exit 0"), "pdffonts gave no font"),
    list(
      list(pdftoppm = c("@", "rm $l-2.pgm", "exit 1")),
      "pdftoppm ended with the status 1"
    ),
    list(
      list(pdftoppm = c("@", "rm $l-2.pgm")),
      "pdftoppm gave 2 pages, and pdftotext 3"
    ),
    list(
      list(
        pdftoppm = c("@", "head -c 500 $l-2.pgm > $l.x", "mv $l.x $l-2.pgm")
      ),
      "pdftoppm gave a page that is not whole"
    )
  )
  for (case in cases) {
    local({
      do.call(local_programs, c(case[[1]], env = environment()))
      for (rule in list(rule_word_pages, rule_word_pages_font)) {
        found <- page_rows(home, rule)
        expect_identical(found$status, "SKIP", info = case[[2]])
        expect_true(
          grepl(
            paste("its pages were not all read, because", case[[2]]),
            found$detail,
            fixed = TRUE
          ),
          info = paste(found$detail, case[[2]])
        )
      }
    })
  }
  # The session keeps no page of a run that failed.
  expect_length(page_faults(page_rows(home)), 2)
})

test_that("a program starts without the LD_LIBRARY_PATH of R, and R keeps its own", {
  skip_on_os("windows")
  folder <- withr::local_tempdir()
  local_programs(soffice = "echo \"[$LD_LIBRARY_PATH]\"")
  log <- file.path(folder, "log.txt")
  withr::local_envvar(LD_LIBRARY_PATH = "/usr/lib/x86_64-linux-gnu:/opt/R/lib")
  run_program("soffice", character(0), 20, log)
  expect_identical(readLines(log), "[]")
  expect_identical(
    Sys.getenv("LD_LIBRARY_PATH"),
    "/usr/lib/x86_64-linux-gnu:/opt/R/lib"
  )
  # An empty value and none are the same for a program, and R keeps its own state.
  withr::local_envvar(LD_LIBRARY_PATH = NA)
  run_program("soffice", character(0), 20, log)
  expect_identical(readLines(log), "[]")
  expect_true(is.na(Sys.getenv("LD_LIBRARY_PATH", NA)))
})

test_that("the first line of an error has no home folder of Linux, macOS or Windows", {
  log <- withr::local_tempfile()
  first <- function(line) {
    writeLines(line, error_file(log))
    return(first_error(log))
  }
  expect_identical(first("no /home/eva/a.docx"), ": no ~/a.docx")
  expect_identical(first("no '/Users/eva/a.docx'"), ": no '~/a.docx'")
  expect_identical(first("no C:\\Users\\eva\\a.docx"), ": no ~\\a.docx")
  expect_identical(first("no C:/Users/eva/a.docx"), ": no ~/a.docx")
  withr::local_envvar(USERPROFILE = "C:\\Users\\Eva Berg")
  expect_identical(first("no C:\\Users\\Eva Berg\\a.docx"), ": no ~\\a.docx")
  expect_identical(first("no C:/Users/Eva Berg/a.docx"), ": no ~/a.docx")
  withr::local_envvar(USERPROFILE = "C:/Users/Eva Berg")
  expect_identical(first("no C:\\Users\\Eva Berg\\a.docx"), ": no ~\\a.docx")
})

test_that("the reason of a program that fails has the first line of its error output, without a home folder", {
  skip_on_os("windows")
  skip_if_not(has_pandoc(), "Pandoc is not there")
  reason <- function(home, ...) {
    none <- stats::setNames(rep(list("exit 0"), 4), page_programs)
    none$soffice <- c(...)
    do.call(local_programs, c(none, env = parent.frame()))
    return(sub("^.*, because ", "", page_rows(home)$detail))
  }
  home <- page_project("Text.")
  expect_identical(
    reason(
      home,
      "echo 'Warning: failed to launch javaldx' >&2",
      "echo >&2",
      "echo 'soffice.bin: error while loading shared libraries: libreglo.so' >&2",
      "echo 'A second line' >&2",
      "exit 127"
    ),
    paste(
      "soffice ended with the status 127:",
      "soffice.bin: error while loading shared libraries: libreglo.so"
    )
  )
  # Without another line, the warning is what there is.
  expect_identical(
    reason(home, "echo 'Warning: no Java' >&2", "exit 1"),
    "soffice ended with the status 1: Warning: no Java"
  )
  expect_identical(reason(home, "exit 1"), "soffice ended with the status 1")
  expect_identical(
    reason(home, "echo 'Error: no filter' >&2", "exit 0"),
    "soffice gave no PDF: Error: no filter"
  )
  withr::local_envvar(HOME = "/srv/people/eva")
  expect_identical(
    reason(
      home,
      "echo 'no /srv/people/eva/a, /home/eva/b, /Users/eva/c and /usr/lib/d' >&2",
      "exit 1"
    ),
    "soffice ended with the status 1: no ~/a, ~/b, ~/c and /usr/lib/d"
  )
})

test_that("a program that does not finish gives SKIP, and no draft gives SKIP", {
  skip_on_os("windows")
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- page_project("Text.")
  none <- stats::setNames(rep(list("exit 0"), 4), page_programs)
  none$soffice <- "exec sleep 20"
  do.call(local_programs, none)
  for (rule in list(rule_word_pages, rule_word_pages_font)) {
    found <- page_rows(home, rule, seconds = 1)
    expect_identical(found$status, "SKIP")
    expect_match(
      found$detail,
      "soffice did not finish in 1 seconds",
      fixed = TRUE
    )
  }
  none <- withr::local_tempdir()
  expect_identical(page_rows(none)$status, "SKIP")
  expect_identical(page_rows(none)$detail, "there is no draft")
})

test_that("a damaged Word file fails, and no program reads it", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  local_mocked_bindings(
    page_programs = character(0),
    write_pdf = function(...) stop("no program runs here", call. = FALSE)
  )
  home <- page_project("Text.")
  file <- page_file(home)
  whole <- readBin(file, "raw", file.size(file))
  cut <- function(part) {
    return(function() {
      return(change_part(file, part, function(x) return(substr(x, 1, 500))))
    })
  }
  damages <- list(
    "empty" = function() return(writeBin(raw(0), file)),
    "half" = function() {
      return(writeBin(whole[seq_len(length(whole) %/% 2)], file))
    },
    "no zip" = function() return(writeLines("no zip", file)),
    "text" = cut("word/document.xml"),
    # The reader of the XML warns when the text ends in a name.
    "name" = function() {
      return(change_part(file, "word/document.xml", function(x) {
        return(sub("(?s)(<w:body>).*$", "\\1<w:p><w:", x, perl = TRUE))
      }))
    },
    "styles" = cut("word/styles.xml"),
    "theme" = cut("word/theme/theme1.xml"),
    "no body" = function() {
      return(change_part(file, "word/document.xml", function(x) {
        return(sub("(?s)<w:body>.*</w:body>", "", x, perl = TRUE))
      }))
    }
  )
  for (name in names(damages)) {
    writeBin(whole, file)
    damages[[name]]()
    # The reader of the XML can warn, and the finding tells enough.
    found <- expect_no_warning(page_rows(home))
    expect_identical(found$status, "FAIL", info = name)
    expect_match(found$detail, "it is not a whole .docx file$", info = name)
    # The rule of the fonts gives no PASS for it.
    expect_identical(
      page_rows(home, rule_word_pages_font)$status,
      "SKIP",
      info = name
    )
  }
})

test_that("a finding belongs to its paragraph or its cell, also when two have the same text", {
  units <- data.frame(
    id = 1:6,
    text = c("Same.", "Same.", "1565", "22", "33", "44"),
    table = c(0L, 0L, 1L, 1L, 1L, 1L),
    at = c(0L, 0L, 1L, 1L, 1L, 2L),
    where = c("P", "P", rep("Table 1, column \"n\"", 4))
  )
  units$fonts <- list("Aptos", "Arial", "Arial", "Arial", "Aptos", "Arial")
  parts <- function(page) {
    rows <- by_place(data.frame(unit = 1:6, page = page), units)
    return(unname(lapply(rows, function(x) return(x$unit))))
  }
  # The cells of a column are together on one page and in one font. Columns 1 and 2 have one name.
  expect_identical(parts(1), list(1L, 2L, 3:4, 5L, 6L))
  expect_identical(parts(c(1, 1, 1, 2, 2, 2)), list(1L, 2L, 3L, 4L, 5L, 6L))
})

test_that("two paragraphs with one text outside the margins give a finding each, in the rule of its font", {
  skip_without_pages()
  # Each paragraph begins 60 points before the margin.
  paragraph <- function(font) {
    return(paste0(
      "<w:p><w:pPr><w:ind w:left=\"-1200\"/></w:pPr><w:r><w:rPr><w:rFonts w:ascii=\"",
      font,
      "\" w:hAnsi=\"",
      font,
      "\"/></w:rPr><w:t>The registration of a made-up trial, with one text at two places.</w:t>",
      "</w:r></w:p>"
    ))
  }
  lines <- c(
    "```{=openxml}",
    paragraph("No Such Font"),
    paragraph("Arial"),
    "```",
    "",
    "Text."
  )
  home <- page_project(lines)
  expect_length(page_faults(page_rows(home)), 1)
  expect_match(
    page_rows(home)$detail,
    "in place of Arial, with the same widths$"
  )
  found <- page_rows(home, rule_word_pages_font)
  expect_length(page_faults(found), 1)
  expect_match(found$detail, "in place of No Such Font, probably with")
})

test_that("a lost cell is named on each result of the file, and most of the cells give SKIP, whatever paragraphs they have", {
  skip_on_os("windows")
  skip_without_pages()
  x <- data.frame(a = "one", b = "bb", c = "cc")
  # Six cells and nine paragraphs.
  names(x) <- c("w1<br>w2<br>w3<br>w4", "bh", "ch")
  tab <- table_parts(x, "**Table 1.** Made up.", NULL, NULL, NULL, NULL)
  table <- word_lines(tab, page_room(a4_page))
  home <- page_project(c(
    table,
    "```{=openxml}",
    rep(page_break, 2),
    "```",
    "",
    "Text."
  ))
  lose <- function(cells) return(paste0("sed -i -E '/>(", cells, ")</d' $l"))
  named <- "Cells of Table 1 that no page shows: 2$"
  local({
    local_programs(pdftotext = c("@", lose("bh|bb")))
    found <- page_rows(home)
    expect_identical(page_faults(found), "page 2 is blank")
    expect_match(found$detail, named)
  })
  # The session keeps the pages of a file, so this file is another one.
  home <- page_project(c(table, "Another text."))
  local({
    local_programs(pdftotext = c("@", lose("bh|ch|bb|cc")))
    found <- page_rows(home)
    expect_identical(found$status, "SKIP")
    expect_match(
      found$detail,
      "no page shows most of the cells of Table 1",
      fixed = TRUE
    )
  })
  # In the rule of the other font, and on a PASS line.
  home <- page_project(
    c(table, "```{=openxml}", rep(page_break, 2), "```", "", "Text."),
    font = "No Such Font"
  )
  local({
    local_programs(pdftotext = c("@", lose("bh|bb")))
    expect_match(page_rows(home, rule_word_pages_font)$detail, named)
    expect_match(page_rows(home)$detail, named)
  })
})

test_that("a table with a cell that no page shows is named on the line", {
  units <- data.frame(
    id = 1:5,
    table = c(0, 1, 1, 1, 2),
    name = c("x", rep("Table 1", 3), "Table 2")
  )
  units$cell <- c(0L, 1:3, 1L)
  units$place <- list(1L, 2L, c(3L, NA), 4L, 5L)
  expect_identical(lost_cells(units), "Cells of Table 1 that no page shows: 1")
  units$place[[4]] <- NA_integer_
  expect_error(
    lost_cells(units),
    "no page shows most of the cells of Table 1",
    fixed = TRUE
  )
  # The reason names each other table too.
  units <- rbind(units, units[c(5, 5), ])
  units$cell <- c(0L, 1:3, 1:3)
  units$place[[6]] <- NA_integer_
  expect_identical(
    or_message(lost_cells(units)),
    paste(
      "no page shows most of the cells of Table 1.",
      "Cells of Table 2 that no page shows: 1"
    )
  )
})

test_that("the rule reads the files of a build only, in the newest draft, and changes none", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- page_project("Text.")
  built <- file.path(home, page_draft)
  for (name in c(
    "checklist_strobe.docx",
    "manuscript_ab.docx",
    "~$nuscript.docx"
  )) {
    file.copy(page_file(home), file.path(built, name))
  }
  write_docx_body(home, "manuscript/manual/v001_m01_AB.docx", w_par("Text."))
  write_docx_body(
    home,
    "manuscript/built/v000_m01/manuscript.docx",
    w_par("Text.")
  )
  write_lines(
    home,
    "manuscript/built/v000_m01/resources/manuscript.qmd",
    "Text."
  )
  expect_identical(
    draft_word_files(built),
    c("checklist_strobe.docx", "manuscript.docx")
  )
  seen <- character(0)
  local_mocked_bindings(
    page_programs = character(0),
    read_pages = function(file, seconds) {
      seen <<- c(seen, relative_to(file, home))
      none <- data.frame(detail = character(0), font = logical(0))
      return(list(count = 2, found = none, note = ""))
    }
  )
  found <- page_rows(home)
  expect_identical(
    seen,
    file.path(page_draft, c("checklist_strobe.docx", "manuscript.docx"))
  )
  expect_identical(
    found$detail,
    "pages read: 4 of checklist_strobe.docx, manuscript.docx"
  )
})

test_that("LibreOffice reads a copy, and the folder of the draft stays as it is", {
  skip_without_pages()
  home <- page_project(count_table())
  state <- function() {
    files <- list.files(
      home,
      recursive = TRUE,
      all.files = TRUE,
      full.names = TRUE
    )
    return(cbind(
      md5 = tools::md5sum(files),
      time = as.character(file.mtime(files))
    ))
  }
  before <- state()
  page_rows(home)
  expect_identical(state(), before)
})

# check_all() on a draft whose pages have the findings `found`.
checked_pages <- function(
  detail = character(0),
  font = logical(0),
  env = parent.frame()
) {
  home <- withr::local_tempdir(.local_envir = env)
  writeLines("extends: writeit_2026_12_22", file.path(home, "writeit.yml"))
  write_lines(home, file.path(page_draft, "resources/manuscript.qmd"), "Text.")
  write_docx_body(
    home,
    file.path(page_draft, "manuscript.docx"),
    w_par(paste(c("Text", detail)))
  )
  local_mocked_bindings(
    page_programs = character(0),
    read_pages = function(...) {
      found <- data.frame(detail = detail, font = font)
      return(list(count = 1, found = found, note = c("", "A note.")))
    }
  )
  return(path_findings_of(home))
}
path_findings_of <- function(home) {
  local_mocked_bindings(
    quit_r = function(status) return(invisible(NULL)),
    .package = "checkit"
  )
  utils::capture.output(found <- check_all(home))
  return(found[found$rule %in% c("word_pages", "word_pages_font"), ])
}

test_that("the first line of each rule names each other file that was not checked as a whole", {
  home <- withr::local_tempdir()
  for (stem in c("a", "b", "c", "d")) {
    write_lines(
      home,
      file.path(page_draft, "resources", paste0(stem, ".qmd")),
      "Text."
    )
    write_docx_body(
      home,
      file.path(page_draft, paste0(stem, ".docx")),
      w_par(stem)
    )
  }
  result <- function(detail = character(0), font = logical(0), ...) {
    found <- data.frame(detail = detail, font = font)
    return(c(list(count = 1, found = found, note = ""), list(...)))
  }
  # The lines of the rule `rule` when `...` holds the pages of some of the files.
  rows <- function(rule, ...) {
    pages <- list(a = result(), b = result(), c = result(), d = result())
    given <- list(...)
    pages[names(given)] <- given
    local_mocked_bindings(
      page_programs = character(0),
      cached_read = function(kind, file, ...) {
        return(pages[[sub("[.]docx$", "", basename(file))]])
      }
    )
    found <- page_rows(home, rule)
    return(paste(
      found$status,
      gsub(paste0(page_draft, "/"), "", found$detail, fixed = TRUE)
    ))
  }
  lost <- "Cells of Table 1 that no page shows: 1"
  unread <- "its pages were not all read, because pdftoppm failed"
  blank <- function(font) return(result("page 2 is blank", font))
  expect_identical(
    rows(
      rule_word_pages,
      a = blank(FALSE),
      b = result(lost = lost),
      c = result(problem = "pdftoppm failed")
    ),
    c(
      paste0(
        "FAIL a.docx: page 2 is blank. b.docx: ",
        lost,
        ". c.docx: ",
        unread
      ),
      paste("SKIP c.docx:", unread)
    )
  )
  expect_identical(
    rows(rule_word_pages_font, a = blank(TRUE), b = result(lost = lost)),
    paste0("FAIL a.docx: page 2 is blank. b.docx: ", lost)
  )
  # The rule of the fonts has no finding here, and its PASS names the table.
  expect_identical(
    rows(rule_word_pages_font, a = blank(FALSE), b = result(lost = lost)),
    paste0("PASS ", pass_word_pages_font, ". b.docx: ", lost)
  )
  expect_identical(
    rows(rule_word_pages, a = blank(TRUE), d = result(lost = lost)),
    paste0(
      "PASS pages read: 4 of a.docx, b.docx, c.docx, d.docx. ",
      "Findings left to word_pages_font: 1. d.docx: ",
      lost
    )
  )
  # The line of a file does not name the table twice.
  own <- result(paste0("page 2 is blank. ", lost), FALSE, lost = lost)
  expect_identical(
    rows(rule_word_pages, a = own),
    paste0("FAIL a.docx: page 2 is blank. ", lost)
  )
  # A damaged file is a FAIL of one rule, and no PASS of the other.
  damaged <- result("damaged", FALSE, problem = "it is damaged", damaged = TRUE)
  expect_identical(rows(rule_word_pages, b = damaged), "FAIL b.docx: damaged")
  expect_identical(
    rows(rule_word_pages_font, b = damaged),
    "SKIP b.docx: its pages were not all read, because it is damaged"
  )
})

test_that("check_all() gives a finding FAIL, one of another font WARN, and else PASS for both", {
  found <- checked_pages(
    c("page 1 is blank", "page 2 is blank"),
    c(FALSE, TRUE)
  )
  expect_identical(found$status, c("FAIL", "WARN"))
  expect_match(
    found$detail[1],
    "manuscript.docx: page 1 is blank. Fix: give the table more"
  )
  expect_match(
    found$detail[2],
    "manuscript.docx: page 2 is blank. Fix: look at the page in Word"
  )
  checkit::expect_rule_red("word_pages", found)
  checkit::expect_rule_red("word_pages_font", found, level = "warn")
  # A PASS of the first rule tells that the second one has a finding.
  found <- checked_pages("page 3 is blank", TRUE)
  expect_identical(found$status, c("PASS", "WARN"))
  expect_match(
    found$detail[1],
    "Findings left to word_pages_font: 1",
    fixed = TRUE
  )
  found <- checked_pages()
  expect_identical(found$status, c("PASS", "PASS"))
  expect_match(
    found$detail[1],
    "/manuscript.docx: A note.",
    fixed = TRUE
  )
  checkit::expect_rule_green("word_pages", found)
  checkit::expect_rule_green("word_pages_font", found)
})

# The places of the words ----------------------------------------------------------

# Words on the lines `lines`, a list of pages, each with one string for each line.
made_words <- function(...) {
  rows <- Map(
    function(lines, page) {
      return(do.call(
        rbind,
        Map(
          function(line, k) {
            text <- strsplit(line, " ")[[1]]
            left <- cumsum(c(0, nchar(text)[-length(text)] + 1)) * 5
            return(data.frame(
              page = page,
              left = left,
              top = 20 * k,
              right = left + 5 * nchar(text),
              bottom = 20 * k + 12,
              text = text
            ))
          },
          lines,
          seq_along(lines)
        )
      ))
    },
    list(...),
    seq_along(list(...))
  )
  return(do.call(rbind, rows))
}
placed <- function(text, words) {
  units <- place_units(data.frame(text = text), words)
  return(lapply(units$place, function(at) return(unique(words$page[at]))))
}

test_that("a text is found after a repeated header, a page number and a footnote mark, and over two pages", {
  words <- made_words(
    c("Group Count", "Exposed 12", "7"),
    c("Group Count", "Unexposed 12", "A long text that goes", "8"),
    c("on to the next1 page.", "9")
  )
  cells <- c("Group", "Count", "Exposed", "12", "Unexposed", "12")
  expect_identical(
    placed(c(cells, "A long text that goes on to the next page."), words),
    list(1L, 1L, 1L, 1L, 2L, 2L, c(2L, 3L))
  )
  # The numbers of a list and a footnote mark are no text of a short item.
  words <- made_words(c("1. One item", "2. Two1 items", "Text."))
  expect_identical(
    placed(c("One item", "Two items", "Text."), words),
    list(1L, 1L, 1L)
  )
  words <- made_words(
    c("Group Count", "Exposed 12", "7"),
    c("Group Count", "A long text that goes", "8")
  )
  # A text that no page shows takes no place of another one.
  expect_identical(
    placed(c("Group", "Count", "A hidden text", "Exposed", "12"), words),
    list(1L, 1L, NA_integer_, 1L, 1L)
  )
})

test_that("the numbers on the two sides of a formula are two numbers", {
  cell <- xml2::read_xml(paste0(
    "<w:p xmlns:w=\"w\" xmlns:m=\"m\"><w:r><w:t>12</w:t></w:r><m:oMath><m:r><m:t>\u00d7</m:t></m:r></m:oMath>",
    "<w:r><w:t>34</w:t></w:r></w:p>"
  ))
  expect_identical(visible_text(cell, squeeze = FALSE, formulas = FALSE), "12 34")
  expect_identical(visible_text(cell), "12\u00d734")
})

test_that("a sign of a formula takes no place of a page number", {
  math <- "xmlns:m=\"http://schemas.openxmlformats.org/officeDocument/2006/math\""
  body <- xml2::read_xml(paste0(
    "<w:body ",
    word_ns,
    " ",
    math,
    "><w:p><m:oMath><m:r><m:t>y1</m:t></m:r></m:oMath><w:r><w:t> and text.</w:t></w:r></w:p>",
    "</w:body>"
  ))
  units <- body_units(body, xml2::read_xml(no_styles))
  expect_identical(units$text, "  and text.")
  # LibreOffice 26.2 writes the number of the page before the text.
  words <- made_words(c("1", "and text."))
  expect_identical(place_units(units, words)$place, list(rep(2:3, c(3, 5))))
})

test_that("the words of a line come from left to right, and those of a cell with two lines stay together", {
  words <- data.frame(
    page = 1L,
    left = c(20, 40, 10, 100, 100, 200),
    top = c(10, 10, 11, 0, 20, 10),
    right = c(30, 50, 19, 120, 120, 220),
    bottom = c(22, 22, 21, 12, 32, 22),
    text = c("1.2", "to", "-", "two", "lines", "next")
  )
  expect_identical(
    in_line_order(words)$text,
    c("-", "1.2", "to", "two", "lines", "next")
  )
})

test_that("the pattern of a number takes its sign, its separators and its percent sign", {
  numbers <- function(x) {
    return(regmatches(x, gregexpr(table_number_pattern, x, perl = TRUE))[[1]])
  }
  nbsp <- chr(0xa0)
  expect_identical(numbers("1,565 (12.3%)"), c("1,565", "12.3%"))
  expect_identical(
    numbers(paste0("12", nbsp, "345 of 7")),
    c(paste0("12", nbsp, "345"), "7")
  )
  expect_identical(numbers("<0.001"), "<0.001")
  expect_identical(numbers("-1.2 to -0.3"), c("-1.2", "-0.3"))
  expect_identical(numbers("2019-2020"), c("2019", "2020"))
  expect_identical(numbers("Table S12, no number"), character(0))
})

test_that("the fonts of a PDF are compared by family, and those with the same widths are equal", {
  key <- function(pdf, docx) return(any(font_forms(pdf) %in% font_key(docx)))
  expect_true(key("Arial-BoldMT", "Arial"))
  expect_true(key("TimesNewRomanPSMT", "Times New Roman"))
  expect_true(key("FranklinGothic-Book", "Franklin Gothic Book"))
  expect_false(key("ArialNarrow", "Arial"))
  expect_false(key("NotoSans-Regular", "Aptos"))
  states <- font_states(
    c("Arial", "Calibri", "Aptos", "Noto Sans"),
    c("NimbusSans", "Calibri", "NotoSans", "DejaVuSans")
  )
  expect_identical(states$state, c("same", "here", "other", "here"))
  expect_identical(font_note("Calibri", states), "")
  expect_identical(
    font_note(c("Arial", "Aptos"), states),
    paste(
      "LibreOffice used NimbusSans in place of Arial, with the same widths;",
      "another font in place of Aptos, probably with NimbusSans or Calibri or NotoSans or DejaVuSans"
    )
  )
  # The font in place of Aptos can be another one of the document.
  states <- font_states(c("Aptos", "Noto Sans"), "NotoSans")
  expect_identical(states$state, c("other", "here"))
  expect_identical(
    font_note("Aptos", states),
    "LibreOffice used another font in place of Aptos, probably with NotoSans"
  )
  # The font of the same widths for Arial is that of the text, and maybe that of the table.
  states <- font_states(
    c("Arial", "Liberation Sans", "Aptos"),
    "LiberationSans"
  )
  expect_identical(states$state, c("same", "here", "other"))
  expect_identical(
    font_note("Aptos", states),
    "LibreOffice used another font in place of Aptos, probably with LiberationSans"
  )
  # When each font is missing, there is no doubt.
  states <- font_states(c("Aptos", "Aptos Display"), "NotoSans")
  expect_identical(
    font_note("Aptos", states),
    "LibreOffice used NotoSans in place of Aptos"
  )
})

test_that("the font of a text comes from its run, its styles or the theme", {
  styles <- paste0(
    "<w:styles ",
    word_ns,
    "><w:docDefaults><w:rPrDefault><w:rPr>",
    "<w:rFonts w:asciiTheme=\"minorHAnsi\"/></w:rPr></w:rPrDefault></w:docDefaults>",
    "<w:style w:type=\"paragraph\" w:default=\"1\" w:styleId=\"Normal\"/>",
    "<w:style w:type=\"paragraph\" w:styleId=\"Top\"><w:rPr><w:rFonts w:ascii=\"Font A\"/></w:rPr></w:style>",
    "<w:style w:type=\"paragraph\" w:styleId=\"Low\"><w:basedOn w:val=\"Top\"/></w:style>",
    "<w:style w:type=\"paragraph\" w:styleId=\"Unused\"><w:rPr><w:rFonts w:ascii=\"Font X\"/></w:rPr></w:style>",
    "</w:styles>"
  )
  theme <- paste0(
    "<a:theme xmlns:a=\"a\"><a:minorFont><a:latin typeface=\"Font M\"/></a:minorFont></a:theme>"
  )
  parts <- with_relations(
    list("word/theme/theme1.xml" = charToRaw(theme)),
    c("word/theme/theme1.xml" = "theme")
  )
  fonts_of <- function(body) {
    body <- xml2::read_xml(paste0("<w:body ", word_ns, ">", body, "</w:body>"))
    docx <- list(parts = parts, body = body, styles = xml2::read_xml(styles))
    return(docx_fonts(docx)$font)
  }
  expect_identical(fonts_of(w_par("a")), "Font M")
  low <- "<w:p><w:pPr><w:pStyle w:val=\"Low\"/></w:pPr><w:r><w:t>a</w:t></w:r></w:p>"
  expect_identical(fonts_of(low), "Font A")
  run <- "<w:p><w:r><w:rPr><w:rFonts w:ascii=\"Font R\"/></w:rPr><w:t>a</w:t></w:r></w:p>"
  expect_identical(fonts_of(paste0(run, low)), c("Font R", "Font A"))
  # A blank page depends on the font of the text, and not on that of a heading.
  fonts <- data.frame(
    id = 1:3,
    font = c("Font H", "Font B", "Font C"),
    size = c(50, 20, 5),
    heading = c(TRUE, FALSE, FALSE)
  )
  units <- data.frame(id = 1:3, display = 0)
  expect_identical(main_font(units, fonts), "Font B")
})
