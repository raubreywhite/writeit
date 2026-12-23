# Tests of make_styles_docx(). Each coauthor file is invented: it is
# Pandoc's own reference.docx with edited parts.

skip_without_pandoc <- function() {
  testthat::skip_if_not(
    requireNamespace("rmarkdown", quietly = TRUE) &&
      rmarkdown::pandoc_available(),
    "Pandoc is not available to rmarkdown"
  )
}

# The parts of the .docx file `file` as UTF-8 strings, named by member, in
# member order.
docx_parts <- function(file) {
  d <- tempfile("docx_parts")
  names <- zip::zip_list(file)$filename
  zip::unzip(file, exdir = d)
  parts <- lapply(names, function(n) {
    f <- file.path(d, n)
    s <- rawToChar(readBin(f, "raw", file.size(f)))
    Encoding(s) <- "UTF-8"
    return(s)
  })
  names(parts) <- names
  return(parts)
}

# The parts of Pandoc's own reference.docx, from rmarkdown's Pandoc.
pandoc_parts <- function() {
  base <- tempfile(fileext = ".docx")
  system2(
    rmarkdown::pandoc_exec(),
    c("-o", shQuote(base), "--print-default-data-file", "reference.docx")
  )
  return(docx_parts(base))
}

# A coauthor .docx made from Pandoc's own reference.docx, with the parts
# changed by `edit`, a function of the named list of parts.
coauthor_docx <- function(edit) {
  parts <- edit(pandoc_parts())
  d <- tempfile("coauthor")
  for (n in names(parts)) {
    dir.create(dirname(file.path(d, n)), recursive = TRUE, showWarnings = FALSE)
    writeBin(charToRaw(enc2utf8(parts[[n]])), file.path(d, n))
  }
  out <- tempfile(fileext = ".docx")
  zip::zip(out, names(parts), root = d, mode = "mirror")
  return(out)
}

# Each <w:style> with the w:styleId `id` in the styles text `styles`.
style_of <- function(styles, id) {
  re <- sprintf("(?s)<w:style\\b[^>]*w:styleId=\"%s\"[^>]*>.*?</w:style>", id)
  return(regmatches(styles, gregexpr(re, styles, perl = TRUE))[[1]])
}

# `styles` with the style `id` replaced by `new`.
replace_style <- function(styles, id, new) {
  re <- sprintf("(?s)<w:style\\b[^>]*w:styleId=\"%s\"[^>]*>.*?</w:style>", id)
  m <- gregexpr(re, styles, perl = TRUE)
  regmatches(styles, m) <- list(new)
  return(styles)
}

# The word/styles.xml of the result of make_styles_docx() on the coauthor
# file that `edit` makes.
styles_out <- function(edit) {
  co <- coauthor_docx(edit)
  out <- file.path(
    withr::local_tempdir(.local_envir = parent.frame()),
    "r.docx"
  )
  make_styles_docx(co, out)
  return(docx_parts(out)[["word/styles.xml"]])
}

# The style Table of the coauthor file has one border, "nil", which
# make_styles_docx() removes.
table_with_nil_border <- function(parts) {
  parts[["word/styles.xml"]] <- sub(
    "(?s)(<w:style\\b[^>]*w:styleId=\"Table\"[^>]*>.*?<w:tblPr>)",
    "\\1<w:tblBorders><w:top w:val=\"nil\"/></w:tblBorders>",
    parts[["word/styles.xml"]],
    perl = TRUE
  )
  return(parts)
}

test_that("make_styles_docx() leaves the style Table without borders", {
  skip_without_pandoc()
  co <- coauthor_docx(table_with_nil_border)
  before <- style_of(docx_parts(co)[["word/styles.xml"]], "Table")
  expect_match(before, "<w:tblBorders>", fixed = TRUE)
  out <- file.path(withr::local_tempdir(), "sub", "reference.docx")
  make_styles_docx(co, out)
  table <- style_of(docx_parts(out)[["word/styles.xml"]], "Table")
  expect_no_match(table, "<w:tblBorders>", fixed = TRUE)
  expect_match(table, "<w:tblCellMar>", fixed = TRUE)
})

test_that("make_styles_docx() adds the paragraph style Table Note at 9 pt, and keeps that of the coauthor file", {
  skip_without_pandoc()
  expect_identical(
    style_of(styles_out(identity), "TableNote"),
    styles_table_note
  )
  expect_match(styles_table_note, "<w:sz w:val=\"18\"/>", fixed = TRUE)
  # There are 6 pt between the table and its note, and between the note and the text.
  expect_match(styles_table_note, "w:before=\"120\"", fixed = TRUE)
  expect_match(styles_table_note, "w:after=\"120\"", fixed = TRUE)
  expect_match(
    styles_table_note,
    "w:line=\"240\" w:lineRule=\"auto\"",
    fixed = TRUE
  )
  expect_match(styles_table_note, "w:firstLine=\"0\"", fixed = TRUE)
  own <- sub("w:val=\"18\"", "w:val=\"16\"", styles_table_note, fixed = TRUE)
  styles <- styles_out(function(p) {
    p[["word/styles.xml"]] <- sub(
      "</w:styles>",
      paste0(own, "</w:styles>"),
      p[["word/styles.xml"]],
      fixed = TRUE
    )
    return(p)
  })
  expect_identical(style_of(styles, "TableNote"), own)
  # Pandoc writes a style without a property for a name that the reference lacks.
  empty <- paste0(
    "<w:styles><w:style w:type=\"paragraph\" w:styleId=\"TableNote\">",
    "<w:name w:val=\"Table Note\"/><w:basedOn w:val=\"BodyText\"/></w:style></w:styles>"
  )
  expect_identical(
    with_table_note(empty),
    paste0("<w:styles>", styles_table_note, "</w:styles>")
  )
})

test_that("make_styles_docx() adds a Pandoc style that the coauthor file lacks", {
  skip_without_pandoc()
  compact <- style_of(pandoc_parts()[["word/styles.xml"]], "Compact")
  styles <- styles_out(function(p) {
    p[["word/styles.xml"]] <- replace_style(
      p[["word/styles.xml"]],
      "Compact",
      ""
    )
    return(p)
  })
  expect_identical(style_of(styles, "Compact"), compact)
})

test_that("make_styles_docx() keeps a style that the coauthor file has", {
  skip_without_pandoc()
  body_text <- paste0(
    "<w:style w:type=\"paragraph\" w:customStyle=\"1\" w:styleId=\"BodyText\">",
    "<w:name w:val=\"Body Text\"/><w:rPr><w:i/></w:rPr></w:style>"
  )
  styles <- styles_out(function(p) {
    p[["word/styles.xml"]] <- replace_style(
      p[["word/styles.xml"]],
      "BodyText",
      body_text
    )
    return(p)
  })
  expect_identical(style_of(styles, "BodyText"), body_text)
})

test_that("make_styles_docx() sets 9 pt at the start of the <w:rPr> of the style Table", {
  skip_without_pandoc()
  styles <- styles_out(function(p) {
    p[["word/styles.xml"]] <- sub(
      "(?s)(<w:style\\b[^>]*w:styleId=\"Table\"[^>]*>.*?)(</w:style>)",
      "\\1<w:rPr><w:b/></w:rPr>\\2",
      p[["word/styles.xml"]],
      perl = TRUE
    )
    return(p)
  })
  table <- style_of(styles, "Table")
  expect_identical(
    regmatches(table, gregexpr("<w:rPr>.*?</w:rPr>", table, perl = TRUE))[[1]],
    "<w:rPr><w:sz w:val=\"18\"/><w:szCs w:val=\"18\"/><w:b/></w:rPr>"
  )
})

test_that("make_styles_docx() adds a <w:rPr> with 9 pt to a style Table without one", {
  skip_without_pandoc()
  styles <- styles_out(function(p) {
    p[["word/styles.xml"]] <- replace_style(
      p[["word/styles.xml"]],
      "Table",
      "<w:style w:type=\"table\" w:styleId=\"Table\"><w:name w:val=\"Table\"/></w:style>"
    )
    return(p)
  })
  expect_identical(
    style_of(styles, "Table"),
    paste0(
      "<w:style w:type=\"table\" w:styleId=\"Table\"><w:name w:val=\"Table\"/>",
      "<w:rPr><w:sz w:val=\"18\"/><w:szCs w:val=\"18\"/></w:rPr></w:style>"
    )
  )
})

test_that("make_styles_docx() adds the character style Note in red", {
  skip_without_pandoc()
  styles <- styles_out(identity)
  expect_identical(
    style_of(styles, "Note"),
    paste0(
      "<w:style w:type=\"character\" w:customStyle=\"1\" w:styleId=\"Note\">",
      "<w:name w:val=\"Note\"/><w:rPr><w:color w:val=\"FF0000\"/></w:rPr>",
      "</w:style>"
    )
  )
})

test_that("make_styles_docx() keeps the style Note of the coauthor file", {
  skip_without_pandoc()
  note <- paste0(
    "<w:style w:type=\"character\" w:customStyle=\"1\" w:styleId=\"Note\">",
    "<w:name w:val=\"Note\"/><w:rPr><w:color w:val=\"0000FF\"/></w:rPr>",
    "</w:style>"
  )
  styles <- styles_out(function(p) {
    p[["word/styles.xml"]] <- sub(
      "</w:styles>",
      paste0(note, "</w:styles>"),
      p[["word/styles.xml"]],
      fixed = TRUE
    )
    return(p)
  })
  expect_identical(style_of(styles, "Note"), note)
})

test_that("make_styles_docx() takes the theme and the font table of the coauthor file", {
  skip_without_pandoc()
  co <- coauthor_docx(function(p) {
    p[["word/theme/theme1.xml"]] <- gsub(
      "Calibri",
      "Inventa Sans",
      p[["word/theme/theme1.xml"]],
      fixed = TRUE
    )
    p[["word/fontTable.xml"]] <- sub(
      "</w:fonts>",
      "<w:font w:name=\"Inventa Sans\"/></w:fonts>",
      p[["word/fontTable.xml"]],
      fixed = TRUE
    )
    return(p)
  })
  out <- file.path(withr::local_tempdir(), "reference.docx")
  make_styles_docx(co, out)
  expect_identical(
    docx_parts(out)[c("word/theme/theme1.xml", "word/fontTable.xml")],
    docx_parts(co)[c("word/theme/theme1.xml", "word/fontTable.xml")]
  )
})

test_that("make_styles_docx() replaces a font table with r:id by Pandoc's", {
  skip_without_pandoc()
  co <- coauthor_docx(function(p) {
    p[["word/fontTable.xml"]] <- sub(
      "</w:fonts>",
      "<w:font w:name=\"Embedded\"><w:embedRegular r:id=\"rId1\"/></w:font></w:fonts>",
      p[["word/fontTable.xml"]],
      fixed = TRUE
    )
    return(p)
  })
  out <- file.path(withr::local_tempdir(), "reference.docx")
  make_styles_docx(co, out)
  expect_identical(
    docx_parts(out)[["word/fontTable.xml"]],
    pandoc_parts()[["word/fontTable.xml"]]
  )
})

test_that("make_styles_docx() keeps the member order of Pandoc's reference.docx", {
  skip_without_pandoc()
  co <- coauthor_docx(identity)
  base <- tempfile(fileext = ".docx")
  system2(
    rmarkdown::pandoc_exec(),
    c("-o", shQuote(base), "--print-default-data-file", "reference.docx")
  )
  out <- file.path(withr::local_tempdir(), "reference.docx")
  make_styles_docx(co, out)
  expect_identical(zip::zip_list(out)$filename, zip::zip_list(base)$filename)
})

test_that("make_styles_docx() returns out, invisibly", {
  skip_without_pandoc()
  co <- coauthor_docx(identity)
  out <- file.path(withr::local_tempdir(), "reference.docx")
  expect_invisible(make_styles_docx(co, out))
  expect_identical(make_styles_docx(co, out), out)
  expect_identical(file.exists(out), TRUE)
})

test_that("make_styles_docx() stops on a part that is not XML and writes nothing", {
  skip_without_pandoc()
  co <- coauthor_docx(function(p) {
    p[["word/theme/theme1.xml"]] <- "<theme><unclosed></theme>"
    return(p)
  })
  out <- file.path(withr::local_tempdir(), "reference.docx")
  expect_error_full(
    make_styles_docx(co, out),
    paste0(
      "make_styles_docx() wrote no file: the part word/theme/theme1.xml ",
      "is not well-formed XML."
    )
  )
  expect_identical(file.exists(out), FALSE)
})

test_that("make_styles_docx() stops on an undeclared prefix and writes nothing", {
  skip_without_pandoc()
  co <- coauthor_docx(function(p) {
    p[["word/styles.xml"]] <- sub(
      "</w:styles>",
      "<w16du:x/></w:styles>",
      p[["word/styles.xml"]],
      fixed = TRUE
    )
    return(p)
  })
  out <- file.path(withr::local_tempdir(), "reference.docx")
  expect_error_full(
    make_styles_docx(co, out),
    paste0(
      "make_styles_docx() wrote no file: the part word/styles.xml ",
      "is not well-formed XML."
    )
  )
  expect_identical(file.exists(out), FALSE)
})

test_that("make_styles_docx() runs quarto pandoc when rmarkdown finds no Pandoc", {
  skip_without_pandoc()
  quarto <- Sys.which("quarto")
  skip_if_not(nzchar(quarto), "Quarto is not available")
  co <- coauthor_docx(identity)
  # A program "quarto" first on the PATH that writes its arguments, one per
  # line, to `log` and then runs the real Quarto.
  bin <- withr::local_tempdir()
  log <- file.path(bin, "quarto.log")
  writeLines(
    c(
      "#!/bin/sh",
      sprintf("printf '%%s\\n' \"$@\" > '%s'", log),
      sprintf("exec '%s' \"$@\"", quarto)
    ),
    file.path(bin, "quarto")
  )
  Sys.chmod(file.path(bin, "quarto"), "0755")
  withr::local_envvar(PATH = paste(bin, Sys.getenv("PATH"), sep = ":"))
  local_mocked_bindings(
    pandoc_available = function(...) FALSE,
    .package = "rmarkdown"
  )
  out <- file.path(withr::local_tempdir(), "reference.docx")
  make_styles_docx(co, out)
  args <- if (file.exists(log)) readLines(log) else character(0)
  # The third argument is the temporary file that Pandoc writes.
  expect_identical(
    c(args[-3], basename(args[3])),
    c(
      "pandoc",
      "-o",
      "--print-default-data-file",
      "reference.docx",
      "default.docx"
    )
  )
})

test_that("make_styles_docx() stops when it finds no Pandoc", {
  skip_without_pandoc()
  co <- coauthor_docx(identity)
  local_mocked_bindings(
    pandoc_available = function(...) FALSE,
    .package = "rmarkdown"
  )
  withr::local_envvar(PATH = "")
  out <- file.path(withr::local_tempdir(), "reference.docx")
  expect_error_full(
    make_styles_docx(co, out),
    paste0(
      "make_styles_docx() needs Pandoc to read its own reference.docx. ",
      "Install the package rmarkdown and Pandoc, or Quarto."
    )
  )
  expect_identical(file.exists(out), FALSE)
})

test_that("make_styles_docx() stops when coauthor is not one existing file", {
  skip_without_pandoc()
  expect_error_full(
    make_styles_docx(file.path(tempdir(), "no-such.docx"), "out.docx"),
    "`coauthor` must be the path of one existing file."
  )
  expect_error_full(
    make_styles_docx(c("a.docx", "b.docx"), "out.docx"),
    "`coauthor` must be the path of one existing file."
  )
})

test_that("make_styles_docx() stops when out is not one string", {
  co <- withr::local_tempfile(fileext = ".docx", lines = "not read")
  expect_error_full(
    make_styles_docx(co, c("a.docx", "b.docx")),
    "`out` must be one string."
  )
})

test_that("the style Table has its parts in the order of the schema, and the text of a part of a table stays", {
  part <- paste0(
    "<w:tblStylePr w:type=\"firstRow\"><w:rPr><w:b/></w:rPr>",
    "<w:tcPr/></w:tblStylePr>"
  )
  size <- "<w:sz w:val=\"18\"/><w:szCs w:val=\"18\"/>"
  table <- function(...) {
    return(paste0(
      "<w:styles><w:style w:type=\"table\" w:styleId=\"Table\"><w:name w:val=\"Table\"/>",
      ...,
      "</w:style></w:styles>"
    ))
  }
  wanted <- table("<w:rPr>", size, "</w:rPr><w:tblPr/>", part)
  expect_identical(styles_table(table("<w:tblPr/>", part)), wanted, info = "no text")
  own <- table("<w:rPr>", size, "<w:i/></w:rPr><w:tblPr/>", part)
  expect_identical(
    styles_table(table("<w:rPr><w:i/></w:rPr><w:tblPr/>", part)),
    own,
    info = "a text at its place"
  )
  expect_identical(
    styles_table(table("<w:tblPr/>", part, "<w:rPr><w:i/></w:rPr>")),
    own,
    info = "a text after the parts"
  )
  for (empty in c("<w:rPr/>", "<w:rPr />", "<w:rPr></w:rPr>")) {
    expect_identical(
      styles_table(table(empty, "<w:tblPr/>", part)),
      wanted,
      info = empty
    )
  }
  none <- "<w:tblStylePr w:type=\"lastRow\"/>"
  expect_identical(
    styles_table(table("<w:tblPr />", none, part)),
    table("<w:rPr>", size, "</w:rPr><w:tblPr />", none, part),
    info = "an empty part of a table"
  )
  expect_identical(
    styles_table(table("<w:pPr/>", none)),
    table("<w:pPr/><w:rPr>", size, "</w:rPr>", none),
    info = "an empty part and no table properties"
  )
  expect_identical(
    styles_table(table("<w:rPr><w:sz w:val=\"20\"/><w:szCs w:val=\"20\"/><w:i/></w:rPr><w:tblPr/>", part)),
    own,
    info = "another size"
  )
  expect_identical(
    styles_table(table("<w:pPr/>")),
    table("<w:pPr/><w:rPr>", size, "</w:rPr>"),
    info = "no table properties"
  )
})
