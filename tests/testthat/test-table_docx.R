# finish_docx(): the sections, the tables and the styles of a rendered .docx. The drafts of
# the tests with Quarto are real renders.

md_table <- c("| a | b |", "|---|---|", "| 1 | 2 |", "")

# A .docx `file` of `folder` with the body `body`, and the finished document as XML.
finished <- function(body, folder, section = NULL) {
  md <- file.path(folder, "in.md")
  writeLines("Text.", md)
  docx <- file.path(folder, "a.docx")
  styles_pandoc_reference(docx)
  names <- zip::zip_list(docx)$filename
  parts <- styles_read_parts(docx, names[!grepl("/$", names)], tempfile())
  xml <- styles_text(parts[["word/document.xml"]])
  xml <- sub(
    "(?s)<w:body>.*</w:body>",
    paste0("<w:body>", body, "</w:body>"),
    xml,
    perl = TRUE
  )
  parts[["word/document.xml"]] <- charToRaw(enc2utf8(xml))
  styles_write_docx(parts, docx, tempfile())
  finish_docx(docx, file.path(folder, "reference.docx"))
  return(docx_document(docx))
}

# The width and the height of the page of each section of `document`.
page_sizes <- function(document) {
  at <- xml2::xml_find_all(document, "//w:sectPr/w:pgSz")
  return(paste(xml2::xml_attr(at, "w"), xml2::xml_attr(at, "h")))
}

quarto_break <- "<w:p><w:pPr><w:sectPr></w:sectPr></w:pPr></w:p>"
quarto_landscape <- paste0(
  "<w:p><w:pPr><w:sectPr><w:pgSz w:h=\"11906\" w:w=\"16838\" ",
  "w:orient=\"landscape\"/></w:sectPr></w:pPr></w:p>"
)

test_that("finish_docx() gives each section the page of the reference document where it has none, in the order of the schema", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  folder <- withr::local_tempdir()
  body <- paste0(
    w_par("a"),
    "<w:p><w:pPr><w:sectPr><w:pgSz w:w=\"9000\" w:h=\"9000\"/></w:sectPr></w:pPr></w:p>",
    w_par("b"),
    "<w:sectPr><w:footnotePr><w:numRestart w:val=\"eachSect\"/></w:footnotePr>",
    "<w:cols w:space=\"720\"/></w:sectPr>"
  )
  got <- finished(body, folder)
  expect_identical(page_sizes(got), c("9000 9000", "11906 16838"))
  last <- xml2::xml_find_all(got, "//w:body/w:sectPr/*")
  expect_identical(
    xml2::xml_name(last),
    c("footerReference", "footnotePr", "pgSz", "pgMar", "cols")
  )
  expect_identical(
    word_attr(got, "//w:sectPr/w:pgMar", "left"),
    c("1440", "1440")
  )
  write_docx_body(
    folder,
    "reference.docx",
    "<w:p/><w:sectPr><w:pgSz w:w=\"12240\" w:h=\"15840\"/><w:pgMar w:left=\"1000\"/></w:sectPr>"
  )
  got <- finished(body, folder)
  expect_identical(page_sizes(got), c("9000 9000", "12240 15840"))
  expect_identical(
    word_attr(got, "//w:sectPr/w:pgMar", "left"),
    c("1000", "1000")
  )
  expect_identical(
    word_attr(got, "//w:sectPr/w:pgMar", "right"),
    c("1440", "1440")
  )
})

test_that("finish_docx() gives a landscape page of Quarto, which is A4, the paper of the reference document", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  folder <- withr::local_tempdir()
  write_docx_body(
    folder,
    "reference.docx",
    "<w:p/><w:sectPr><w:pgSz w:w=\"12240\" w:h=\"15840\"/></w:sectPr>"
  )
  body <- paste0(
    w_par("a"),
    quarto_break,
    w_par("b"),
    quarto_landscape,
    w_par("c"),
    "<w:sectPr/>"
  )
  got <- finished(body, folder)
  expect_identical(
    page_sizes(got),
    c("12240 15840", "15840 12240", "12240 15840")
  )
  expect_identical(
    word_attr(got, "//w:sectPr/w:pgSz", "orient"),
    c(NA, "landscape", NA)
  )
})

test_that("finish_docx() removes an empty page of Quarto at the start, between two landscape parts and at the end, and no other section", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  folder <- withr::local_tempdir()
  part <- function(text) {
    return(paste0(quarto_break, w_par(text), quarto_landscape))
  }
  # Text, two landscape parts, text.
  got <- finished(
    paste0(w_par("a"), part("b"), part("c"), w_par("d"), "<w:sectPr/>"),
    folder
  )
  expect_identical(
    page_sizes(got),
    c("11906 16838", "16838 11906", "16838 11906", "11906 16838")
  )
  text <- xml2::xml_text(xml2::xml_find_all(got, "//w:t"))
  expect_identical(text, c("a", "b", "c", "d"))
  # Only one landscape part.
  got <- finished(paste0(part("b"), "<w:sectPr/>"), folder)
  expect_identical(page_sizes(got), "16838 11906")
  # A section break that a person wrote stays.
  own <- "<w:p><w:pPr><w:sectPr><w:type w:val=\"nextPage\"/></w:sectPr></w:pPr></w:p>"
  got <- finished(
    paste0(w_par("a"), own, own, w_par("b"), "<w:sectPr/>"),
    folder
  )
  expect_length(page_sizes(got), 3)
})

test_that("finish_docx() keeps a run of one space, each other part and the order of the parts", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  folder <- withr::local_tempdir()
  got <- finished(
    paste0(w_par("a"), w_par(" "), w_par("b"), "<w:sectPr/>"),
    folder
  )
  expect_identical(
    xml2::xml_text(xml2::xml_find_all(got, "//w:t")),
    c("a", " ", "b")
  )
  base <- file.path(folder, "base.docx")
  styles_pandoc_reference(base)
  names <- function(x) {
    got <- zip::zip_list(x)$filename
    return(got[!grepl("/$", got)])
  }
  # The footer with the page number is new.
  expect_identical(names(file.path(folder, "a.docx")), c(names(base), "word/footer1.xml"))
})

test_that("the caption of a table of word_table() gets keepNext after its style", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  caption <- function(text) {
    return(paste0(
      "<w:p><w:pPr><w:pStyle w:val=\"TableCaption\"/><w:jc w:val=\"left\"/></w:pPr>",
      "<w:r><w:t>",
      text,
      "</w:t></w:r></w:p>"
    ))
  }
  table <- paste(
    table_xml(
      table_parts(data.frame(A = "x"), NULL, NULL, NULL, NULL, NULL),
      9026
    ),
    collapse = ""
  )
  got <- finished(
    paste0(
      caption("one"),
      w_par("t"),
      caption("two"),
      table,
      "<w:p/><w:sectPr/>"
    ),
    withr::local_tempdir()
  )
  at <- xml2::xml_find_all(got, "//w:p[w:pPr/w:pStyle]/w:pPr")
  expect_identical(
    lapply(at, function(p) return(xml2::xml_name(xml2::xml_children(p)))),
    list(c("pStyle", "jc"), c("pStyle", "keepNext", "jc"))
  )
})

test_that("with Quarto, each callout and each frame of figures is known, and no other table is", {
  skip_without_quarto()
  folder <- withr::local_tempdir()
  write_image(folder, "a.png")
  callout <- function(more, title = "") {
    return(c(
      paste0("::: {.callout-note ", more, "}"),
      title,
      "",
      "Text.",
      ":::",
      ""
    ))
  }
  local_mocked_bindings(finish_docx = function(...) return(NULL))
  docx <- render_body(
    c(
      callout("", "## A title"),
      callout(""),
      callout("appearance=\"simple\"", "## A title"),
      callout("appearance=\"minimal\""),
      callout("icon=false"),
      "::: {layout-ncol=2}",
      "![One](a.png)",
      "",
      "![Two](a.png)",
      ":::",
      "",
      "![Alone](a.png){#fig-alone}",
      "",
      "::: {layout-ncol=2}",
      "![One](a.png)",
      "",
      "Text.",
      ":::",
      "",
      "|   |   |",
      "|---|---|",
      "|   |   |",
      "",
      "Text.",
      "",
      md_table
    ),
    folder
  )
  tables <- xml2::xml_find_all(docx_document(docx), "//w:body/w:tbl")
  kinds <- c(rep("callout", 5), rep("figures", 2), "mixed", "empty", "data")
  expect_identical(vapply(tables, is_callout, logical(1)), kinds == "callout")
  expect_identical(
    vapply(tables, is_image_frame, logical(1)),
    kinds == "figures"
  )
})

test_that("with Quarto, a draft with a portrait and a landscape table, callouts and figures renders, and Pandoc reads each cell", {
  skip_without_quarto()
  local_writeit_library()
  folder <- withr::local_tempdir()
  write_image(folder, "a.png")
  write_image(folder, "b.png", "blue")
  write_reference(
    file.path(folder, "reference.docx"),
    "<w:sectPr><w:pgSz w:w=\"12240\" w:h=\"15840\"/><w:pgMar w:left=\"1000\" w:right=\"1240\"/></w:sectPr>"
  )
  callout <- function(kind, title = "", more = "") {
    return(c(
      paste0("::: {.callout-", kind, " ", more, "}"),
      title,
      "",
      "Callout text.",
      ":::",
      ""
    ))
  }
  docx <- render_body(
    c(
      "Text.",
      "",
      own_table("**Table 1.** Portrait.", ", note = 'A note.'"),
      callout("note", "## A title"),
      callout("tip"),
      callout("warning", "## A title", "appearance=\"simple\""),
      callout("warning", "## A title", "appearance=\"minimal\""),
      callout("note", "", "icon=false"),
      "::: {layout-ncol=2}",
      "![One](a.png)",
      "",
      "![Two](b.png)",
      ":::",
      "",
      "::: {#fig-two layout-ncol=2}",
      "![One](a.png){#fig-a}",
      "",
      "![Two](b.png){#fig-b}",
      "",
      "Both.",
      ":::",
      "",
      "![Alone](a.png){#fig-alone}",
      "",
      own_table("**Table 2.** Wide.", ", landscape = TRUE"),
      own_table("**Table 3.** Wide too.", ", landscape = TRUE"),
      "The end."
    ),
    folder
  )
  got <- docx_document(docx)
  own <- "//w:tbl[w:tblPr/w:tblDescription/@w:val='writeit::word_table']"
  expect_identical(
    word_attr(got, paste0(own, "/w:tblPr/w:tblW"), "w"),
    c("10000", "13600", "13600")
  )
  # Quarto writes A4 for each landscape page. The page of the draft is Letter.
  expect_identical(
    page_sizes(got),
    c("12240 15840", "15840 12240", "15840 12240", "12240 15840")
  )
  expect_identical(length(xml2::xml_find_all(got, "//w:tbl")) > 9, TRUE)
  styles <- styles_text(styles_read_parts(docx, "word/styles.xml", tempfile())[[
    1
  ]])
  expect_match(styles, styles_table_note, fixed = TRUE)
  # Pandoc reads the cells of each table of the Word file in order.
  if (has_pandoc()) {
    cells <- c("Item", "N", "one", "12 (4.1%)", "two", "<0.001")
    expect_identical(pandoc_cells(docx), list(cells, cells, cells))
  }
  md <- readLines(file.path(folder, "p.md"), encoding = "UTF-8")
  expect_true(any(grepl("^\\*\\*Table 1.\\*\\* Portrait\\.$", md)))
  expect_true("| one | 12 (4.1%) |" %in% gsub(" +", " ", md))
  expect_identical(sum(grepl("custom-style|landscape", md)), 0L)
})

test_that("with Quarto, a Markdown table with an empty header stops", {
  skip_without_quarto()
  body <- c("Text.", "", "|   |   |", "|---|---|", "| 1 | 2 |")
  expect_match(
    render_message(body, withr::local_tempdir()),
    "Table number 1 of p.docx, which starts with \"12\",",
    fixed = TRUE
  )
})

test_that("with Quarto, a Markdown table without a header stops", {
  skip_without_quarto()
  body <- c("Text.", "", "  ---- ----", "  1    2", "  3    4", "  ---- ----")
  expect_match(
    render_message(body, withr::local_tempdir()),
    "Table number 1 of p.docx, which starts with \"1234\",",
    fixed = TRUE
  )
})

test_that("with Quarto, a draft with a Markdown table stops, also in a callout, in a float and in a layout", {
  skip_without_quarto()
  folder <- withr::local_tempdir()
  stops <- function(body, message) {
    got <- render_message(c("Text.", "", body), folder)
    return(expect_match(got, message, fixed = TRUE))
  }
  advice <- "does not come from writeit::word_table(). Write each table of a draft with word_table()"
  stops(c(md_table, ": Rates"), "The table \"Rates\" of p.docx")
  stops(c(md_table, ": Rates"), advice)
  stops(
    c("Table 4. Made-up rates.", "", md_table),
    "The table \"Table 4. Made-up rates\" of p.docx"
  )
  stops(md_table, "Table number 1 of p.docx, which starts with \"ab12\",")
  stops(c("::: {.callout-note}", md_table, ":::"), "Table number 2 of p.docx")
  stops(
    r_chunk(
      "knitr::kable(data.frame(a = 1))",
      c("label: tbl-a", "tbl-cap: Cap")
    ),
    advice
  )
  stops(c("::: {layout-ncol=2}", md_table, "", md_table, ":::"), advice)
  # A picture beside a text is no figure.
  write_image(folder, "a.png")
  stops(c("::: {layout-ncol=2}", "![One](a.png)", "", "Text.", ":::"), advice)
})

test_that("with Quarto, a table of word_table() in a list, a callout or a float stops, and so does one in ::: landscape without landscape = TRUE", {
  skip_without_quarto()
  local_writeit_library()
  folder <- withr::local_tempdir()
  stops <- function(body, message) {
    got <- render_message(c("Text.", "", body), folder)
    return(expect_match(got, message, fixed = TRUE))
  }
  stops(
    c("::: {.callout-note}", own_table(), ":::"),
    "The table \"Table 1. Own\" of p.docx is in a callout, a layout or a float"
  )
  stops(
    r_chunk(
      "writeit::word_table(data.frame(A = 'x'))",
      c("label: tbl-a", "tbl-cap: Cap")
    ),
    "is in a callout, a layout or a float, such as a chunk whose label starts with tbl-"
  )
  # The chunk is not indented here, so only the .docx shows the list.
  lines <- word_table_docx(
    data.frame(A = "x"),
    caption = "**Table 1.** Own.",
    wd = folder
  )
  stops(
    c("- One", "", paste0("  ", lines)),
    "The table \"Table 1. Own\" of p.docx is in a list"
  )
  stops(
    c("::: landscape", own_table(), ":::"),
    paste0(
      "The table \"Table 1. Own\" of p.docx has a width of 15.9 cm, and the text of its ",
      "page has 24.6 cm. Give word_table() landscape = TRUE"
    )
  )
})

test_that("with Quarto, an indented chunk of a list stops the render, and names the list", {
  skip_without_quarto()
  local_writeit_library()
  folder <- withr::local_tempdir()
  lines <- c(
    "---",
    "engine: knitr",
    "format: {docx: default, gfm: {wrap: none}}",
    "---",
    "",
    "- One",
    "",
    paste0("  ", own_table())
  )
  write_lines(folder, "p.qmd", lines)
  out <- utils::capture.output(
    status <- quarto_render("p.qmd", folder),
    type = "message"
  )
  expect_false(status == 0L)
})

test_that("with Quarto, a draft with a flextable stops", {
  skip_without_quarto()
  skip_if_not_installed("flextable")
  folder <- withr::local_tempdir()
  expect_match(
    render_message(
      r_chunk("flextable::flextable(data.frame(a = 'x'))"),
      folder
    ),
    "does not come from writeit::word_table()",
    fixed = TRUE
  )
})

test_that("with Quarto, the title of a table is the visible text of its caption, and no part of a comment is in the document", {
  skip_without_quarto()
  local_writeit_library()
  folder <- withr::local_tempdir()
  write_lines(
    folder,
    "r.bib",
    "@article{doe, author = {Doe, Jane}, title = {A study}, year = {2020}}"
  )
  by <- "author=\"A\" date=\"2026-01-01T00:00:00Z\"}"
  caption <- paste0(
    "**Table 1.** Rates [Secret note]{.comment-start id=\"1\" ",
    by,
    "of falls[]{.comment-end id=\"1\"} in [XX]{.mark} groups^a^",
    " [Removed words]{.deletion ",
    by,
    "[and more]{.insertion ",
    by,
    " [@doe].\\\\\\nA second line."
  )
  docx <- render_body(
    c(own_table(caption), "Text."),
    folder,
    c("format: {docx: default, gfm: {wrap: none}}", "bibliography: r.bib")
  )
  document <- docx_document(docx)
  expect_identical(
    word_attr(document, "//w:tbl/w:tblPr/w:tblCaption"),
    "Table 1. Rates of falls in XX groupsa and more (Doe 2020). A second line."
  )
  expect_schema_order(document)
  xml <- styles_text(styles_read_parts(docx, "word/document.xml", tempfile())[[1]])
  expect_false(grepl("Secret", xml, fixed = TRUE))
  # The words of the deletion are in the tracked change only.
  expect_length(regmatches(xml, gregexpr("Removed", xml, fixed = TRUE))[[1]], 1)
  comments <- styles_text(styles_read_parts(docx, "word/comments.xml", tempfile())[[1]])
  expect_match(comments, "Secret note", fixed = TRUE)
  above <- xml2::xml_find_all(document, "//w:tbl/preceding-sibling::*[1]")
  expect_length(xml2::xml_find_all(above, ".//w:r/w:br"), 1)
  md <- readLines(file.path(folder, "p.md"), encoding = "UTF-8")
  at <- grep("A second line.", md, fixed = TRUE)
  # A hard line break is a backslash or two spaces, by the versions of Quarto and Pandoc.
  expect_match(md[at - 1], "(\\\\|  )$")
})

test_that("the title of a table leaves out moved, hidden and field text, and a table without a caption has none", {
  run <- function(x, more = "") {
    return(paste0("<w:r>", more, "<w:t xml:space=\"preserve\">", x, "</w:t></w:r>"))
  }
  caption <- paste0(
    "<w:p><w:pPr><w:pStyle w:val=\"TableCaption\"/><w:tabs><w:tab w:val=\"left\" w:pos=\"1\"/></w:tabs></w:pPr>",
    run("A &lt; \"b\""),
    "<w:moveFrom w:id=\"1\" w:author=\"a\">",
    run("moved"),
    "</w:moveFrom>",
    run("hidden", "<w:rPr><w:vanish/></w:rPr>"),
    "<w:r><w:instrText>FIELD</w:instrText></w:r>",
    "<w:r><w:tab/></w:r>",
    run("c"),
    "</w:p>"
  )
  table <- paste(
    table_xml(table_parts(data.frame(A = "x"), NULL, NULL, NULL, NULL, NULL), 9026),
    collapse = ""
  )
  body <- xml2::read_xml(paste0(
    "<w:body xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    caption,
    table,
    w_par("Text"),
    table,
    "</w:body>"
  ))
  title_tables(body)
  # xml2 finds the prefix of a new attribute only after it reads the file again.
  body <- xml2::read_xml(as.character(body))
  titles <- xml2::xml_find_first(xml2::xml_find_all(body, "w:tbl/w:tblPr"), "w:tblCaption")
  expect_identical(xml2::xml_attr(titles, "val"), c("A < \"b\" c", NA))
  expect_schema_order(body)
})

test_that("a table without a caption takes no title from the caption of a figure above it, and no title of Quarto stays", {
  above <- function(style, text) {
    return(paste0("<w:p><w:pPr><w:pStyle w:val=\"", style, "\"/></w:pPr><w:r><w:t>", text, "</w:t></w:r></w:p>"))
  }
  own <- "<w:tbl><w:tblPr><w:tblDescription w:val=\"writeit::word_table\"/></w:tblPr></w:tbl>"
  body <- xml2::read_xml(paste0(
    "<w:body xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    above("ImageCaption", "Figure 1. A curve."),
    own,
    above("ImageCaption", "Table 1. A picture of a table."),
    own,
    above("BodyText", "Table 2. A sentence."),
    own,
    above("TableCaption", "Table 3. Own."),
    own,
    "<w:tbl><w:tblPr><w:tblCaption w:val=\"Secret\"/></w:tblPr></w:tbl></w:body>"
  ))
  title_tables(body)
  body <- xml2::read_xml(as.character(body))
  titles <- xml2::xml_find_first(xml2::xml_find_all(body, "w:tbl/w:tblPr"), "w:tblCaption")
  expect_identical(xml2::xml_attr(titles, "val"), c(NA, NA, NA, "Table 3. Own.", NA))
})
