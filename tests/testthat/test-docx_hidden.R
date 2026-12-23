# The texts of a rendered .docx that a reader does not see: alternative texts, properties and
# bookmarks. The drafts of the tests with Quarto are real renders.

# A comment with the words `x`, and a tracked deletion of them, in Markdown.
comment_span <- function(x, id) {
  by <- "author=\"A\" date=\"2026-01-01T00:00:00Z\"}"
  return(paste0(
    "[",
    x,
    "]{.comment-start id=\"",
    id,
    "\" ",
    by,
    "word[]{.comment-end id=\"",
    id,
    "\"} [",
    x,
    "]{.deletion ",
    by
  ))
}

# The parts of the .docx `docx` that hold `word`, apart from the comments and the text of a
# tracked change that Word shows.
parts_with <- function(docx, word) {
  names <- zip::zip_list(docx)$filename
  names <- setdiff(names[grepl("[.](xml|rels)$", names)], "word/comments.xml")
  parts <- styles_read_parts(docx, names, tempfile())
  has <- vapply(
    parts,
    function(part) {
      text <- gsub("(?s)<w:delText[^>]*>.*?</w:delText>", "", styles_text(part), perl = TRUE)
      return(grepl(word, text, ignore.case = TRUE))
    },
    logical(1)
  )
  return(names[has])
}

core_property <- function(docx, name) {
  x <- xml2::read_xml(unz(docx, "docProps/core.xml"))
  return(xml2::xml_text(xml2::xml_find_first(x, paste0("*[local-name()='", name, "']"))))
}

# The alternative texts of `node`: descr and title of each element.
alt_texts <- function(node) {
  at <- xml2::xml_find_all(node, "//*[local-name()='docPr' or local-name()='cNvPr']")
  return(list(descr = xml2::xml_attr(at, "descr"), title = xml2::xml_attr(at, "title")))
}

# The parts of the .docx `docx` in word/ whose name starts with `start`.
part_names <- function(docx, start) {
  names <- zip::zip_list(docx)$filename
  return(grep(paste0("^word/", start, "[^/]*[.]xml$"), names, value = TRUE))
}

# A reference document `reference` with a logo in its header and its footer. The logo has
# paths in its hidden texts, and beside it is a link to the heading "methods".
logo_reference <- function(reference) {
  footer_reference(reference)
  names <- zip::zip_list(reference)$filename
  parts <- styles_read_parts(reference, names[!grepl("/$", names)], tempfile())
  logo <- function(descr, path) {
    return(paste0(
      "<w:p><w:hyperlink w:anchor=\"methods\"><w:r><w:t>Methods</w:t></w:r></w:hyperlink><w:r><w:drawing>",
      "<wp:inline xmlns:wp=\"http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing\">",
      "<wp:docPr id=\"1\" name=\"C:\\me\\logo.png\" descr=\"",
      descr,
      "\" title=\"C:\\me\\logo.png\"/>",
      "<pic:pic xmlns:pic=\"http://schemas.openxmlformats.org/drawingml/2006/picture\"><pic:nvPicPr>",
      "<pic:cNvPr id=\"1\" name=\"C:\\me\\logo.png\" descr=\"",
      path,
      "\" title=\"C:\\me\\logo.png\"/></pic:nvPicPr></pic:pic></wp:inline></w:drawing></w:r></w:p>"
    ))
  }
  footer <- styles_text(parts[["word/footer1.xml"]])
  with_logo <- function(...) return(charToRaw(sub("</w:ftr>", paste0(logo(...), "</w:ftr>"), footer, fixed = TRUE)))
  parts[["word/footer1.xml"]] <- with_logo("C:\\\\me\\\\logo.png", "C:\\\\me\\\\logo.png")
  parts[["word/header1.xml"]] <- with_logo("The logo", "/home/me/logo.png")
  add <- function(part, before, new) {
    return(charToRaw(sub(before, paste0(new, before), styles_text(parts[[part]]), fixed = TRUE)))
  }
  parts[["word/_rels/document.xml.rels"]] <- add(
    "word/_rels/document.xml.rels",
    "</Relationships>",
    paste0(
      "<Relationship Id=\"rIdHead\" Type=\"http://schemas.openxmlformats.org/officeDocument/",
      "2006/relationships/header\" Target=\"header1.xml\"/>"
    )
  )
  parts[["[Content_Types].xml"]] <- add(
    "[Content_Types].xml",
    "</Types>",
    paste0(
      "<Override PartName=\"/word/header1.xml\" ContentType=\"application/vnd.openxmlformats-",
      "officedocument.wordprocessingml.header+xml\"/>"
    )
  )
  parts[["word/header1.xml"]] <- charToRaw(gsub("w:ftr", "w:hdr", styles_text(parts[["word/header1.xml"]]), fixed = TRUE))
  parts[["word/document.xml"]] <- add(
    "word/document.xml",
    "<w:footerReference",
    "<w:headerReference w:type=\"default\" r:id=\"rIdHead\"/>"
  )
  return(styles_write_docx(parts, reference, tempfile()))
}

test_that("with Quarto, no hidden place holds a word of a comment, of a deletion, of the header or of a path", {
  skip_without_quarto()
  local_writeit_library()
  folder <- withr::local_tempdir()
  write_image(folder, "secret_folder/a.png")
  dir.create(file.path(folder, "resources"))
  header <- c(
    "format: {docx: default, gfm: {wrap: none}}",
    paste0("title: 'A title ", comment_span("SecretTitle", 1), " end'"),
    paste0("author: ['First ", comment_span("SecretAuthor", 5), " end', Second Author]"),
    "description: SecretKey",
    "subject: SecretKey",
    "category: SecretKey",
    "keywords: [SecretKey]",
    "note-to-self: SecretKey"
  )
  body <- c(
    paste("# Head", comment_span("SecretHead", 2), "end"),
    "",
    "See [the head](#head-secretheadword-secrethead-end).^[A note on [it](#head-secretheadword-secrethead-end).]",
    "",
    paste0("![Figure 1. A ", comment_span("SecretFigure", 3), " end.](../secret_folder/a.png \"SecretHover\")"),
    "",
    "![](../secret_folder/a.png)",
    "",
    "Text.",
    "",
    own_table(paste0("**Table 1.** A ", comment_span("SecretTable", 4), " end."))
  )
  docx <- render_body(body, file.path(folder, "resources"), header)
  expect_identical(parts_with(docx, "secret"), character(0))
  # The words are in the file where Word shows them.
  comments <- styles_text(styles_read_parts(docx, "word/comments.xml", tempfile())[[1]])
  for (word in c("SecretTitle", "SecretHead", "SecretFigure", "SecretTable")) {
    expect_match(comments, word, fixed = TRUE)
  }
  expect_identical(core_property(docx, "title"), "A title word end")
  expect_identical(core_property(docx, "creator"), "First word end; Second Author")
  for (name in c("description", "keywords", "subject", "category")) {
    expect_true(core_property(docx, name) %in% "", info = name)
  }
  expect_match(core_property(docx, "created"), "^20")
  custom <- xml2::read_xml(unz(docx, "docProps/custom.xml"))
  expect_length(xml2::xml_children(custom), 0)
  document <- docx_document(docx)
  figure <- "Figure 1. A word end."
  expect_identical(alt_texts(document), list(descr = c(figure, "a.png", "", "a.png"), title = rep(NA_character_, 4)))
  # Each link to the heading, also that of the footnote, goes to its new name.
  names <- word_attr(document, "//w:bookmarkStart", "name")
  new <- grep("^writeit_heading_", names, value = TRUE)
  expect_length(new, 1)
  footnotes <- xml2::read_xml(unz(docx, "word/footnotes.xml"))
  expect_identical(word_attr(document, "//w:hyperlink", "anchor"), new)
  expect_identical(word_attr(footnotes, "//w:hyperlink", "anchor"), new)
})

test_that("with Quarto, a figure of a chunk, of a float and of a layout has its own caption as the alternative text", {
  skip_without_quarto()
  folder <- withr::local_tempdir()
  write_image(folder, "a.png")
  body <- c(
    r_chunk("plot(1)", "fig-cap: \"Chunk cap\""),
    "![Float cap](a.png){#fig-a}",
    "",
    "::: {layout-ncol=2}",
    "![One](a.png)",
    "",
    "![Two](a.png)",
    ":::",
    "",
    "![](a.png)",
    "",
    "**Figure 9.** A typed caption.",
    "",
    "Text with ![](a.png) an image.",
    "",
    "See @fig-a.",
    "",
    # A file with a comment gives each figure its visible caption.
    comment_span("Note", 1)
  )
  for (place in c("bottom", "top")) {
    header <- paste0("format: {docx: {fig-cap-location: ", place, "}, gfm: {wrap: none}}")
    docx <- render_body(body, folder, header)
    got <- alt_texts(docx_document(docx))$descr
    wanted <- c("Chunk cap", "Figure 1: Float cap", "One", "Two", "Figure 9. A typed caption.", "")
    is_file <- seq_along(got) %% 2 == 0
    expect_identical(gsub(chr(0xa0), " ", got[!is_file]), wanted, info = place)
    # The name of a file has no folder.
    expect_identical(grepl("^[^/]+[.]png$", got[is_file]), rep(TRUE, 6), info = place)
    # A bookmark of another place keeps its name, and so does the link to it.
    document <- docx_document(docx)
    expect_true("fig-a" %in% word_attr(document, "//w:bookmarkStart", "name"), info = place)
    expect_true("fig-a" %in% word_attr(document, "//w:hyperlink", "anchor"), info = place)
  }
})

test_that("a checklist has no key of a header in its properties, and no path of a logo of reference.docx, on both ways to Pandoc", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- resources_checklist_project()
  logo_reference(file.path(home, mini_draft, "resources/reference.docx"))
  docx <- file.path(home, mini_draft, "checklist_mini.docx")
  # Pandoc writes these keys into the properties. A later version of the lines can have them.
  lines <- checklist_word_lines
  local_mocked_bindings(checklist_word_lines = function(...) {
    header <- c("---", "title: SecretKey", "keywords: [SecretKey]", "description: SecretKey", "note: SecretKey", "---", "")
    return(c(header, lines(...)))
  })
  check <- function(way) {
    unlink(docx)
    make_mini(home, layout = "resources", rendered = TRUE)
    for (name in c("description", "keywords")) {
      expect_true(core_property(docx, name) %in% "", info = paste(way, name))
    }
    custom <- xml2::read_xml(unz(docx, "docProps/custom.xml"))
    expect_length(xml2::xml_children(custom), 0)
    # The page shows the title.
    expect_identical(core_property(docx, "title"), "SecretKey", info = paste(way, "title"))
    header <- xml2::read_xml(unz(docx, part_names(docx, "header")))
    wanted <- list(descr = c("The logo", "logo.png"), title = c(NA_character_, NA))
    expect_identical(alt_texts(header), wanted, info = paste(way, "header"))
    footer <- xml2::read_xml(unz(docx, part_names(docx, "footer")))
    wanted$descr[1] <- ""
    expect_identical(alt_texts(footer), wanted, info = paste(way, "footer"))
    expect_identical(parts_with(docx, "guidelines|resources|paper"), character(0), info = way)
  }
  check("rmarkdown")
  skip_without_quarto()
  local_mocked_bindings(
    pandoc_available = function(...) return(FALSE),
    .package = "rmarkdown"
  )
  check("quarto")
})

test_that("each bookmark of a heading gets a name of its own, by the English name of the style, and a link to another place stays", {
  mark <- function(name) return(paste0("<w:bookmarkStart w:id=\"1\" w:name=\"", name, "\"/>"))
  link <- function(name) return(paste0("<w:hyperlink w:anchor=\"", name, "\"/>"))
  par <- function(style, inside = "", hidden = "<w:commentReference w:id=\"1\"/>") {
    return(paste0("<w:p><w:pPr><w:pStyle w:val=\"", style, "\"/></w:pPr>", inside, hidden, "</w:p>"))
  }
  ns <- "xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\""
  body <- xml2::read_xml(paste0(
    "<w:body ",
    ns,
    ">",
    mark("one"),
    mark("two"),
    "<w:bookmarkEnd w:id=\"0\"/>",
    par("Overskrift1"),
    par("Overskrift1", mark("inside")),
    mark("text"),
    par("Vanlig", paste0(link("one"), link("two"), link("inside"), link("text"), link("gone"))),
    "</w:body>"
  ))
  styles <- xml2::read_xml(paste0(
    "<w:styles ",
    ns,
    "><w:style w:type=\"paragraph\" w:styleId=\"Overskrift1\"><w:name w:val=\"heading 1\"/></w:style>",
    "<w:style w:type=\"paragraph\" w:styleId=\"Vanlig\"><w:name w:val=\"Normal\"/></w:style></w:styles>"
  ))
  follow_links(body, hide_bookmarks(list(body), styles))
  new <- paste0("writeit_heading_", 1:3)
  expect_identical(word_attr(body, "//w:bookmarkStart", "name"), c(new, "text"))
  expect_identical(word_attr(body, "//w:hyperlink", "anchor"), c(new, "text", "gone"))
})

test_that("the new name of a bookmark is that of no other bookmark, in any case and in any part", {
  ns <- "xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\""
  mark <- function(name) return(paste0("<w:bookmarkStart w:id=\"1\" w:name=\"", name, "\"/>"))
  heading <- "<w:p><w:pPr><w:pStyle w:val=\"Heading1\"/></w:pPr><w:del/></w:p>"
  body <- xml2::read_xml(paste0(
    "<w:body ",
    ns,
    "><w:p>",
    mark("writeit_heading_1"),
    "</w:p>",
    mark("one"),
    heading,
    mark("two"),
    heading,
    "<w:p><w:hyperlink w:anchor=\"one\"/><w:hyperlink w:anchor=\"writeit_heading_1\"/></w:p></w:body>"
  ))
  header <- xml2::read_xml(paste0("<w:hdr ", ns, "><w:p>", mark("Writeit_Heading_3"), "</w:p></w:hdr>"))
  styles <- xml2::read_xml(paste0("<w:styles ", ns, "/>"))
  follow_links(body, hide_bookmarks(list(body, header), styles))
  expect_identical(
    word_attr(body, "//w:bookmarkStart", "name"),
    c("writeit_heading_1", "writeit_heading_2", "writeit_heading_4")
  )
  expect_identical(
    word_attr(body, "//w:hyperlink", "anchor"),
    c("writeit_heading_2", "writeit_heading_1")
  )
  expect_identical(word_attr(header, "//w:bookmarkStart", "name"), "Writeit_Heading_3")
})

test_that("an alternative text stays in a file without marks, and is the caption or empty in a file with one", {
  texts <- c("Jane wears a mask", "The caption", "See data.csv and resources/supplement.docx", " Two  spaces ")
  for (given in texts) {
    expect_identical(alternative_text(given, "Figure 1. The caption.", FALSE), given, info = given)
    expect_identical(alternative_text(given, "Figure 1. The caption.", TRUE), "Figure 1. The caption.", info = paste("marked", given))
    expect_identical(alternative_text(given, "", TRUE), "", info = paste("no caption", given))
  }
  # An empty text is no typed text.
  for (given in c("", " ", chr(0xa0))) {
    expect_identical(alternative_text(given, "Figure 1. The caption.", FALSE), "Figure 1. The caption.", info = paste("empty", given))
    expect_identical(alternative_text(given, "", FALSE), "", info = paste("empty, no caption", given))
  }
  # The path beside the picture is no text of an author. A text there can be a copy of it.
  path <- "C:\\me\\logo.png"
  expect_identical(alternative_text(path, "", FALSE, path), "")
  expect_identical(alternative_text(path, "Figure 1. A.", FALSE, path), "Figure 1. A.")
  expect_identical(alternative_text("See a.png", "", FALSE, "a.png"), "See a.png")
  expect_identical(alternative_text("The logo", "", FALSE, "The logo"), "The logo")
})

test_that("with Quarto, a fig-alt stays in a file without a comment", {
  skip_without_fig_alt()
  folder <- withr::local_tempdir()
  write_image(folder, "a.png")
  body <- c(
    "![Figure 1. A.](a.png){fig-alt=\"Jane wears a mask\"}",
    "",
    "![Figure 2. B.](a.png){fig-alt=\"Drawn from data.csv\"}",
    "",
    "![](a.png){fig-alt=\"No caption\"}",
    "",
    "Text."
  )
  got <- alt_texts(docx_document(render_body(body, folder)))$descr[c(TRUE, FALSE)]
  expect_identical(got, c("Jane wears a mask", "Drawn from data.csv", "No caption"))
})

test_that("with Quarto, a mark in any part gives each figure with a fig-alt its caption", {
  skip_without_quarto()
  folder <- withr::local_tempdir()
  write_image(folder, "a.png")
  by <- "author=\"A\" date=\"2026-01-01T00:00:00Z\"}"
  comment <- paste0("[Ask Jane]{.comment-start id=\"1\" ", by, "word[]{.comment-end id=\"1\"}")
  figures <- c(
    "![Figure 1. A.](a.png){fig-alt=\"Jane wears a mask\"}",
    "",
    "![Figure 2. B.](a.png){fig-alt=\"Drawn from data.csv\"}",
    "",
    "![](a.png){fig-alt=\"No caption\"}",
    ""
  )
  captions <- c("Figure 1. A.", "Figure 2. B.", "")
  cases <- list(
    comment = list(comment, captions),
    footnote = list(paste0("Text.^[A note with a ", comment, ".]"), captions),
    insertion = list(paste0("Text [new]{.insertion ", by, "."), captions),
    deletion = list(paste0("Text [old]{.deletion ", by, "."), captions)
  )
  for (case in names(cases)) {
    docx <- render_body(c(figures, cases[[case]][[1]]), folder)
    got <- alt_texts(docx_document(docx))$descr[c(TRUE, FALSE)]
    expect_identical(got, cases[[case]][[2]], info = case)
  }
})

test_that("with Quarto, a figure without a text has its caption in a file without a comment", {
  skip_without_quarto()
  folder <- withr::local_tempdir()
  write_image(folder, "a.png")
  body <- c(
    "![Figure 1. Empty.](a.png){fig-alt=\"\"}",
    "",
    "![Labelled](a.png){#fig-a}",
    "",
    "![](a.png)"
  )
  got <- alt_texts(docx_document(render_body(body, folder)))$descr[c(TRUE, FALSE)]
  got <- stats::setNames(gsub(chr(0xa0), " ", got), c("empty", "label", "no caption"))
  wanted <- c("Figure 1. Empty.", "Figure 1: Labelled", "")
  for (i in 1:3) {
    expect_identical(got[[i]], wanted[i], info = names(got)[i])
  }
})

test_that("a picture without the attribute descr gets the caption too", {
  figure <- function(descr) {
    return(xml2::read_xml(paste0(
      "<w:x xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\" xmlns:wp=\"wp\">",
      "<w:p><w:r><w:drawing><wp:inline><wp:docPr",
      descr,
      "/></wp:inline></w:drawing></w:r></w:p>",
      "<w:p><w:pPr><w:pStyle w:val=\"ImageCaption\"/></w:pPr><w:r><w:t>Figure 1. A.</w:t></w:r></w:p></w:x>"
    )))
  }
  for (descr in c("", " descr=\"\"")) {
    x <- figure(descr)
    hide_pictures(x, FALSE)
    expect_identical(alt_texts(x)$descr, "Figure 1. A.", info = descr)
  }
})

test_that("has_marks() finds each kind of comment and tracked change, and no other element", {
  inside <- function(x) {
    ns <- "xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\""
    return(xml2::read_xml(paste0("<w:x ", ns, "><w:p>", x, "</w:p></w:x>")))
  }
  for (mark in c("comment", "commentReference", "commentRangeStart", "ins", "del", "moveFrom", "moveTo")) {
    expect_true(has_marks(inside(paste0("<w:", mark, "/>"))), info = mark)
  }
  expect_false(has_marks(inside("<w:r><w:instrText>del</w:instrText><w:t>comment</w:t></w:r>")))
})

test_that("a mark in one part counts for the pictures of each part", {
  ns <- paste(
    "xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\"",
    "xmlns:wp=\"http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing\""
  )
  figure <- "<w:p><w:r><w:drawing><wp:inline><wp:docPr descr=\"Typed\"/></wp:inline></w:drawing></w:r></w:p>"
  styles <- xml2::read_xml(paste0("<w:styles ", ns, "/>"))
  # The relationships give the kind of a part, and its name says nothing.
  kinds <- c(
    "word/comments.xml" = "comments",
    "word/footnotes.xml" = "footnotes",
    "word/endnotes.xml" = "endnotes",
    "word/h.xml" = "header",
    "word/own/part.xml" = "footer"
  )
  marks <- c("none", "word/document.xml", names(kinds))
  for (where in marks) {
    part <- function(name) {
      mark <- if (name == where) "<w:p><w:moveFrom/></w:p>" else ""
      return(paste0("<w:x ", ns, ">", figure, mark, "</w:x>"))
    }
    body <- xml2::read_xml(part("word/document.xml"))
    parts <- lapply(stats::setNames(names(kinds), names(kinds)), function(n) return(charToRaw(part(n))))
    hidden <- hide_texts(with_relations(parts, kinds), body, styles)
    read <- c(list(body), lapply(hidden[names(kinds)], xml2::read_xml))
    got <- vapply(read, function(x) return(alt_texts(x)$descr), "")
    wanted <- if (where == "none") "Typed" else ""
    expect_identical(unname(got), rep(wanted, length(read)), info = where)
  }
})

test_that("with Quarto, a logo and a link in the header and the footer of reference.docx lose the path and follow the heading", {
  skip_without_quarto()
  folder <- withr::local_tempdir()
  reference <- file.path(folder, "reference.docx")
  logo_reference(reference)
  body <- c(paste("# Methods", comment_span("SecretHead", 1), "{#methods}"), "", "Text.", "", "## Plain heading")
  docx <- render_body(body, folder)
  new <- word_attr(docx_document(docx), "//w:bookmarkStart", "name")
  expect_true("plain-heading" %in% new)
  new <- setdiff(new, "plain-heading")
  expect_match(new, "^writeit_heading_")
  names <- part_names(docx, "(header|footer)")
  expect_length(names, 2)
  for (name in names) {
    part <- xml2::read_xml(unz(docx, name))
    kind <- xml2::xml_name(part)
    # The draft has a comment, so no text of a picture stays.
    expect_identical(alt_texts(part), list(descr = c("", "logo.png"), title = c(NA_character_, NA)), info = kind)
    named <- xml2::xml_find_all(part, "//*[local-name()='docPr' or local-name()='cNvPr']")
    expect_identical(xml2::xml_attr(named, "name"), c("logo.png", "logo.png"), info = kind)
    expect_identical(word_attr(part, "//w:hyperlink", "anchor"), new, info = kind)
  }
})

test_that("a bookmark changes only when its heading has a comment, a deletion or moved text", {
  ns <- "xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\""
  heading <- function(name, inside = "") {
    return(paste0(
      "<w:bookmarkStart w:id=\"1\" w:name=\"",
      name,
      "\"/><w:p><w:pPr><w:pStyle w:val=\"Heading2\"/></w:pPr><w:r><w:t>A</w:t></w:r>",
      inside,
      "</w:p>"
    ))
  }
  body <- xml2::read_xml(paste0(
    "<w:body ",
    ns,
    ">",
    heading("plain"),
    heading("range", "<w:commentRangeStart w:id=\"1\"/>"),
    heading("reference", "<w:r><w:commentReference w:id=\"1\"/></w:r>"),
    heading("deletion", "<w:del/>"),
    heading("moved", "<w:moveFrom/>"),
    heading("inserted", "<w:ins/>"),
    "</w:body>"
  ))
  styles <- xml2::read_xml(paste0("<w:styles ", ns, "/>"))
  names <- hide_bookmarks(list(body), styles)
  expect_named(names, c("range", "reference", "deletion", "moved"))
  expect_identical(word_attr(body, "//w:bookmarkStart", "name"), c("plain", unname(names), "inserted"))
})

test_that("a field code that points to a renamed bookmark follows it, and another text stays", {
  names <- c("a.b-secret" = "writeit_heading_1", "two" = "writeit_heading_2")
  cases <- c(
    " REF a.b-secret \\h " = " REF writeit_heading_1 \\h ",
    "PAGEREF a.b-secret" = "PAGEREF writeit_heading_1",
    "noteref two \\h" = "noteref writeit_heading_2 \\h",
    "REF \"two\" \\h" = "REF \"writeit_heading_2\" \\h",
    " HYPERLINK \\l \"a.b-secret\" " = " HYPERLINK \\l \"writeit_heading_1\" ",
    # The switches have any order, and only \\l names a bookmark.
    "HYPERLINK \\o \"A tip\" \\l \"two\"" = "HYPERLINK \\o \"A tip\" \\l \"writeit_heading_2\"",
    "HYPERLINK \\l \"two\" \\o \"two\" \\h" = "HYPERLINK \\l \"writeit_heading_2\" \\o \"two\" \\h",
    "HYPERLINK \"\" \\l \"two\"" = "HYPERLINK \"\" \\l \"writeit_heading_2\"",
    "hyperlink\\l two" = "hyperlink\\l writeit_heading_2",
    "REF \\h two" = "REF \\h writeit_heading_2",
    "REF Two" = "REF writeit_heading_2",
    "REF other \\d \"two\"" = "REF other \\d \"two\"",
    # With a file or an address, the bookmark is in another document.
    "HYPERLINK \"file.docx\" \\l \"two\"" = "HYPERLINK \"file.docx\" \\l \"two\"",
    "HYPERLINK file.docx \\l two" = "HYPERLINK file.docx \\l two",
    "HYPERLINK \"https://example.org\" \\l \"two\"" = "HYPERLINK \"https://example.org\" \\l \"two\"",
    "HYPERLINK \"C:\\\\me\\\\file.docx\" \\l \"two\"" = "HYPERLINK \"C:\\\\me\\\\file.docx\" \\l \"two\"",
    "HYPERLINK \\l \"two\" \"file.docx\"" = "HYPERLINK \\l \"two\" \"file.docx\"",
    "HYPERLINK \\t \"_blank\" \"file.docx\" \\l \"two\"" = "HYPERLINK \\t \"_blank\" \"file.docx\" \\l \"two\"",
    "HYPERLINK \"https://example.org/two\"" = "HYPERLINK \"https://example.org/two\"",
    "REF axb-secret" = "REF axb-secret",
    "REF two-more" = "REF two-more",
    " PAGE " = " PAGE ",
    "SEQ two" = "SEQ two"
  )
  for (code in names(cases)) {
    expect_identical(followed_code(code, names), cases[[code]], info = code)
  }
})

test_that("each kind of link to a renamed bookmark follows it in each part, also a code that is split over runs", {
  ns <- "xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\""
  sign <- function(type) return(paste0("<w:r><w:fldChar w:fldCharType=\"", type, "\"/></w:r>"))
  code <- function(...) {
    runs <- paste0("<w:r><w:instrText xml:space=\"preserve\">", c(...), "</w:instrText></w:r>", collapse = "")
    return(paste0(sign("begin"), runs, sign("separate"), "<w:r><w:t>Shown</w:t></w:r>", sign("end")))
  }
  links <- paste0(
    "<w:p><w:hyperlink w:anchor=\"Secret\"/><w:fldSimple w:instr=\" REF secret \\h \"/>",
    code(" PAGEREF secret "),
    code(" HYPER", "LINK \\l \"sec", "ret\" "),
    code(" REF other "),
    "</w:p>"
  )
  part <- function(tag) return(charToRaw(paste0("<w:", tag, " ", ns, ">", links, "</w:", tag, ">")))
  parts <- list(
    "word/footnotes.xml" = part("footnotes"),
    "word/endnotes.xml" = part("endnotes"),
    "word/comments.xml" = part("comments"),
    "word/h.xml" = part("hdr"),
    "word/f.xml" = part("ftr")
  )
  kinds <- stats::setNames(c("footnotes", "endnotes", "comments", "header", "footer"), names(parts))
  body <- xml2::read_xml(paste0(
    "<w:body ",
    ns,
    "><w:bookmarkStart w:id=\"1\" w:name=\"secret\"/><w:p><w:pPr><w:pStyle w:val=\"Heading1\"/></w:pPr><w:del/></w:p>",
    links,
    "</w:body>"
  ))
  got <- hide_texts(with_relations(parts, kinds), body, xml2::read_xml(paste0("<w:styles ", ns, "/>")))[names(kinds)]
  read <- c(list("word/document.xml" = body), lapply(got, xml2::read_xml))
  new <- "writeit_heading_1"
  for (name in names(read)) {
    x <- read[[name]]
    expect_identical(word_attr(x, "//w:hyperlink", "anchor"), new, info = paste(name, "hyperlink"))
    expect_identical(word_attr(x, "//w:fldSimple", "instr"), paste0(" REF ", new, " \\h "), info = paste(name, "simple"))
    codes <- xml2::xml_text(xml2::xml_find_all(x, "//w:instrText"))
    expect_identical(codes[1], paste0(" PAGEREF ", new, " "), info = paste(name, "field"))
    expect_identical(codes[2:4], c(paste0(" HYPERLINK \\l \"", new, "\" "), "", ""), info = paste(name, "split"))
    expect_identical(codes[5], " REF other ", info = paste(name, "other"))
    expect_false(grepl("secret", as.character(x), ignore.case = TRUE), info = paste(name, "word"))
  }
})

test_that("a picture keeps the name of its file, and a text beside it stays only without a folder", {
  place <- function(descr, name = "Picture") {
    x <- xml2::read_xml("<cNvPr/>")
    xml2::xml_set_attr(x, "descr", descr)
    xml2::xml_set_attr(x, "name", name)
    hide_picture_path(x)
    return(c(xml2::xml_attr(x, "descr"), xml2::xml_attr(x, "name")))
  }
  cases <- list(
    "../a.png" = c("a.png", draft_image),
    "a.png" = c("a.png", "Picture"),
    "../../v000/a.png" = c("a.png", "Picture"),
    "C:\\me\\a.png" = c("a.png", "Picture"),
    "The logo" = c("The logo", "Picture"),
    "data:image/png;base64,AAAA" = c("", "Picture")
  )
  for (descr in names(cases)) {
    expect_identical(place(descr), cases[[descr]], info = descr)
  }
  expect_identical(place("a.png", "/home/me/b.png")[2], "b.png")
})

test_that("with Quarto, an image without a caption and without a text has an empty alternative text, also of a chunk and of a PDF", {
  skip_without_quarto()
  folder <- withr::local_tempdir()
  write_image(folder, "a.png")
  grDevices::pdf(file.path(folder, "b.pdf"), 2, 2)
  grid::grid.newpage()
  grDevices::dev.off()
  body <- c(
    r_chunk("plot(1)"),
    r_chunk("knitr::include_graphics(\"a.png\")"),
    r_chunk("plot(1)", "label: fig-one"),
    "![](b.pdf)",
    "",
    "Text ![](a.png) here."
  )
  got <- alt_texts(docx_document(render_body(body, folder)))$descr
  is_figure <- seq_along(got) %% 2 == 1
  # Quarto shows the label "Figure 1" below the one with a label.
  expect_identical(gsub(chr(0xa0), " ", got[is_figure]), c("", "", "Figure 1", "", ""))
  expect_true(all(grepl("^[^/]+[.](png|pdf)$", got[!is_figure])))
})
