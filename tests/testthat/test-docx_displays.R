# The displays of a .docx: a display that directly follows another one starts on a new page,
# and the parts of a display stay together. Each case is a row of signs, one for each node.

w_styled <- function(text, style, more = "") {
  return(paste0(
    "<w:p><w:pPr><w:pStyle w:val=\"",
    style,
    "\"/>",
    more,
    "</w:pPr><w:r><w:t>",
    text,
    "</w:t></w:r></w:p>"
  ))
}
w_section <- function(inside = "") {
  return(paste0("<w:p><w:pPr><w:sectPr>", inside, "</w:sectPr></w:pPr></w:p>"))
}
w_cell_table <- function(cells, before = "") {
  return(paste0(
    "<w:tbl><w:tblPr>",
    before,
    "</w:tblPr>",
    paste0(
      "<w:tr>",
      paste0("<w:tc>", cells, "</w:tc>"),
      "</w:tr>",
      collapse = ""
    ),
    "</w:tbl>"
  ))
}
w_image <- "<w:p><w:r><w:drawing/></w:r></w:p>"

# The signs: T a table, K its caption, N a note, I an image, C the caption of a figure in its
# style, c the same without a style, U a caption in that style without a number, G a frame of
# images with a caption for each one, E an empty paragraph, X a text, P a paragraph with a page
# break, S a section break, Q a section break on the same page, B a caption of a table that
# starts a page, and Y one whose style does. J is an image that starts a page, and H an image
# with a page break after it. k is the caption of a table without a style, W a paragraph with
# white space, a tab and a bookmark, V the image of a table by its file, M the end of a comment, and D a tracked deletion.
display_signs <- c(
  "T" = w_cell_table(
    c(w_par("a"), w_par("b")),
    paste0("<w:tblDescription w:val=\"", "writeit::word_table", "\"/>")
  ),
  K = w_styled("Table 1. Made up.", "TableCaption"),
  N = w_styled("A note.", "TableNote"),
  I = w_image,
  C = w_styled("Figure 1. Made up.", "ImageCaption"),
  c = w_par("Figure 1. Made up."),
  U = w_styled("Made up.", "ImageCaption"),
  G = w_cell_table(
    paste0(w_image, w_styled("Panel A", "ImageCaption")),
    "<w:tblStyle w:val=\"Table\"/>"
  ),
  E = "<w:p/>",
  X = w_par("Text."),
  P = "<w:p><w:r><w:br w:type=\"page\"/></w:r></w:p>",
  S = w_section(),
  Q = w_section(),
  B = w_styled("Table 1. Made up.", "TableCaption", "<w:pageBreakBefore/>"),
  k = w_par("Table 1. Made up."),
  W = paste0(
    "<w:p><w:bookmarkStart w:id=\"9\" w:name=\"here\"/><w:r><w:t xml:space=\"preserve\">",
    " &#160;&#8201;&#8203;</w:t><w:tab/><w:br/></w:r><w:bookmarkEnd w:id=\"9\"/></w:p>"
  ),
  M = "<w:commentRangeEnd w:id=\"9\"/>",
  D = "<w:p><w:del w:id=\"1\"><w:r><w:delText>Old.</w:delText></w:r></w:del></w:p>",
  V = paste0(
    "<w:p><w:r><w:drawing><pic><nvPicPr><cNvPr descr=\"../fake_data_tab_1_flow.png\"/>",
    "</nvPicPr></pic></w:drawing></w:r></w:p>"
  ),
  J = "<w:p><w:pPr><w:pageBreakBefore/></w:pPr><w:r><w:drawing/></w:r></w:p>",
  H = "<w:p><w:r><w:drawing/><w:br w:type=\"page\"/></w:r></w:p>",
  Y = w_styled("Table 1. Made up.", "Paged")
)

# The body of the signs `signs`, such as "K T N K T", as a document. The section after a Q
# starts on the same page.
sign_document <- function(signs) {
  signs <- strsplit(signs, " ")[[1]]
  last <- if ("Q" %in% signs) "<w:type w:val=\"continuous\"/>" else ""
  return(xml2::read_xml(paste0(
    "<w:document ",
    word_ns,
    "><w:body>",
    paste(display_signs[signs], collapse = ""),
    "<w:sectPr>",
    last,
    "</w:sectPr></w:body></w:document>"
  )))
}
paged_style <- paste0(
  "<w:styles ",
  word_ns,
  "><w:style w:type=\"paragraph\" w:styleId=\"Base\"><w:pPr><w:pageBreakBefore/></w:pPr>",
  "</w:style><w:style w:type=\"paragraph\" w:styleId=\"Paged\"><w:basedOn w:val=\"Base\"/>",
  "</w:style></w:styles>"
)

# The document of `signs` after arrange_displays(), as signs. A "|" stands before each node
# that got a page break.
arranged <- function(signs, what = "pageBreakBefore") {
  document <- sign_document(signs)
  body <- xml2::xml_find_first(document, "w:body")
  children <- xml2::xml_children(body)
  for (i in seq_len(length(children) - 1)) {
    xml2::xml_set_attr(children[[i]], "sign", strsplit(signs, " ")[[1]][i])
  }
  arrange_displays(body, xml2::read_xml(paged_style))
  after <- xml2::xml_children(body)
  after <- after[-length(after)]
  sign <- xml2::xml_attr(after, "sign", default = "new")
  has <- vapply(
    after,
    function(node) {
      return(is_on(
        node,
        paste0("self::w:p/w:pPr/w:", what, " | w:tr[last()]//w:", what)
      ))
    },
    logical(1)
  )
  return(paste0(ifelse(has, "|", ""), sign, collapse = " "))
}
expect_arranged <- function(cases, ...) {
  got <- vapply(names(cases), arranged, character(1), ...)
  return(expect_identical(got, cases))
}

test_that("a display that directly follows another one starts on a new page, for the four transitions", {
  expect_arranged(c(
    "X K T N K T N X" = "X K T N |K T N X",
    "X K T N I C X" = "X K T N |I C X",
    "X I C I C X" = "X I C |I C X",
    "X I C K T X" = "X I C |K T X",
    "K T N K T N I C I C K T" = "K T N |K T N |I C |I C |K T"
  ))
})

test_that("empty paragraphs between two displays go, so that none gives a blank page", {
  expect_arranged(c(
    "K T E K T" = "K T |K T",
    "K T E E I C" = "K T |I C",
    # Before a table without a caption, a paragraph with the break keeps the two tables apart.
    "K T E T" = "K T |new T",
    "K T N T" = "K T N |new T"
  ))
})

test_that("a paragraph with only white space goes, and its bookmark stays", {
  expect_arranged(c(
    "K T W I C" = "K T |I C",
    "K T N W W K T" = "K T N |K T",
    "K T W T" = "K T |new T",
    "I W C W K T" = "I W C |K T",
    # A marker between two paragraphs is no text, and a tracked deletion stays.
    "K T M I C" = "K T M |I C",
    "K T D I C" = "K T D |I C",
    # The section break stays, and the paragraph before it goes.
    "K T W S W K T" = "K T S W K T"
  ))
  document <- sign_document("K T W I C")
  arrange_displays(
    xml2::xml_find_first(document, "w:body"),
    xml2::read_xml(paged_style)
  )
  image <- xml2::xml_find_first(document, "//w:p[w:r/w:drawing]")
  expect_identical(
    xml2::xml_name(xml2::xml_children(image)),
    c("pPr", "bookmarkStart", "bookmarkEnd", "r")
  )
})

test_that("a caption as a text belongs to the display of its kind", {
  expect_arranged(c(
    # The caption of a figure is never that of the table after it.
    "I c T" = "I c |new T",
    "T I c" = "T |I c",
    "I c k T" = "I c |k T",
    "X c T X" = "X c T X",
    # Without its figure, it is a text.
    "K T c T" = "K T c T",
    "I I c T" = "I I c |new T",
    # The captions of tables stand above them, or below them.
    "k T k T" = "k T |k T",
    "T k T k" = "T k |new T k",
    "k T I c k T" = "k T |I c |k T",
    # An image is a table when its file is one of a table, and else a figure.
    "I K V" = "I |K V",
    "I C K I" = "I C K I",
    "V k I c" = "V k |I c",
    "V c I" = "V |c I",
    "T k" = "T k"
  ))
  expect_arranged(
    c("I c T" = "|I c new T", "T k T k" = "|T k new |T k"),
    what = "keepNext"
  )
})

# The signs of a display with its caption by argument, as a text above, as a text below, or none.
caption_signs <- list(
  table = c(argument = "K T", above = "k T", below = "T k", none = "T"),
  figure = c(argument = "I C", above = "c I", below = "I c", none = "I")
)

# The result that the rule gives for displays of the kinds `kind` with captions at `place`, by a
# rewriting of the places: a text between two displays of one kind is the caption of the first
# one, when that has no other. Then each display has its own caption, and only images that
# directly follow each other can be one figure.
wanted_signs <- function(kind, place) {
  signs <- unlist(Map(
    function(k, p) return(caption_signs[[k]][[p]]),
    kind,
    place
  ))
  names <- paste(signs, collapse = " ")
  for (i in seq_along(kind)[-1]) {
    if (
      kind[i] == kind[i - 1] && place[i - 1] == "none" && place[i] == "above"
    ) {
      place[c(i - 1, i)] <- c("below", "none")
    }
  }
  out <- caption_signs[[kind[1]]][[place[1]]]
  captioned <- place[1] != "none"
  for (i in seq_along(kind)[-1]) {
    sign <- caption_signs[[kind[i]]][[place[i]]]
    touch <- all(kind[c(i - 1, i)] == "figure") &&
      place[i - 1] %in% c("none", "above") &&
      place[i] != "above"
    has <- place[i] != "none"
    if (touch && !(captioned && has)) {
      captioned <- captioned || has
      out <- paste(out, sign)
      next
    }
    captioned <- has
    # A table starts its page with an empty paragraph when it has no caption before it.
    out <- paste0(out, if (startsWith(sign, "T")) " |new " else " |", sign)
  }
  return(stats::setNames(paste("X", out, "X"), paste("X", names, "X")))
}

test_that("for each place of the captions of two and of three displays, the break stands between the displays", {
  for (n in 2:3) {
    cases <- expand.grid(
      rep(list(c("table", "figure"), names(caption_signs$table)), each = n),
      stringsAsFactors = FALSE
    )
    expect_identical(nrow(cases), as.integer(8^n))
    want <- unlist(lapply(seq_len(nrow(cases)), function(r) {
      x <- unlist(cases[r, ], use.names = FALSE)
      return(wanted_signs(x[seq_len(n)], x[n + seq_len(n)]))
    }))
    # Two cases with the same signs have the same result.
    same <- vapply(
      split(want, names(want)),
      function(x) return(length(unique(x))),
      integer(1)
    )
    expect_identical(unique(unname(same)), 1L)
    expect_arranged(want[!duplicated(names(want))])
  }
  # Written out: the cases that a rewriting could get wrong.
  expect_arranged(c(
    "T k T k K T" = "T k |new T k |K T",
    "T k T" = "T k |new T",
    "T k T k T" = "T k |new T k |new T",
    "k T k T k T" = "k T |k T |k T",
    "I c I" = "I c |I",
    "I I c" = "I I c",
    "c I I" = "c I I",
    "c I I c" = "c I |I c",
    "c I I c I" = "c I |I c |I",
    "c I I I c" = "c I I |I c",
    "I I c I" = "I I c |I",
    "T k I c K T" = "T k |I c |K T"
  ))
})

test_that("a page break or a section break that is there already is enough", {
  expect_arranged(c(
    "K T N P K T" = "K T N P K T",
    "K T E P E I C" = "K T E P E I C",
    "K T N S K T" = "K T N S K T",
    "S K T S S K T S" = "S K T S S K T S",
    "K T N Y T" = "K T N Y T",
    # B has its break before.
    "K T E B T" = "K T E |B T"
  ))
  # A section that continues on the page is no page break.
  expect_arranged(c("K T N Q K T" = "K T N Q |K T"))
})

test_that("a break that comes before the first display or after the second one does not count", {
  expect_arranged(c(
    "P K T K T" = "P K T |K T",
    "B T K T" = "|B T |K T",
    "K T K T P" = "K T |K T P",
    "J K T" = "|J |K T",
    "K T H" = "K T |H",
    "H K T" = "H K T",
    "K T K T S" = "K T |K T S"
  ))
})

test_that("displays with a text between them stay where they are", {
  expect_arranged(c(
    "K T X K T" = "K T X K T",
    "I C X I C" = "I C X I C",
    "K T N X I C" = "K T N X I C"
  ))
})

test_that("several images with one caption are one display", {
  expect_arranged(c(
    "X I I C X" = "X I I C X",
    "I E I C I C" = "I E I C |I C",
    "I C I I C" = "I C |I I C",
    "I I U I U" = "I I U |I U",
    "G C I C" = "G C |I C",
    "I C G U" = "I C |new G U"
  ))
})

test_that("a caption without a style, a caption above an image and a list of legends are read", {
  expect_arranged(c(
    "I c I c" = "I c |I c",
    # The table is an image with its caption above it.
    "K V I C" = "K V |I C",
    "I C K V" = "I C |K V",
    "X c c c X" = "X c c c X",
    "I C U K T" = "I C U |K T"
  ))
})

test_that("each part of a display stays with the next one, and the last one is free", {
  expect_arranged(
    c(
      "X K T N X" = "X |K |T N X",
      "X K T X" = "X |K T X",
      "X K T N N X" = "X |K |T |N N X",
      "X I C X" = "X |I C X",
      "X I I C X" = "X |I |I C X",
      "X G C X" = "X |G C X"
    ),
    what = "keepNext"
  )
})

test_that("only the last row of a table stays with its note", {
  document <- sign_document("K T N")
  body <- xml2::xml_find_first(document, "w:body")
  arrange_displays(body, xml2::read_xml(paged_style))
  rows <- xml2::xml_find_all(document, "//w:tr")
  expect_identical(
    vapply(rows, is_on, logical(1), path = ".//w:keepNext"),
    c(FALSE, TRUE)
  )
})

test_that("the two switches go to their places in the schema, and one that is off goes on", {
  document <- xml2::read_xml(paste0(
    "<w:body ",
    word_ns,
    "><w:p><w:pPr><w:pStyle w:val=\"a\"/><w:keepNext w:val=\"0\"/><w:keepLines/>",
    "<w:spacing w:line=\"240\"/></w:pPr></w:p><w:p/></w:body>"
  ))
  for (p in xml2::xml_find_all(document, "w:p")) {
    switch_on(p, "pageBreakBefore")
    switch_on(p, "keepNext")
    switch_on(p, "keepNext")
  }
  expect_identical(
    lapply(xml2::xml_find_all(document, "w:p/w:pPr"), function(p) {
      return(xml2::xml_name(xml2::xml_children(p)))
    }),
    list(
      c("pStyle", "keepNext", "keepLines", "pageBreakBefore", "spacing"),
      c("keepNext", "pageBreakBefore")
    )
  )
  expect_length(xml2::xml_find_all(document, "//w:keepNext[@w:val]"), 0)
})

test_that("with Quarto, the displays of a draft start on new pages, and its text does not change", {
  skip_without_quarto()
  folder <- withr::local_tempdir()
  write_image(folder, "a.png")
  body <- c(
    "Text.",
    "",
    own_table("**Table 1.** One."),
    own_table("**Table 2.** Two.", ", note = 'A note.'"),
    figure_lines("Figure 1. One."),
    "::: {layout-ncol=2}",
    "![](a.png)",
    "",
    "![](a.png)",
    ":::",
    "",
    "Figure 2. Two panels.",
    "",
    own_table("**Table 3.** Wide.", ", landscape = TRUE"),
    own_table("**Table 4.** Four."),
    "Text."
  )
  document <- docx_document(render_body(body, folder))
  broken <- xml2::xml_find_all(
    document,
    "//w:body/w:p[w:pPr/w:pageBreakBefore]"
  )
  # The page of Figure 2 starts with the frame of its images, so an empty paragraph has it.
  expect_identical(
    vapply(broken, node_text, character(1)),
    c("Table 2. Two.", "", "")
  )
  text <- node_text(document)
  for (part in c(
    "Table 1. One.",
    "A note.",
    "Figure 2. Two panels.",
    "Table 4. Four."
  )) {
    expect_identical(
      lengths(regmatches(text, gregexpr(part, text, fixed = TRUE))),
      1L
    )
  }
})
