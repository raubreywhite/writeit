# The layout of a rendered .docx: line spacing, line numbers, headers and footers. The drafts
# are real renders with Quarto. The expected spacing is read from the XML as Word reads it.

# The w:line of each paragraph of the body of `docx`, named by its text or, without text, by
# "image": its own, else that of its style and of the styles below it, else that of the
# defaults, else 240. `outside` TRUE leaves out the paragraphs in a table.
line_spacing <- function(docx, outside = FALSE) {
  document <- docx_document(docx)
  styles <- xml2::read_xml(unz(docx, "word/styles.xml"))
  ids <- xml2::xml_attr(xml2::xml_find_all(styles, "//w:style"), "styleId")
  nodes <- xml2::xml_find_all(styles, "//w:style")
  normal <- xml2::xml_attr(
    xml2::xml_find_first(
      styles,
      "//w:style[@w:type='paragraph'][@w:default='1']"
    ),
    "styleId"
  )
  one <- function(node, path) {
    return(xml2::xml_attr(xml2::xml_find_first(node, path), "val"))
  }
  line_of <- function(node) {
    spacing <- xml2::xml_find_first(node, "w:pPr/w:spacing[@w:line]")
    rule <- xml2::xml_attr(spacing, "lineRule")
    line <- xml2::xml_attr(spacing, "line")
    return(
      if (is.na(line) || rule %in% c(NA, "auto")) line else paste(line, rule)
    )
  }
  resolve <- function(p) {
    line <- line_of(p)
    style <- one(p, "w:pPr/w:pStyle")
    if (!style %in% ids) {
      style <- normal
    }
    while (is.na(line) && !is.na(style)) {
      node <- nodes[[match(style, ids)]]
      line <- line_of(node)
      style <- one(node, "w:basedOn")
    }
    if (is.na(line)) {
      line <- xml2::xml_attr(
        xml2::xml_find_first(styles, "//w:pPrDefault/w:pPr/w:spacing"),
        "line"
      )
    }
    return(if (is.na(line)) "240" else line)
  }
  path <- if (outside) "//w:body/w:p" else "//w:body//w:p"
  paragraphs <- xml2::xml_find_all(document, path)
  text <- vapply(paragraphs, node_text, character(1))
  image <- vapply(
    paragraphs,
    function(p) return(length(xml2::xml_find_all(p, ".//w:drawing")) > 0),
    logical(1)
  )
  text[image & !nzchar(text)] <- "image"
  out <- vapply(paragraphs, resolve, character(1))
  names(out) <- gsub(chr(0xa0), " ", text, fixed = TRUE)
  return(out[nzchar(text)])
}

# The attributes of w:lnNumType of each section of `docx`, or NA for a section without it.
line_numbers <- function(docx) {
  sections <- xml2::xml_find_all(docx_document(docx), "//w:sectPr")
  return(vapply(
    sections,
    function(s) {
      n <- xml2::xml_find_first(s, "w:lnNumType")
      if (inherits(n, "xml_missing")) {
        return(NA_character_)
      }
      return(paste(xml2::xml_attr(n, "countBy"), xml2::xml_attr(n, "restart")))
    },
    character(1)
  ))
}

# The paragraphs of layout_body() by their kind.
double_kinds <- c(
  abstract = "The abstract.",
  first = "First paragraph.",
  body = "Second paragraph.",
  tight = "Tight item",
  loose = "Loose item",
  quote = "A quote.",
  after = "After the wide table [1].",
  reference = "1. Doe J."
)
single_kinds <- c(
  title = "A title",
  author = "An author",
  heading = "Results",
  subheading = "Rates",
  figure = "Figure 1. The curve.",
  image = "image",
  table = "Table 1. Own.",
  wide = "Table 2. Wide.",
  note = "A note.",
  cell = "12 (4.1%)",
  callout = "Callout text."
)
layout_body <- function() {
  return(c(
    "# Results {.unnumbered}",
    "",
    "First paragraph.",
    "",
    "Second paragraph.",
    "",
    "## Rates",
    "",
    "- Tight item",
    "- Tight item",
    "",
    "Between.",
    "",
    "1. Loose item",
    "",
    "2. Loose item",
    "",
    "> A quote.",
    "",
    "![Figure 1. The curve.](a.png)",
    "",
    "Between.",
    "",
    # No caption, so this image has the style of the body text.
    "![](a.png)",
    "",
    "::: {.callout-note}",
    "Callout text.",
    ":::",
    "",
    own_table("**Table 1.** Own.", ", note = 'A note.'"),
    own_table("**Table 2.** Wide.", ", landscape = TRUE"),
    "After the wide table [@doe].",
    "",
    "# References {.unnumbered}",
    "",
    "::: {#refs}",
    ":::"
  ))
}

# The file <stem>.docx of layout_body(), rendered in `folder`.
render_layout <- function(stem, folder) {
  write_image(folder, "a.png")
  write_lines(
    folder,
    "r.bib",
    "@article{doe, author = {Doe, Jane}, title = {A made-up study}, year = {2020}}"
  )
  write_lines(
    folder,
    "numbers.csl",
    c(
      "<style xmlns=\"http://purl.org/net/xbiblio/csl\" class=\"in-text\" version=\"1.0\">",
      "<info><title>n</title><id>n</id><updated>2020-01-01T00:00:00Z</updated></info>",
      "<citation><layout prefix=\"[\" suffix=\"]\"><text variable=\"citation-number\"/></layout></citation>",
      "<bibliography><layout><text variable=\"citation-number\" suffix=\". \"/>",
      "<names variable=\"author\"><name form=\"long\" name-as-sort-order=\"all\" ",
      "sort-separator=\" \" initialize-with=\"\"/></names><text value=\".\"/>",
      "</layout></bibliography></style>"
    )
  )
  lines <- c(
    "---",
    "title: A title",
    "author: An author",
    "abstract: The abstract.",
    "engine: knitr",
    "format: {docx: default, gfm: {wrap: none}}",
    "bibliography: r.bib",
    "csl: numbers.csl",
    "---",
    "",
    layout_body()
  )
  file <- paste0(stem, ".qmd")
  write_lines(folder, file, lines)
  utils::capture.output(status <- quarto_render(file, folder), type = "message")
  expect_identical(status, 0L)
  return(file.path(folder, paste0(stem, ".docx")))
}

# Expects each paragraph of the kinds `kinds` of `spacing` to have the line `line`.
expect_line <- function(spacing, kinds, line, info = "") {
  for (kind in names(kinds)) {
    got <- unique(unname(spacing[names(spacing) == kinds[[kind]]]))
    expect_identical(got, line, info = paste(info, kind))
  }
}

# Gives each paragraph style of the reference document `file` the line `line` with the rule
# `rule`, and each section line numbers.
other_reference <- function(file, line, rule = "auto") {
  write_reference(
    file,
    "<w:sectPr><w:lnNumType w:countBy=\"5\" w:restart=\"newPage\"/></w:sectPr>"
  )
  names <- zip::zip_list(file)$filename
  parts <- styles_read_parts(file, names[!grepl("/$", names)], tempfile())
  styles <- xml2::read_xml(parts[["word/styles.xml"]])
  for (style in xml2::xml_find_all(styles, "//w:style[@w:type='paragraph']")) {
    properties <- xml2::xml_find_first(style, "w:pPr")
    if (inherits(properties, "xml_missing")) {
      next
    }
    xml2::xml_remove(xml2::xml_find_all(properties, "w:spacing"))
    set_line(properties, FALSE)
    spacing <- xml2::xml_find_first(properties, "w:spacing")
    xml2::xml_set_attr(spacing, "w:line", line)
    xml2::xml_set_attr(spacing, "w:lineRule", rule)
  }
  parts[["word/styles.xml"]] <- xml_bytes(styles)
  return(styles_write_docx(parts, file, tempfile()))
}

test_that("with Quarto, manuscript.docx has double spacing in its text and single spacing elsewhere", {
  skip_without_quarto()
  local_writeit_library()
  docx <- render_layout("manuscript", withr::local_tempdir())
  got <- line_spacing(docx)
  expect_line(got, double_kinds, "480")
  expect_line(got, single_kinds, "240")
  expect_identical(line_numbers(docx), rep("1 continuous", 3))
})

test_that("with Quarto, supplement.docx has single spacing and no line numbers", {
  skip_without_quarto()
  local_writeit_library()
  docx <- render_layout("supplement", withr::local_tempdir())
  got <- line_spacing(docx)
  expect_line(got, c(double_kinds, single_kinds), "240")
  expect_identical(line_numbers(docx), rep(NA_character_, 3))
})

test_that("with Quarto, the layout wins over a reference.docx with other spacing and line numbers", {
  skip_without_quarto()
  local_writeit_library()
  folder <- withr::local_tempdir()
  other_reference(file.path(folder, "reference.docx"), "360", "exact")
  docx <- render_layout("manuscript", folder)
  expect_line(line_spacing(docx), double_kinds, "480", "manuscript")
  expect_line(line_spacing(docx), single_kinds, "240", "manuscript")
  expect_identical(line_numbers(docx), rep("1 continuous", 3))
  other_reference(file.path(folder, "reference.docx"), "480")
  docx <- render_layout("supplement", folder)
  expect_line(
    line_spacing(docx),
    c(double_kinds, single_kinds),
    "240",
    "supplement"
  )
  expect_identical(line_numbers(docx), rep(NA_character_, 3))
})

test_that("a checklist has single spacing and no line numbers with a reference.docx that has both, on both ways to Pandoc", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- resources_checklist_project()
  unlink(file.path(home, "guidelines/mini.yml"))
  file.copy(
    test_path("fixtures/guidelines/strobe.yml"),
    file.path(home, "guidelines")
  )
  other_reference(file.path(home, mini_draft, "resources/reference.docx"), "480")
  check <- function(way) {
    docx <- file.path(home, mini_draft, "checklist_strobe.docx")
    unlink(docx)
    make_mini(home, layout = "resources", rendered = TRUE)
    got <- line_spacing(docx)
    expect_gt(length(got), 100)
    outside <- line_spacing(docx, outside = TRUE)
    expect_identical(unique(unname(outside)), "240", info = paste(way, "text"))
    expect_identical(unique(unname(got)), "240", info = paste(way, "each paragraph"))
    # A paragraph that a person adds gets the spacing of its style.
    styles <- xml2::read_xml(unz(docx, "word/styles.xml"))
    lines <- word_attr(styles, "//w:style[@w:type='paragraph']/w:pPr/w:spacing", "line")
    expect_identical(unique(lines), "240", info = paste(way, "styles"))
    expect_identical(line_numbers(docx), NA_character_, info = paste(way, "numbers"))
  }
  check("rmarkdown")
  skip_without_quarto()
  local_mocked_bindings(
    pandoc_available = function(...) return(FALSE),
    .package = "rmarkdown"
  )
  check("quarto")
})

test_that("with Quarto, only the exact name manuscript.docx gets the layout of a manuscript", {
  skip_without_quarto()
  local_writeit_library()
  folder <- withr::local_tempdir()
  for (stem in c("manuscript_si", "my_manuscript")) {
    docx <- render_layout(stem, folder)
    expect_line(line_spacing(docx), c(double_kinds, single_kinds), "240", stem)
    expect_identical(line_numbers(docx), rep(NA_character_, 3), info = paste(stem, "numbers"))
  }
})

test_that("with Quarto, the text of a manuscript has its spacing from its style, and none of its own", {
  skip_without_quarto()
  local_writeit_library()
  docx <- render_layout("manuscript", withr::local_tempdir())
  paragraphs <- xml2::xml_find_all(docx_document(docx), "//w:body/w:p")
  text <- vapply(paragraphs, node_text, character(1))
  own <- !is.na(xml2::xml_find_first(paragraphs, "w:pPr/w:spacing"))
  for (kind in names(double_kinds)) {
    at <- text == double_kinds[[kind]]
    expect_true(any(at), info = kind)
    expect_false(any(own[at]), info = kind)
  }
})

test_that("a style takes the spacing of its English name, and else that of the style below it", {
  style <- function(id, name, based = NULL) {
    return(paste0(
      "<w:style w:type=\"paragraph\" w:styleId=\"",
      id,
      "\"><w:name w:val=\"",
      name,
      "\"/>",
      if (!is.null(based)) paste0("<w:basedOn w:val=\"", based, "\"/>"),
      "</w:style>"
    ))
  }
  styles <- xml2::read_xml(paste0(
    "<w:styles xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    style("Vanlig", "Normal"),
    style("Overskrift1", "heading 1", "Vanlig"),
    style("Mine", "My heading", "Overskrift1"),
    style("Deep", "My deep heading", "Mine"),
    style("Text", "My text", "Vanlig"),
    style("Root", "My root"),
    "</w:styles>"
  ))
  expect_identical(
    double_spaced(styles),
    c(
      Vanlig = TRUE,
      Overskrift1 = FALSE,
      Mine = FALSE,
      Deep = FALSE,
      Text = TRUE,
      Root = TRUE
    )
  )
})

test_that("each kind of paragraph has its spacing by its name, whatever style it is based on", {
  single <- c(
    c("heading 1", "Title", "Subtitle", "Author", "Date", "Abstract Title"),
    c("caption", "Table Caption", "Image Caption", "Figure", "Captioned Figure"),
    c("Table Note", "header", "footer", "footnote text", "toc 1", "TOC Heading", "Source Code")
  )
  double <- c(
    c("Normal", "Body Text", "First Paragraph", "Compact", "Abstract", "Block Text"),
    c("Bibliography", "Definition", "List Paragraph")
  )
  based <- c("Title", "Normal")[c(rep(2, length(single)), rep(1, length(double)))]
  styles <- xml2::read_xml(paste0(
    "<w:styles xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    paste0(
      "<w:style w:type=\"paragraph\" w:styleId=\"",
      c(single, double),
      "\"><w:name w:val=\"",
      c(single, double),
      "\"/><w:basedOn w:val=\"",
      based,
      "\"/></w:style>",
      collapse = ""
    ),
    "</w:styles>"
  ))
  got <- double_spaced(styles)
  for (name in single) {
    expect_false(got[[name]], info = name)
  }
  for (name in double) {
    expect_true(got[[name]], info = name)
  }
})

test_that("line numbers and spacing go to their places in the schema, and the room around a paragraph stays", {
  body <- xml2::read_xml(paste0(
    "<w:body xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    "<w:sectPr><w:pgSz/><w:pgMar/><w:pgBorders/><w:pgNumType/><w:cols/></w:sectPr></w:body>"
  ))
  number_lines(body, TRUE)
  expect_identical(
    xml2::xml_name(xml2::xml_find_all(body, "w:sectPr/*")),
    c("pgSz", "pgMar", "pgBorders", "lnNumType", "pgNumType", "cols")
  )
  styles <- xml2::read_xml(paste0(
    "<w:styles xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    "<w:style w:type=\"paragraph\" w:styleId=\"A\"><w:name w:val=\"Normal\"/><w:qFormat/><w:rPr/></w:style>",
    "<w:style w:type=\"paragraph\" w:styleId=\"B\"><w:name w:val=\"Quote\"/>",
    "<w:pPr><w:keepNext/><w:spacing w:before=\"60\" w:after=\"90\"/><w:jc w:val=\"left\"/></w:pPr></w:style>",
    "<w:style w:type=\"paragraph\" w:styleId=\"C\"><w:name w:val=\"Title\"/>",
    "<w:pPr><w:keepNext/><w:ind w:left=\"0\"/></w:pPr></w:style></w:styles>"
  ))
  space_styles(styles, TRUE)
  children <- function(path) {
    return(xml2::xml_name(xml2::xml_find_all(styles, path)))
  }
  expect_identical(children("w:style[1]/*"), c("name", "qFormat", "pPr", "rPr"))
  expect_identical(
    children("w:style[2]/w:pPr/*"),
    c("keepNext", "spacing", "jc")
  )
  expect_identical(
    children("w:style[3]/w:pPr/*"),
    c("keepNext", "spacing", "ind")
  )
  expect_identical(word_attr(styles, "//w:spacing", "before"), c(NA, "60", NA))
  expect_identical(word_attr(styles, "//w:spacing", "after"), c(NA, "90", NA))
})

test_that("a caption whose style is not in the file has single spacing in a manuscript", {
  ns <- "xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\""
  body <- xml2::read_xml(paste0(
    "<w:body ",
    ns,
    "><w:p><w:pPr><w:pStyle w:val=\"ImageCaption\"/></w:pPr></w:p>",
    "<w:p><w:pPr><w:pStyle w:val=\"BodyText\"/></w:pPr></w:p></w:body>"
  ))
  space_paragraphs(body, xml2::read_xml(paste0("<w:styles ", ns, "/>")))
  expect_identical(
    xml2::xml_attr(
      xml2::xml_find_first(xml2::xml_find_all(body, "w:p"), "w:pPr/w:spacing"),
      "line"
    ),
    c("240", NA)
  )
})

# Headers and footers --------------------------------------------------------------

# The field of the footer of each section of `docx`, or NA for a section without a footer.
footer_fields <- function(docx) {
  folder <- tempfile("footer")
  utils::unzip(docx, exdir = folder)
  links <- xml2::xml_children(xml2::read_xml(file.path(
    folder,
    "word/_rels/document.xml.rels"
  )))
  target <- stats::setNames(
    xml2::xml_attr(links, "Target"),
    xml2::xml_attr(links, "Id")
  )
  sections <- xml2::xml_find_all(docx_document(docx), "//w:sectPr")
  id <- xml2::xml_attr(
    xml2::xml_find_first(sections, "w:footerReference"),
    "id"
  )
  return(vapply(
    id,
    function(i) {
      if (is.na(i)) {
        return(NA_character_)
      }
      footer <- xml2::read_xml(file.path(folder, "word", target[[i]]))
      return(xml2::xml_attr(
        xml2::xml_find_first(footer, "//w:fldSimple"),
        "instr"
      ))
    },
    character(1),
    USE.NAMES = FALSE
  ))
}

test_that("with Quarto, each section beside a landscape table has the page number of reference.docx", {
  skip_without_quarto()
  local_writeit_library()
  folder <- withr::local_tempdir()
  footer_reference(file.path(folder, "reference.docx"))
  docx <- render_layout("manuscript", folder)
  expect_identical(footer_fields(docx), rep(" PAGE ", 3))
  first <- xml2::xml_find_all(docx_document(docx), "//w:sectPr/*[1]")
  expect_identical(xml2::xml_name(first), rep("footerReference", 3))
})

test_that("a first page of its own and a first page number stay at the start of the document", {
  section <- function(x) return(paste0("<w:sectPr>", x, "</w:sectPr>"))
  body <- xml2::read_xml(paste0(
    "<w:body xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\" ",
    "xmlns:r=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships\">",
    "<w:p><w:pPr>",
    section("<w:pgSz/>"),
    "</w:pPr></w:p><w:p><w:pPr>",
    section("<w:pgSz/>"),
    "</w:pPr></w:p><w:p><w:pPr>",
    section("<w:headerReference r:id=\"own\"/><w:pgSz/>"),
    "</w:pPr></w:p>",
    section(paste0(
      "<w:headerReference r:id=\"a\"/><w:footerReference r:id=\"b\"/><w:pgSz/>",
      "<w:pgNumType w:fmt=\"lowerRoman\" w:start=\"3\"/><w:titlePg/>"
    )),
    "</w:body>"
  ))
  share_headers(body)
  sections <- section_nodes(body)
  names <- lapply(sections, function(s) {
    return(xml2::xml_name(xml2::xml_children(s)))
  })
  both <- c("headerReference", "footerReference", "pgSz", "pgNumType")
  expect_identical(
    names,
    list(c(both, "titlePg"), both, c("headerReference", "pgSz"), both)
  )
  number <- xml2::xml_find_first(sections, "w:pgNumType")
  expect_identical(
    xml2::xml_attr(number, "fmt"),
    c("lowerRoman", "lowerRoman", NA, "lowerRoman")
  )
  expect_identical(xml2::xml_attr(number, "start"), c("3", NA, NA, NA))
  expect_identical(
    xml2::xml_attr(xml2::xml_find_first(sections, "w:headerReference"), "id"),
    c("a", "a", "own", "a")
  )
})

# The reference document -----------------------------------------------------------

test_that("with Quarto, the .docx has the styles of resources/reference.docx without a line in the header", {
  skip_without_quarto()
  folder <- withr::local_tempdir()
  file <- file.path(folder, "reference.docx")
  write_reference(file, "<w:sectPr/>")
  names <- zip::zip_list(file)$filename
  parts <- styles_read_parts(file, names[!grepl("/$", names)], tempfile())
  mark <- "<w:style w:type=\"character\" w:styleId=\"OwnMark\"><w:name w:val=\"Own Mark\"/></w:style>"
  parts[["word/styles.xml"]] <- charToRaw(enc2utf8(sub(
    "</w:styles>",
    paste0(mark, "</w:styles>"),
    styles_text(parts[["word/styles.xml"]]),
    fixed = TRUE
  )))
  styles_write_docx(parts, file, tempfile())
  has_mark <- function(docx) {
    styles <- xml2::read_xml(unz(docx, "word/styles.xml"))
    return("OwnMark" %in% word_attr(styles, "//w:style", "styleId"))
  }
  expect_true(has_mark(render_body("Text.", folder)))
  named <- "format: {docx: {reference-doc: reference.docx}, gfm: {wrap: none}}"
  expect_true(has_mark(render_body("Text.", folder, named)))
  expect_false(has_mark(render_body("Text.", withr::local_tempdir())))
})

test_that("with Quarto, a header stops that names another reference document or an absent one", {
  skip_without_quarto()
  folder <- withr::local_tempdir()
  message_of <- function(name) {
    header <- paste0(
      "format: {docx: {reference-doc: ",
      name,
      "}, gfm: {wrap: none}}"
    )
    return(tryCatch(
      {
        render_body("Text.", folder, header)
        "no error"
      },
      error = conditionMessage
    ))
  }
  stops <- function(name) {
    return(expect_match(
      message_of(name),
      paste0(
        "The header of p.qmd or _quarto.yml has reference-doc: ",
        name,
        ", and writeit::render_built() takes only "
      ),
      fixed = TRUE
    ))
  }
  stops("reference.docx")
  write_reference(file.path(folder, "other.docx"), "<w:sectPr/>")
  stops("other.docx")
  file.copy(
    file.path(folder, "other.docx"),
    file.path(folder, "reference.docx")
  )
  stops("other.docx")
  expect_identical(message_of("reference.docx"), "no error")
})
