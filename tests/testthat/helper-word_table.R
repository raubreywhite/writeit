# The fixtures of word_table(): its Word lines as XML, and drafts that Quarto renders.

# A character by its code point. In the C locale, R reads "−" in a test file as other
# text.
chr <- function(...) return(intToUtf8(c(...)))

# The lines of word_table() for Word, from the working directory `wd`.
word_table_docx <- function(..., wd = withr::local_tempdir()) {
  testthat::local_mocked_bindings(
    pandoc_to = function(...) return("docx"),
    .package = "knitr"
  )
  withr::local_dir(wd)
  return(unclass(word_table(...)))
}

# The table of the lines `lines` as a node w:tbl.
tbl_node <- function(lines) {
  at <- c(match("<w:tbl>", lines), match("</w:tbl>", lines))
  return(xml2::xml_find_first(
    xml2::read_xml(paste(
      c(
        "<w:body xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
        lines[seq(at[1], at[2])],
        "</w:body>"
      ),
      collapse = "\n"
    )),
    "w:tbl"
  ))
}

# word_table() for Word as a node w:tbl.
word_node <- function(...) return(tbl_node(word_table_docx(...)))

# The attribute `attr` of each node that `path` finds in `node`.
word_attr <- function(node, path, attr = "val") {
  return(xml2::xml_attr(xml2::xml_find_all(node, path), attr))
}

# The text of each cell of each row of `node`, a list with one vector for each row. Each
# no-break space is a space.
word_cells <- function(node) {
  return(lapply(xml2::xml_find_all(node, "w:tr"), function(row) {
    text <- xml2::xml_text(xml2::xml_find_all(row, "w:tc"))
    return(gsub(chr(0xa0), " ", text, fixed = TRUE))
  }))
}

# The widths of the grid of `node`.
grid_widths <- function(node) {
  return(as.integer(word_attr(node, "w:tblGrid/w:gridCol", "w")))
}

# A small table with a group, a value column and a text column.
small_table <- function() {
  return(data.frame(
    Set = c("Women", "Women", "Men", NA),
    Outcome = c("Low mood", "Poor sleep", "Low mood", "All"),
    N = c("12 (4.1)", "30 (10.2)", "9 (3.8)", "51 (6.1)"),
    P = c("0.21", "<0.001", "Reference", NA)
  ))
}

# A coauthor's reference document `file`: that of Pandoc with the section `section`, an
# element w:sectPr.
write_reference <- function(file, section) {
  base <- tempfile(fileext = ".docx")
  styles_pandoc_reference(base)
  folder <- tempfile("reference")
  names <- zip::zip_list(base)$filename
  parts <- styles_read_parts(base, names[!grepl("/$", names)], folder)
  xml <- styles_text(parts[["word/document.xml"]])
  # The element is empty in the reference.docx of Pandoc 3.4 and older.
  old <- "(?s)<w:sectPr\\s*/>|<w:sectPr.*</w:sectPr>"
  stopifnot(grepl(old, xml, perl = TRUE))
  xml <- sub(old, section, xml, perl = TRUE)
  parts[["word/document.xml"]] <- charToRaw(xml)
  return(styles_write_docx(parts, file, paste0(folder, "_out")))
}

# The document of the .docx `file` as XML.
docx_document <- function(file) {
  return(xml2::read_xml(unz(file, "word/document.xml")))
}

# The file p.docx of a draft with the lines `body`, which quarto_render() makes in the folder
# `folder`.
render_body <- function(
  body,
  folder,
  header = "format: {docx: default, gfm: {wrap: none}}"
) {
  lines <- c("---", "engine: knitr", header, "---", "", body)
  write_lines(folder, "p.qmd", lines)
  utils::capture.output(quarto_render("p.qmd", folder), type = "message")
  return(file.path(folder, "p.docx"))
}

# A chunk of a draft with the code `code`.
r_chunk <- function(code, options = character(0)) {
  return(c(
    "```{r}",
    "#| echo: false",
    paste0("#| ", options, recycle0 = TRUE),
    code,
    "```",
    ""
  ))
}

skip_without_quarto <- function() {
  return(testthat::skip_if_not(
    nzchar(Sys.which("quarto")),
    "quarto is not on the PATH"
  ))
}

# Skips when Quarto is absent, or leaves a typed fig-alt out of the .docx. By a render of each
# version, 1.11.6 does so and 1.11.7 is the first one that keeps the text.
skip_without_fig_alt <- function() {
  skip_without_quarto()
  version <- system2(Sys.which("quarto"), "--version", stdout = TRUE)[1]
  return(testthat::skip_if(
    package_version(version) < "1.11.7",
    paste("Quarto", version, "leaves a typed fig-alt out of the .docx")
  ))
}

# The order of the children in the schema of ECMA-376, wml.xsd.
word_schema <- list(
  tblPr = c(
    "tblStyle",
    "tblpPr",
    "tblOverlap",
    "bidiVisual",
    "tblStyleRowBandSize",
    "tblStyleColBandSize",
    "tblW",
    "jc",
    "tblCellSpacing",
    "tblInd",
    "tblBorders",
    "shd",
    "tblLayout",
    "tblCellMar",
    "tblLook",
    "tblCaption",
    "tblDescription"
  ),
  tblCellMar = c("top", "left", "bottom", "right"),
  trPr = c(
    "cnfStyle",
    "divId",
    "gridBefore",
    "gridAfter",
    "wBefore",
    "wAfter",
    "cantSplit",
    "trHeight",
    "tblHeader",
    "tblCellSpacing",
    "jc",
    "hidden"
  ),
  tcPr = c(
    "cnfStyle",
    "tcW",
    "gridSpan",
    "hMerge",
    "vMerge",
    "tcBorders",
    "shd",
    "noWrap",
    "tcMar",
    "textDirection",
    "tcFitText",
    "vAlign",
    "hideMark"
  ),
  tcBorders = c(
    "top",
    "left",
    "bottom",
    "right",
    "insideH",
    "insideV",
    "tl2br",
    "tr2bl"
  ),
  pPr = c(
    "pStyle",
    "keepNext",
    "keepLines",
    "pageBreakBefore",
    "framePr",
    "widowControl",
    "numPr",
    "suppressLineNumbers",
    "pBdr",
    "shd",
    "tabs",
    "suppressAutoHyphens",
    "kinsoku",
    "wordWrap",
    "overflowPunct",
    "topLinePunct",
    "autoSpaceDE",
    "autoSpaceDN",
    "bidi",
    "adjustRightInd",
    "snapToGrid",
    "spacing",
    "ind",
    "contextualSpacing",
    "mirrorIndents",
    "suppressOverlap",
    "jc",
    "textDirection",
    "textAlignment",
    "textboxTightWrap",
    "outlineLvl",
    "divId",
    "cnfStyle",
    "rPr",
    "sectPr",
    "pPrChange"
  ),
  rPr = c(
    "rStyle",
    "rFonts",
    "b",
    "bCs",
    "i",
    "iCs",
    "caps",
    "smallCaps",
    "strike",
    "dstrike",
    "outline",
    "shadow",
    "emboss",
    "imprint",
    "noProof",
    "snapToGrid",
    "vanish",
    "webHidden",
    "color",
    "spacing",
    "w",
    "kern",
    "position",
    "sz",
    "szCs",
    "highlight",
    "u",
    "effect",
    "bdr",
    "shd",
    "fitText",
    "vertAlign"
  )
)

# Expects the children of each property element of `nodes` in the order of word_schema.
expect_schema_order <- function(nodes, info = NULL) {
  bad <- character(0)
  for (tag in names(word_schema)) {
    for (one in xml2::xml_find_all(nodes, paste0(".//w:", tag))) {
      children <- xml2::xml_name(xml2::xml_children(one))
      if (!identical(children, intersect(word_schema[[tag]], children))) {
        bad <- c(bad, paste(tag, paste(children, collapse = " ")))
      }
    }
  }
  return(expect_identical(bad, character(0), info = info))
}

# The text of each cell of each table with a header in the .docx `file`, as Pandoc reads it:
# a list with one vector for each table.
pandoc_cells <- function(file) {
  html <- tempfile(fileext = ".html")
  rmarkdown::pandoc_convert(
    normalizePath(file),
    to = "html",
    from = "docx",
    output = html
  )
  # The default option NOBLANKS drops the space between two marks.
  page <- xml2::read_html(
    html,
    encoding = "UTF-8",
    options = c("RECOVER", "NOERROR")
  )
  breaks <- xml2::xml_find_all(page, "//br")
  xml2::xml_text(breaks) <- rep(" ", length(breaks))
  tables <- xml2::xml_find_all(page, "//table[.//th]")
  return(lapply(tables, function(table) {
    text <- vapply(
      xml2::xml_find_all(table, ".//th | .//td"),
      function(cell) {
        lines <- xml2::xml_find_all(cell, "p")
        if (length(lines) == 0) {
          return(xml2::xml_text(cell))
        }
        return(paste(xml2::xml_text(lines), collapse = " "))
      },
      character(1)
    )
    return(squeeze_space(text))
  }))
}

# The message with which the render of the lines `body` stops, or "no error".
render_message <- function(body, folder) {
  return(tryCatch(
    {
      render_body(body, folder)
      "no error"
    },
    error = conditionMessage
  ))
}

# The code of a chunk that writes a table with the caption `caption`.
own_table <- function(caption = "**Table 1.** Own.", more = "") {
  return(r_chunk(paste0(
    "writeit::word_table(data.frame(Item = c('one', 'two'), N = c('12 (4.1%)', '<0.001')), ",
    "caption = '",
    caption,
    "'",
    more,
    ")"
  )))
}

# The value of `code`, or the message of its error.
or_message <- function(code) return(tryCatch(code, error = conditionMessage))

# A reference document `file` whose footer has the field of the page number, and whose section
# has the properties `more` after its reference.
footer_reference <- function(file, more = "") {
  write_reference(
    file,
    paste0(
      "<w:sectPr><w:footerReference w:type=\"default\" r:id=\"rIdFoot\"/>",
      more,
      "</w:sectPr>"
    )
  )
  names <- zip::zip_list(file)$filename
  parts <- styles_read_parts(file, names[!grepl("/$", names)], tempfile())
  add <- function(part, before, new) {
    text <- styles_text(parts[[part]])
    stopifnot(grepl(before, text, fixed = TRUE))
    return(charToRaw(enc2utf8(sub(
      before,
      paste0(new, before),
      text,
      fixed = TRUE
    ))))
  }
  parts[["word/_rels/document.xml.rels"]] <- add(
    "word/_rels/document.xml.rels",
    "</Relationships>",
    paste0(
      "<Relationship Id=\"rIdFoot\" Type=\"http://schemas.openxmlformats.org/officeDocument/",
      "2006/relationships/footer\" Target=\"footer1.xml\"/>"
    )
  )
  parts[["[Content_Types].xml"]] <- add(
    "[Content_Types].xml",
    "</Types>",
    paste0(
      "<Override PartName=\"/word/footer1.xml\" ContentType=\"application/vnd.openxmlformats-",
      "officedocument.wordprocessingml.footer+xml\"/>"
    )
  )
  parts[["word/footer1.xml"]] <- charToRaw(paste0(
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?><w:ftr xmlns:w=\"http://schemas.openxmlformats",
    ".org/wordprocessingml/2006/main\"><w:p><w:r><w:t>Page </w:t></w:r>",
    "<w:fldSimple w:instr=\" PAGE \"><w:r><w:t>1</w:t></w:r></w:fldSimple></w:p></w:ftr>"
  ))
  return(styles_write_docx(parts, file, tempfile()))
}

# The body of a draft with each kind of paragraph, and a landscape table.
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

# The parts `parts` with the relationships of word/document.xml to each of them. `kinds` gives
# the kind of each part, named by the part.
with_relations <- function(parts, kinds) {
  links <- paste0(
    "<Relationship Id=\"r",
    seq_along(kinds),
    "\" Type=\"",
    office_types,
    "/",
    kinds,
    "\" Target=\"",
    sub("^word/", "", names(kinds)),
    "\"/>",
    collapse = ""
  )
  xml <- paste0("<Relationships xmlns=\"", package_types, "relationships\">", links, "</Relationships>")
  parts[[word_relations]] <- charToRaw(xml)
  return(parts)
}

word_ns <- "xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\""

# A paragraph with the field code `code`, in one run w:instrText for each element.
field_paragraph <- function(code) {
  runs <- paste0("<w:r><w:instrText xml:space=\"preserve\">", code, "</w:instrText></w:r>", collapse = "")
  sign <- function(type) return(paste0("<w:r><w:fldChar w:fldCharType=\"", type, "\"/></w:r>"))
  return(paste0("<w:p>", sign("begin"), runs, sign("separate"), w_run("1"), sign("end"), "</w:p>"))
}
w_run <- function(x) return(paste0("<w:r><w:t>", x, "</w:t></w:r>"))
simple_paragraph <- function(code) {
  return(paste0("<w:p><w:fldSimple w:instr=\"", code, "\">", w_run("1"), "</w:fldSimple></w:p>"))
}

# A .docx `file` with the headers and footers `inside`, the content of each part named by its
# place and its type, such as "footer_default". `more` goes into the last section, `settings`
# into the settings, and `front` before the last section of the body.
paged_docx <- function(file, inside = character(0), more = "", settings = "", front = "") {
  place <- sub("_.*$", "", names(inside))
  id <- paste0("rIdOwn", seq_along(inside), recycle0 = TRUE)
  references <- paste0(
    "<w:",
    place,
    "Reference w:type=\"",
    sub("^.*_", "", names(inside)),
    "\" r:id=\"",
    id,
    "\"/>",
    recycle0 = TRUE
  )
  section <- paste0("<w:sectPr>", paste(references, collapse = ""), more, "</w:sectPr>")
  styles_pandoc_reference(file)
  parts <- all_parts(file)
  parts[["word/document.xml"]] <- charToRaw(sub(
    "(?s)<w:body>.*</w:body>",
    paste0("<w:body>", w_par("Start"), front, section, "</w:body>"),
    styles_text(parts[["word/document.xml"]]),
    perl = TRUE
  ))
  add <- function(part, before, new) {
    text <- styles_text(parts[[part]])
    stopifnot(grepl(before, text, fixed = TRUE))
    return(charToRaw(enc2utf8(sub(before, paste0(paste(new, collapse = ""), before), text, fixed = TRUE))))
  }
  type <- "http://schemas.openxmlformats.org/officeDocument/2006/relationships/"
  target <- paste0(place, seq_along(inside), ".xml", recycle0 = TRUE)
  parts[[word_relations]] <- add(
    word_relations,
    "</Relationships>",
    paste0("<Relationship Id=\"", id, "\" Type=\"", type, place, "\" Target=\"", target, "\"/>", recycle0 = TRUE)
  )
  parts[["[Content_Types].xml"]] <- add(
    "[Content_Types].xml",
    "</Types>",
    paste0(
      "<Override PartName=\"/word/",
      target,
      "\" ContentType=\"application/vnd.openxmlformats-officedocument.wordprocessingml.",
      place,
      "+xml\"/>",
      recycle0 = TRUE
    )
  )
  parts[["word/settings.xml"]] <- add("word/settings.xml", "</w:settings>", settings)
  for (i in seq_along(inside)) {
    tag <- c(header = "hdr", footer = "ftr")[[place[i]]]
    parts[[paste0("word/", target[i])]] <- charToRaw(paste0("<w:", tag, " ", word_ns, ">", inside[[i]], "</w:", tag, ">"))
  }
  return(styles_write_docx(parts, file, tempfile()))
}

# The parts of the .docx `docx`, without the dates of the zip file.
all_parts <- function(docx) {
  names <- zip::zip_list(docx)$filename
  return(styles_read_parts(docx, names[!grepl("/$", names)], tempfile()))
}
