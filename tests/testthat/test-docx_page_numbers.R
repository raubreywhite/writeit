# The page numbers of a rendered .docx. Each expectation reads the file as Word does: a section
# without a header or a footer of its own has that of the section before it.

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

# The part that each section of `docx` has for `place` and `type`, or NA.
section_parts <- function(docx, place, type = "default") {
  links <- xml2::xml_children(xml2::read_xml(unz(docx, word_relations)))
  target <- stats::setNames(xml2::xml_attr(links, "Target"), xml2::xml_attr(links, "Id"))
  sections <- xml2::xml_find_all(docx_document(docx), "//w:sectPr")
  path <- paste0("w:", place, "Reference[@w:type='", type, "']")
  own <- unname(target[xml2::xml_attr(xml2::xml_find_first(sections, path), "id")])
  for (i in seq_along(own)[-1]) {
    if (is.na(own[i])) {
      own[i] <- own[i - 1]
    }
  }
  return(own)
}

# The number of the fields PAGE in the header and the footer of each section of `docx`.
page_fields <- function(docx, type = "default") {
  count <- function(part) {
    if (is.na(part)) {
      return(0L)
    }
    x <- xml2::read_xml(unz(docx, paste0("word/", part)))
    # The runs between two field signs are one code.
    nodes <- xml2::xml_find_all(x, "//w:fldChar | //w:instrText")
    is_sign <- xml2::xml_name(nodes) == "fldChar"
    text <- split(xml2::xml_text(nodes)[!is_sign], cumsum(is_sign)[!is_sign])
    code <- vapply(text, paste, "", collapse = "")
    simple <- xml2::xml_attr(xml2::xml_find_all(x, "//w:fldSimple"), "instr")
    return(length(grep("^ *PAGE\\b", c(code, simple))))
  }
  each <- lapply(c("header", "footer"), function(p) {
    return(vapply(section_parts(docx, p, type), count, 1L, USE.NAMES = FALSE))
  })
  return(each[[1]] + each[[2]])
}

# The parts of the .docx `docx`, without the dates of the zip file.
all_parts <- function(docx) {
  names <- zip::zip_list(docx)$filename
  return(styles_read_parts(docx, names[!grepl("/$", names)], tempfile()))
}

# The .docx of paged_docx() with `...` after finish_docx(), as the file `name`.
finished_pages <- function(..., name = "supplement.docx", env = parent.frame()) {
  folder <- withr::local_tempdir(.local_envir = env)
  docx <- file.path(folder, name)
  paged_docx(docx, ...)
  finish_docx(docx, file.path(folder, "reference.docx"))
  return(docx)
}

# Two sections before the last one, of which the second is a landscape page.
two_sections <- function(first = "", second = "") {
  return(paste0(
    "<w:p><w:pPr><w:sectPr>",
    first,
    "<w:pgSz w:w=\"11906\" w:h=\"16838\"/></w:sectPr></w:pPr></w:p>",
    w_par("Wide"),
    "<w:p><w:pPr><w:sectPr>",
    second,
    "<w:pgSz w:w=\"16838\" w:h=\"11906\" w:orient=\"landscape\"/></w:sectPr></w:pPr></w:p>",
    w_par("End")
  ))
}

test_that("page_fields() of these tests counts each field PAGE by itself", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  file <- withr::local_tempfile(fileext = ".docx")
  page <- field_paragraph(c(" PA", "GE "))
  inside <- paste0(field_paragraph(" NUMPAGES "), page, page, simple_paragraph("PAGE"))
  paged_docx(file, c(footer_default = inside, header_default = page))
  expect_identical(page_fields(file), 4L)
})

test_that("with Quarto, each section of a manuscript and of a supplement has one page number, also beside a landscape table", {
  skip_without_quarto()
  local_writeit_library()
  folder <- withr::local_tempdir()
  for (stem in c("manuscript", "supplement")) {
    docx <- render_layout(stem, folder)
    expect_identical(page_fields(docx), rep(1L, 3), info = stem)
    # One part for all sections, and each section points to it.
    expect_identical(section_parts(docx, "footer"), rep("footer1.xml", 3), info = stem)
    own <- xml2::xml_find_all(docx_document(docx), "//w:sectPr/w:footerReference")
    expect_length(own, 3)
    # The images keep the link to their files.
    path <- paste0("//*[local-name()='blip']/@*[namespace-uri()='", office_types, "']")
    expect_gte(length(xml2::xml_find_all(docx_document(docx), path)), 2, label = paste(stem, "images"))
  }
})

test_that("the number is the field PAGE alone, centred, at 9 pt, single-spaced and without a line number", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  docx <- finished_pages(name = "manuscript.docx")
  footer <- xml2::read_xml(unz(docx, "word/footer1.xml"))
  expect_identical(xml2::xml_name(footer), "ftr")
  expect_length(xml2::xml_children(footer), 1)
  expect_identical(xml2::xml_text(xml2::xml_find_all(footer, "//w:t")), "1")
  expect_identical(xml2::xml_text(xml2::xml_find_all(footer, "//w:instrText")), " PAGE ")
  expect_identical(word_attr(footer, "//w:fldChar", "fldCharType"), c("begin", "separate", "end"))
  expect_identical(word_attr(footer, "//w:pPr/w:jc"), "center")
  expect_identical(unique(word_attr(footer, "//w:sz")), "18")
  expect_length(xml2::xml_find_all(footer, "//w:r[w:rPr/w:sz]"), 5)
  expect_identical(word_attr(footer, "//w:pPr/w:spacing", "line"), "240")
  expect_identical(word_attr(footer, "//w:pPr/w:spacing", "lineRule"), "auto")
  expect_length(xml2::xml_find_all(footer, "//w:pPr/w:suppressLineNumbers"), 1)
  # No font of its own, so it has that of the document.
  expect_length(xml2::xml_find_all(footer, "//w:rFonts | //w:pStyle"), 0)
  expect_schema_order(footer)
})

test_that("the new footer has its relationship and its content type, and names that are free", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  # The section has no footer, and a part with the name footer1.xml is there.
  folder <- withr::local_tempdir()
  docx <- file.path(folder, "supplement.docx")
  paged_docx(docx, c(header_default = w_par("Head")))
  parts <- all_parts(docx)
  parts[["word/Footer1.xml"]] <- charToRaw(paste0("<w:ftr ", word_ns, "/>"))
  ids <- word_attr(xml2::read_xml(parts[[word_relations]]), "/*/*", "Id")
  styles_write_docx(parts, docx, tempfile())
  finish_docx(docx, file.path(folder, "reference.docx"))
  expect_identical(section_parts(docx, "footer"), "footer2.xml")
  # The header has a text, and no number.
  expect_identical(page_fields(docx), 1L)
  links <- xml2::xml_children(xml2::read_xml(unz(docx, word_relations)))
  new <- links[xml2::xml_attr(links, "Target") == "footer2.xml"]
  expect_identical(
    xml2::xml_attr(new, "Type"),
    "http://schemas.openxmlformats.org/officeDocument/2006/relationships/footer"
  )
  expect_false(xml2::xml_attr(new, "Id") %in% ids)
  types <- xml2::xml_children(xml2::read_xml(unz(docx, "[Content_Types].xml")))
  type <- types[xml2::xml_attr(types, "PartName") %in% "/word/footer2.xml"]
  expect_identical(
    xml2::xml_attr(type, "ContentType"),
    "application/vnd.openxmlformats-officedocument.wordprocessingml.footer+xml"
  )
  # The header stays, and the reference goes behind it.
  first <- xml2::xml_name(xml2::xml_find_all(docx_document(docx), "//w:sectPr/*"))[1:2]
  expect_identical(first, c("headerReference", "footerReference"))
})

test_that("a file with a page number gets no other one, in each form of the field and in each place", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  cases <- list(
    footer = c(footer_default = field_paragraph(" PAGE ")),
    header = c(header_default = field_paragraph(" PAGE ")),
    simple = c(footer_default = simple_paragraph(" PAGE ")),
    split = c(footer_default = field_paragraph(c(" PA", "GE  \\* MERGE", "FORMAT "))),
    behind = c(footer_default = paste0(field_paragraph(" NUMPAGES "), field_paragraph(" PAGE "))),
    small = c(footer_default = field_paragraph("page")),
    old = c(footer_default = "<w:p><w:r><w:pgNum/></w:r></w:p>")
  )
  for (case in names(cases)) {
    docx <- finished_pages(cases[[case]], front = two_sections())
    part <- sub("_default", "1.xml", names(cases[[case]]))
    text <- styles_text(all_parts(docx)[[paste0("word/", part)]])
    before <- xml2::read_xml(paste0("<w:x ", word_ns, ">", cases[[case]], "</w:x>"))
    after <- xml2::read_xml(text)
    expect_identical(as.character(xml2::xml_children(after)), as.character(xml2::xml_children(before)), info = case)
    others <- grep("^word/(header|footer)", names(all_parts(docx)), value = TRUE)
    expect_identical(others, paste0("word/", part), info = case)
  }
})

test_that("another field and a part that no page uses are no page number", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  cases <- list(
    pages = c(footer_default = field_paragraph(" NUMPAGES ")),
    reference = c(footer_default = field_paragraph(" PAGEREF x ")),
    # Without w:titlePg and w:evenAndOddHeaders, Word uses neither of these.
    first = c(footer_first = field_paragraph(" PAGE ")),
    even = c(header_even = field_paragraph(" PAGE "))
  )
  for (case in names(cases)) {
    docx <- finished_pages(cases[[case]])
    expect_false(is.na(section_parts(docx, "footer")), info = paste(case, "has a footer"))
    expect_identical(page_fields(docx), 1L, info = case)
  }
})

test_that("a footer with text gets the number in a paragraph below it, once", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  docx <- finished_pages(c(footer_default = w_par("Confidential")), front = two_sections())
  expect_identical(section_parts(docx, "footer"), rep("footer1.xml", 3))
  footer <- xml2::read_xml(unz(docx, "word/footer1.xml"))
  paragraphs <- xml2::xml_find_all(footer, "/w:ftr/w:p")
  expect_identical(xml2::xml_text(xml2::xml_find_first(paragraphs, "w:r/w:t")), c("Confidential", "1"))
  expect_identical(xml2::xml_text(xml2::xml_find_first(paragraphs, "w:r/w:instrText")), c(NA, " PAGE "))
})

test_that("a first page and even pages of their own have the number too", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  even <- "<w:evenAndOddHeaders/>"
  docx <- finished_pages(more = "<w:titlePg/>", settings = even)
  for (type in c("default", "first", "even")) {
    expect_identical(page_fields(docx, type), 1L, info = type)
  }
  # Each kind is a part of its own with a relationship of its own, which the sections share.
  docx <- finished_pages(more = "<w:titlePg/>", settings = even, front = two_sections("<w:titlePg/>", "<w:titlePg/>"))
  got <- lapply(c("default", "first", "even"), section_parts, docx = docx, place = "footer")
  expect_identical(lengths(lapply(got, unique)), rep(1L, 3))
  expect_identical(anyDuplicated(unlist(lapply(got, unique))), 0L)
  id <- word_attr(docx_document(docx), "//w:footerReference", "id")
  type <- word_attr(docx_document(docx), "//w:footerReference", "type")
  # Two of the three sections have a first page: that of the last one went to the start.
  expect_length(id, 8)
  expect_length(unique(id), 3)
  expect_identical(nrow(unique(data.frame(id, type))), 3L)
  # Each kind of footer that is there gets it, and each other kind gets the new one.
  docx <- finished_pages(
    c(footer_default = w_par("Odd"), footer_first = w_par("First")),
    more = "<w:titlePg/>",
    settings = even
  )
  got <- vapply(c("default", "first", "even"), section_parts, "", docx = docx, place = "footer")
  expect_identical(unname(got), c("footer1.xml", "footer2.xml", "footer3.xml"))
  for (type in c("default", "first", "even")) {
    expect_identical(page_fields(docx, type), 1L, info = paste("text", type))
  }
  # Both can be switched off, and then no page has them.
  docx <- finished_pages(more = "<w:titlePg w:val=\"0\"/>", settings = "<w:evenAndOddHeaders w:val=\"false\"/>")
  expect_identical(section_parts(docx, "footer", "first"), NA_character_)
  expect_identical(section_parts(docx, "footer", "even"), NA_character_)
  # With a number on the other pages, the first page stays as it is.
  docx <- finished_pages(c(footer_default = field_paragraph(" PAGE ")), more = "<w:titlePg/>")
  expect_identical(section_parts(docx, "footer", "first"), NA_character_)
})

test_that("a section takes the footer of the section before it, and the numbers run from 1", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  # Only the first section has a footer of its own. The last one has a header.
  docx <- finished_pages(
    c(header_default = w_par("Head"), footer_default = w_par("Text")),
    more = "<w:pgNumType w:fmt=\"decimal\" w:start=\"7\"/>",
    front = two_sections()
  )
  number <- xml2::xml_find_all(docx_document(docx), "//w:pgNumType")
  expect_length(number, 3)
  expect_identical(xml2::xml_attr(number, "start"), rep(NA_character_, 3))
  expect_identical(xml2::xml_attr(number, "fmt"), rep("decimal", 3))
  body <- xml2::read_xml(paste0(
    "<w:body ",
    word_ns,
    " xmlns:r=\"",
    office_types,
    "\"><w:p><w:pPr><w:sectPr><w:footerReference w:type=\"default\" r:id=\"a\"/></w:sectPr></w:pPr></w:p>",
    "<w:sectPr><w:headerReference w:type=\"default\" r:id=\"b\"/></w:sectPr></w:body>"
  ))
  relations <- paste0("<Relationships><Relationship Id=\"a\" Target=\"/word/f.xml\"/><Relationship Id=\"b\" Target=\"h.xml\"/></Relationships>")
  parts <- list(charToRaw(relations), charToRaw("<x/>"), charToRaw("<x/>"))
  names(parts) <- c(word_relations, "word/f.xml", "word/h.xml")
  used <- used_parts(parts, section_nodes(body))
  expect_identical(used$part[used$place == "footer"], c("word/f.xml", "word/f.xml"))
  expect_identical(used$part[used$place == "header"], c(NA, "word/h.xml"))
})

test_that("the form of the numbers and an own first page go to the start of the document without a header or a footer too", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  docx <- finished_pages(more = "<w:pgNumType w:fmt=\"lowerRoman\"/><w:titlePg/>", front = two_sections())
  expect_identical(word_attr(docx_document(docx), "//w:pgNumType", "fmt"), rep("lowerRoman", 3))
  sections <- xml2::xml_find_all(docx_document(docx), "//w:sectPr")
  has_title <- !is.na(xml2::xml_name(xml2::xml_find_first(sections, "w:titlePg")))
  expect_identical(has_title, c(TRUE, FALSE, FALSE))
  expect_identical(page_fields(docx, "first")[1], 1L)
  # In a document of one section, both stay.
  docx <- finished_pages(more = "<w:titlePg/>")
  expect_length(xml2::xml_find_all(docx_document(docx), "//w:titlePg"), 1)
})

test_that("a first page number of a file with a page number stays", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  docx <- finished_pages(c(footer_default = field_paragraph(" PAGE ")), more = "<w:pgNumType w:start=\"7\"/>")
  expect_identical(word_attr(docx_document(docx), "//w:pgNumType", "start"), "7")
})

test_that("a second pass adds nothing", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  for (inside in list(character(0), c(footer_default = w_par("Text")))) {
    docx <- finished_pages(inside, "<w:titlePg/>", "<w:evenAndOddHeaders/>", two_sections())
    first <- all_parts(docx)
    finish_docx(docx, "none.docx")
    second <- all_parts(docx)
    expect_identical(names(second), names(first))
    expect_identical(page_fields(docx), rep(1L, 3))
    expect_identical(second[["word/footer1.xml"]], first[["word/footer1.xml"]])
  }
})

test_that("a document without the prefix r gets one with its footer", {
  body <- xml2::read_xml(paste0("<w:document ", word_ns, "><w:body><w:sectPr/></w:body></w:document>"))
  types <- "<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\"/>"
  parts <- list("[Content_Types].xml" = charToRaw(types))
  got <- or_message(number_pages(parts, xml2::xml_find_first(body, "w:body")))
  again <- xml2::read_xml(as.character(body))
  expect_identical(word_attr(again, "//w:footerReference", "id"), "rId1")
  expect_match(as.character(again), paste0("xmlns:r=\"", office_types), fixed = TRUE)
  expect_true(all(c("word/footer1.xml", word_relations) %in% names(got)))
})

test_that("a checklist has a page number on both ways to Pandoc, and the step on hidden text reads its footer", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- resources_checklist_project()
  docx <- file.path(home, mini_draft, "checklist_mini.docx")
  hidden <- character(0)
  hide <- hide_texts
  local_mocked_bindings(hide_texts = function(parts, ...) {
    hidden <<- names(parts)
    return(hide(parts, ...))
  })
  check <- function(way) {
    unlink(docx)
    hidden <<- character(0)
    make_mini(home, layout = "resources", rendered = TRUE)
    expect_identical(page_fields(docx), 1L, info = way)
    expect_true("word/footer1.xml" %in% hidden, info = paste(way, "hidden"))
  }
  check("rmarkdown")
  skip_without_quarto()
  local_mocked_bindings(
    pandoc_available = function(...) return(FALSE),
    .package = "rmarkdown"
  )
  check("quarto")
})

test_that("with Quarto, the page number of reference.docx in its footer or its header is the only one", {
  skip_without_quarto()
  local_writeit_library()
  folder <- withr::local_tempdir()
  for (place in c("footer", "header")) {
    inside <- stats::setNames(field_paragraph(c(" PA", "GE ")), paste0(place, "_default"))
    paged_docx(file.path(folder, "reference.docx"), inside)
    docx <- render_layout("supplement", folder)
    expect_identical(page_fields(docx), rep(1L, 3), info = place)
    names <- grep("^word/(header|footer)", names(all_parts(docx)), value = TRUE)
    expect_length(names, 1)
  }
  # A text without a number keeps its place, with the number below it, on odd and even pages.
  inside <- c(footer_default = w_par("Odd text"), footer_even = w_par("Even text"))
  paged_docx(file.path(folder, "reference.docx"), inside, "<w:titlePg/>", "<w:evenAndOddHeaders/>")
  docx <- render_layout("supplement", folder)
  expect_identical(page_fields(docx), rep(1L, 3), info = "text")
  expect_identical(page_fields(docx, "even"), rep(1L, 3), info = "even")
  expect_identical(page_fields(docx, "first")[1], 1L, info = "first")
  text <- xml2::xml_text(xml2::read_xml(unz(docx, paste0("word/", section_parts(docx, "footer", "even")[1]))))
  expect_match(text, "^Even text PAGE")
})
