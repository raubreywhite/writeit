# The forms of a .docx that Word allows and Quarto does not write: switches with a value, parts
# with any name, older pictures and lengths with a unit.

ns_w <- "xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\""
on_values <- c("", " w:val=\"1\"", " w:val=\"true\"", " w:val=\"on\"")
off_values <- c(" w:val=\"0\"", " w:val=\"false\"", " w:val=\"off\"")

# Calls `check` with the element `tag` with each value of a switch, and TRUE when it is on.
each_switch <- function(tag, check) {
  for (value in on_values) {
    check(paste0("<w:", tag, value, "/>"), TRUE)
  }
  for (value in off_values) {
    check(paste0("<w:", tag, value, "/>"), FALSE)
  }
}

test_that("switched_on() reads each value of a switch, and an absent element is off", {
  each_switch("vanish", function(element, on) {
    x <- xml2::read_xml(paste0("<w:x ", ns_w, ">", element, "</w:x>"))
    expect_identical(switched_on(xml2::xml_find_first(x, "w:vanish")), on, info = element)
    expect_identical(is_on(x, "w:vanish"), on, info = paste("is_on", element))
    expect_false(is_on(x, "w:b"), info = element)
  })
  x <- xml2::read_xml(paste0("<w:x ", ns_w, "/>"))
  expect_false(switched_on(xml2::xml_find_first(x, "w:vanish")))
})

test_that("visible_text() leaves out a run with w:vanish only when it is on", {
  each_switch("vanish", function(element, on) {
    x <- xml2::read_xml(paste0(
      "<w:p ",
      ns_w,
      "><w:r><w:t>A </w:t></w:r><w:r><w:rPr>",
      element,
      "</w:rPr><w:t>run</w:t></w:r></w:p>"
    ))
    expect_identical(visible_text(x), if (on) "A" else "A run", info = element)
  })
})

test_that("visible_text() reads each sign of Word that is no w:t, and content in w:sdt and mc:Choice once", {
  x <- xml2::read_xml(paste0(
    "<w:p ",
    ns_w,
    " xmlns:mc=\"http://schemas.openxmlformats.org/markup-compatibility/2006\">",
    "<w:pPr><w:tabs><w:tab w:val=\"left\"/></w:tabs></w:pPr>",
    "<w:r><w:t>well</w:t><w:noBreakHyphen/><w:t>being</w:t><w:cr/><w:t>a</w:t><w:ptab/><w:t>b</w:t></w:r>",
    "<w:sdt><w:sdtContent><w:r><w:t> in</w:t></w:r></w:sdtContent></w:sdt>",
    "<w:r><mc:AlternateContent><mc:Choice><w:t> once</w:t></mc:Choice><mc:Fallback><w:t> once</w:t></mc:Fallback></mc:AlternateContent></w:r>",
    "</w:p>"
  ))
  expect_identical(visible_text(x), "well-being a b in once")
})

test_that("a frame of Quarto has no header row also with w:tblHeader that is off", {
  each_switch("tblHeader", function(element, on) {
    x <- xml2::read_xml(paste0(
      "<w:tbl ",
      ns_w,
      "><w:tblPr><w:tblStyle w:val=\"Table\"/></w:tblPr><w:tr><w:trPr>",
      element,
      "</w:trPr></w:tr></w:tbl>"
    ))
    expect_identical(has_frame_form(x), !on, info = element)
  })
})

test_that("the caption of a table gets keepNext, also when it is off there", {
  each_switch("keepNext", function(element, on) {
    x <- xml2::read_xml(paste0(
      "<w:body ",
      ns_w,
      "><w:p><w:pPr><w:pStyle w:val=\"TableCaption\"/>",
      element,
      "</w:pPr><w:r><w:t>Made up.</w:t></w:r></w:p><w:tbl><w:tblPr><w:tblDescription w:val=\"writeit::word_table\"/></w:tblPr></w:tbl></w:body>"
    ))
    arrange_displays(x, xml2::read_xml(no_styles))
    found <- xml2::xml_find_all(x, "//w:keepNext")
    expect_identical(switched_on(found), TRUE, info = element)
  })
})

test_that("a first page of its own goes to the start only when w:titlePg is on", {
  each_switch("titlePg", function(element, on) {
    for (first in c("", "<w:titlePg w:val=\"0\"/>")) {
      x <- xml2::read_xml(paste0(
        "<w:body ",
        ns_w,
        "><w:p><w:pPr><w:sectPr>",
        first,
        "</w:sectPr></w:pPr></w:p><w:sectPr>",
        element,
        "</w:sectPr></w:body>"
      ))
      share_headers(x)
      got <- vapply(section_nodes(x), is_on, NA, "w:titlePg")
      expect_identical(got, c(on, FALSE), info = paste(element, first))
      expect_lte(length(xml2::xml_find_all(x, "//w:titlePg")), 1)
    }
  })
})

test_that("w:titlePg and w:evenAndOddHeaders count with each value that is on, also with settings of another name", {
  for (tag in c("titlePg", "evenAndOddHeaders")) {
    type <- c(titlePg = "first", evenAndOddHeaders = "even")[[tag]]
    each_switch(tag, function(element, on) {
      setting <- if (tag == "titlePg") "" else element
      body <- xml2::read_xml(paste0(
        "<w:body ",
        ns_w,
        "><w:sectPr>",
        if (tag == "titlePg") element,
        "</w:sectPr></w:body>"
      ))
      parts <- list("word/own.xml" = charToRaw(paste0("<w:settings ", ns_w, ">", setting, "</w:settings>")))
      used <- used_parts(with_relations(parts, c("word/own.xml" = "settings")), section_nodes(body))
      expect_identical(type %in% used$type, on, info = element)
    })
  }
})

test_that("relations() reads each form of a target, and the kind from the type", {
  type <- c(office_types, "http://purl.oclc.org/ooxml/officeDocument/relationships")
  x <- paste0(
    "<Relationships><Relationship Target=\"one.xml\" Type=\"",
    type[1],
    "/header\" Id=\"a\"/><Relationship Id=\"b\" Type=\"",
    type[2],
    "/footer\" Target=\"/word/Two.xml\"/><Relationship Id=\"c\" Type=\"",
    type[1],
    "/footer\" Target=\"./own/three.xml\"/><Relationship Id=\"d\" Type=\"",
    type[1],
    "/comments\" Target=\"../four.xml\"/><Relationship Id=\"e\" Type=\"",
    type[1],
    "/hyperlink\" Target=\"https://example.org\" TargetMode=\"External\"/></Relationships>"
  )
  names <- c("word/one.xml", "word/two.xml", "word/own/three.xml", "four.xml", "word/header9.xml")
  got <- relations(charToRaw(x), names)
  expect_identical(got$id, letters[1:5])
  expect_identical(got$kind, c("header", "footer", "footer", "comments", "hyperlink"))
  expect_identical(got$part, c(names[1:4], NA))
  parts <- stats::setNames(rep(list(raw(0)), 5), names)
  parts[[word_relations]] <- charToRaw(x)
  # A part that no relationship names is no header, whatever its name is.
  expect_identical(related_parts(parts, c("header", "footer")), names[1:3])
  expect_identical(related_parts(list(), "header"), character(0))
})

# Each target with the part that it points to, from a part in word/. "" is no part.
targets <- c(
  "f.xml" = "word/f.xml",
  "own/f.xml" = "word/own/f.xml",
  # From the top.
  "/word/f.xml" = "word/f.xml",
  "/f.xml" = "f.xml",
  # The same folder and the one above, anywhere.
  "./f.xml" = "word/f.xml",
  "own/./f.xml" = "word/own/f.xml",
  "././own/././f.xml" = "word/own/f.xml",
  "../f.xml" = "f.xml",
  "own/../f.xml" = "word/f.xml",
  "own/deep/../../f.xml" = "word/f.xml",
  "own/../../word/own/f.xml" = "word/own/f.xml",
  "/word/own/../f.xml" = "word/f.xml",
  "/./word/f.xml" = "word/f.xml",
  # Above the top there is only the top.
  "../../../word/f.xml" = "word/f.xml",
  "/../f.xml" = "f.xml",
  # Two slashes.
  "own//f.xml" = "word/own/f.xml",
  "own//../f.xml" = "word/f.xml",
  "//word///f.xml" = "word/f.xml",
  # Percent codes.
  "my%20part.xml" = "word/my part.xml",
  "%66.xml" = "word/f.xml",
  "own/%2E%2e/f.xml" = "word/f.xml",
  "%C3%A6.xml" = "word/æ.xml",
  "own%2Ff.xml" = "word/own%2Ff.xml",
  "%zz.xml" = "word/%zz.xml",
  "%FF.xml" = "",
  # What stands behind the path.
  "f.xml#top" = "word/f.xml",
  "f.xml?a=b/../c" = "word/f.xml",
  " f.xml " = "word/f.xml",
  # No part.
  "#top" = "",
  "own/" = "",
  "own/f.xml/." = "",
  "own/.." = "",
  ".." = "",
  "https://example.org/f.xml" = "",
  "mailto:a@example.org" = "",
  # A name can start and end with a full stop.
  ".f.xml" = "word/.f.xml",
  "..f.xml" = "word/..f.xml",
  "own/f..xml" = "word/own/f..xml"
)

test_that("resolved_target() gives the part of each form of a target", {
  for (target in names(targets)) {
    wanted <- targets[[target]]
    got <- or_message(resolved_target(target))
    expect_identical(enc2utf8(if (is.na(got)) "" else got), enc2utf8(wanted), info = target)
  }
  # The folder is that of the part with the relationship.
  expect_identical(resolved_target("../f.xml", "word/own"), "word/f.xml")
  expect_identical(resolved_target("f.xml", ""), "f.xml")
  expect_identical(resolved_target(character(0)), character(0))
  expect_identical(resolved_target(NA), NA_character_)
})

test_that("relations() compares names without capitals and with percent codes on both sides, and leaves out the mode External", {
  link <- function(id, target, more = "") {
    return(paste0("<Relationship Id=\"", id, "\" Type=\"", office_types, "/footer\" Target=\"", target, "\"", more, "/>"))
  }
  x <- paste0(
    "<Relationships>",
    link("a", "OWN/../F.xml"),
    link("b", "my%20Part.xml"),
    link("c", "my%20other.xml"),
    link("d", "f.xml", " TargetMode=\"External\""),
    link("e", "f.xml", " TargetMode=\"Internal\""),
    link("f", "gone.xml"),
    link("g", "own/"),
    "</Relationships>"
  )
  names <- c("word/f.xml", "word/my part.xml", "word/my%20other.xml", "%FF")
  got <- relations(charToRaw(x), names)
  expect_identical(got$part, c(names[1:3], NA, names[1], NA, NA))
})

# A .docx `file` with a header h.xml and a footer foot/f.xml, each with a logo and `inside`.
# `target` gives the targets of their relationships.
named_docx <- function(file, inside = "", target = c("h.xml", "foot/f.xml")) {
  logo <- function(tag) {
    return(paste0(
      "<w:",
      tag,
      " ",
      ns_w,
      " xmlns:r=\"",
      office_types,
      "\"><w:p><w:r><w:drawing><inline><docPr name=\"Picture\"/><pic><cNvPr descr=\"/home/me/logo.png\"/>",
      "<blip r:embed=\"rId1\"/></pic></inline></w:drawing></w:r></w:p>",
      inside,
      "</w:",
      tag,
      ">"
    ))
  }
  paged_docx(file, c(header_default = w_par("x"), footer_default = w_par("x")))
  parts <- all_parts(file)
  old <- c("header1.xml", "footer2.xml")
  new <- c("h.xml", "foot/f.xml")
  for (i in 1:2) {
    parts[[paste0("word/", old[i])]] <- NULL
    parts[[paste0("word/", new[i])]] <- charToRaw(logo(c("hdr", "ftr")[i]))
    change <- function(part, to) return(charToRaw(gsub(old[i], to, styles_text(parts[[part]]), fixed = TRUE)))
    parts[[word_relations]] <- change(word_relations, target[i])
    parts[["[Content_Types].xml"]] <- change("[Content_Types].xml", new[i])
  }
  return(styles_write_docx(parts, file, tempfile()))
}

test_that("finish_docx() reads a header and a footer with any name", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  docx <- withr::local_tempfile(fileext = ".docx")
  named_docx(docx)
  finish_docx(docx, "none.docx")
  parts <- all_parts(docx)
  for (name in c("word/h.xml", "word/foot/f.xml")) {
    x <- xml2::read_xml(parts[[name]])
    place <- xml2::xml_find_first(x, "//*[local-name()='cNvPr']")
    expect_identical(xml2::xml_attr(place, "descr"), "logo.png", info = name)
  }
  # The footer that is there gets the number, and no other one comes.
  expect_true(has_page_field(parts[["word/foot/f.xml"]]))
  expect_false("word/footer1.xml" %in% names(parts))
})

test_that("the logo of a header with any name is no image of the draft for image_paths", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  docx <- withr::local_tempfile(fileext = ".docx")
  named_docx(docx)
  expect_identical(nrow(docx_pictures(docx)), 0L)
})

test_that("a picture of the older form w:pict has no path, and its text follows the rule of a figure", {
  picture <- function(more = "") {
    return(xml2::read_xml(paste0(
      "<w:hdr ",
      ns_w,
      " xmlns:v=\"urn:schemas-microsoft-com:vml\" xmlns:o=\"urn:schemas-microsoft-com:office:office\">",
      "<w:p><w:r><w:pict><v:shape id=\"a\"",
      more,
      "><v:imagedata o:title=\"C:\\me\\logo.png\"/></v:shape></w:pict></w:r></w:p>",
      "<w:p><w:r><w:pict><v:shape alt=\"No image\"/></w:pict></w:r></w:p></w:hdr>"
    )))
  }
  read <- function(x) {
    shape <- xml2::xml_find_all(x, "//v:shape")
    return(c(xml2::xml_attr(shape, "alt"), xml2::xml_attr(xml2::xml_find_first(x, "//v:imagedata"), "title")))
  }
  cases <- list(
    list(" alt=\"The logo\"", FALSE, "The logo"),
    list(" alt=\"The logo\"", TRUE, ""),
    list(" alt=\"C:\\me\\logo.png\"", FALSE, "")
  )
  for (case in cases) {
    x <- picture(case[[1]])
    hide_pictures(x, case[[2]])
    expect_identical(read(x), c(case[[3]], "No image", "logo.png"), info = paste(case[[1]], case[[2]]))
  }
})

test_that("a page number in w:sdt, in a text box or in a table counts", {
  field <- "<w:p><w:r><w:fldChar w:fldCharType=\"begin\"/><w:instrText>PAGE</w:instrText><w:fldChar w:fldCharType=\"end\"/></w:r></w:p>"
  cases <- c(
    "<w:sdt><w:sdtContent>%s</w:sdtContent></w:sdt>",
    "<w:p><w:r><mc:AlternateContent><mc:Choice><w:txbxContent>%s</w:txbxContent></mc:Choice></mc:AlternateContent></w:r></w:p>",
    "<w:tbl><w:tr><w:tc>%s</w:tc></w:tr></w:tbl>"
  )
  for (case in cases) {
    x <- paste0("<w:ftr ", ns_w, " xmlns:mc=\"mc\">", sprintf(case, field), "</w:ftr>")
    expect_true(has_page_field(charToRaw(x)), info = case)
  }
})

test_that("a page reads a length with a unit, and a number alone is in twips", {
  page <- function(width) {
    x <- xml2::read_xml(paste0("<w:sectPr ", ns_w, "><w:pgSz w:h=\"15840\" w:w=\"", width, "\"/></w:sectPr>"))
    return(section_page(x, a4_page)$size[["w"]])
  }
  expect_identical(page("12240"), 12240)
  for (width in c("8.5in", "612pt", "21.59cm", "215.9mm", "51pc", "51pi")) {
    expect_identical(page(width), 12240, info = width)
  }
  expect_identical(page("wide"), 11906)
})

test_that("a part with another prefix than w stops, and one of the strict form does not", {
  part <- function(prefix, space) {
    text <- "<P:ftr xmlns:P=\"SPACE\"><P:p><P:fldSimple P:instr=\"PAGE\"/></P:p></P:ftr>"
    return(charToRaw(gsub("P:", paste0(prefix, ":"), sub(":P=", paste0(":", prefix, "="), sub("SPACE", space, text)))))
  }
  or_text <- function(...) return(as.character(or_message(has_page_field(...))))
  for (space in word_spaces) {
    expect_identical(or_text(part("w", space), "word/f.xml"), "TRUE", info = space)
    expect_match(or_text(part("x", space), "word/f.xml"), "The part word/f.xml of reference.docx has another prefix than w", fixed = TRUE)
  }
  file <- withr::local_tempfile(fileext = ".docx")
  body <- paste0("<x:document xmlns:x=\"", word_spaces[1], "\"><x:body><x:sectPr/></x:body></x:document>")
  write_zip(file, "word/document.xml", body)
  got <- suppressWarnings(or_message(reference_page(file)))
  expect_match(paste(unlist(got), collapse = " "), "another prefix than w", fixed = TRUE)
})

# The attribute descr of each docPr of `node`.
alt_descr <- function(node) {
  return(xml2::xml_attr(xml2::xml_find_all(node, "//*[local-name()='docPr']"), "descr"))
}

# Targets of the header and the footer of named_docx() that a comparison of texts misses.
winding <- c("foot/../h.xml", "/word/x/..//FOOT/%66.xml")

test_that("a tracked change in a footer with a winding target gives each figure of the file its caption", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  docx <- withr::local_tempfile(fileext = ".docx")
  figure <- paste0(
    "<w:p><w:r><w:drawing><inline><docPr descr=\"Typed\"/></inline></w:drawing></w:r></w:p>",
    "<w:p><w:pPr><w:pStyle w:val=\"ImageCaption\"/></w:pPr><w:r><w:t>Figure 1. A.</w:t></w:r></w:p>"
  )
  cases <- list(c("", "Typed"), c("<w:p><w:ins><w:r><w:t>new</w:t></w:r></w:ins></w:p>", "Figure 1. A."))
  for (case in cases) {
    named_docx(docx, case[1], winding)
    parts <- all_parts(docx)
    text <- styles_text(parts[["word/document.xml"]])
    parts[["word/document.xml"]] <- charToRaw(sub("<w:body>", paste0("<w:body>", figure), text, fixed = TRUE))
    styles_write_docx(parts, docx, tempfile())
    finish_docx(docx, "none.docx")
    expect_identical(alt_descr(docx_document(docx)), case[2], info = case[2])
    # Both parts lose the path of their logo.
    for (name in c("word/h.xml", "word/foot/f.xml")) {
      text <- styles_text(all_parts(docx)[[name]])
      expect_false(grepl("/home/me", text, fixed = TRUE), info = name)
    }
  }
})

test_that("a page number in a footer with a winding target is not doubled", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  docx <- withr::local_tempfile(fileext = ".docx")
  named_docx(docx, "<w:p><w:fldSimple w:instr=\"PAGE\"/></w:p>", winding)
  finish_docx(docx, "none.docx")
  parts <- all_parts(docx)
  expect_false("word/footer1.xml" %in% names(parts))
  footer <- styles_text(parts[["word/foot/f.xml"]])
  expect_identical(lengths(regmatches(footer, gregexpr("PAGE", footer, fixed = TRUE))), 1L)
})

test_that("image_paths finds the file of an image with a winding target", {
  folder <- withr::local_tempdir()
  write_lines(folder, "word/media/a.png", "image")
  write_lines(folder, "media/b.png", "other")
  link <- function(id, target) return(paste0("<Relationship Id=\"", id, "\" Type=\"x/image\" Target=\"", target, "\"/>"))
  xml <- paste0("<Relationships>", link("a", "x/../media//A.png"), link("b", "/media/b.png"), link("c", "gone.png"), "</Relationships>")
  write_lines(folder, "word/_rels/document.xml.rels", xml)
  got <- part_media(file.path(folder, "word"), "document.xml")
  md5 <- unname(tools::md5sum(file.path(folder, c("word/media/a.png", "media/b.png"))))
  expect_identical(got, c(a = md5[1], b = md5[2], c = NA))
})
