# track_edits(): the tracked changes in the XML of a .docx, and each stop.

ours <- function(...) return(paste0(c("del", "ins"), " A. Author: ", c(...)))
bee <- "B. Bee"

test_that("an edit is a deletion and an insertion of the changed words, with author and date", {
  folder <- edit_case(w_p(run_xml("We followed a cohort of 100 adults.")))
  file <- file.path(folder, "coauthor.docx")
  md5 <- tools::md5sum(file)
  out <- run_edits(
    folder,
    edit_yaml("a cohort of 100 adults.", "a cohort of 120 children.")
  )
  expect_identical(listed_changes(out), ours("100 adults", "120 children"))
  expect_match(
    part_string(out),
    "<w:del w:id=\"[0-9]+\" w:author=\"A. Author\" w:date=\"2027-01-15T00:00:00Z\">"
  )
  expect_identical(tools::md5sum(file), md5)
  expect_identical(pandoc_text(out, "reject"), pandoc_text(file, "accept"))
  expect_identical(
    pandoc_text(out, "accept"),
    "We followed a cohort of 120 children."
  )
})

test_that("the change is as small as whole words allow", {
  cases <- list(
    c("a rate of 1.21 (95%", "a rate of 1.23 (95%", "1.21", "1.23"),
    c("long-term use", "short-term use", "long-term", "short-term"),
    # A find that ends inside a word changes the whole word.
    c("long", "short", "long-term", "short-term"),
    c("term use", "life use", "long-term", "long-life"),
    c("the author's", "the authors'", "author's", "authors'")
  )
  text <- "It had a rate of 1.21 (95% CI) for long-term use in the author's data."
  for (case in cases) {
    folder <- edit_case(w_p(run_xml(text)))
    out <- run_edits(folder, edit_yaml(case[1], case[2]))
    expect_identical(
      listed_changes(out),
      ours(case[3], case[4]),
      info = case[1]
    )
  }
})

test_that("an insertion has no deletion, and an empty replace has no insertion", {
  folder <- edit_case(w_p(run_xml("We saw a very large effect.")))
  out <- run_edits(folder, edit_yaml("We saw", "We also saw"))
  expect_identical(listed_changes(out), "ins A. Author: also ")
  out <- run_edits(folder, "- find: 'very '\n  replace: ''")
  expect_identical(listed_changes(out), "del A. Author: very ")
  out <- run_edits(folder, "- find: 'very '\n  replace:")
  expect_identical(listed_changes(out), "del A. Author: very ")
})

test_that("an edit at the start and at the end of a paragraph stands there", {
  folder <- edit_case(paste0(
    w_p(run_xml("Alpha beta.")),
    w_p(run_xml("Gamma."))
  ))
  out <- run_edits(
    folder,
    edit_yaml(c("Alpha", "beta."), c("Then alpha", "beta. New end."))
  )
  expect_identical(
    listed_changes(out),
    c(ours("Alpha", "Then alpha"), "ins A. Author:  New end.")
  )
  expect_identical(
    pandoc_text(out, "accept"),
    c("Then alpha beta. New end.", "", "Gamma.")
  )
  out <- run_edits(folder, edit_yaml("Alpha", "So Alpha"))
  expect_identical(pandoc_text(out, "accept")[1], "So Alpha beta.")
  expect_identical(listed_changes(out), "ins A. Author: So ")
})

test_that("a text over several runs keeps the format of each of its parts", {
  sup <- "<w:vertAlign w:val=\"superscript\"/>"
  body <- w_p(
    run_xml("A "),
    run_xml("bo", "<w:b/>"),
    run_xml("ld", "<w:b/>"),
    run_xml(" area of 10 m", "<w:i/>"),
    run_xml("2", sup),
    run_xml(" here.")
  )
  folder <- edit_case(body)
  out <- run_edits(
    folder,
    edit_yaml(c("bold area", "10 m2 here"), c("bolder area", "10 m3 here"))
  )
  expect_identical(
    listed_changes(out),
    c(ours("bold", "bolder"), ours("m2", "m3"))
  )
  xml <- part_string(out)
  new <- function(x, format) {
    return(paste0(
      "<w:r><w:rPr>",
      format,
      "</w:rPr><w:t xml:space=\"preserve\">",
      x,
      "</w:t></w:r>"
    ))
  }
  expect_match(xml, new("bolder", "<w:b/>"), fixed = TRUE)
  expect_match(
    xml,
    paste0(new("m", "<w:i/>"), new("3", sup), "</w:ins>"),
    fixed = TRUE
  )
  # The new words after a superscript are not in superscript.
  out <- run_edits(folder, edit_yaml("m2", "m2 of skin"))
  expect_match(
    part_string(out),
    "<w:ins [^>]*><w:r><w:rPr><w:i/></w:rPr><w:t xml:space=\"preserve\"> of skin</w:t></w:r></w:ins>"
  )
})

test_that("two edits in one paragraph and in one run are two changes", {
  folder <- edit_case(w_p(run_xml("One two three four five.")))
  out <- run_edits(folder, edit_yaml(c("four", "two"), c("4", "2")))
  expect_identical(listed_changes(out), c(ours("two", "2"), ours("four", "4")))
  expect_identical(pandoc_text(out, "accept"), "One 2 three 4 five.")
})

test_that("an edit in a table cell, in a footnote and in a header works", {
  cell <- function(x) {
    return(paste0("<w:tc><w:tcPr/>", w_p(run_xml(x)), "</w:tc>"))
  }
  table <- paste0(
    "<w:tbl><w:tblPr/><w:tblGrid><w:gridCol/><w:gridCol/></w:tblGrid><w:tr>",
    cell("Age"),
    cell("50 years"),
    "</w:tr></w:tbl>"
  )
  body <- paste0(
    table,
    w_p(run_xml("Text."), "<w:r><w:footnoteReference w:id=\"20\"/></w:r>")
  )
  folder <- edit_case(body, note = run_xml("From the old register."))
  file <- file.path(folder, "coauthor.docx")
  parts <- lapply(docx_texts(file), function(x) return(charToRaw(enc2utf8(x))))
  header <- sub("(.*)", "\\1", footer_root)
  header <- paste0(
    sub("w:ftr", "w:hdr", header),
    w_p(run_xml("Draft one")),
    "</w:hdr>"
  )
  got <- add_word_part(
    parts,
    "word/header%s.xml",
    header,
    paste0(office_types, "/header"),
    "header+xml"
  )
  styles_write_docx(got$parts, file, file.path(folder, "parts"))
  out <- run_edits(
    folder,
    edit_yaml(
      c("50 years", "old register", "Draft one"),
      c("51 years", "new register", "Draft two")
    )
  )
  expect_identical(listed_changes(out), ours("50", "51"))
  expect_match(part_string(out), "<w:tc><w:tcPr/><w:p><w:del ")
  expect_identical(
    listed_changes(out, "word/footnotes.xml"),
    ours("old", "new")
  )
  expect_identical(listed_changes(out, got$part), ours("one", "two"))
  ids <- unlist(lapply(docx_texts(out), function(x) {
    return(regmatches(
      x,
      gregexpr("(?<=<w:(ins|del) w:id=\")[0-9]+", x, perl = TRUE)
    ))
  }))
  expect_length(ids, 6)
  expect_identical(anyDuplicated(ids), 0L)
})

test_that("special characters and non-breaking spaces stay as they are", {
  folder <- edit_case(w_p(run_xml(
    "A &amp; B &lt; 5\u00a0mg, p\u00a0=\u00a00.05 \u2265 \u03b2."
  )))
  out <- run_edits(
    folder,
    edit_yaml("A & B < 5\u00a0mg", "A & C <\u00a06\u00a0mg \\1 \"\u00e5\"")
  )
  expect_identical(
    pandoc_text(out, "accept"),
    "A & C <\u00a06\u00a0mg \\1 \u201c\u00e5\u201d, p\u00a0=\u00a00.05 \u2265 \u03b2." |>
      gsub(pattern = "[\u201c\u201d]", replacement = "\"")
  )
  expect_error(
    run_edits(folder, edit_yaml("p = 0.05", "p = 0.04")),
    "only with other signs, such as a non-breaking space"
  )
})

test_that("a tab and a non-breaking hyphen are elements of Word in the new text too", {
  body <- w_p(
    "<w:r><w:t>one</w:t><w:tab/><w:t>non</w:t><w:noBreakHyphen/><w:t>user</w:t></w:r>"
  )
  folder <- edit_case(body)
  out <- run_edits(
    folder,
    "- find: \"one\\tnon\\u2011user\"\n  replace: \"two\\tnon\\u2011case\""
  )
  expect_match(
    part_string(out),
    "two</w:t><w:tab/><w:t xml:space=\"preserve\">non</w:t><w:noBreakHyphen/><w:t xml:space=\"preserve\">case",
    fixed = TRUE
  )
})

test_that("the values of the file of edits stay text", {
  folder <- edit_case(w_p(run_xml("In 2005 it was 5.10 and yes.")))
  out <- run_edits(
    folder,
    c(
      "- find: 2005",
      "  replace: 2006",
      "- find: 5.10",
      "  replace: 5.20",
      "- find: yes",
      "  replace: no"
    )
  )
  expect_identical(pandoc_text(out, "accept"), "In 2006 it was 5.20 and no.")
})

# Earlier changes ----------------------------------------------------------------

test_that("an edit in an own earlier insertion changes the text there, without a deletion", {
  body <- w_p(
    run_xml("Start "),
    w_change("ins", 5, edit_who$author, run_xml("with old words", "<w:i/>")),
    run_xml(" end.")
  )
  folder <- edit_case(body)
  out <- run_edits(folder, edit_yaml("old words", "new, better words"))
  expect_identical(listed_changes(out), "ins A. Author: with new, better words")
  expect_match(part_string(out), "w:id=\"5\"")
  expect_match(
    part_string(out),
    "<w:r><w:rPr><w:i/></w:rPr><w:t xml:space=\"preserve\">new, better</w:t></w:r>",
    fixed = TRUE
  )
  out <- run_edits(folder, edit_yaml("old words", "old, worn words"))
  expect_identical(listed_changes(out), "ins A. Author: with old, worn words")
  # Without any text, the insertion goes.
  out <- run_edits(folder, edit_yaml("with old words", ""))
  expect_identical(listed_changes(out), character(0))
})

test_that("an edit in the insertion of another person stands inside it, as in Word", {
  body <- w_p(
    run_xml("Start "),
    w_change("ins", 5, bee, run_xml("with some old words")),
    run_xml(" end.")
  )
  folder <- edit_case(body)
  out <- run_edits(folder, edit_yaml(c("some", "words"), c("few", "text")))
  expect_identical(
    listed_changes(out),
    c(
      "ins B. Bee: with ",
      ours("some", "few"),
      "ins B. Bee:  old ",
      ours("words", "text")
    )
  )
  doc <- xml2::read_xml(docx_texts(out)[["word/document.xml"]])
  expect_length(xml2::xml_find_all(doc, "//w:ins/w:del"), 2)
  expect_length(xml2::xml_find_all(doc, "//w:ins/w:ins"), 0)
  expect_length(
    xml2::xml_find_all(doc, "//w:ins[@w:date='2026-05-05T10:00:00Z']"),
    2
  )
  expect_identical(pandoc_text(out, "accept"), "Start with few old text end.")
  expect_identical(pandoc_text(out, "reject"), "Start end.")
})

test_that("an edit in deleted text stops, and one around it leaves it alone", {
  body <- w_p(
    run_xml("Start "),
    w_change("del", 5, bee, run_xml("gone ")),
    run_xml("end.")
  )
  folder <- edit_case(body)
  expect_error(
    run_edits(folder, edit_yaml("gone", "away")),
    "is in a tracked deletion"
  )
  expect_error(
    run_edits(folder, edit_yaml("Start gone end", "Stop")),
    "is in a tracked deletion"
  )
  out <- run_edits(folder, edit_yaml("Start end", "Stop now"))
  expect_identical(
    listed_changes(out),
    c("del A. Author: Start ", "del B. Bee: gone ", ours("end", "Stop now"))
  )
})

test_that("a deletion goes around the marks and the deletions between its runs", {
  body <- w_p(
    run_xml("One "),
    run_xml("two "),
    "<w:bookmarkStart w:id=\"70\" w:name=\"m\"/>",
    run_xml("three "),
    w_change("del", 5, bee, run_xml("gone ")),
    run_xml("four "),
    "<w:bookmarkEnd w:id=\"70\"/>",
    run_xml("five.")
  )
  folder <- edit_case(body)
  out <- run_edits(folder, edit_yaml("One two three four five", "1"))
  expect_identical(
    listed_changes(out),
    c(
      "del A. Author: One two ",
      "del A. Author: three ",
      "del B. Bee: gone ",
      "del A. Author: four ",
      ours("five", "1")
    )
  )
})

test_that("a run with a tracked change of its format splits into two with two ids", {
  format <- paste0(
    "<w:b/><w:rPrChange w:id=\"3\" w:author=\"B. Bee\" w:date=\"2026-05-05T10:00:00Z\">",
    "<w:rPr/></w:rPrChange>"
  )
  folder <- edit_case(w_p(run_xml("One two three.", format)))
  out <- run_edits(folder, edit_yaml("two", "2"))
  doc <- xml2::read_xml(docx_texts(out)[["word/document.xml"]])
  changes <- xml2::xml_find_all(doc, "//w:rPrChange")
  expect_length(changes, 3)
  expect_identical(anyDuplicated(xml2::xml_attr(changes, "id")), 0L)
  expect_length(xml2::xml_find_all(doc, "//w:ins//w:rPrChange"), 0)
  # The same in an own insertion, where the text changes in place.
  own <- w_change("ins", 5, edit_who$author, run_xml("One two three.", format))
  out <- run_edits(edit_case(w_p(own)), edit_yaml("two", "2"))
  expect_identical(accepted(out), "One 2 three.")
})

test_that("a new id is above each id, and a repeated id of the file gets a new one", {
  body <- w_p(
    "<w:bookmarkStart w:id=\"70\" w:name=\"m\"/><w:bookmarkEnd w:id=\"70\"/>",
    run_xml("One "),
    w_change("ins", 5, bee, run_xml("two ")),
    w_change("del", 5, bee, run_xml("2 ")),
    run_xml("three.")
  )
  folder <- edit_case(body)
  out <- run_edits(folder, edit_yaml("three", "3"))
  doc <- xml2::read_xml(docx_texts(out)[["word/document.xml"]])
  ids <- xml2::xml_attr(xml2::xml_find_all(doc, "//w:ins | //w:del"), "id")
  expect_identical(ids[1], "5")
  expect_identical(anyDuplicated(ids), 0L)
  expect_true(all(as.numeric(ids[-1]) > 70))
})

# Fields, links and marks ---------------------------------------------------------

field <- paste0(
  "<w:r><w:fldChar w:fldCharType=\"begin\"/></w:r>",
  "<w:r><w:instrText xml:space=\"preserve\"> CITE x </w:instrText></w:r>",
  "<w:r><w:fldChar w:fldCharType=\"separate\"/></w:r>",
  run_xml("[12]"),
  "<w:r><w:fldChar w:fldCharType=\"end\"/></w:r>"
)
closed <- list(
  "a field" = field,
  "a field" = paste0(
    "<w:fldSimple w:instr=\"REF x\">",
    run_xml("[12]"),
    "</w:fldSimple>"
  ),
  "a hyperlink" = paste0(
    "<w:hyperlink w:anchor=\"x\">",
    run_xml("[12]"),
    "</w:hyperlink>"
  ),
  "a content control" = paste0(
    "<w:sdt><w:sdtContent>",
    run_xml("[12]"),
    "</w:sdtContent></w:sdt>"
  )
)

test_that("a change over a field, a link or a content control stops, and one beside it works", {
  for (i in seq_along(closed)) {
    folder <- edit_case(w_p(
      run_xml("As shown "),
      closed[[i]],
      run_xml(" before.")
    ))
    label <- names(closed)[i]
    for (case in list(
      c("[12]", "[13]"),
      c("shown [12] before", "seen earlier"),
      c("[12]", "[1 2]")
    )) {
      expect_error(
        run_edits(folder, edit_yaml(case[1], case[2])),
        paste0("the change is in ", label, " or goes over it"),
        fixed = TRUE,
        info = paste(label, case[1])
      )
    }
    out <- run_edits(
      folder,
      edit_yaml("shown [12] before", "shown [12] earlier")
    )
    expect_identical(listed_changes(out), ours("before", "earlier"))
    out <- run_edits(folder, edit_yaml("[12]", "[12], and"))
    expect_identical(accepted(out), "As shown [12], and before.")
    out <- run_edits(folder, edit_yaml("[12]", "in [12]"))
    expect_identical(accepted(out), "As shown in [12] before.")
  }
})

test_that("new text after a field at the end of a paragraph stands outside it", {
  for (one in closed) {
    folder <- edit_case(w_p(run_xml("As shown "), one))
    out <- run_edits(folder, edit_yaml("[12]", "[12] here"))
    expect_match(
      part_string(out),
      "<w:p>.*<w:ins [^>]*><w:r><w:t [^>]*> here</w:t></w:r></w:ins></w:p>"
    )
    doc <- xml2::read_xml(docx_texts(out)[["word/document.xml"]])
    expect_length(xml2::xml_find_all(doc, "//w:body/w:p/w:ins"), 1)
  }
})

test_that("new text after a field in the insertion of another person splits that one", {
  for (one in closed) {
    body <- w_p(w_change("ins", 5, bee, one, run_xml(" as before.")))
    folder <- edit_case(body)
    out <- run_edits(
      folder,
      edit_yaml(c("[12]", "before"), c("[12], and", "then"))
    )
    expect_identical(accepted(out), "[12], and as then.")
    doc <- xml2::read_xml(docx_texts(out)[["word/document.xml"]])
    expect_length(xml2::xml_find_all(doc, "//w:ins/w:ins"), 0)
    expect_length(xml2::xml_find_all(doc, "//w:ins[@w:author='B. Bee']"), 3)
  }
})

test_that("new text stands between two hyperlinks, and outside them", {
  link <- function(...) {
    return(paste0("<w:hyperlink w:anchor=\"x\">", ..., "</w:hyperlink>"))
  }
  first <- link(run_xml("one"))
  second <- link(run_xml("t"), run_xml("w"), run_xml("o"))
  folder <- edit_case(w_p(first, run_xml(" and "), second, run_xml(".")))
  expect_silent(
    out <- run_edits(folder, edit_yaml("one and two", "one or two"))
  )
  expect_identical(accepted(out), "one or two.")
  p <- read_paragraphs(
    open_docx(out)$docs["word/document.xml"],
    open_docx(out)$looks
  )[[1]]
  paths <- p$leaves$closed[!is.na(p$leaves$closed)]
  expect_identical(match(paths, unique(paths)), c(1L, 2L, 2L, 2L))
})

test_that("a field over two paragraphs is a field in both", {
  part <- function(type) {
    return(paste0("<w:r><w:fldChar w:fldCharType=\"", type, "\"/></w:r>"))
  }
  body <- paste0(
    w_p(
      part("begin"),
      "<w:r><w:instrText>BIB</w:instrText></w:r>",
      part("separate"),
      run_xml("First.")
    ),
    w_p(run_xml("Second."), part("end"), run_xml(" After."))
  )
  folder <- edit_case(body)
  expect_error(run_edits(folder, edit_yaml("Second", "2nd")), "is in a field")
  out <- run_edits(folder, edit_yaml("After", "Then"))
  expect_identical(listed_changes(out), ours("After", "Then"))
})

test_that("a change over a footnote mark stops, and a new sentence goes after it", {
  mark <- "<w:r><w:footnoteReference w:id=\"20\"/></w:r>"
  folder <- edit_case(
    w_p(run_xml("One risk."), mark, run_xml(" Two.")),
    note = run_xml("N.")
  )
  expect_error(
    run_edits(folder, edit_yaml("risk. Two", "harm")),
    "is in a footnote mark"
  )
  out <- run_edits(folder, edit_yaml("risk. Two", "harm. Two"))
  expect_identical(listed_changes(out), ours("risk", "harm"))
  out <- run_edits(folder, edit_yaml("risk.", "risk. New."))
  expect_match(
    part_string(out),
    "w:footnoteReference w:id=\"20\"/></w:r><w:ins "
  )
})

test_that("a picture and moved text stop", {
  moved <- w_change("moveTo", 8, bee, run_xml("moved"))
  folder <- edit_case(w_p(
    run_xml("Some "),
    moved,
    "<w:r><w:sym w:font=\"Symbol\" w:char=\"F062\"/></w:r>",
    run_xml(" text.")
  ))
  expect_error(
    run_edits(folder, edit_yaml("moved", "new")),
    "is in text that a person moved"
  )
  expect_error(
    run_edits(folder, edit_yaml("Some moved text", "No")),
    "is in text that a person moved"
  )
  folder <- edit_case(w_p(
    run_xml("Some "),
    "<w:r><w:sym w:font=\"Symbol\" w:char=\"F062\"/></w:r>",
    run_xml("text.")
  ))
  expect_error(
    run_edits(folder, edit_yaml("Some text", "No")),
    "is in a picture, an equation or a symbol"
  )
})

test_that("a text box stops, and its second form does not count", {
  box <- paste0("<w:txbxContent>", w_p(run_xml("Boxed")), "</w:txbxContent>")
  body <- w_p(
    "<w:r><mc:AlternateContent xmlns:mc=\"",
    compatibility,
    "\"><mc:Choice Requires=\"wps\">",
    box,
    "</mc:Choice><mc:Fallback>",
    box,
    "</mc:Fallback></mc:AlternateContent></w:r>",
    run_xml("Around.")
  )
  folder <- edit_case(body)
  expect_error(
    run_edits(folder, edit_yaml("Boxed", "Open")),
    "is in a text box"
  )
  out <- run_edits(folder, edit_yaml("Around", "Beside"))
  expect_identical(listed_changes(out), ours("Around", "Beside"))
})

# Stops --------------------------------------------------------------------------

test_that("a find that is absent, repeated or over two paragraphs stops with the item", {
  folder <- edit_case(paste0(
    w_p(run_xml("One one-off one.")),
    w_p(run_xml("Two."))
  ))
  stops <- function(find, message) {
    expect_error(
      run_edits(folder, edit_yaml(c("Two", find), c("2", "x"))),
      message,
      fixed = TRUE
    )
    expect_false(file.exists(file.path(folder, "edited.docx")))
  }
  stops("three", "Item 2 (find \"three\"): the text is not in the document.")
  stops("one", "Item 2 (find \"one\"): the text is there 2 times.")
  stops("one.Two", "goes over more than one paragraph")
  message <- tryCatch(
    run_edits(folder, edit_yaml(c("three", "one"), "x")),
    error = conditionMessage
  )
  expect_match(message, "Item 1 .*Item 2 ")
  expect_match(message, "Nothing was written")
})

test_that("a find that overlaps itself is there twice", {
  folder <- edit_case(w_p(run_xml("1 0 1 0 1")))
  expect_error(run_edits(folder, edit_yaml("1 0 1", "x")), "there 2 times")
})

test_that("two items with shared text or one place stop", {
  folder <- edit_case(w_p(run_xml("One two three four.")))
  shared <- "Item 2 .*it shares text or the place of its change with item 1"
  expect_error(
    run_edits(
      folder,
      edit_yaml(c("One two", "two three"), c("1 two", "two 3"))
    ),
    shared
  )
  expect_error(
    run_edits(folder, edit_yaml(c("two ", "three"), c("two x ", "y three"))),
    shared
  )
  expect_error(
    run_edits(folder, edit_yaml(c("thr", "ee"), c("x", "y"))),
    shared
  )
})

test_that("`out` must be a new file, and the author and the date have no default", {
  folder <- edit_case(w_p(run_xml("One.")))
  file <- file.path(folder, "coauthor.docx")
  yaml <- file.path(folder, "edits.yml")
  writeLines(edit_yaml("One", "Two"), yaml)
  out <- file.path(folder, "new", "out.docx")
  md5 <- tools::md5sum(file)
  expect_error(track_edits(file, yaml, file, "A", "2027-01-15"), "It is `docx`")
  expect_identical(tools::md5sum(file), md5)
  file.create(file.path(folder, "there.docx"))
  expect_error(
    track_edits(file, yaml, file.path(folder, "there.docx"), "A", "2027-01-15"),
    "It exists"
  )
  expect_error(track_edits(file, yaml, out, date = "2027-01-15"), "author")
  expect_error(track_edits(file, yaml, out, author = "A"), "date")
  expect_error(
    track_edits(file, yaml, out, " ", "2027-01-15"),
    "`author` must be one name"
  )
  for (date in list("15 January", "2027-02-30", NA, 5, Sys.Date() + 0:1)) {
    expect_error(
      track_edits(file, yaml, out, "A", date),
      "`date` must be a date"
    )
  }
  expect_error(
    track_edits("none.docx", yaml, out, "A", "2027-01-15"),
    "`docx` must be"
  )
  expect_error(
    track_edits(yaml, yaml, out, "A", "2027-01-15"),
    "is no .docx file"
  )
  expect_false(dir.exists(dirname(out)))
  time <- as.POSIXct("2027-01-15 09:30:00", tz = "UTC")
  expect_identical(track_edits(file, yaml, out, "A", time), out)
  expect_match(part_string(out), "w:date=\"2027-01-15T09:30:00Z\"")
  expect_identical(
    edit_author("A", as.Date("2027-01-15"))$date,
    "2027-01-15T00:00:00Z"
  )
})

test_that("a file of edits with another form stops with the item", {
  folder <- edit_case(w_p(run_xml("One.")))
  stops <- function(yaml, message) {
    expect_error(run_edits(folder, yaml), message, fixed = TRUE, info = yaml)
  }
  stops("find: One\nreplace: Two", "must be a list of items")
  stops("- find: One", "Item 1: it must have the keys find and replace")
  stops("- find: One\n  with: Two", "Item 1: it must have the keys")
  stops(
    "- find: One\n  replace: Two\n  reply: No",
    "Item 1: it must have the keys"
  )
  stops("- find: [One, Two]\n  replace: x", "`find` must be one text")
  stops("- find: ' '\n  replace: x", "`find` is empty")
  stops("- comment: x\n  reply: ''", "`reply` is empty")
  stops("- find: One\n  replace: One", "`find` and `replace` are the same")
  stops(
    "- find: One\n  replace: |\n    a\n    b",
    "`replace` holds a line break"
  )
  stops(
    "- find: One\n  replace: \"a\\u0002\"",
    "`replace` holds a control character"
  )
  stops("- find: 'One", "is not valid YAML")
})
