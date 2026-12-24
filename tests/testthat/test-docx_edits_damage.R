# The findings of a review: what track_edits() MUST NOT change, and each damage of a finished
# file that check_tracked_edits() MUST find.

# Runs `yaml` in `folder`, changes the finished file with `damage`, a function of its parts as
# text, and expects the check to stop with `message`.
expect_found <- function(
  folder,
  yaml,
  damage,
  message = "is not the one that the edits give"
) {
  out <- run_edits(folder, yaml)
  expect_silent(check_edits(folder))
  old <- docx_texts(out)
  new <- damage(old)
  expect_false(identical(old, new))
  write_texts(new, out)
  expect_error(check_edits(folder), message, fixed = TRUE)
}

# `texts` with each `from` of the part `part` replaced by `to`. `from` MUST be there.
swap <- function(texts, from, to, part = "word/document.xml", fixed = TRUE) {
  expect_true(grepl(from, texts[[part]], fixed = fixed, perl = !fixed))
  texts[[part]] <- sub(from, to, texts[[part]], fixed = fixed, perl = !fixed)
  return(texts)
}

superscript <- "<w:vertAlign w:val=\"superscript\"/>"
own_mark <- paste0(
  "<w:pPr><w:rPr><w:ins w:id=\"7\" w:author=\"A. Author\" ",
  "w:date=\"2026-05-05T10:00:00Z\"/></w:rPr></w:pPr>"
)

test_that("the tracked mark of a paragraph, a row and a cell stays", {
  own <- w_change("ins", 5, edit_who$author, run_xml("mistke"))
  row <- gsub("w:id=\"7\"", "w:id=\"8\"", own_mark)
  row <- sub("<w:pPr><w:rPr>(.*)</w:rPr></w:pPr>", "<w:trPr>\\1</w:trPr>", row)
  cell <- "<w:tcPr><w:cellIns w:id=\"9\" w:author=\"A. Author\" w:date=\"2026-05-05T10:00:00Z\"/></w:tcPr>"
  table <- paste0(
    "<w:tbl><w:tblPr/><w:tblGrid><w:gridCol/></w:tblGrid><w:tr>",
    row,
    "<w:tc>",
    cell,
    w_p(own_mark, run_xml("A cell.")),
    "</w:tc></w:tr></w:tbl>"
  )
  table <- sub("w:id=\"7\"", "w:id=\"10\"", table)
  folder <- edit_case(paste0(
    w_p(own_mark, run_xml("One word. "), own),
    w_p(run_xml("Two.")),
    table
  ))
  out <- run_edits(
    folder,
    edit_yaml(c("word", "mistke", "cell"), c("term", "", "box"))
  )
  xml <- part_string(out)
  for (id in 7:10) {
    expect_match(xml, paste0(" w:id=\"", id, "\""), fixed = TRUE)
  }
  expect_no_match(xml, " w:id=\"5\"", fixed = TRUE)
})

test_that("a replacement of text in two formats stops, and one item for each format works", {
  body <- w_p(
    run_xml("It is 10 m"),
    run_xml("2", superscript),
    run_xml(" here.")
  )
  folder <- edit_case(body)
  expect_error(
    run_edits(folder, edit_yaml("10 m2 here", "10 cm3 here")),
    "Item 1 (find \"10 m2 here\"): the replaced text has more than one format",
    fixed = TRUE
  )
  out <- run_edits(folder, edit_yaml(c("10 m", "2 here"), c("10 cm", "3 here")))
  expect_identical(accepted(out), "It is 10 cm3 here.")
  new <- xml2::xml_find_all(
    xml2::read_xml(docx_texts(out)[["word/document.xml"]]),
    "//w:ins/w:r[w:rPr/w:vertAlign]"
  )
  expect_identical(xml2::xml_text(new), "3")
  # To delete text in two formats is no question of format.
  out <- run_edits(folder, edit_yaml(" m2", ""))
  expect_identical(accepted(out), "It is 10 here.")
})

test_that("a change that fits two places with other formats stops", {
  body <- w_p(
    run_xml("A "),
    run_xml("very ", "<w:b/>"),
    run_xml("very good m"),
    run_xml("2", superscript),
    run_xml(".")
  )
  folder <- edit_case(body)
  message <- "the change fits two places with different formats"
  expect_error(
    run_edits(folder, edit_yaml("A very very good", "A very good")),
    message
  )
  expect_error(
    run_edits(folder, edit_yaml("good m2", "good m22")),
    "directly beside superscript"
  )
  out <- run_edits(folder, edit_yaml("very good", "good"))
  expect_match(
    part_string(out),
    "<w:del [^>]*><w:r><w:delText [^>]*>very </w:delText></w:r></w:del>"
  )
})

test_that("a word after a superscript stops, because it can belong to it", {
  folder <- edit_case(w_p(
    run_xml("Ten m"),
    run_xml("2", superscript),
    run_xml(" here.")
  ))
  expect_error(run_edits(folder, edit_yaml("2 here", "2a here")), "format")
})

test_that("a language or a proof mark of a run is no format", {
  body <- w_p(
    run_xml("One "),
    run_xml("two ", "<w:lang w:val=\"en-GB\"/>"),
    run_xml("three.", "<w:noProof/>")
  )
  folder <- edit_case(body)
  out <- run_edits(folder, edit_yaml("One two three", "Four five"))
  expect_identical(accepted(out), "Four five.")
})

test_that("new text at the end and at the start of a paragraph in an open field stops", {
  sign <- function(type) {
    return(paste0("<w:r><w:fldChar w:fldCharType=\"", type, "\"/></w:r>"))
  }
  body <- paste0(
    w_p(
      run_xml("Before "),
      sign("begin"),
      "<w:r><w:instrText>BIB</w:instrText></w:r>",
      sign("separate"),
      run_xml("First.")
    ),
    w_p(run_xml("Middle.")),
    w_p(run_xml("Last."), sign("end"))
  )
  folder <- edit_case(body)
  cases <- list(
    c("First.", "First. Additional text."),
    c("Middle.", "Middle. More."),
    c("Middle.", "New Middle."),
    c("Last.", "New Last.")
  )
  for (case in cases) {
    expect_error(
      run_edits(folder, edit_yaml(case[1], case[2])),
      "is in a field",
      info = case[2]
    )
  }
  out <- run_edits(folder, edit_yaml("Last.", "Last. After."))
  expect_match(part_string(out), "fldCharType=\"end\"/></w:r><w:ins ")
})

test_that("a content control around whole paragraphs stops", {
  body <- paste0(
    "<w:sdt><w:sdtContent>",
    w_p(run_xml("Listed work.")),
    "</w:sdtContent></w:sdt>"
  )
  folder <- edit_case(body)
  expect_error(
    run_edits(folder, edit_yaml("work", "book")),
    "is in a content control"
  )
  expect_error(
    run_edits(folder, edit_yaml("work.", "work. More.")),
    "is in a content control"
  )
})

test_that("a change over the border of an own insertion stops, and new text at it is tracked", {
  own <- w_change("ins", 5, edit_who$author, run_xml("with old words"))
  folder <- edit_case(w_p(run_xml("Start "), own, run_xml(" end.")))
  message <- "goes over the border of an earlier insertion of A. Author"
  expect_error(
    run_edits(folder, edit_yaml("Start with old", "Begin by old")),
    message
  )
  expect_error(run_edits(folder, edit_yaml("words end", "text stop")), message)
  out <- run_edits(
    folder,
    edit_yaml(c("Start", "with old"), c("Begin", "by old"))
  )
  expect_identical(accepted(out), "Begin by old words end.")
  out <- run_edits(folder, edit_yaml("old words", "old words here"))
  expect_identical(
    listed_changes(out),
    paste("ins A. Author:", c("with old words", " here"))
  )
})

test_that("the check finds a deletion of the same words at another place", {
  folder <- edit_case(w_p(
    run_xml("It is "),
    run_xml("very ", "<w:b/>"),
    run_xml("very good.")
  ))
  expect_found(folder, edit_yaml("very good", "good"), function(texts) {
    xml <- texts[["word/document.xml"]]
    mark <- regmatches(xml, regexpr("<w:del [^>]*>", xml))
    body <- paste0(
      "<w:body><w:p>",
      run_xml("It is "),
      mark,
      "<w:r><w:rPr><w:b/></w:rPr>",
      "<w:delText xml:space=\"preserve\">very </w:delText></w:r></w:del>",
      run_xml("very good."),
      "</w:p>"
    )
    return(swap(texts, "(?s)<w:body>.*</w:p>", body, fixed = FALSE))
  })
})

test_that("the check finds another format and an object in the new text", {
  folder <- edit_case(w_p(run_xml("We had 100 adults.")))
  yaml <- edit_yaml("100", "120")
  new <- "<w:r><w:t xml:space=\"preserve\">120"
  expect_found(folder, yaml, function(texts) {
    return(swap(
      texts,
      new,
      sub("<w:r>", paste0("<w:r><w:rPr>", superscript, "</w:rPr>"), new)
    ))
  })
  expect_found(folder, yaml, function(texts) {
    return(swap(texts, new, paste0("<w:r><w:drawing/></w:r>", new)))
  })
})

commented_case <- function(env = parent.frame()) {
  body <- paste0(
    w_p(w_commented(0, run_xml("One.")), run_xml(" More.")),
    w_p(run_xml("Other."))
  )
  return(edit_case(body, comments = w_comment(0, "Why?"), env = env))
}
reply_yaml <- "- comment: Why\n  reply: |\n    Thank you.\n\n    We corrected it."

test_that("the check finds a reply that stands at another passage", {
  expect_found(commented_case(), reply_yaml, function(texts) {
    xml <- texts[["word/document.xml"]]
    marks <- "<w:comment(RangeStart|RangeEnd) w:id=\"(?!0\")[0-9]+\"/>|<w:r><w:commentReference w:id=\"(?!0\")[0-9]+\"/></w:r>"
    found <- regmatches(xml, gregexpr(marks, xml, perl = TRUE))[[1]]
    expect_length(found, 3)
    texts[["word/document.xml"]] <- gsub(marks, "", xml, perl = TRUE)
    other <- run_xml("Other.")
    return(swap(texts, other, paste0(found[1], other, found[2], found[3])))
  })
})

test_that("the check finds a durable id that is there twice", {
  damage <- function(texts) {
    part <- "word/commentsIds.xml"
    ids <- regmatches(
      texts[[part]],
      gregexpr("durableId=\"[^\"]*\"", texts[[part]])
    )[[1]]
    return(swap(texts, ids[2], ids[1], part))
  }
  expect_found(commented_case(), reply_yaml, damage)
  expect_found(
    commented_case(),
    reply_yaml,
    damage,
    "a durable id of a comment is there more than once"
  )
})

test_that("a reply keeps its paragraphs and its empty lines, and the check finds a lost one", {
  folder <- commented_case()
  out <- run_edits(folder, reply_yaml)
  reply <- xml2::xml_find_all(
    xml2::read_xml(docx_texts(out)[["word/comments.xml"]]),
    "/*/w:comment[2]/w:p"
  )
  expect_identical(
    xml2::xml_text(reply),
    c("Thank you.", "", "We corrected it.")
  )
  expect_found(folder, reply_yaml, function(texts) {
    return(swap(texts, "<w:p/>", "", "word/comments.xml"))
  })
})

test_that("a change inside a word with a superscript stops where its place or format is not clear", {
  folder <- edit_case(w_p(
    run_xml("1", superscript),
    run_xml(" Unit of x1"),
    run_xml("1", superscript),
    run_xml(" here.")
  ))
  expect_error(
    run_edits(folder, edit_yaml("1 Unit", "A1 Unit")),
    "directly beside superscript"
  )
  expect_error(
    run_edits(folder, edit_yaml("x11 here", "x1 here")),
    "fits two places"
  )
  out <- run_edits(folder, edit_yaml("x11 here", "x11, here"))
  expect_match(
    part_string(out),
    "<w:ins [^>]*><w:r><w:t [^>]*>,</w:t></w:r></w:ins>"
  )
})

test_that("a letter or a number beside superscript or subscript stops on each side", {
  for (value in c("superscript", "subscript")) {
    script <- paste0("<w:vertAlign w:val=\"", value, "\"/>")
    folder <- edit_case(w_p(
      run_xml("It is 10"),
      run_xml("2", script),
      run_xml(" here.")
    ))
    for (case in list(
      c("102", "1012"),
      c("10", "101"),
      c("102", "102a"),
      c("2 here", "2a here")
    )) {
      expect_error(
        run_edits(folder, edit_yaml(case[1], case[2])),
        "directly beside superscript or subscript",
        info = paste(value, case[2])
      )
    }
    # Another sign is clear, and so is a replacement of text in one format.
    out <- run_edits(folder, edit_yaml("102", "10,2"))
    expect_match(
      part_string(out),
      "<w:ins [^>]*><w:r><w:t [^>]*>10,</w:t></w:r><w:r><w:rPr>"
    )
    out <- run_edits(folder, edit_yaml("is 10", "is 35"))
    expect_match(
      part_string(out),
      "<w:ins [^>]*><w:r><w:t [^>]*>35</w:t></w:r></w:ins>"
    )
  }
})

test_that("two own insertions side by side stay two, with new text between them as a third", {
  first <- w_change("ins", 5, edit_who$author, run_xml("early "))
  second <- w_change("ins", 6, edit_who$author, run_xml("results"))
  later <- sub("2026-05-05", "2026-05-06", second)
  # Another date, and another id only.
  for (other in c(later, second)) {
    folder <- edit_case(w_p(run_xml("The "), first, other, run_xml(" show.")))
    message <- "goes over the border of an earlier insertion of A. Author"
    expect_error(
      run_edits(folder, edit_yaml("early results", "preliminary findings")),
      message
    )
    out <- run_edits(folder, edit_yaml("early results", "early trial results"))
    expect_identical(
      listed_changes(out),
      paste("ins A. Author:", c("early ", "trial ", "results"))
    )
    ids <- xml2::xml_attr(
      xml2::xml_find_all(
        xml2::read_xml(docx_texts(out)[["word/document.xml"]]),
        "//w:ins"
      ),
      "id"
    )
    expect_identical(ids[c(1, 3)], c("5", "6"))
    out <- run_edits(
      folder,
      edit_yaml(c("early", "results"), c("first", "findings"))
    )
    expect_identical(
      listed_changes(out),
      paste("ins A. Author:", c("first ", "findings"))
    )
  }
})

test_that("empty lines at the end of a reply are left out", {
  for (yaml in c(
    "- comment: Why\n  reply: \"One.\\n\\nTwo.\\n\\n\"",
    "- comment: Why\n  reply: |+\n    One.\n\n    Two.\n\n"
  )) {
    out <- run_edits(commented_case(), yaml)
    reply <- xml2::xml_find_all(
      xml2::read_xml(docx_texts(out)[["word/comments.xml"]]),
      "/*/w:comment[2]/w:p"
    )
    expect_identical(xml2::xml_text(reply), c("One.", "", "Two."))
  }
})

# `folder` with the styles `styles` in coauthor.docx.
with_styles <- function(folder, ...) {
  file <- file.path(folder, "coauthor.docx")
  texts <- docx_texts(file)
  texts <- swap(
    texts,
    "</w:styles>",
    paste0(..., "</w:styles>"),
    "word/styles.xml"
  )
  write_texts(texts, file)
  return(folder)
}

w_style <- function(id, format, parent = NULL, type = "character") {
  based <- if (!is.null(parent)) paste0("<w:basedOn w:val=\"", parent, "\"/>")
  return(paste0(
    "<w:style w:type=\"",
    type,
    "\" w:customStyle=\"1\" w:styleId=\"",
    id,
    "\"><w:name w:val=\"",
    id,
    "\"/>",
    based,
    if (nzchar(format)) paste0("<w:rPr>", format, "</w:rPr>"),
    "</w:style>"
  ))
}
ours_of <- function(...) return(paste0(c("del", "ins"), " A. Author: ", c(...)))

styled <- function(id, more = "") {
  return(paste0("<w:rStyle w:val=\"", id, "\"/>", more))
}

test_that("superscript and subscript of a character style count as direct ones", {
  styles <- c(
    w_style("Exponent", superscript),
    w_style("Low", "<w:vertAlign w:val=\"subscript\"/>"),
    # The parent stands after its child, and a style of its own ends the search.
    w_style("Child", "<w:b/>", "Later"),
    w_style("Later", "", "Exponent"),
    w_style("Flat", "<w:vertAlign w:val=\"baseline\"/>", "Exponent"),
    w_style("Round", "", "Trip"),
    w_style("Trip", "", "Round")
  )
  make <- function(format) {
    folder <- edit_case(
      w_p(run_xml("It is 10"), run_xml("2", format), run_xml(" here.")),
      env = parent.frame(2)
    )
    return(with_styles(folder, paste(styles, collapse = "")))
  }
  for (format in c(
    styled("Exponent"),
    styled("Low"),
    styled("Child"),
    styled("Flat", superscript)
  )) {
    folder <- make(format)
    for (case in list(c("102", "1012"), c("2 here", "2a here"))) {
      expect_error(
        run_edits(folder, edit_yaml(case[1], case[2])),
        "directly beside superscript",
        info = format
      )
    }
    # The sign after the script takes the format of plain text.
    out <- run_edits(folder, edit_yaml("2 here", "2, here"))
    expect_match(
      part_string(out),
      "<w:ins [^>]*><w:r><w:t [^>]*>,</w:t></w:r></w:ins>"
    )
  }
  flat <- c(
    styled("Flat"),
    styled("Round"),
    styled("Absent"),
    styled("Exponent", "<w:vertAlign w:val=\"baseline\"/>")
  )
  for (format in flat) {
    out <- run_edits(make(format), edit_yaml("102", "1012"))
    expect_identical(accepted(out), "It is 1012 here.", info = format)
  }
})

test_that("hidden text is no text to find, and new text beside it is not hidden", {
  styles <- paste0(
    w_style("Hidden", "<w:vanish/>"),
    w_style("Under", "", "Hidden"),
    w_style("HiddenText", "<w:vanish/>", type = "paragraph")
  )
  make <- function(format, paragraph = "") {
    body <- w_p(
      paragraph,
      run_xml("One "),
      run_xml("secret ", format),
      run_xml("two.")
    )
    return(with_styles(edit_case(body, env = parent.frame(2)), styles))
  }
  for (format in c("<w:vanish/>", styled("Hidden"), styled("Under"))) {
    folder <- make(format)
    expect_error(
      run_edits(folder, edit_yaml("secret", "open")),
      "the text is not in the document"
    )
    expect_error(
      run_edits(folder, edit_yaml("One two", "Three")),
      "the change is in hidden text or goes over it"
    )
    out <- run_edits(folder, edit_yaml("two", "or two"))
    expect_identical(listed_changes(out), "ins A. Author: or ")
    expect_no_match(part_string(out), "<w:ins [^>]*><w:r><w:rPr>")
  }
})

test_that("a changed word in an own insertion belongs to it, also at the border of the next one", {
  first <- w_change("ins", 5, edit_who$author, run_xml("result"))
  second <- sub(
    "2026-05-05",
    "2026-05-06",
    w_change("ins", 6, edit_who$author, run_xml(" show"))
  )
  folder <- edit_case(w_p(run_xml("The "), first, second, run_xml(" it.")))
  out <- run_edits(folder, edit_yaml("result show", "results show"))
  expect_identical(
    listed_changes(out),
    paste("ins A. Author:", c("results", " show"))
  )
})

# A chain of `length` character styles S1, S2 and so on, each based on the next one. `formats`
# gives the format of some of them, named by number.
style_chain <- function(length, formats) {
  return(paste(
    vapply(
      seq_len(length),
      function(i) {
        format <- if (as.character(i) %in% names(formats)) {
          formats[[as.character(i)]]
        } else {
          ""
        }
        return(w_style(
          paste0("S", i),
          format,
          if (i < length) paste0("S", i + 1)
        ))
      },
      ""
    ),
    collapse = ""
  ))
}

chain_case <- function(length, formats, env = parent.frame()) {
  body <- w_p(
    run_xml("It is 10"),
    run_xml("2", styled("S1")),
    run_xml(" here.")
  )
  return(with_styles(edit_case(body, env = env), style_chain(length, formats)))
}

test_that("a script is found at each place of a chain of 1 to 6 styles", {
  flat <- "<w:vertAlign w:val=\"baseline\"/>"
  for (length in 1:6) {
    for (at in seq_len(length)) {
      folder <- chain_case(length, stats::setNames(list(superscript), at))
      expect_error(
        run_edits(folder, edit_yaml("102", "1012")),
        "directly beside superscript",
        info = paste(length, at)
      )
      if (at > 1) {
        # A nearer style with another value ends the search, at each place too.
        for (near in seq_len(at - 1)) {
          x <- open_docx(file.path(
            chain_case(
              length,
              stats::setNames(list(superscript, flat), c(at, near))
            ),
            "coauthor.docx"
          ))
          expect_identical(
            x$looks$script[["S1"]],
            "baseline",
            info = paste(length, at, near)
          )
        }
      }
    }
  }
})

test_that("a chain of styles in any order, with a branch or a circle, ends", {
  # 1 is based on 4, 4 on 2, 2 on 3. 5 is based on 2. 6 and 7 are a circle, and 8 leads to it.
  parent <- c(4, 3, NA, 2, 2, 7, 6, 6)
  styles <- vapply(
    1:8,
    function(i) {
      return(w_style(
        paste0("S", i),
        "",
        if (!is.na(parent[i])) paste0("S", parent[i])
      ))
    },
    ""
  )
  nodes <- xml2::xml_children(xml2::read_xml(paste0(
    "<w:styles ",
    "xmlns:w=\"",
    word_spaces[1],
    "\"",
    ">",
    paste(styles, collapse = ""),
    "</w:styles>"
  )))
  expect_identical(style_parents(nodes), as.integer(parent))
  own <- c(NA, NA, "c", NA, NA, NA, NA, NA)
  expect_identical(
    unname(inherited(own, nodes)),
    c("c", "c", "c", "c", "c", NA, NA, NA)
  )
  own[7] <- "g"
  expect_identical(unname(inherited(own, nodes)[6:8]), c("g", "g", "g"))
  expect_identical(set_levels(!is.na(own), parent)[1:5], c(1L, 1L, 1L, 1L, 1L))
  expect_gt(min(set_levels(!is.na(own), parent)[6:8]), 0)
})

test_that("a find with a sign that looks like that of the file stops with this reason", {
  body <- w_p(run_xml(
    "At 5\u00a0mg, the long\u2011term \u201cuse\u201d in the author\u2019s data 10\u201320."
  ))
  folder <- edit_case(body)
  message <- "only with other signs, such as a non-breaking space"
  for (find in c("5 mg", "long-term", "\"use\"", "author's")) {
    expect_error(run_edits(folder, edit_yaml(find, "x")), message, info = find)
  }
  # A dash is another sign, and not one that looks alike.
  expect_error(
    run_edits(folder, edit_yaml("10-20", "x")),
    "the text is not in the document"
  )
})

test_that("text that two levels hide stops a find that touches it or could be there too", {
  hide <- "<w:vanish/>"
  # The levels are the run, a style and the paragraph style.
  cases <- list(
    list(styles = list("1" = hide, "2" = hide), run = styled("S1")),
    list(styles = list("1" = hide, "4" = hide), run = styled("S1")),
    list(
      styles = list("3" = hide, "6" = "<w:vanish w:val=\"0\"/>"),
      run = styled("S1")
    ),
    list(styles = list("5" = hide), run = styled("S1", hide)),
    list(
      styles = list("5" = hide),
      run = styled("S1", "<w:vanish w:val=\"0\"/>")
    ),
    list(styles = list("6" = hide), run = styled("S1"), paragraph = TRUE),
    list(styles = list(), run = hide, paragraph = TRUE)
  )
  message <- "Word can show or hide"
  for (case in cases) {
    pPr <- if (isTRUE(case$paragraph)) {
      "<w:pPr><w:pStyle w:val=\"HiddenText\"/></w:pPr>"
    }
    body <- paste0(
      w_p(pPr, run_xml("A risk ", case$run)),
      w_p(
        run_xml("The risk was "),
        run_xml("not ", if (is.null(pPr)) case$run else ""),
        run_xml("very low.")
      )
    )
    folder <- with_styles(
      edit_case(body),
      paste0(
        style_chain(6, case$styles),
        w_style("HiddenText", hide, type = "paragraph")
      )
    )
    # Once only without the uncertain text, and in it only.
    expect_error(run_edits(folder, edit_yaml("risk", "odds")), message)
    expect_error(run_edits(folder, edit_yaml("A risk", "An odds")), message)
    if (is.null(pPr)) {
      expect_error(
        run_edits(folder, edit_yaml("was not very", "was so")),
        message
      )
      expect_error(run_edits(folder, edit_yaml("was very", "was so")), message)
    }
    out <- run_edits(folder, edit_yaml(c("The", "low"), c("This", "high")))
    expect_length(listed_changes(out), 4)
  }
})

test_that("a match that needs one uncertain text and not another is found", {
  leaves <- data.frame(
    text = c("a", "b", "c", "d", "e"),
    kind = c("text", "object", "text", "object", "text"),
    unsure = c(FALSE, TRUE, FALSE, TRUE, FALSE)
  )
  has <- function(find) return(is_unsure_match(find, leaves))
  for (find in c("abce", "acde", "ace", "abcde", "b", "bc", "ac", "de")) {
    expect_true(has(find), info = find)
  }
  for (find in c("a", "c", "e", "ae", "abd", "x")) {
    expect_false(has(find), info = find)
  }
})

test_that("one level hides text at each place of a chain, and a style without a type is one of paragraphs", {
  for (at in 1:6) {
    styles <- style_chain(6, stats::setNames(list("<w:vanish/>"), at))
    folder <- with_styles(
      edit_case(w_p(run_xml("A risk ", styled("S1")), run_xml("of risk."))),
      styles
    )
    out <- run_edits(folder, edit_yaml("risk", "odds"))
    expect_match(
      part_string(out),
      "A risk </w:t></w:r><w:r><w:t [^>]*>of </w:t></w:r><w:del "
    )
  }
  style <- sub(
    " w:type=\"paragraph\"",
    "",
    w_style("HiddenText", "<w:vanish/>", type = "paragraph")
  )
  folder <- with_styles(
    edit_case(w_p(
      "<w:pPr><w:pStyle w:val=\"HiddenText\"/></w:pPr>",
      run_xml("A risk.")
    )),
    style
  )
  expect_error(
    run_edits(folder, edit_yaml("risk", "odds")),
    "the text is not in the document"
  )
})

test_that("a paragraph without a style has the default one", {
  folder <- edit_case(paste0(
    w_p(run_xml("A risk.")),
    w_p("<w:pPr><w:pStyle w:val=\"Shown\"/></w:pPr>", run_xml("Of risk."))
  ))
  file <- file.path(folder, "coauthor.docx")
  texts <- docx_texts(file)
  at <- "(<w:style (?=[^>]*w:default=\"1\")(?=[^>]*w:type=\"paragraph\")[^>]*>)"
  texts <- swap(
    texts,
    at,
    "<w:style w:type=\"paragraph\" w:default=\"1\" w:styleId=\"Base\"><w:name w:val=\"Base\"/><w:rPr><w:vanish/></w:rPr></w:style>\\1",
    "word/styles.xml",
    fixed = FALSE
  )
  write_texts(texts, file)
  with_styles(folder, w_style("Shown", "<w:b/>", type = "paragraph"))
  out <- run_edits(folder, edit_yaml("risk", "odds"))
  expect_match(part_string(out), "A risk\\.</w:t>.*<w:del ")
})

test_that("a style without an id is the parent of none", {
  nameless <- sub(
    " w:styleId=\"X\"",
    "",
    w_style("X", superscript),
    fixed = TRUE
  )
  folder <- edit_case(w_p(
    run_xml("It is 10"),
    run_xml("2", styled("Alone")),
    run_xml(" here.")
  ))
  with_styles(folder, nameless, w_style("Alone", "<w:b/>"))
  out <- run_edits(folder, edit_yaml("102", "1012"))
  expect_identical(accepted(out), "It is 1012 here.")
})

test_that("a new id skips a used one near the limit, and two comments with one id stop", {
  high <- "<w:bookmarkStart w:id=\"%s\" w:name=\"b%s\"/><w:bookmarkEnd w:id=\"%s\"/>"
  marks <- paste(
    vapply(
      c("2146483647", "2146483648"),
      function(id) return(sprintf(high, id, id, id)),
      ""
    ),
    collapse = ""
  )
  out <- run_edits(
    edit_case(w_p(marks, run_xml("One two."))),
    edit_yaml("two", "2")
  )
  ids <- xml2::xml_attr(
    xml2::xml_find_all(
      xml2::read_xml(docx_texts(out)[["word/document.xml"]]),
      "//w:ins | //w:del"
    ),
    "id"
  )
  expect_identical(ids, c("2146483649", "2146483650"))
  folder <- edit_case(
    w_p(w_commented(3, run_xml("One")), run_xml(" two.")),
    comments = paste0(w_comment(3, "A"), w_comment(3, "B"))
  )
  expect_error(
    run_edits(folder, edit_yaml("two", "2")),
    "an id of a tracked change or of a comment is there more than once"
  )
})

test_that("a change directly beside uncertain text stops on each side, whatever its format", {
  hide <- "<w:vanish/>"
  shown <- "<w:vanish w:val=\"0\"/>"
  styles <- paste0(
    w_style("Script", paste0(hide, superscript)),
    w_style("Plain", hide)
  )
  message <- "the change stands directly beside text that Word can show or hide"
  make <- function(...) {
    return(with_styles(edit_case(w_p(...), env = parent.frame(2)), styles))
  }
  gone <- w_change("del", 5, "B. Bee", run_xml("gone"))
  hidden <- run_xml("hidden", hide)
  mark <- "<w:r><w:footnoteReference w:id=\"20\"/></w:r>"
  for (id in c("Script", "Plain")) {
    unsure <- run_xml("2", styled(id, shown))
    # Deleted and hidden text and a footnote mark are no shown characters, so the uncertain text
    # is still the next one.
    for (between in c("", gone, hidden, mark, paste0(gone, mark, hidden))) {
      after <- make(run_xml("It is 10"), between, unsure, run_xml(" here now."))
      before <- make(
        run_xml("It is here "),
        unsure,
        between,
        run_xml("10 now.")
      )
      stops <- function(folder, find, replace) {
        expect_error(
          run_edits(folder, edit_yaml(find, replace)),
          message,
          info = paste(id, between, replace)
        )
      }
      # New text, other text and no text.
      for (new in c("101", "35", "")) {
        stops(after, "10", new)
        stops(before, "10", new)
      }
      stops(after, "10", "10,")
      stops(after, "10", "10. New")
      stops(before, "10", ",10")
      # The new sign stands on the other side of the word.
      out <- run_edits(before, edit_yaml("10", "10,"))
      expect_match(
        part_string(out),
        "<w:ins [^>]*><w:r><w:t [^>]*>,</w:t></w:r></w:ins>"
      )
      stops(after, " here", ", here")
      # With a shown word between the two, the change is clear.
      out <- run_edits(after, edit_yaml(c("is", "now"), c("was", "then")))
      expect_length(listed_changes(out), if (grepl("gone", between)) 5 else 4)
      out <- run_edits(before, edit_yaml(c("here", "now"), c("there", "then")))
      expect_length(listed_changes(out), if (grepl("gone", between)) 5 else 4)
    }
  }
})

test_that("uncertain text counts at the border of an insertion, of a field and of a paragraph", {
  unsure <- run_xml("2", styled("Plain", "<w:vanish/>"))
  own <- w_change("ins", 5, edit_who$author, run_xml("own words"))
  link <- paste0(
    "<w:hyperlink w:anchor=\"x\">",
    run_xml("link"),
    unsure,
    "</w:hyperlink>"
  )
  message <- "directly beside text that Word can show or hide"
  cases <- list(
    list(
      w_p(run_xml("One "), own, unsure, run_xml(" end.")),
      "words",
      "words here"
    ),
    list(w_p(run_xml("One "), own, unsure, run_xml(" end.")), "words", "terms"),
    list(w_p(run_xml("One "), link, run_xml(" end.")), " end", ", the end"),
    list(w_p(unsure, run_xml("One end.")), "One", "The one"),
    list(w_p(run_xml("One end."), unsure), "end.", "end. New."),
    list(
      w_p(run_xml("very "), unsure, run_xml("very good.")),
      "very good",
      "good"
    )
  )
  for (case in cases) {
    folder <- with_styles(edit_case(case[[1]]), w_style("Plain", "<w:vanish/>"))
    expect_error(
      run_edits(folder, edit_yaml(case[[2]], case[[3]])),
      message,
      info = case[[3]]
    )
  }
})
