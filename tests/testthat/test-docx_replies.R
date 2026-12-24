# track_edits(): the replies to the comments of a .docx.

xml_of <- function(file, part) {
  return(xml2::read_xml(docx_texts(file)[[part]]))
}

two_comments <- function(env = parent.frame()) {
  return(edit_case(
    w_p(
      w_commented(0, run_xml("One")),
      run_xml(" and "),
      w_commented(1, run_xml("two.")),
      run_xml(" End.")
    ),
    comments = paste0(
      w_comment(0, "Is this right?"),
      w_comment(1, "Is it &amp; so?")
    ),
    env = env
  ))
}

test_that("a reply is in the thread of its comment, with the parts that Word writes", {
  folder <- two_comments()
  old <- docx_texts(file.path(folder, "coauthor.docx"))
  expect_false("word/commentsExtended.xml" %in% names(old))
  out <- run_edits(folder, "- comment: Is it & so\n  reply: 'Yes, it is < 5.'")
  comments <- xml2::xml_find_all(
    xml_of(out, "word/comments.xml"),
    "/*/w:comment"
  )
  expect_length(comments, 3)
  reply <- comments[[3]]
  expect_identical(xml2::xml_attr(reply, "author"), "A. Author")
  expect_identical(xml2::xml_attr(reply, "date"), "2027-01-15T00:00:00Z")
  expect_identical(xml2::xml_attr(reply, "initials"), "AA")
  expect_identical(visible_text(reply), "Yes, it is < 5.")
  para <- xml2::xml_attr(
    xml2::xml_find_first(comments, "w:p[last()]"),
    "paraId"
  )
  expect_identical(is.na(para), c(TRUE, FALSE, FALSE))
  threads <- xml2::xml_children(xml_of(out, "word/commentsExtended.xml"))
  expect_identical(xml2::xml_attr(threads, "paraId"), para[2:3])
  expect_identical(xml2::xml_attr(threads, "paraIdParent"), c(NA, para[2]))
  ids <- xml2::xml_children(xml_of(out, "word/commentsIds.xml"))
  expect_identical(xml2::xml_attr(ids, "paraId"), para[2:3])
  expect_identical(anyDuplicated(xml2::xml_attr(ids, "durableId")), 0L)
  people <- xml2::xml_children(xml_of(out, "word/people.xml"))
  expect_identical(xml2::xml_attr(people, "author"), "A. Author")
  links <- docx_texts(out)[["word/_rels/document.xml.rels"]]
  types <- docx_texts(out)[["[Content_Types].xml"]]
  for (kind in names(reply_parts)) {
    expect_match(links, paste0("relationships/", kind, "\""), fixed = TRUE)
    expect_match(types, paste0("/word/", kind, ".xml\""), fixed = TRUE)
  }
  id <- xml2::xml_attr(reply, "id")
  expect_match(
    part_string(out),
    paste0(
      "<w:commentRangeStart w:id=\"1\"/><w:commentRangeStart w:id=\"",
      id,
      "\"/>",
      ".*<w:commentReference w:id=\"1\"/></w:r><w:commentRangeEnd w:id=\"",
      id,
      "\"/>",
      "<w:r><w:commentReference w:id=\"",
      id,
      "\"/></w:r>"
    )
  )
  expect_length(listed_changes(out), 0)
})

test_that("a reply to a reply goes to the first comment, after the others", {
  folder <- two_comments()
  first <- run_edits(folder, "- comment: Is this\n  reply: First answer")
  file.rename(first, file.path(folder, "coauthor.docx"))
  out <- run_edits(
    folder,
    c(
      "- comment: First answer",
      "  reply: Second answer",
      "- comment: Is this",
      "  reply: Third answer",
      "- comment: Is it",
      "  reply: |",
      "    Line one",
      "    Line two"
    ),
    author = "C. Cee"
  )
  x <- comment_table(open_docx(out))
  expect_identical(
    x$text[3:6],
    c("First answer", "Second answer", "Third answer", "Line one Line two")
  )
  expect_identical(x$parent, c(NA, NA, "0", "0", "0", "1"))
  marks <- xml2::xml_find_all(
    xml_of(out, "word/document.xml"),
    "//w:commentReference"
  )
  expect_identical(xml2::xml_attr(marks, "id"), x$id[c(1, 3, 4, 5, 2, 6)])
  people <- xml2::xml_children(xml_of(out, "word/people.xml"))
  expect_identical(xml2::xml_attr(people, "author"), c("A. Author", "C. Cee"))
})

test_that("a comment that is absent or there twice stops with the item", {
  folder <- two_comments()
  expect_error(
    run_edits(folder, "- comment: What\n  reply: x"),
    "Item 1 (comment \"What\"): no comment of the document has this text",
    fixed = TRUE
  )
  expect_error(
    run_edits(folder, "- comment: Is\n  reply: x"),
    "2 comments have this text"
  )
  expect_false(file.exists(file.path(folder, "edited.docx")))
  folder <- edit_case(w_p(run_xml("One.")))
  expect_error(
    run_edits(folder, "- comment: Is\n  reply: x"),
    "no comment of the document"
  )
  folder <- edit_case(w_p(run_xml("One.")), comments = w_comment(0, "Lost"))
  expect_error(
    run_edits(folder, "- comment: Lost\n  reply: x"),
    "has no place in the text"
  )
})

test_that("the whole text of a comment finds it also when another one starts with it", {
  folder <- edit_case(
    w_p(w_commented(0, run_xml("One")), w_commented(1, run_xml("two."))),
    comments = paste0(w_comment(0, "Yes, all"), w_comment(1, "Yes"))
  )
  out <- run_edits(folder, "- comment: Yes\n  reply: Good")
  expect_identical(comment_table(open_docx(out))$parent, c(NA, NA, "1"))
})

test_that("edits and replies go beside the revisions and the comments of others", {
  body <- paste0(
    w_p(
      w_commented(
        0,
        run_xml("The study "),
        w_change("ins", 0, "B. Bee", run_xml("also "))
      ),
      run_xml("began in July"),
      w_change("del", 1, "B. Bee", run_xml(" or August")),
      run_xml(" 2005.")
    ),
    w_p(run_xml("It ended."))
  )
  folder <- edit_case(body, comments = w_comment(0, "Check the date."))
  out <- run_edits(
    folder,
    c(
      edit_yaml(
        "The study also began in July 2005",
        "The study also began in January 2006"
      ),
      "- comment: Check the date.",
      "  reply: It is January 2006."
    )
  )
  expect_identical(
    listed_changes(out),
    c(
      "ins B. Bee: also ",
      "del A. Author: July",
      "del B. Bee:  or August",
      "del A. Author:  2005",
      "ins A. Author: January 2006"
    )
  )
  x <- open_docx(out)
  expect_identical(anyDuplicated(docx_ids(x)), 0L)
  expect_identical(comment_table(x)$parent, c(NA, "0"))
  expect_match(
    pandoc_text(out, "accept")[1],
    "The study also began in January 2006."
  )
  expect_match(
    pandoc_text(out, "reject")[1],
    "The study began in July or August 2005."
  )
})

test_that("a reply goes to the first comment of a thread of any depth", {
  # Another program than Word can write a reply to a reply to a reply.
  folder <- edit_case(
    w_p(w_commented(0, run_xml("One")), w_commented(1, run_xml(" two"))),
    comments = paste0(w_comment(0, "First"), w_comment(1, "Other"))
  )
  file <- file.path(folder, "coauthor.docx")
  for (text in c("R1", "R2", "R3", "R4")) {
    out <- run_edits(folder, paste0("- comment: First\n  reply: ", text))
    file.rename(out, file)
  }
  para <- comment_table(open_docx(file))$para
  expect_length(para, 6)
  texts <- docx_texts(file)
  part <- "word/commentsExtended.xml"
  for (i in 4:6) {
    from <- paste0("(paraId=\"", para[i], "\" w15:paraIdParent=\")[0-9A-F]+")
    expect_match(texts[[part]], from)
    texts[[part]] <- sub(from, paste0("\\1", para[i - 1]), texts[[part]])
  }
  write_texts(texts, file)
  for (text in c("First", "R1", "R3", "R4")) {
    x <- open_docx(run_edits(
      folder,
      paste0("- comment: ", text, "\n  reply: New")
    ))
    expect_identical(comment_table(x)$parent[7], "0", info = text)
    marks <- xml2::xml_find_all(
      x$docs[["word/document.xml"]],
      "//w:commentReference"
    )
    expect_identical(
      xml2::xml_attr(marks, "id"),
      comment_table(x)$id[c(1, 3:7, 2)],
      info = text
    )
  }
  expect_identical(
    first_of_thread(c(NA, 1, 2, 3, 6, 5, NA)),
    c(1L, 1L, 1L, 1L, 5L, 6L, 7L)
  )
})
