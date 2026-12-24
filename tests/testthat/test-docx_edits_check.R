# check_tracked_edits(): each kind of other change in a file of track_edits() is a fault.

case <- function(env = parent.frame()) {
  body <- paste0(
    w_p(
      run_xml("One "),
      w_change("ins", 2, "B. Bee", run_xml("nice ")),
      w_commented(0, run_xml("two")),
      run_xml(" three.")
    ),
    w_p(run_xml("Other text."))
  )
  folder <- edit_case(body, comments = w_comment(0, "Why?"), env = env)
  run_edits(folder, c(edit_yaml("three", "3"), "- comment: Why\n  reply: So."))
  return(folder)
}

# Changes the first `from` of the part `part` of edited.docx to `to`.
spoil <- function(folder, from, to, part = "word/document.xml") {
  file <- file.path(folder, "edited.docx")
  texts <- docx_texts(file)
  new <- sub(from, to, texts[[part]], perl = TRUE)
  expect_false(identical(new, texts[[part]]))
  texts[[part]] <- new
  write_texts(texts, file)
}

mark <- " w:author=\"A. Author\" w:date=\"2027-01-15T00:00:00Z\">"

test_that("the check passes the file of track_edits(), and says nothing", {
  folder <- case()
  expect_silent(got <- check_edits(folder))
  expect_identical(got, file.path(folder, "edited.docx"))
})

test_that("the check passes another order of attributes, place of a prefix and compression", {
  folder <- case()
  spoil(
    folder,
    "<w:ins (w:id=\"[0-9]+\") (w:author=\"A. Author\")",
    "<w:ins xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\" \\2 \\1"
  )
  expect_silent(check_edits(folder))
  # A prefix with another meaning is another file.
  spoil(folder, "xmlns:r=\"[^\"]*\"", "xmlns:r=\"http://example.org\"")
  expect_error(check_edits(folder), "is not the one that the edits give")
})

# Damages of the text: the message of the check that does not need the code of the writer, or
# "" when only the comparison with the file that the edits give can find it, `from` and `to`.
text_damages <- list(
  c(
    "",
    "<w:r><w:t xml:space=\"preserve\">Other text.</w:t></w:r>",
    paste0(
      "<w:del w:id=\"900\"",
      mark,
      "<w:r><w:delText>Other</w:delText></w:r></w:del>",
      "<w:ins w:id=\"901\"",
      mark,
      "<w:r><w:t>Other</w:t></w:r></w:ins>",
      "<w:r><w:t xml:space=\"preserve\"> text.</w:t></w:r>"
    )
  ),
  c(
    "the new text of the paragraph \"Other text.\" is not",
    "Other text",
    "Another text"
  ),
  c(
    "without the new changes, word/document.xml is not",
    "<w:r><w:t xml:space=\"preserve\">Other",
    "<w:r><w:rPr><w:b/></w:rPr><w:t xml:space=\"preserve\">Other"
  ),
  c(
    "without the new changes, word/document.xml is not",
    "w:author=\"B. Bee\"",
    "w:author=\"C. Cee\""
  ),
  c("is there more than once", "(<w:del w:id=)\"[0-9]+\"", "\\1\"2\""),
  c("", "(<w:ins [^>]*)2027-01-15(?=[^>]*><w:r><w:t[^>]*>3)", "\\12027-01-16"),
  c("another number of paragraphs", "<w:p>", "<w:p/><w:p>")
)

test_that("the check finds each other change", {
  for (one in text_damages) {
    folder <- case()
    spoil(folder, one[2], one[3])
    expect_error(
      check_edits(folder),
      "the part word/document.xml is not the one that the edits give",
      fixed = TRUE,
      info = one[3]
    )
  }
})

test_that("the checks beside it find what they are for without the code of the writer", {
  local_mocked_bindings(package_faults = function(...) return(NULL))
  for (one in text_damages[vapply(
    text_damages,
    function(x) return(nzchar(x[1])),
    NA
  )]) {
    folder <- case()
    expect_silent(check_edits(folder))
    spoil(folder, one[2], one[3])
    expect_error(check_edits(folder), one[1], fixed = TRUE)
  }
  folder <- case()
  spoil(folder, "Why", "Who", "word/comments.xml")
  expect_error(check_edits(folder), "a comment of the coauthor's file changed")
})

test_that("the check finds another reply, a changed comment and a changed part", {
  faults <- list(
    c("So\\.", "No.", "word/comments.xml"),
    c("Why", "Who", "word/comments.xml"),
    c(" w15:paraIdParent=\"[0-9A-F]+\"", "", "word/commentsExtended.xml"),
    c("A. Author", "D. Dee", "word/people.xml"),
    c("w:styleId=\"BodyText\"", "w:styleId=\"BodyTexts\"", "word/styles.xml"),
    c("<Override [^>]*styles.xml[^>]*>", "", "[Content_Types].xml"),
    c("<w:commentRangeEnd w:id=\"(?!0\")[0-9]+\"/>", "", "word/document.xml")
  )
  for (one in faults) {
    folder <- case()
    spoil(folder, one[1], one[2], one[3])
    message <- paste("the part", one[3], "is not the one that the edits give")
    expect_error(check_edits(folder), message, fixed = TRUE)
  }
})

test_that("the check finds a part that is absent or new", {
  folder <- case()
  file <- file.path(folder, "edited.docx")
  texts <- docx_texts(file)
  write_texts(texts[names(texts) != "word/people.xml"], file)
  message <- "does not have the parts that the edits give: word/"
  expect_error(check_edits(folder), paste0(message, "people.xml"))
  write_texts(c(texts, "word/more.xml" = "<a/>"), file)
  expect_error(check_edits(folder), paste0(message, "more.xml"))
})

test_that("the check finds an item that the file lacks", {
  folder <- case()
  cat(
    edit_yaml("Other", "More"),
    file = file.path(folder, "edits.yml"),
    append = TRUE
  )
  expect_error(check_edits(folder), "is not that of the edits")
})

test_that("an edit in an own insertion passes, and another text there does not", {
  folder <- edit_case(w_p(
    run_xml("One "),
    w_change("ins", 5, edit_who$author, run_xml("two three")),
    run_xml(".")
  ))
  run_edits(folder, edit_yaml("three", "3"))
  expect_silent(check_edits(folder))
  spoil(folder, "two", "2")
  expect_error(check_edits(folder), "is not that of the edits")
  run_edits(folder, edit_yaml("three", "3"))
  spoil(
    folder,
    "(<w:t xml:space=\"preserve\">3</w:t></w:r>)",
    paste0(
      "\\1<w:del w:id=\"900\"",
      mark,
      "<w:r><w:delText>x</w:delText></w:r></w:del>"
    )
  )
  expect_error(check_edits(folder), "is not the one that the edits give")
})

test_that("track_edits() writes nothing when the check of its result fails", {
  folder <- edit_case(w_p(run_xml("One.")))
  local_mocked_bindings(edit_faults = function(...) return("a fault."))
  expect_error(
    run_edits(folder, edit_yaml("One", "Two")),
    "wrote nothing, .*a fault"
  )
  expect_false(file.exists(file.path(folder, "edited.docx")))
})
