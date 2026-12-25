# The rule display_text_length under the rule set writeit_2026_12_22. The drafts are invented.

# The status and the detail of display_text_length for a draft with the files `md`, a named
# list of lines, and the lines `yml` below the rule in writeit.yml.
text_length_rows <- function(...) {
  found <- text_length_found(...)
  detail <- gsub("manuscript/built/v001_m01/resources/", "", found$detail)
  return(paste(found$status, sub("\\. Fix: .*$", "", detail)))
}

# The rows of the rule for the same draft.
text_length_found <- function(md, yml = c("table: 8", "figure: 6")) {
  home <- withr::local_tempdir()
  writeLines(
    c(
      "extends: writeit_2026_12_22",
      if (length(yml) > 0) {
        c("rules:", "  display_text_length:", paste0("    ", yml))
      }
    ),
    file.path(home, "writeit.yml")
  )
  for (n in names(md)) {
    file <- file.path("manuscript/built/v001_m01/resources", n)
    write_lines(home, paste0(file, ".md"), md[[n]])
    write_lines(home, paste0(file, ".qmd"), "x")
  }
  found <- checkit::folder_findings(
    home,
    "writeit.yml",
    rules = writeit_rules(),
    sets = system.file("rules", package = "writeit"),
    scope = writeit_scope,
    set_pattern = writeit_set_pattern
  )
  return(found[found$rule == "display_text_length", ])
}

# A table as word_table() writes it, with a caption and a note of more paragraphs.
length_table <- function(caption, note = NULL) {
  return(c(
    "<!-- table caption -->",
    "",
    caption,
    "",
    "<!-- end -->",
    "",
    "| Week | Mean |",
    "|:-----|-----:|",
    "| 1 | 2 |",
    "",
    if (!is.null(note)) {
      c("<!-- table note -->", "", note, "", "<!-- end -->", "")
    }
  ))
}

test_that("the caption and the note of a table count together, and a WARN gives the display, its count and the limit", {
  caption <- "**Table 1.** Naps by week."
  # 5 words, and 3 in two paragraphs of the note.
  good <- length_table(caption, c("Mean", "", "(SD), hours."))
  expect_identical(
    text_length_rows(list(manuscript = good)),
    paste(
      "PASS the longest table: manuscript.md: Table 1 has a text of 8 of 8 words;",
      "no figure has a caption"
    )
  )
  long <- length_table(caption, c("Mean", "", "(SD), in hours."))
  expect_identical(
    text_length_rows(list(manuscript = c(good, long), manuscript_si = long)),
    paste0(
      "WARN ",
      c("manuscript.md", "manuscript_si.md"),
      ": Table 1 has a text of 9 of 8 words"
    )
  )
  checkit::expect_rule_green(
    "display_text_length",
    text_length_found(list(manuscript = good))
  )
  checkit::expect_rule_red(
    "display_text_length",
    text_length_found(list(manuscript = long)),
    level = "warn"
  )
  # A cell of the table and a paragraph below it do not count.
  expect_match(
    text_length_rows(list(
      manuscript = c(good, "A paragraph of the text below it.")
    )),
    "^PASS"
  )
})

test_that("the legend of a figure counts as an image, as an <img>, as a paragraph and in a style for captions", {
  legends <- list(
    c("![Figure 2. The curve of", "the naps.](../fig_2_naps.png)"),
    "<img src=\"../a.png\" style=\"width:50%\" alt=\"Figure 2. The curve of the naps.\" />",
    "**Figure 2.** The curve of the naps.",
    c(
      "<div data-custom-style=\"Image Caption\">",
      "",
      "Figure 2. The curve",
      "",
      "of the naps.",
      "",
      "</div>"
    )
  )
  for (legend in legends) {
    lines <- c(
      "Text.",
      "",
      legend,
      "",
      "Figure 2 shows the naps of all the persons."
    )
    expect_identical(
      text_length_rows(list(manuscript = lines)),
      "WARN manuscript.md: Figure 2 has a text of 7 of 6 words"
    )
    expect_identical(
      text_length_rows(list(manuscript = lines), c("table: 8", "figure: 7")),
      paste(
        "PASS no table has a caption;",
        "the longest figure: manuscript.md: Figure 2 has a text of 7 of 7 words"
      )
    )
  }
})

# The label and the words of each display of the lines `x`, such as "Table 1 5".
length_texts <- function(...) {
  file <- withr::local_tempfile(fileext = ".md")
  writeLines(c(...), file)
  found <- display_texts(file, "a.md")
  return(paste(found$kind, found$label, found$words, sep = "|"))
}

# A table of word_table() without a caption.
length_bare <- function(note = NULL) {
  return(utils::tail(length_table("x", note), -6))
}

test_that("a note counts with its own table, and alone without a caption", {
  caption <- "**Table 1.** Naps by week."
  alone <- "table|a table without a caption|2"
  expect_identical(length_texts(length_bare("Mean hours.")), alone)
  # Not with the table before it, with and without a text between the two.
  expect_identical(
    length_texts(
      length_table(caption),
      "Text.",
      "",
      length_bare("Mean hours.")
    ),
    c("table|Table 1|5", alone)
  )
  expect_identical(
    length_texts(length_table(caption, "Mean."), length_bare("Mean hours.")),
    c("table|Table 1|6", alone)
  )
  expect_identical(
    length_texts(length_table(caption), length_bare("Mean hours.")),
    c("table|Table 1|5", alone)
  )
})

test_that("a caption above word_table() counts with the note, and the caption of a table before it does not", {
  caption <- c("**Table 1.** Naps by week.", "")
  styled <- c(
    "<div data-custom-style=\"Table Caption\">",
    "",
    caption,
    "</div>",
    ""
  )
  for (above in list(caption, styled)) {
    expect_identical(
      length_texts(above, length_bare("Mean hours.")),
      "table|Table 1|7"
    )
  }
  # The tags of a landscape part stand between the two.
  expect_identical(
    length_texts(
      caption,
      "<div class=\"landscape\">",
      "",
      length_bare("Mean hours.")
    ),
    "table|Table 1|7"
  )
  alone <- "table|a table without a caption|2"
  expect_identical(
    length_texts(caption, "Text.", "", length_bare("Mean hours.")),
    c("table|Table 1|5", alone)
  )
  # Between two tables without a caption, the text is the caption of the first one.
  expect_identical(
    length_texts(length_bare(), caption, length_bare("Mean hours.")),
    c("table|Table 1|5", alone)
  )
  expect_identical(
    length_texts(length_bare("Mean."), caption, length_bare("Mean hours.")),
    c("table|a table without a caption|1", "table|Table 1|7")
  )
})

test_that("an image of a table is a table, and its caption takes no note", {
  expect_identical(
    length_texts(
      "![Table 1. The flow.](../tab_1_flow.png)",
      "",
      "![The flow.](../tab_2_flow.png)",
      "",
      length_bare("Mean hours.")
    ),
    c(
      "table|Table 1|4",
      "table|a table without a number|2",
      "table|a table without a caption|2"
    )
  )
})

test_that("a legend without a number, or with Fig. 1. in a style, is a figure, and an empty image is none", {
  styled <- function(text) {
    return(c(
      "<div data-custom-style=\"Image Caption\">",
      "",
      text,
      "",
      "</div>",
      ""
    ))
  }
  figure <- "figure|a figure without a number|3"
  expect_identical(length_texts(styled("The nap curve.")), figure)
  expect_identical(length_texts("![The nap curve.](../a.png)"), figure)
  expect_identical(
    length_texts("<img src=\"../a.png\" alt=\"The nap curve.\" />"),
    figure
  )
  expect_identical(
    length_texts(styled("Fig. 1. The curve.")),
    "figure|Fig. 1|4"
  )
  none <- c(
    "![](../a.png)",
    "",
    "<img src=\"../a.png\" data-fig-alt=\"A hidden text.\" />",
    "",
    "![nap](../a.png) is an image in a text.",
    "",
    "<div class=\"abstract\">The naps of the children.</div>"
  )
  expect_identical(length_texts(none), character(0))
  expect_identical(
    length_texts(
      "<img src=\"../a.png\" data-fig-alt=\"A hidden text.\" alt=\"Figure 1. Naps.\" />"
    ),
    "figure|Figure 1|3"
  )
})

test_that("an open note does not count, and the PASS line names the longest display", {
  open <- c(
    "**Figure 1.** Naps. \\[NOTE: ask the first author about the naps\\]",
    "",
    "**Figure 2.** Naps by week. <span custom-style=\"Note\">NOTE: ask her about it</span>"
  )
  expect_identical(
    text_length_rows(list(manuscript = open)),
    paste(
      "PASS no table has a caption;",
      "the longest figure: manuscript.md: Figure 2 has a text of 5 of 6 words"
    )
  )
})

test_that("the limits are 80 and 100 words, and a limit that is no whole number stops", {
  words <- function(n) return(paste(rep("nap", n), collapse = " "))
  draft <- function(more) {
    return(list(
      manuscript = c(
        length_table(paste("Table 1.", words(78 + more))),
        paste("**Figure 1.**", words(98 + more))
      )
    ))
  }
  expect_match(
    text_length_rows(draft(0), NULL),
    "^PASS .*80 of 80 words;.*100 of 100 words$"
  )
  expect_identical(
    text_length_rows(draft(1), NULL),
    c(
      "WARN manuscript.md: Table 1 has a text of 81 of 80 words",
      "WARN manuscript.md: Figure 1 has a text of 101 of 100 words"
    )
  )
  expect_error_full(
    text_length_rows(draft(0), "figure: many"),
    paste(
      "writeit.yml: rules: display_text_length: figure MUST be a whole number of 1",
      "or more."
    )
  )
  expect_identical(
    text_length_rows(list()),
    "SKIP there is no .md file of the newest draft, so there is no display to check"
  )
})
