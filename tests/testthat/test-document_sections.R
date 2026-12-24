# The rule document_sections under the rule set writeit_2026_12_22. The drafts are invented.

sections_res <- "manuscript/built/v001_m01/resources"
sections_fix <- paste(
  "write, move or shorten the section, or change the list of the document in the",
  "config file"
)

# A project whose draft `folder` holds the files `md` (a named list: stem, lines), each with
# its .qmd that has a title. `yml` holds the lines below `documents:`, and NULL gives no rule.
sections_project <- function(
  md,
  yml = NULL,
  folder = sections_res,
  env = parent.frame()
) {
  home <- withr::local_tempdir(.local_envir = env)
  for (n in names(md)) {
    write_lines(home, file.path(folder, paste0(n, ".md")), md[[n]])
    write_lines(
      home,
      file.path(folder, paste0(n, ".qmd")),
      c("---", "title: Naps", "---")
    )
  }
  sections_config(home, yml)
  return(home)
}

sections_config <- function(home, yml) {
  rule <- if (!is.null(yml)) {
    c("rules:", "  document_sections:", "    documents:", paste0("      ", yml))
  }
  writeLines(
    c("extends: writeit_2026_12_22", rule),
    file.path(home, "writeit.yml")
  )
  return(invisible(home))
}

# The rows of document_sections in `home`, as check_all() gives them.
sections_found <- function(home) {
  found <- checkit::folder_findings(
    home,
    "writeit.yml",
    rules = writeit_rules(),
    sets = system.file("rules", package = "writeit"),
    scope = writeit_scope,
    set_pattern = writeit_set_pattern
  )
  found <- found[found$rule == "document_sections", ]
  rownames(found) <- NULL
  return(found)
}

# The status and the detail of each row, without the fix.
sections_rows <- function(home) {
  found <- sections_found(home)
  detail <- sub(
    paste0(". Fix: ", sections_fix, "."),
    "",
    found$detail,
    fixed = TRUE
  )
  return(paste(found$status, detail))
}

# "nap nap nap", `n` words.
some_words <- function(n) {
  return(paste(rep("nap", n), collapse = " "))
}

# By hand, without the headings: Abstract 3, Keywords 1, Methods 3 + 3 + 4.
naps <- c(
  "# Naps",
  "",
  "# Abstract",
  "",
  "Naps are short.",
  "",
  "# Keywords",
  "",
  "nap",
  "",
  "# Methods",
  "",
  "## Study population",
  "",
  "We asked adults.",
  "",
  "## Ethics",
  "",
  "A board agreed.",
  "",
  "## Statistical analysis",
  "",
  "We fitted a model.",
  "",
  "# References",
  "",
  "<div id=\"refs\">",
  "",
  "1. Doe J. A title.",
  "",
  "</div>"
)
naps_yml <- c(
  "manuscript:",
  "  total: 100",
  "  sections:",
  "    Abstract: {max: 250}",
  "    Methods:",
  "      max: 1000",
  "      sections:",
  "        Study population:",
  "        Statistical analysis: {max: 400}"
)
naps_counts <- paste0(
  "manuscript: Abstract 3 of 250, Methods 10 of 1000, ",
  "Methods > Study population 3, ",
  "Methods > Statistical analysis 4 of 400, total 13 of 100"
)

# Point 1: the file ------------------------------------------------------------------

test_that("the rule reads resources/<name>.md of the newest draft, and the map documents comes from writeit.yml", {
  home <- sections_project(list(manuscript = "# Old"), naps_yml)
  new <- "manuscript/built/v001_m02/resources"
  write_lines(home, file.path(new, "manuscript.md"), naps)
  write_lines(
    home,
    file.path(new, "manuscript.qmd"),
    c("---", "title: Naps", "---")
  )
  # A note without a .qmd is no document, and nor is a file at the top of the draft.
  write_lines(home, file.path(new, "sap.md"), "# Notes")
  write_lines(home, "manuscript/built/v001_m02/manuscript.md", "# Notes")
  sections_config(home, c(naps_yml, "sap: {sections: {Design: }}"))
  found <- sections_found(home)
  checkit::expect_rule_green("document_sections", found)
  expect_identical(
    found$detail,
    paste0(naps_counts, "; no sap in the draft")
  )
  # The path of a finding is the file.
  sections_config(
    home,
    c("manuscript:", "  total: 12", "  sections: {Abstract: , Methods: }")
  )
  found <- sections_found(home)
  checkit::expect_rule_red("document_sections", found)
  expect_identical(found$path, file.path(new, "manuscript.md"))
})

test_that("a document has no short form: without the key documents, writeit.yml stops", {
  home <- sections_project(list(manuscript = naps))
  writeLines(
    c(
      "extends: writeit_2026_12_22",
      "rules:",
      "  document_sections:",
      "    manuscript: {total: 5}"
    ),
    file.path(home, "writeit.yml")
  )
  expect_error(
    sections_found(home),
    "rules: document_sections has no parameter manuscript.",
    fixed = TRUE
  )
})

# Point 2: the sections --------------------------------------------------------------

test_that("a heading matches in any case, with a number in front, with emphasis and with other white space", {
  for (heading in c(
    "STUDY population",
    "3 Study population",
    "2.1 Study population",
    "2.1. Study population",
    "**Study** *population*",
    "Study   population",
    "<span class=\"smallcaps\">Study</span> population {#sec-pop .unnumbered}"
  )) {
    md <- sub("## Study population", paste("##", heading), naps, fixed = TRUE)
    home <- sections_project(list(manuscript = md), naps_yml)
    expect_match(sections_rows(home), "^PASS ", info = heading)
  }
  # The list can have the number and the emphasis too.
  yml <- sub("Study population:", "\"2.1 *study* population\":", naps_yml)
  home <- sections_project(list(manuscript = naps), yml)
  expect_match(sections_rows(home), "^PASS ")
  # A number inside a word is a part of the name.
  expect_identical(
    heading_key(c("30-day mortality", "3) Outcomes", NA)),
    c("30-day mortality", "outcomes", NA)
  )
})

test_that("the first sections are the highest headings without the title, and a subsection is one level below its parent", {
  # The title is at level 1 and the sections are at level 2.
  deep <- c("# Naps", sub("^#", "##", naps[-1]))
  home <- sections_project(list(manuscript = deep), naps_yml)
  expect_identical(sections_rows(home), paste("PASS", naps_counts))
  # The same without a title in the header, because no other heading is at level 1.
  write_lines(home, file.path(sections_res, "manuscript.qmd"), "x")
  expect_identical(sections_rows(home), paste("PASS", naps_counts))
  # A document without a title.
  home <- sections_project(list(manuscript = naps[-(1:2)]), naps_yml)
  write_lines(home, file.path(sections_res, "manuscript.qmd"), "x")
  expect_identical(sections_rows(home), paste("PASS", naps_counts))
  # A named subsection at the level of its parent is not in it.
  md <- sub("## Study population", "# Study population", naps, fixed = TRUE)
  home <- sections_project(list(manuscript = md), naps_yml)
  expect_match(
    sections_rows(home),
    "Methods > Study population 0 words, but the section is missing",
    fixed = TRUE,
    all = FALSE
  )
})

test_that("a section that the list does not name is allowed at each level, and its words count for the section above", {
  home <- sections_project(list(manuscript = naps), naps_yml)
  expect_identical(sections_rows(home), paste("PASS", naps_counts))
  # Without Ethics, Methods has 3 words less.
  md <- naps[-(17:20)]
  home <- sections_project(list(manuscript = md), naps_yml)
  expect_match(sections_rows(home), "Methods 7 of 1000", fixed = TRUE)
})

test_that("a named section that is missing fails, at each level", {
  home <- sections_project(list(manuscript = naps[-(3:6)]), naps_yml)
  expect_identical(
    sections_rows(home),
    paste0(
      "FAIL manuscript: Abstract 0 of 250 words, but the section is missing. ",
      "The counts of manuscript: Methods 10 of 1000, ",
      "Methods > Study population 3, ",
      "Methods > Statistical analysis 4 of 400, total 10 of 100"
    )
  )
  home <- sections_project(list(manuscript = naps[-(21:24)]), naps_yml)
  expect_match(
    sections_rows(home),
    paste(
      "FAIL manuscript: Methods > Statistical analysis 0 of 400 words, but the",
      "section is missing"
    ),
    fixed = TRUE
  )
})

test_that("a named section that is there twice at its level fails, and the same heading at another level does not", {
  home <- sections_project(
    list(manuscript = c(naps[1:24], "# 4 Abstract", "", "More naps.")),
    naps_yml
  )
  expect_match(
    sections_rows(home),
    "FAIL manuscript: Abstract 5 of 250 words, but the section is there 2 times",
    fixed = TRUE
  )
  md <- append(naps, c("### Abstract", "", "Naps."), 23)
  home <- sections_project(list(manuscript = md), naps_yml)
  expect_match(sections_rows(home), "^PASS ")
})

test_that("a named section without text fails, and the text of its subsections counts", {
  # Methods has no text of its own.
  home <- sections_project(list(manuscript = naps), naps_yml)
  expect_match(sections_rows(home), "^PASS ")
  for (body in list(
    character(0),
    "<span data-custom-style=\"Note\">NOTE: write this.</span>",
    c("## Aims", ""),
    c("| a |", "|---|", "| 1 |")
  )) {
    md <- c(naps[1:4], body, naps[6:31])
    home <- sections_project(list(manuscript = md), naps_yml)
    expect_match(
      sections_rows(home),
      "^FAIL manuscript: Abstract 0 of 250 words, but the section has no text"
    )
  }
  # The text of a reference list is the list.
  home <- sections_project(
    list(manuscript = naps),
    c("manuscript:", "  sections:", "    References:")
  )
  expect_identical(sections_rows(home), "PASS manuscript: References 0")
})

test_that("a named section out of the order of the list fails", {
  md <- c(naps[1:2], naps[7:24], naps[3:6], naps[25:31])
  home <- sections_project(list(manuscript = md), naps_yml)
  rows <- sections_rows(home)
  expect_length(rows, 1)
  expect_match(
    rows,
    paste(
      "FAIL manuscript: Methods 10 of 1000 words, but the section stands before",
      "Abstract, not after it"
    ),
    fixed = TRUE
  )
})

test_that("words up to the limit pass and one more fails, for a section, a subsection and the total, and no heading counts", {
  # `n` words and one more, below the title and three headings of the section.
  md <- function(n) {
    return(c(
      "# Naps",
      "",
      "# Methods",
      "",
      "## The model of the naps",
      "",
      some_words(n),
      "",
      "### A heading below it",
      "",
      "nap"
    ))
  }
  for (limit in c(250, 1000)) {
    lists <- list(
      "Methods %s of %s" = c("  sections:", "    Methods: {max: %s}"),
      "Methods > The model of the naps %s of %s" = c(
        "  sections:",
        "    Methods: {sections: {The model of the naps: {max: %s}}}"
      ),
      "total %s of %s" = c("  total: %s", "  sections:", "    Methods:")
    )
    for (count in names(lists)) {
      yml <- c("manuscript:", sub("%s", limit, lists[[count]], fixed = TRUE))
      # The last word stands below the last heading.
      home <- sections_project(list(manuscript = md(limit - 1)), yml)
      rows <- sections_rows(home)
      expect_match(rows, "^PASS ", info = count)
      expect_match(rows, sprintf(count, limit, limit), fixed = TRUE)
      home <- sections_project(list(manuscript = md(limit)), yml)
      expect_match(
        sections_rows(home),
        paste(
          "FAIL manuscript:",
          sprintf(count, limit + 1, limit),
          "words, which is more than the limit"
        ),
        fixed = TRUE,
        info = count
      )
    }
  }
})

test_that("an abstract of exactly 250 words passes max: 250, and one of 251 fails", {
  abstract <- function(n) {
    home <- sections_project(
      list(manuscript = c("# Naps", "", "# Abstract", "", some_words(n))),
      c("manuscript:", "  sections:", "    Abstract: {max: 250}")
    )
    return(sections_rows(home))
  }
  expect_identical(abstract(250), "PASS manuscript: Abstract 250 of 250")
  expect_match(abstract(251), "^FAIL manuscript: Abstract 251 of 250 words")
})

methods_yml <- c("manuscript:", "  sections:", "    Methods: {max: 5}")

# A text with a line that looks like the heading "Results", in a text that does not count.
no_headings <- list(
  "a comment" = c("<!--", "# Results", "-->"),
  "the caption of word_table()" = c(
    "<!-- table caption -->",
    "",
    "# Results",
    "",
    "<!-- end -->"
  ),
  "a block of code" = c("```", "# Results", "```"),
  "a block with the style Note" = c(
    "<div data-custom-style=\"Note\">",
    "",
    "# Results",
    "",
    "</div>"
  ),
  "an open note" = c("\\[NOTE: a", "# Results", "nap\\]"),
  "a table in HTML" = c("<table><tr><td>", "# Results", "</td></tr></table>"),
  "a display formula" = c("$$", "# Results", "$$"),
  "the reference list of Pandoc" = c(
    "<div id=\"refs\">",
    "",
    "# Results",
    "",
    "</div>"
  ),
  "a tracked deletion" = "# <span class=\"deletion\" author=\"A\">Results</span>"
)
for (what in names(no_headings)) {
  test_that(paste("a line that looks like a heading is none in", what), {
    md <- c(
      "# Naps",
      "",
      "# Methods",
      "",
      "We asked.",
      "",
      no_headings[[what]],
      "",
      "More data."
    )
    home <- sections_project(
      list(manuscript = md),
      c(methods_yml, "    Results:")
    )
    # It ends no section, and it is no section.
    expect_identical(
      sections_rows(home),
      c(
        paste(
          "FAIL manuscript: Results 0 words, but the section is missing. The",
          "counts of manuscript: Methods 4 of 5"
        )
      )
    )
  })
}

test_that("a heading with the form of a caption ends a section, and its words do not count", {
  md <- c(
    "# Naps",
    "",
    "# Methods",
    "",
    "We asked.",
    "",
    "# Table S1. Rates",
    "",
    "More data."
  )
  home <- sections_project(
    list(manuscript = md),
    c(methods_yml, "    Table S1. Rates:")
  )
  expect_identical(
    sections_rows(home),
    "PASS manuscript: Methods 2 of 5, Table S1. Rates 2"
  )
})

test_that("the reference list is no text of a section above it", {
  md <- c("# Naps", "", "# Methods", "", "## References", "", "Doe J. A study.")
  home <- sections_project(list(manuscript = md), methods_yml)
  expect_match(
    sections_rows(home),
    "FAIL manuscript: Methods 0 of 5 words, but the section has no text",
    fixed = TRUE
  )
})

# The title of the header, and the first lines that Quarto 1.11 writes for it.
titles <- list(
  "only an open note" = c(
    "\"[NOTE: Choose a title]\"",
    "# \\[NOTE: Choose a title\\]"
  ),
  "only a text in the style Note" = c(
    "'[NOTE: Choose]{custom-style=\"Note\"}'",
    "# <span data-custom-style=\"Note\">NOTE: Choose</span>"
  ),
  "an open note and words" = c(
    "\"[NOTE: Choose] Naps\"",
    "# \\[NOTE: Choose\\] Naps"
  ),
  "only a comment" = c("\"<!-- choose -->\"", ""),
  "only the mark of a footnote" = c("\"^[Only adults.]\"", "# [^1]"),
  "only an image" = c("\"![](a.png)\"", "# ![](a.png)"),
  "the words of a named section" = c("Methods", "# Methods")
)
for (what in names(titles)) {
  test_that(paste("the first section is found below a title with", what), {
    for (level in c("#", "##")) {
      md <- c(
        titles[[what]][2],
        "",
        "",
        paste(level, "Methods"),
        "",
        "We asked.",
        "",
        paste(level, "Results"),
        "",
        "They slept more.",
        "",
        "[^1]: Only adults."
      )
      home <- sections_project(
        list(manuscript = md),
        c("manuscript:", "  sections:", "    Methods:", "    Results:")
      )
      write_lines(
        home,
        file.path(sections_res, "manuscript.qmd"),
        c("---", paste("title:", titles[[what]][1]), "---")
      )
      expect_identical(
        sections_rows(home),
        "PASS manuscript: Methods 2, Results 3",
        info = level
      )
    }
  })
}

test_that("a typed title that the list names is a section", {
  md <- c("# Methods", "", "We asked.", "", "## Data", "", "More data.")
  home <- sections_project(list(manuscript = md), methods_yml)
  write_lines(home, file.path(sections_res, "manuscript.qmd"), "x")
  expect_identical(
    sections_rows(home),
    "PASS manuscript: Methods 4 of 5"
  )
})

test_that("a footnote on a heading does not change the heading, and it is text of the section", {
  md <- c(
    "# Naps",
    "",
    "# Methods[^1]",
    "",
    "We asked.",
    "",
    "[^1]: Only adults."
  )
  home <- sections_project(list(manuscript = md), methods_yml)
  expect_identical(sections_rows(home), "PASS manuscript: Methods 4 of 5")
  # A section with only that footnote.
  home <- sections_project(list(manuscript = md[-(5:6)]), methods_yml)
  expect_identical(sections_rows(home), "PASS manuscript: Methods 2 of 5")
})

test_that("the title of the header is no section, also when the list has the same words", {
  md <- c(
    "# Methods",
    "",
    "A study protocol.",
    "",
    "# Results",
    "",
    "No differences."
  )
  home <- sections_project(
    list(manuscript = md),
    c("manuscript:", "  sections:", "    Methods:", "    Results:")
  )
  qmd <- function(...) {
    return(write_lines(
      home,
      file.path(sections_res, "manuscript.qmd"),
      c("---", ..., "---")
    ))
  }
  missing <- paste(
    "FAIL manuscript: Methods 0 words, but the section is missing. The counts of",
    "manuscript: Results 2"
  )
  # Quarto writes each of these as the first heading.
  qmd("title: Methods # words")
  expect_identical(sections_rows(home), missing)
  qmd("format:", "  gfm:", "    title: Methods")
  expect_identical(sections_rows(home), missing)
  # Quarto writes none of these.
  none <- "PASS manuscript: Methods 3, Results 2"
  for (header in list(
    "author: A. Doe",
    "title: \"\"",
    c("format:", "  gfm: default", "  docx:", "    title: Methods"),
    c("author:", "  - name: A. Doe", "    title: Dr")
  )) {
    qmd(header)
    expect_identical(sections_rows(home), none, info = header[1])
  }
  # A document with only a title has no section.
  qmd("title: Methods")
  write_lines(home, file.path(sections_res, "manuscript.md"), md[1:3])
  expect_match(
    sections_rows(home),
    "Methods 0 words, but the section is missing",
    fixed = TRUE,
    all = FALSE
  )
})

# Point 3: the count -----------------------------------------------------------------

# The counted words of the lines `x` of an .md file, without the reference list.
count_md <- function(x) {
  file <- withr::local_tempfile(fileext = ".md")
  writeLines(enc2utf8(x), file, useBytes = TRUE)
  got <- counted_lines(file)
  expect_length(got$words, length(x))
  return(sum(got$words[!got$ref]))
}

test_that("a token counts as a word when it holds a letter or a digit", {
  expect_identical(count_md("95% CI 0.98 to 1.54"), 5L)
  expect_identical(count_md("*p* \\< 0.001 – a well-known — nap & more"), 6L)
  expect_identical(count_md("å β 12 kg"), 4L)
  expect_identical(count_md(c("- one nap", "", "2.  two", "", "> three")), 4L)
  expect_identical(count_md("kg/m<sup>2</sup> and H<sub>2</sub>O"), 3L)
  expect_identical(
    count_md("a [long nap](https://example.org/a_(b) \"The nap\")."),
    3L
  )
  expect_identical(count_md("the slope $\\beta = 0.5$, and `nap`"), 5L)
})

test_that("an indented line counts in a list and not in a block of code at the start", {
  expect_identical(count_md(c("1.  one", "", "    more naps", "", "end")), 4L)
  expect_identical(count_md(c("    x <- 1", "", "    y", "Two words")), 2L)
  expect_identical(count_md("$5 and \\$6 a [nap]"), 5L)
})

test_that("an address alone on a line is one word, and a line of HTML tags has none", {
  expect_identical(count_md("<https://example.org>"), 1L)
  expect_identical(count_md("<a.doe@example.org>"), 1L)
  expect_identical(
    count_md(c("<div class=\"a b\">", "<br /> <span>", "</span></div>")),
    0L
  )
})

test_that("code in a sentence counts token by token", {
  expect_identical(count_md("We used `glm()`."), 3L)
  expect_identical(count_md("We used `x + y`."), 4L)
})

test_that("a footnote of a text that does not count does not count", {
  expect_identical(
    count_md(c(
      "Two <span data-custom-style=\"Note\">NOTE: naps[^1]</span> words",
      "",
      "\\[NOTE: a [nap](https://example.org)[^2]\\]",
      "",
      "| a[^3] |",
      "|---|",
      "",
      "[^1]: One nap.",
      "",
      "[^2]: Two naps.",
      "",
      "[^3]: Three naps."
    )),
    2L
  )
})

test_that("a heading at each level has no words, and the text below it and a footnote on it have", {
  for (level in 1:6) {
    mark <- strrep("#", level)
    expect_identical(count_md(paste(mark, "2.1 Data on naps {#sec-data}")), 0L)
    expect_identical(count_md(c(paste(mark, "Data"), "Two words")), 2L)
    expect_identical(
      count_md(c(paste0(mark, " Data[^1]"), "", "[^1]: Two words")),
      2L
    )
  }
})

# Each text has the 2 words "Two words" that count, and other text that does not.
not_counted <- list(
  "a table" = c("Two words", "", "| a | b |", "|---|---|", "| c d | 1 |"),
  "a table in HTML" = c(
    "Two words",
    "",
    "<table>",
    "<tr><td>",
    "a b",
    "</td></tr>",
    "</table>"
  ),
  "the caption of a table" = c(
    "**Table 1.** The naps of a week. By age.",
    "",
    "Two words"
  ),
  "the caption of a figure" = c(
    "Figure 2. **The naps.**\\",
    "Each bar is a week.",
    "",
    "Two words"
  ),
  "a caption of Quarto" = c("Figure 1: The naps", "", "Two words"),
  "a caption by its style" = c(
    "<div data-custom-style=\"Image Caption\">",
    "",
    "The naps",
    "",
    "of a week.",
    "",
    "</div>",
    "",
    "Two words"
  ),
  "a table note" = c(
    "<div data-custom-style=\"Table Note\">",
    "",
    "Naps of",
    "",
    "adults.",
    "",
    "</div>",
    "",
    "Two words"
  ),
  "an image" = c("Two ![Figure 1. The", "naps](../fig_1.png)", "words"),
  "an image with a width" = c(
    "<img src=\"a.png\" style=\"width:50%\" alt=\"The naps\" />",
    "",
    "Two words"
  ),
  "a block of code" = c("Two words", "", "``` r", "# naps", "x <- 1", "```"),
  "an indented block of code" = c("Two words", "", "    x <- 1", "    y"),
  "a footnote mark" = c("Two[^1] words [^1]", "", "[^1]: "),
  "a superscript that stands alone" = "Two words <sup>a</sup>",
  "a comment in HTML" = c("Two <!-- a nap", "", "or two --> words"),
  "a comment in Word" = "Two <span class=\"comment-start\" id=\"1\" author=\"A\">a nap</span>words<span class=\"comment-end\" id=\"1\"></span>",
  "a tracked deletion" = "Two <span class=\"deletion\" author=\"A\">short naps</span> words",
  "an author note" = "Two <span data-custom-style=\"Note\">NOTE: a *nap* <span>or</span> two</span> words",
  "an author note over paragraphs" = c(
    "<div data-custom-style=\"Note\">",
    "",
    "One nap.",
    "",
    "Two naps.",
    "",
    "</div>",
    "",
    "Two words"
  ),
  "an author note in brackets" = "Two \\[NOTE: naps\\] words \\[VERIFY\\]",
  "a display formula" = c("Two words", "", "$$", "y = x + 1", "$$"),
  "the reference list" = c(
    "Two words",
    "",
    "# 7 References",
    "",
    "1. Doe J. A title."
  ),
  "the reference list of Pandoc" = c(
    "Two words",
    "",
    "<div id=\"refs\" class=\"references\">",
    "",
    "<div id=\"ref-doe\" class=\"csl-entry\">",
    "",
    "Doe J. A title.",
    "",
    "</div>",
    "",
    "</div>"
  )
)
for (what in names(not_counted)) {
  test_that(paste("the count leaves out", what), {
    expect_identical(count_md(not_counted[[what]]), 2L)
  })
}

test_that("the text of a footnote counts in the section of its mark", {
  md <- c(
    "# Naps",
    "",
    "# Methods",
    "",
    "We asked.[^1]",
    "",
    "# Results",
    "",
    "They slept.",
    "",
    "[^1]: Only adults",
    "",
    "    in one town."
  )
  home <- sections_project(
    list(manuscript = md),
    c("manuscript:", "  sections:", "    Methods:", "    Results:")
  )
  expect_identical(
    sections_rows(home),
    "PASS manuscript: Methods 7, Results 2"
  )
})

test_that("a heading with the word preferences is no reference list", {
  expect_identical(count_md(c("# Patient preferences", "", "Two words")), 2L)
})

test_that("the total is the sum of the named first sections that are there", {
  total <- function(names, md = naps) {
    home <- sections_project(
      list(manuscript = md),
      c("manuscript:", "  total: 100", "  sections:", paste0("    ", names))
    )
    return(sub("^.*, total ", "", sections_rows(home)))
  }
  # A named subsection counts once, in its section.
  methods <- "Methods: {sections: {Study population: }}"
  expect_identical(total(c("Abstract:", methods)), "13 of 100")
  # The keywords count only when they are named.
  expect_identical(total(c("Abstract:", "Keywords:", methods)), "14 of 100")
  # The reference list has no words.
  expect_identical(total(c("Abstract:", "References:")), "3 of 100")
  # The total of a document without the Abstract is that of the Methods.
  expect_identical(total(c("Abstract:", methods), naps[-(3:6)]), "10 of 100")
})

test_that("the caption and the note of word_table() in a render do not count", {
  local_mocked_bindings(
    pandoc_to = function(...) return("commonmark"),
    .package = "knitr"
  )
  lines <- as.character(word_table(
    data.frame(a = "1", b = "2"),
    caption = "The naps",
    note = c("One nap.", "Two naps.")
  ))
  expect_identical(count_md(c(lines, "", "Two words")), 2L)
})

# Point 4: the output ----------------------------------------------------------------

test_that("each fault is one row with the document, the path of headings, the count and the limit", {
  md <- sub("We fitted a model.", some_words(401), naps, fixed = TRUE)
  md <- md[-(3:6)]
  home <- sections_project(
    list(manuscript = md, sap = c("# Plan", "", "# Design", "", "A nap.")),
    c(naps_yml, "sap: {sections: {Design: }}")
  )
  found <- sections_found(home)
  expect_identical(found$status, c("FAIL", "FAIL", "FAIL", "PASS"))
  expect_identical(
    sections_rows(home),
    c(
      paste0(
        "FAIL manuscript: Abstract 0 of 250 words, but the section is missing. ",
        "The counts of manuscript: Methods 407 of 1000, ",
        "Methods > Study population 3, ",
        "Methods > Statistical analysis 401 of 400, total 407 of 100"
      ),
      paste(
        "FAIL manuscript: Methods > Statistical analysis 401 of 400 words,",
        "which is more than the limit"
      ),
      "FAIL manuscript: total 407 of 100 words, which is more than the limit",
      "PASS sap: Design 2"
    )
  )
  expect_match(
    found$detail[2],
    paste0("Fix: ", sections_fix, "."),
    fixed = TRUE
  )
})

# Point 5: SKIP and PASS -------------------------------------------------------------

test_that("without the rule in writeit.yml, or without a document, the rule passes", {
  none <- "PASS no document has a list of sections"
  home <- sections_project(list(manuscript = naps))
  expect_identical(sections_rows(home), none)
  for (yml in list(
    character(0),
    "{}",
    "[]",
    c("manuscript:", "  sections:"),
    c("manuscript:", "  sections: {}"),
    c("manuscript:", "  sections: []")
  )) {
    sections_config(home, yml)
    rows <- tryCatch(sections_rows(home), error = conditionMessage)
    expect_identical(rows, none)
  }
  # Also without a draft.
  expect_identical(sections_rows(sections_project(list())), none)
})

test_that("without a draft, the rule gives SKIP", {
  home <- sections_project(list(), naps_yml)
  expect_identical(
    sections_rows(home),
    "SKIP there is no .md file of the newest draft, so there is no section to check"
  )
})

test_that("a listed document that is not in the draft is no fault", {
  home <- sections_project(
    list(manuscript = naps),
    c("sap:", "  sections:", "    Study design:")
  )
  expect_identical(sections_rows(home), "PASS no sap in the draft")
})

# Point 6: a wrong config ------------------------------------------------------------

test_that("a wrong list of sections stops with the place in writeit.yml", {
  home <- sections_project(list(manuscript = naps))
  stops <- function(yml, message) {
    sections_config(home, yml)
    return(expect_error_full(
      sections_found(home),
      paste0("writeit.yml: rules: document_sections: documents", message)
    ))
  }
  in_methods <- function(...) {
    return(c(
      "manuscript:",
      "  sections:",
      "    Methods:",
      paste0("      ", c(...))
    ))
  }
  # An unknown key.
  stops(
    c("manuscript:", "  max: 5"),
    ": manuscript: the key max is not known. The keys are total and sections."
  )
  stops(
    in_methods("limit: 5"),
    paste(
      ": manuscript: sections: Methods: the key limit is not known. The keys are",
      "max and sections."
    )
  )
  # A limit that is no whole number of 1 or more.
  for (value in c("0", "-1", "1.5", "many", "yes", "[1, 2]", "null")) {
    shown <- if (value == "[1, 2]") "1 2" else value
    stops(
      in_methods("sections:", paste0("  Model: {max: ", value, "}")),
      paste0(
        ": manuscript: sections: Methods: sections: Model: max is ",
        shown,
        ", and it MUST be a whole number of 1 or more."
      )
    )
  }
  stops(
    c("manuscript:", "  total: 0"),
    ": manuscript: total is 0, and it MUST be a whole number of 1 or more."
  )
  # A total without sections has nothing to add up.
  for (yml in list("  total: 5", c("  total: 5", "  sections:"))) {
    stops(
      c("manuscript:", yml),
      paste(
        ": manuscript: total is the sum of the counts of the named sections, so",
        "it needs sections."
      )
    )
  }
  # A heading twice.
  stops(
    c("manuscript:", "  sections:", "    Data:", "    2.1 DATA:"),
    paste(
      ": manuscript: sections: the heading 2.1 DATA is there twice. Capitals, a",
      "number in front and emphasis do not count."
    )
  )
  # A list in place of a map.
  stops(
    "- manuscript",
    " MUST be a map. Its keys are the names of the documents."
  )
  stops(
    c("manuscript:", "  - Methods"),
    ": manuscript MUST be a map. Its keys are total and sections."
  )
  stops(
    c("manuscript:", "  sections: [Methods]"),
    ": manuscript: sections MUST be a map. Its keys are the headings of the sections."
  )
  stops(
    in_methods("- Model"),
    ": manuscript: sections: Methods MUST be a map. Its keys are max and sections."
  )
  stops(
    "manuscript.qmd: {total: 5}",
    paste(
      ": manuscript.qmd MUST be the name of the file without its extension, such",
      "as manuscript."
    )
  )
  # The same heading letter for letter is no valid YAML.
  sections_config(
    home,
    c("manuscript:", "  sections:", "    Data:", "    Data:")
  )
  expect_error(sections_found(home), "Duplicate map key: 'Data'", fixed = TRUE)
})

# Point 7: the rule set --------------------------------------------------------------

test_that("the released rule set has the rule with no document, so a project that names it does not change", {
  set <- yaml::read_yaml(
    system.file("rules", "writeit_2026_12_22.yml", package = "writeit")
  )
  expect_identical(set$document_sections$level, "fail")
  expect_length(set$document_sections$documents, 0)
  home <- sections_project(list(manuscript = "no heading"))
  expect_identical(
    sections_rows(home),
    "PASS no document has a list of sections"
  )
})
