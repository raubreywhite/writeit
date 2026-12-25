# read_caption(), the one reader of the captions of tables and figures, and the three
# places that use it.

captions <- list(
  c(
    "## Supplementary Table 5. Rates {#tbl-rates}",
    "tab_s5",
    "Supplementary Table 5",
    "Rates"
  ),
  c("Table S3. The rates.", "tab_s3", "Table S3", "The rates"),
  c("Figure 2: The gap", "fig_2", "Figure 2", "The gap"),
  c("**Figure 1.** The gap. By week.", "fig_1", "Figure 1", "The gap"),
  c(
    "**Fig. 2 | Nap length by week.**",
    "fig_2",
    "Fig. 2",
    "Nap length by week"
  ),
  c(
    "**Supplementary Table 5.** Rates.",
    "tab_s5",
    "Supplementary Table 5",
    "Rates"
  ),
  c("Supplemental Figure S2. Rates.", "fig_s2", "Figure S2", "Rates"),
  c("## Supplementary Fig. 2. Rate", "fig_s2", "Supplementary Fig. 2", "Rate"),
  c(
    "## Table 1. Rates of 0.5 or more. All",
    "tab_1",
    "Table 1",
    "Rates of 0.5 or more. All"
  ),
  c(
    "Extended Data Figure 4: The gap.",
    "fig_ed4",
    "Extended Data Fig. 4",
    "The gap"
  ),
  c(
    "**Extended Data Table 3 |** Rates.",
    "tab_ed3",
    "Extended Data Table 3",
    "Rates"
  ),
  c("![Figure 1. The gap](../fig_1_a.png)", "fig_1", "Figure 1", "The gap"),
  c(
    "<img src=\"../fig_s1_a.png\" style=\"width:50.0%\" alt=\"Supplementary Fig. 1. The gap\" />",
    "fig_s1",
    "Supplementary Fig. 1",
    "The gap"
  ),
  # Quarto writes the hidden text of fig-alt before the caption.
  c(
    "<img src=\"../a.png\" data-fig-alt=\"Hidden words\" alt=\"Figure 1. The gap\" />",
    "fig_1",
    "Figure 1",
    "The gap"
  )
)
no_captions <- c(
  "Supplementary Table 5.",
  "**Supplementary Table 5.**",
  "**Extended Data Table 3 |**",
  "## Supplementary Table 5. {#tbl-rates}",
  "![Figure 1.](../fig_1_a.png)",
  "Figure 1 shows the gap.",
  "Table 1.5 is no number.",
  "Fig. 1. x",
  "Figure 1 | x"
)

test_that("read_caption() gives the key, the label and the title of each form, and NULL for a label without a title", {
  for (x in captions) {
    got <- read_caption(x[1])
    expect_identical(c(x[1], got$key, got$label, got$title), x)
  }
  for (x in no_captions) {
    expect_null(read_caption(x), info = x)
  }
})

test_that("cross_references(), display_numbering and make_checklists() read the same captions", {
  home <- withr::local_tempdir()
  readers <- function(line) {
    write_lines(home, "a.md", c("# A", "", line))
    found <- xref_titles(
      list(readLines(file.path(home, "a.md"))),
      list(xref_captions(readLines(file.path(home, "a.md"))))
    )
    return(list(
      xref = names(found),
      display = display_manuscript_text(home, "a.md")$captions$key,
      checklist = unlist(
        manuscript_text(file.path(home, "a.md"))$sections$captions
      )
    ))
  }
  for (x in captions) {
    expect_identical(
      readers(x[1]),
      list(xref = x[3], display = x[2], checklist = x[2]),
      info = x[1]
    )
  }
  for (x in no_captions) {
    expect_identical(
      lengths(readers(x)),
      c(xref = 0L, display = 0L, checklist = 0L),
      info = x
    )
  }
})

test_that("braces at the end of a heading are text, unless they hold only Pandoc attributes", {
  file <- withr::local_tempfile(fileext = ".md")
  heading_of <- function(line) {
    writeLines(enc2utf8(line), file, useBytes = TRUE)
    return(md_lines(file)$heading)
  }
  # What Pandoc 3.10 of Quarto keeps as text.
  titles <- c(
    "Results for samples {#1,#2}",
    "Estimates from {survival}",
    "Counts for outcomes {0, 1}",
    paste(
      "Rates",
      c(
        "{#a b}",
        "{#a,b}",
        "{#a/b}",
        "{#ab=c}",
        "{#}",
        "{.5}",
        "{._a}",
        "{.a,b}",
        "{.ab=c}",
        "{5k=a}",
        "{_k=a}",
        "{k = a}",
        "{k=\"a\"b}",
        "{-a}"
      )
    )
  )
  for (title in titles) {
    line <- paste("## Table 1.", title)
    expect_identical(read_caption(line)$title, title)
    expect_identical(heading_of(line), paste("Table 1.", title))
  }
  # What it takes as attributes.
  attributes <- c(
    "{#tbl-rates}",
    "{#1}",
    "{#fig:one}",
    "{#a.b}",
    "{#a_b}",
    "{#é}",
    "{.unnumbered}",
    "{.é}",
    "{-}",
    "{- .a}",
    "{#a .b width=\"5 cm\"}",
    "{ key=value data-x='a b' }",
    "{key=a,b}",
    "{k=}",
    "{k=a\"b}",
    "{k=\"a}\\\"b\"}",
    "{.b#a}"
  )
  for (block in attributes) {
    line <- paste("## Table 1. Rates", block)
    expect_identical(read_caption(line)$title, "Rates", info = block)
    expect_identical(heading_of(line), "Table 1. Rates", info = block)
    expect_null(read_caption(paste("## Table 1.", block)), info = block)
  }
  # Only the last block is one.
  expect_identical(
    without_attributes("From {survival} {#a}"),
    "From {survival}"
  )
})

test_that("a caption goes over lines, and a heading, a table and a Nature-style caption end the paragraph before it", {
  x <- c(
    "See",
    "Table S9. They rose.",
    "**Fig. 1 | One",
    "title.** More.",
    "# Tables",
    "Table S1. Two",
    "| a |",
    "",
    "Text."
  )
  found <- xref_captions(x)
  expect_identical(which(lengths(found) > 0), c(3L, 6L))
  expect_identical(found[[3]]$title, "One title")
  expect_identical(found[[6]]$title, "Two")
})
