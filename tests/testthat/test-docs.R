# The article as Markdown in the installed package, inst/docs/writing-a-manuscript.md.

docs_lines <- function() {
  file <- system.file("docs", "writing-a-manuscript.md", package = "writeit")
  return(readLines(file, encoding = "UTF-8"))
}

test_that("the installed article equals its source", {
  article <- test_path("../../vignettes/articles/writing-a-manuscript.Rmd")
  skip_if_not(file.exists(article), "the article is not in the built package")
  maker <- new.env()
  sys.source(test_path("../../dev/make_docs.R"), maker)
  # When this fails, run: Rscript dev/make_docs.R
  expect_identical(
    docs_lines(),
    maker$article_markdown(readLines(article, encoding = "UTF-8"))
  )
})

test_that("the installed article shows the example file, has no chunk and no relative link", {
  lines <- docs_lines()
  example <- system.file("example", "manuscript.qmd", package = "writeit")
  start <- match("````markdown", lines)
  end <- start + match("````", lines[-seq_len(start)])
  expect_identical(lines[seq(start + 1, end - 1)], readLines(example))
  outside <- lines[-seq(start, end)]
  expect_identical(grep("^```\\{", outside, value = TRUE), character(0))
  expect_identical(
    grep("](../reference/", outside, fixed = TRUE, value = TRUE),
    character(0)
  )
})

test_that("the table of tasks names headings of the article, in at most 12 lines", {
  lines <- docs_lines()
  table <- lines[seq_len(which(lines == "")[2])]
  table <- table[startsWith(table, "|")]
  expect_lte(length(table), 12)
  named <- unlist(regmatches(
    table,
    gregexpr("(?<=\")[^\",|]+(?=\")", table, perl = TRUE)
  ))
  named <- named[nzchar(trimws(named))]
  headings <- sub("^#+ ", "", grep("^#+ ", lines, value = TRUE))
  expect_gt(length(named), 10)
  expect_identical(setdiff(named, headings), character(0))
})
