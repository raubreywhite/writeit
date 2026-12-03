# Knits a small .Rmd that reads the blocks file `path` `reads` times, in a
# temporary folder, and returns the lines of the output.
knit_reads <- function(path, reads, fake_attribute = "writeit_fake") {
  dir <- withr::local_tempdir()
  rmd <- file.path(dir, "doc.Rmd")
  writeLines(
    c(
      "---",
      "title: A test",
      "---",
      "",
      "Text.",
      "",
      "```{r}",
      rep("x <- read_blocks(path, fake_attribute)", reads),
      "```"
    ),
    rmd
  )
  env <- new.env()
  env$read_blocks <- read_blocks
  env$path <- path
  env$fake_attribute <- fake_attribute
  out <- knitr::knit(
    rmd,
    output = file.path(dir, "doc.md"),
    quiet = TRUE,
    envir = env
  )
  return(readLines(out))
}

test_that("read_blocks adds the FAKE DATA mark once in a knitr render, after the YAML header", {
  path <- withr::local_tempfile(fileext = ".qs2")
  write_blocks(structure(list(a = 1), writeit_fake = TRUE), path)
  out <- knit_reads(path, reads = 2)
  expect_identical(out[1:3], c("---", "title: A test", "---"))
  expect_identical(out[nzchar(out)][4], "**FAKE DATA**")
  expect_identical(sum(grepl("FAKE DATA", out, fixed = TRUE)), 1L)
  # knitr sets its options back, so the next document gets the mark too.
  out <- knit_reads(path, reads = 1)
  expect_identical(sum(grepl("FAKE DATA", out, fixed = TRUE)), 1L)
  expect_null(knitr::opts_knit$get("writeit_fake_marked"))
})

test_that("read_blocks adds no mark on real values, on another attribute, or outside knitr", {
  path <- withr::local_tempfile(fileext = ".qs2")
  write_blocks(list(a = 1), path)
  out <- knit_reads(path, reads = 1)
  expect_identical(sum(grepl("FAKE DATA", out, fixed = TRUE)), 0L)
  expect_true("Text." %in% out)
  write_blocks(structure(list(a = 1), writeit_fake = TRUE), path)
  out <- knit_reads(path, reads = 1, fake_attribute = "other_fake")
  expect_identical(sum(grepl("FAKE DATA", out, fixed = TRUE)), 0L)
  write_blocks(structure(list(a = 1), other_fake = TRUE), path)
  out <- knit_reads(path, reads = 1, fake_attribute = "other_fake")
  expect_identical(sum(grepl("FAKE DATA", out, fixed = TRUE)), 1L)
  # Outside knitr, read_blocks only reads.
  expect_identical(
    read_blocks(path),
    structure(list(a = 1), other_fake = TRUE)
  )
  expect_null(knitr::opts_knit$get("other_fake_marked"))
})
