# A project folder with blocks.R, results.qs2 and blocks.qs2: the paths of the
# three. `...` are manifest fields of the results.
local_read_project <- function(..., env = parent.frame()) {
  # The default results_file has the separator "/" of dirname(), also on
  # Windows, where tempdir() gives "\\".
  dir <- normalizePath(withr::local_tempdir(.local_envir = env), winslash = "/")
  p <- list(
    blocks_file = file.path(dir, "blocks.R"),
    results = file.path(dir, "results.qs2"),
    path = file.path(dir, "blocks.qs2")
  )
  writeLines(
    "blocks <- list(a = writeit::block(function(results) results$d, \"ci\"))",
    p$blocks_file
  )
  write_test_results(p$results, list(d = data.frame(est = 0.5)), ...)
  make_blocks(p$results, p$blocks_file, p$path, home = dirname(p$path))
  return(p)
}

# Knits a small .Rmd that reads the blocks file of the project `p` `reads`
# times, in a temporary folder, and returns the lines of the output.
knit_reads <- function(p, reads) {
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
      rep("x <- read_blocks(path, blocks_file)", reads),
      "```"
    ),
    rmd
  )
  env <- new.env()
  env$read_blocks <- read_blocks
  env$path <- p$path
  env$blocks_file <- p$blocks_file
  out <- knitr::knit(
    rmd,
    output = file.path(dir, "doc.md"),
    quiet = TRUE,
    envir = env
  )
  return(readLines(out))
}

test_that("read_blocks adds the FAKE DATA mark once in a knitr render, after the YAML header", {
  p <- local_read_project(fake = TRUE)
  out <- knit_reads(p, reads = 2)
  expect_identical(out[1:3], c("---", "title: A test", "---"))
  expect_identical(out[nzchar(out)][4], "**FAKE DATA**")
  expect_identical(sum(grepl("FAKE DATA", out, fixed = TRUE)), 1L)
  # knitr sets its options back, so the next document gets the mark too.
  out <- knit_reads(p, reads = 1)
  expect_identical(sum(grepl("FAKE DATA", out, fixed = TRUE)), 1L)
  expect_null(knitr::opts_knit$get("writeit_fake_marked"))
})

test_that("read_blocks adds no mark on real values, or outside knitr", {
  p <- local_read_project()
  out <- knit_reads(p, reads = 1)
  expect_identical(sum(grepl("FAKE DATA", out, fixed = TRUE)), 0L)
  expect_true("Text." %in% out)
  p <- local_read_project(fake = TRUE)
  expect_identical(
    bare_values(read_blocks(p$path, p$blocks_file)),
    list(a = data.frame(est = 0.5))
  )
  expect_null(knitr::opts_knit$get("writeit_fake_marked"))
})

test_that("read_blocks stops on a file without the attribute, also with an old fake attribute", {
  p <- local_read_project()
  for (old in list(
    list(a = data.frame(est = 0.5)),
    structure(list(a = data.frame(est = 0.5)), writeit_fake = TRUE)
  )) {
    qs2::qs_save(old, p$path)
    expect_error_full(
      read_blocks(p$path, p$blocks_file),
      paste0(
        p$path,
        ": the values have no attribute writeit_blocks, so nothing tells ",
        "which results and which code they come from. Make the values again ",
        "with writeit::make_blocks()."
      )
    )
  }
})

test_that("read_blocks accepts a results file written again with the same bytes, and stops on other bytes", {
  p <- local_read_project()
  values <- read_blocks(p$path, p$blocks_file)
  bytes <- readBin(p$results, "raw", file.size(p$results))
  unlink(p$results)
  writeBin(bytes, p$results)
  Sys.setFileTime(p$results, as.POSIXct("2020-01-01", tz = "UTC"))
  expect_identical(read_blocks(p$path, p$blocks_file), values)
  write_test_results(p$results, list(d = data.frame(est = 0.6)))
  expect_error_full(
    read_blocks(p$path, p$blocks_file),
    paste0(
      p$path,
      ": the values do not come from ",
      p$results,
      " as it is now, because its md5 differs. Make the values again with ",
      "writeit::make_blocks()."
    )
  )
  # blocks_only does not exempt a results file that is there.
  expect_error(
    read_blocks(p$path, p$blocks_file, blocks_only = TRUE),
    "its md5 differs",
    fixed = TRUE
  )
})

test_that("read_blocks stops on an absent results file, and with blocks_only it does not compare it", {
  p <- local_read_project()
  values <- read_blocks(p$path, p$blocks_file)
  unlink(p$results)
  expect_error_full(
    read_blocks(p$path, p$blocks_file),
    paste0(
      p$path,
      ": the results file ",
      p$results,
      " is absent, so nothing shows that the values are current. Give its ",
      "path as results_file, or set blocks_only to TRUE when the project has ",
      "only its blocks."
    )
  )
  expect_identical(
    read_blocks(p$path, p$blocks_file, blocks_only = TRUE),
    values
  )
  # With blocks_only, the code of the blocks still counts.
  writeLines(
    "blocks <- list(a = writeit::block(function(results) 100 * results$d, \"ci\"))",
    p$blocks_file
  )
  expect_error(
    read_blocks(p$path, p$blocks_file, blocks_only = TRUE),
    "changed after the values were made",
    fixed = TRUE
  )
})

test_that("read_blocks compares the results file that results_file names", {
  p <- local_read_project()
  other <- file.path(dirname(p$path), "other.qs2")
  file.rename(p$results, other)
  expect_silent(read_blocks(p$path, p$blocks_file, results_file = other))
  write_test_results(other, list(d = data.frame(est = 0.6)))
  expect_error(
    read_blocks(p$path, p$blocks_file, results_file = other),
    paste("the values do not come from", other),
    fixed = TRUE
  )
})

test_that("read_blocks stops when two blocks swap their names, also when the digest is the same", {
  dir <- withr::local_tempdir()
  file <- file.path(dir, "blocks.R")
  lines <- function(a, b) {
    return(c(
      "blocks <- list(",
      paste0("  ", a, " = writeit::block(function(results) results$x, \"ci\"),"),
      paste0("  ", b, " = writeit::block(function(results) results$y, \"ci\")"),
      ")"
    ))
  }
  writeLines(lines("low", "high"), file)
  path <- file.path(dir, "blocks.qs2")
  results <- file.path(dir, "results.qs2")
  write_test_results(
    results,
    list(x = data.frame(est = 1), y = data.frame(est = 2))
  )
  make_blocks(results, file, path, home = dir)
  md5 <- blocks_code(file)$md5
  writeLines(lines("high", "low"), file)
  expect_identical(blocks_code(file)$md5, md5)
  expect_error(
    read_blocks(path, file),
    "the names of the values are \"low\", \"high\", and the names of the blocks of",
    fixed = TRUE
  )
})

test_that("read_blocks and txt stop on blocks_file = NULL, also when the stamp is valid and the results changed", {
  p <- local_read_project()
  message <- paste0(
    "`blocks_file` must be one string, the path of the R file that assigns ",
    "blocks."
  )
  write_test_results(p$results, list(d = data.frame(est = 0.6)))
  for (bad in list(NULL, NA_character_, character(0), c("a", "b"), 1)) {
    expect_error_full(read_blocks(p$path, bad), message)
    expect_error(txt("a", path = p$path, blocks_file = bad))
  }
  expect_error(read_blocks(p$path), "\"blocks_file\" is missing", fixed = TRUE)
  # The validator itself never skips the comparison on NULL.
  expect_match(
    values_fault(qs2::qs_read(p$path), NULL, p$results),
    "there is no blocks file",
    fixed = TRUE
  )
})

test_that("read_blocks stops on an absent path, a results_file that is no string", {
  p <- local_read_project()
  absent <- paste0(p$path, ".absent")
  expect_error_full(
    read_blocks(absent, p$blocks_file),
    paste0("There is no ", absent, ". Write it with writeit::make_blocks().")
  )
  expect_error_full(
    read_blocks(p$path, p$blocks_file, results_file = NA_character_),
    paste0(
      p$path,
      ": `results_file` must be one string, the path of the results file."
    )
  )
})
