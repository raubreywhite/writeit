# The house formatters. The cases and the strings are those of pbn
# 2026.12.20, tests/testthat/test-formatters.R, lines 32 to 123.

test_that("ci formats row 1 of the formatter table", {
  x <- data.frame(est = 0.8, lo = 0.46, hi = 1.16)
  expect_identical(find_formatter("ci")(x), "0.80 (95% CI 0.46 to 1.16)")
})

test_that("ci formats row 2 of the formatter table, with the minus sign U+2212", {
  x <- data.frame(est = 0.46, lo = -0.0712, hi = 1.0)
  expect_identical(
    find_formatter("ci")(x),
    "0.46 (95% CI −0.07 to 1.00)"
  )
})

test_that("p formats row 3 of the formatter table, p < 0.001", {
  expect_identical(find_formatter("p")(data.frame(p = 0.0002)), "p < 0.001")
})

test_that("p formats row 4 of the formatter table, 0.0499 as p = 0.050", {
  expect_identical(find_formatter("p")(data.frame(p = 0.0499)), "p = 0.050")
})

test_that("p formats row 5 of the formatter table, 0.0474 as p = 0.047", {
  expect_identical(find_formatter("p")(data.frame(p = 0.0474)), "p = 0.047")
})

test_that("effect formats row 6 of the formatter table, with the unit", {
  x <- data.frame(est = 0.8, lo = 0.46, hi = 1.16, p = 0.0002, unit = "points")
  expect_identical(
    find_formatter("effect")(x),
    "(0.80 points, 95% CI 0.46 to 1.16, p < 0.001)"
  )
})

test_that("effect formats row 7 of the formatter table, without a unit column", {
  x <- data.frame(est = 0.8, lo = 0.46, hi = 1.16, p = 0.0002)
  expect_identical(
    find_formatter("effect")(x),
    "(0.80, 95% CI 0.46 to 1.16, p < 0.001)"
  )
})

test_that("n_pct formats row 8 of the formatter table, 1,037 (68.7%)", {
  x <- data.frame(n = 1037, total = 1509)
  expect_identical(find_formatter("n_pct")(x), "1,037 (68.7%)")
})

test_that("mean_sd formats row 9 of the formatter table, 30.7 (4.8)", {
  x <- data.frame(mean = 30.66, sd = 4.81)
  expect_identical(find_formatter("mean_sd")(x), "30.7 (4.8)")
})

test_that("the house formatters take a data.table, the column digits, and give NA for a row with NA, one string per row", {
  x <- data.table::data.table(
    est = c(0.8, NA, -0.0004),
    lo = c(0.46, 0.1, -0.01),
    hi = c(1.16, 0.2, 0.01),
    digits = c(1, 2, 2)
  )
  expect_identical(
    find_formatter("ci")(x),
    c("0.8 (95% CI 0.5 to 1.2)", NA, "0.00 (95% CI −0.01 to 0.01)")
  )
  expect_identical(
    find_formatter("mean_sd")(data.frame(mean = 30.66, sd = 4.81, digits = 2)),
    "30.66 (4.81)"
  )
  expect_identical(
    find_formatter("effect")(data.frame(
      est = 1,
      lo = 0,
      hi = 2,
      p = 0.5,
      unit = NA_character_
    )),
    "(1.00, 95% CI 0.00 to 2.00, p = 0.500)"
  )
  expect_error(
    find_formatter("ci")(data.frame(est = 1, lo = 0)),
    "the formatter ci needs the column hi, and the value has the columns est, lo",
    fixed = TRUE
  )
  expect_error(
    find_formatter("p")(data.frame(p = "0.04")),
    "the column p of the formatter p MUST be numeric",
    fixed = TRUE
  )
  expect_error(
    find_formatter("ci")(data.frame(est = 1, lo = 0, hi = 2, digits = 1.5)),
    "the column digits of the formatter ci MUST hold whole numbers of 0 or more",
    fixed = TRUE
  )
})

test_that("house_formatters() gives the 5 house formatters, and find_formatter() gives them", {
  house <- house_formatters()
  expect_identical(names(house), c("ci", "p", "effect", "n_pct", "mean_sd"))
  for (name in names(house)) {
    expect_identical(find_formatter(name), house[[name]])
  }
  expect_identical(
    house$n_pct(data.frame(n = 1234567, total = 2469134)),
    "1,234,567 (50.0%)"
  )
})

test_that("find_formatter() takes a project formatter before the house formatter, and stops on an unknown name", {
  own <- function(x) return("own")
  expect_identical(find_formatter("ci", list(ci = own)), own)
  expect_identical(
    find_formatter("p", list(ci = own)),
    house_formatters()$p
  )
  expect_error(
    find_formatter("nope", list(ci = own)),
    paste(
      "There is no formatter nope. The house formatters are ci, p, effect,",
      "n_pct, mean_sd. A project formatter is a function in the file",
      "`formatters_file`, by default formatters.R beside the blocks file."
    ),
    fixed = TRUE
  )
})

test_that("read_formatters() gives the functions of the file, which find each other, and stops on another shape with the line", {
  file <- withr::local_tempfile(
    lines = c(
      "# A comment.",
      "one <- function(x) return(two(x))",
      "two = function(x) return(paste0(\"n\", x$n))"
    )
  )
  got <- read_formatters(file)
  expect_identical(names(got), c("one", "two"))
  expect_identical(got$one(data.frame(n = 1:2)), c("n1", "n2"))
  expect_length(read_formatters(NULL), 0)
  bad <- list(
    list("formatters <- list(ci = function(x) return(x))", 1, "the top level of "),
    list(c("a <- function(x) return(x)", "k <- Sys.time()"), 2, "the top level of "),
    list(rep("a <- function(x) return(x)", 2), 2, "a is assigned more than once")
  )
  for (b in bad) {
    writeLines(b[[1]], file)
    expect_error(
      read_formatters(file),
      paste0(file, ":", b[[2]], ": ", b[[3]]),
      fixed = TRUE
    )
  }
})

test_that("formatters_path() gives formatters.R beside the blocks file when it is there, and stops on an absent formatters_file", {
  home <- normalizePath(withr::local_tempdir(), winslash = "/")
  dir.create(file.path(home, "manuscript"))
  blocks <- "manuscript/blocks.R"
  expect_null(formatters_path(NULL, blocks, home))
  file <- file.path(home, "manuscript/formatters.R")
  writeLines("a <- function(x) return(x)", file)
  expect_identical(formatters_path(NULL, blocks, home), file)
  expect_identical(formatters_path(NULL, file.path(home, blocks)), file)
  expect_error_full(
    formatters_path("manuscript/other.R", blocks, home),
    paste0("There is no formatters file ", file.path(home, "manuscript/other.R"), ".")
  )
  expect_error_full(
    formatters_path(list(), blocks, home),
    "`formatters_file` must be one string, an R file."
  )
})
