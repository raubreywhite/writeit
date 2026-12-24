test_that("block() returns a writeit_block with fn, format and items", {
  fn <- function(results) return(results$estimates)
  b <- block(fn, "ci", c("guide:4a", "guide:5"))
  expect_identical(
    b,
    structure(
      list(fn = fn, format = "ci", items = c("guide:4a", "guide:5")),
      class = "writeit_block"
    )
  )
  expect_identical(block(fn, "p")$items, character(0))
})

test_that("block() stops on a bad fn, format or items", {
  fn <- function(results) return(results$estimates)
  expect_error(
    block("x", "ci"),
    "`fn` must be a function of results.",
    fixed = TRUE
  )
  for (format in list(NA_character_, "", c("a", "b"), 1)) {
    expect_error(
      block(fn, format),
      "`format` must be one string, the name of a formatter.",
      fixed = TRUE
    )
  }
  expect_error(
    block(fn, "ci", NULL),
    "`items` must be a character vector of \"<id>:<item>\" strings, without names.",
    fixed = TRUE
  )
  # A named vector fails too.
  expect_error(
    block(fn, "ci", c(a = "guide:4a")),
    "`items` must be a character vector of \"<id>:<item>\" strings, without names.",
    fixed = TRUE
  )
  expect_error(
    block(fn, "ci", "guide 4a"),
    "`items` must be \"<id>:<item>\" strings, such as \"guide:1a\", and \"guide 4a\" is not.",
    fixed = TRUE
  )
  expect_error(
    block(fn, "ci", c("guide:1", NA)),
    "`items` must be \"<id>:<item>\" strings, such as \"guide:1a\", and NA is not.",
    fixed = TRUE
  )
  expect_error(
    block(fn, "ci", c("guide:1", "guide:1")),
    "`items` must name each item once, and \"guide:1\" comes more than once.",
    fixed = TRUE
  )
})

test_that("block() takes no format for a block with a figure, and stops on a block without both and on a table without a format", {
  fn <- function(results) return(results$estimates)
  f <- figure("fig_1_a", function(x) return(NULL))
  expect_no_error(b <- block(fn, figure = f))
  expect_null(b$format)
  expect_identical(b$figure, f)
  expect_error_full(
    block(fn),
    "The block has no format and no figure. Give it one of them."
  )
  expect_error_full(
    block(fn, figure = f, table = table_sheet("tab_1_x")),
    "The block has a table and no format. A formatter makes the table."
  )
})

test_that("a label with a digit after a letter holds no formatted number, and each other number before a bracket, a percent sign or a decimal does", {
  labels <- c(
    c("CCL5 (RANTES)", "IL6 (interleukin 6)", "TNFR1 (p55)", "v1.2", "A5%"),
    c("\u03b12 (x)", "IL12.5 (x)", "Group 1", "CD4")
  )
  for (x in labels) {
    expect_identical(first_formatted_cell(c("a", x)), NA_integer_, info = x)
  }
  numbers <- c(
    c("12 (3.4)", "12 (3)", "IL6 12 (3)", "1.2", "5%", "12.5%", "1,037 (x)", "(5 (", "p < 1"),
    c("CCL5 (1.2)", "\u22125%", "n=3")
  )
  for (x in numbers) {
    expect_identical(first_formatted_cell(c("a", x)), 2L, info = x)
  }
})

test_that("a mean with its standard deviation in brackets is a formatted number", {
  expect_identical(first_formatted_cell(c("a", "12 (3.4)")), 2L)
})
