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
    "`items` must be \"<id>:<item>\" strings, such as \"strobe:13a\", and \"guide 4a\" is not.",
    fixed = TRUE
  )
  expect_error(
    block(fn, "ci", c("guide:1", NA)),
    "`items` must be \"<id>:<item>\" strings, such as \"strobe:13a\", and NA is not.",
    fixed = TRUE
  )
  expect_error(
    block(fn, "ci", c("guide:1", "guide:1")),
    "`items` must name each item once, and \"guide:1\" comes more than once.",
    fixed = TRUE
  )
})
