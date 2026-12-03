# A blocks file with the lines `lines` inside list(), and a blocks file of
# the raw values `values`, both removed when the calling test ends. txt()
# parses the R file and does not run it, so a block need not be callable.
local_txt_files <- function(lines, values, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  blocks_file <- file.path(dir, "blocks.R")
  writeLines(c("blocks <- list(", lines, ")"), blocks_file)
  path <- file.path(dir, "blocks.qs2")
  write_blocks(values, path)
  return(list(blocks_file = blocks_file, path = path))
}

# The lines of three blocks that call the function `fn`.
txt_block_lines <- function(fn) {
  return(c(
    paste0("  Effect = ", fn, "("),
    "    function(results) return(results$effect),",
    "    format = \"ci\"",
    "  ),",
    paste0("  Sample = ", fn, "("),
    "    function(results) return(results$sample),",
    "    format = \"n_pct\"",
    "  ),",
    paste0("  Table = ", fn, "("),
    "    function(results) return(results$table),",
    "    format = \"wide\"",
    "  )"
  ))
}

txt_values <- list(
  Effect = data.frame(est = 0.8, lo = 0.46, hi = 1.16),
  Sample = data.frame(
    group = c("all", "cases"),
    n = c(1037, 12),
    total = 1509
  ),
  Table = data.frame(n = 1:2)
)

# A project formatter that returns a data.frame of two columns.
wide <- function(x) return(data.frame(a = paste0("n", x$n), b = x$n))

test_that("txt() formats a cell with a house formatter, from a file of writeit::block() calls", {
  f <- local_txt_files(txt_block_lines("writeit::block"), txt_values)
  expect_identical(
    txt("Effect", path = f$path, blocks_file = f$blocks_file),
    "0.80 (95% CI 0.46 to 1.16)"
  )
  expect_identical(
    txt("Sample", path = f$path, blocks_file = f$blocks_file),
    "1,037 (68.7%)"
  )
  expect_identical(
    txt("Sample", row = 2, path = f$path, blocks_file = f$blocks_file),
    "12 (0.8%)"
  )
})

test_that("txt() with block_call = \"pbn::block\" reads a file of pbn::block() calls, and the default block_call stops on that file", {
  f <- local_txt_files(txt_block_lines("pbn::block"), txt_values)
  expect_identical(
    txt(
      "Effect",
      path = f$path,
      blocks_file = f$blocks_file,
      block_call = "pbn::block"
    ),
    "0.80 (95% CI 0.46 to 1.16)"
  )
  expect_error(
    txt("Effect", path = f$path, blocks_file = f$blocks_file),
    paste0(
      "The block \"Effect\" of ",
      f$blocks_file,
      " is not a call writeit::block() with a string format."
    ),
    fixed = TRUE
  )
})

test_that("a project formatter wins over the house formatter of the same name, from a list and from an environment", {
  f <- local_txt_files(txt_block_lines("writeit::block"), txt_values)
  own <- function(x) return(paste0("own ", x$est))
  expect_identical(
    txt(
      "Effect",
      path = f$path,
      blocks_file = f$blocks_file,
      formatters = list(ci = own)
    ),
    "own 0.8"
  )
  env <- new.env()
  assign("ci", own, envir = env)
  expect_identical(
    txt("Effect", path = f$path, blocks_file = f$blocks_file, formatters = env),
    "own 0.8"
  )
  # The house formatter n_pct still formats the block Sample.
  expect_identical(
    txt("Sample", path = f$path, blocks_file = f$blocks_file, formatters = env),
    "1,037 (68.7%)"
  )
})

test_that("txt() selects the row and the column of a data.frame formatter, and stops on a missing row or column", {
  f <- local_txt_files(txt_block_lines("writeit::block"), txt_values)
  get_txt <- function(...) {
    return(txt(
      "Table",
      ...,
      path = f$path,
      blocks_file = f$blocks_file,
      formatters = list(wide = wide)
    ))
  }
  expect_identical(get_txt(row = 2, col = "a"), "n2")
  expect_identical(get_txt(row = 1, col = 1), "n1")
  one <- list(wide = function(x) return(data.frame(a = paste0("m", x$n))))
  expect_identical(
    txt(
      "Table",
      row = 2,
      path = f$path,
      blocks_file = f$blocks_file,
      formatters = one
    ),
    "m2"
  )
  expect_error(
    get_txt(),
    "The formatter of the block \"Table\" returns 2 columns. Give the column as col.",
    fixed = TRUE
  )
  expect_error(
    get_txt(col = "b"),
    paste(
      "The cell of row 1 of the block \"Table\" is not a string. A formatter",
      "formats each number as a string."
    ),
    fixed = TRUE
  )
  expect_error(
    get_txt(col = "z"),
    "The formatted value of the block \"Table\" has no column z.",
    fixed = TRUE
  )
  expect_error(
    get_txt(row = 3, col = "a"),
    "The block \"Table\" has 2 rows, so it has no row 3.",
    fixed = TRUE
  )
  expect_error(
    txt("Effect", row = 2, path = f$path, blocks_file = f$blocks_file),
    "The block \"Effect\" has 1 row, so it has no row 2.",
    fixed = TRUE
  )
  expect_error(
    txt("Effect", col = 1, path = f$path, blocks_file = f$blocks_file),
    paste(
      "The formatter of the block \"Effect\" returns a character vector, so",
      "col MUST be NULL."
    ),
    fixed = TRUE
  )
})

test_that("txt() stops on a raw value that holds a formatted number", {
  values <- txt_values
  values$Effect <- data.frame(est = "0.8", lo = 0.46, hi = 1.16)
  f <- local_txt_files(txt_block_lines("writeit::block"), values)
  expect_error(
    txt("Effect", path = f$path, blocks_file = f$blocks_file),
    paste0(
      "The block \"Effect\" holds a formatted number in the column est, ",
      "row 1: \"0.8\". A block of writeit::block() returns numbers, and its ",
      "formatter formats them"
    ),
    fixed = TRUE
  )
})

test_that("txt() stops on a name that the blocks file or the values do not hold, and on an absent path", {
  f <- local_txt_files(txt_block_lines("writeit::block"), txt_values["Effect"])
  expect_error(
    txt("Nope", path = f$path, blocks_file = f$blocks_file),
    paste0("There is no block \"Nope\" in ", f$blocks_file, "."),
    fixed = TRUE
  )
  expect_error(
    txt("Sample", path = f$path, blocks_file = f$blocks_file),
    paste0(
      f$path,
      " holds no block \"Sample\". Write it again with writeit::make_blocks()."
    ),
    fixed = TRUE
  )
  missing <- paste0(f$path, ".absent")
  expect_error(
    txt("Effect", path = missing, blocks_file = f$blocks_file),
    paste0("There is no ", missing, ". Write it with writeit::make_blocks()."),
    fixed = TRUE
  )
})

test_that("txt() stops on a blocks file with no list blocks, on an unknown formatter and on a formatter of the wrong shape", {
  f <- local_txt_files(txt_block_lines("writeit::block"), txt_values)
  writeLines("other <- list()", f$blocks_file)
  expect_error(
    txt("Effect", path = f$path, blocks_file = f$blocks_file),
    paste0(
      "There is no list blocks to read in ",
      f$blocks_file,
      ". It needs one assignment blocks <- list(...) in a file that parses."
    ),
    fixed = TRUE
  )
  f <- local_txt_files(txt_block_lines("writeit::block"), txt_values)
  expect_error(
    txt("Table", path = f$path, blocks_file = f$blocks_file),
    paste(
      "There is no formatter wide. The house formatters are ci, p, effect,",
      "n_pct, mean_sd. A project formatter is a function in the file of",
      "project formatters."
    ),
    fixed = TRUE
  )
  expect_error(
    txt(
      "Table",
      path = f$path,
      blocks_file = f$blocks_file,
      formatters = list(wide = function(x) return("one"))
    ),
    paste(
      "The formatter wide of the block \"Table\" MUST return a data.frame, or",
      "a character vector with one string for each of the 2 rows of the raw",
      "value."
    ),
    fixed = TRUE
  )
})
