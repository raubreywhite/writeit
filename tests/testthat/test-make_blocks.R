# A blocks file in a temporary folder with the lines `lines`. It returns its
# path.
local_blocks_file <- function(lines, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  file <- file.path(dir, "blocks.R")
  writeLines(lines, file)
  return(file)
}

# A results object of fake data.
fake_results <- function() {
  return(list(
    estimates = data.frame(term = c("a", "b"), estimate = c(0.1, 0.2)),
    counts = data.frame(grp = c("a", "b"), n = c(20, 20))
  ))
}

test_that("make_blocks writes the raw value of each block, in the order of blocks, and read_blocks reads them back", {
  file <- local_blocks_file(c(
    "blocks <- list(",
    "  est = writeit::block(function(results) return(results$estimates), \"ci\"),",
    "  n = writeit::block(function(results) return(results$counts), \"n_pct\")",
    ")"
  ))
  path <- file.path(dirname(file), "blocks.qs2")
  expect_identical(make_blocks(fake_results(), file, path), path)
  expect_invisible(make_blocks(fake_results(), file, path))
  expect_identical(
    read_blocks(path),
    list(est = fake_results()$estimates, n = fake_results()$counts)
  )
  expect_identical(qs2::qs_read(path), read_blocks(path))
})

test_that("a plain function passes with require_block = FALSE and stops with TRUE", {
  file <- local_blocks_file(c(
    "blocks <- list(",
    "  est = function(results) return(results$estimates),",
    "  txt = function(results) return(\"a label\")",
    ")"
  ))
  path <- file.path(dirname(file), "blocks.qs2")
  expect_error(
    make_blocks(fake_results(), file, path),
    paste0(
      "blocks of ",
      file,
      " fails check_blocks(), so writeit::make_blocks() wrote no file:\n",
      "- block_class: these elements of blocks are not of the class ",
      "writeit_block: est, txt. Declare each block with writeit::block()"
    ),
    fixed = TRUE
  )
  expect_false(file.exists(path))
  make_blocks(fake_results(), file, path, require_block = FALSE)
  expect_identical(
    read_blocks(path),
    list(est = fake_results()$estimates, txt = "a label")
  )
})

test_that("make_blocks names each FAIL detail of check_blocks", {
  file <- local_blocks_file(c(
    "f <- function(results) return(results$estimates)",
    "blocks <- list(a = f, a = 1)"
  ))
  path <- file.path(dirname(file), "blocks.qs2")
  expect_error(
    make_blocks(fake_results(), file, path),
    paste0(
      "blocks of ",
      file,
      " fails check_blocks(), so writeit::make_blocks() wrote no file:\n",
      "- blocks_list: these names of blocks are there more than once: a; ",
      "these elements of blocks are neither a function nor of the class ",
      "writeit_block: a\n",
      "- block_class: these elements of blocks are not of the class ",
      "writeit_block: a, a. Declare each block with writeit::block()"
    ),
    fixed = TRUE
  )
  expect_false(file.exists(path))
})

test_that("make_blocks stops when the blocks file assigns no blocks", {
  file <- local_blocks_file("x <- 1")
  path <- file.path(dirname(file), "blocks.qs2")
  expect_error(
    make_blocks(
      fake_results(),
      file,
      path,
      messages = list(make_blocks = "mk()")
    ),
    paste0(file, " assigns no object blocks, so mk() wrote no file."),
    fixed = TRUE
  )
  expect_false(file.exists(path))
})

test_that("a block can call a function of envir", {
  envir <- new.env(parent = globalenv())
  envir$first_rows <- function(d) return(d[1, , drop = FALSE])
  file <- local_blocks_file(c(
    "blocks <- list(",
    "  est = writeit::block(",
    "    function(results) return(first_rows(results$estimates)),",
    "    \"ci\"",
    "  )",
    ")"
  ))
  path <- file.path(dirname(file), "blocks.qs2")
  make_blocks(fake_results(), file, path, envir = envir)
  expect_identical(
    read_blocks(path),
    list(est = fake_results()$estimates[1, , drop = FALSE])
  )
  # The blocks file runs in a child of envir, and leaves envir as it was.
  expect_identical(ls(envir), "first_rows")
})

test_that("a plain function that returns a list stops, and writes no file", {
  file <- local_blocks_file(
    "blocks <- list(est = function(results) return(as.list(results$counts)))"
  )
  path <- file.path(dirname(file), "blocks.qs2")
  expect_error(
    make_blocks(fake_results(), file, path, require_block = FALSE),
    paste0(
      "block 1 \"est\" failed, so writeit::make_blocks() wrote no file: ",
      "it returned an object of the class list, and a block MUST return a ",
      "data.frame or a character vector"
    ),
    fixed = TRUE
  )
  expect_false(file.exists(path))
})

test_that("a raw value with a formatted number stops, and writes no file", {
  file <- local_blocks_file(c(
    "blocks <- list(",
    "  est = writeit::block(function(results) return(results$estimates), \"ci\"),",
    "  bad = writeit::block(",
    "    function(results) return(data.frame(ci = c(\"1\", \"0.1 (0.0, 0.2)\"))),",
    "    \"ci\"",
    "  )",
    ")"
  ))
  path <- file.path(dirname(file), "blocks.qs2")
  expect_error(
    make_blocks(fake_results(), file, path),
    paste0(
      "block 2 \"bad\" failed, so writeit::make_blocks() wrote no file: ",
      "it holds a formatted number in the column ci, row 2: ",
      "\"0.1 (0.0, 0.2)\". A block of writeit::block() returns numbers, and ",
      "its formatter formats them"
    ),
    fixed = TRUE
  )
  expect_false(file.exists(path))
  # A block of block() that returns no data.frame stops too, and the text
  # names the function of messages.
  file <- local_blocks_file(
    "blocks <- list(est = writeit::block(function(results) return(1), \"ci\"))"
  )
  expect_error(
    make_blocks(
      fake_results(),
      file,
      path,
      messages = list(block = "my::block()", make_blocks = "mk()")
    ),
    paste0(
      "block 1 \"est\" failed, so mk() wrote no file: it returned an object ",
      "of the class numeric, and a block of my::block() MUST return a ",
      "data.frame or a data.table of numbers"
    ),
    fixed = TRUE
  )
  expect_false(file.exists(path))
})

test_that("a block that errs stops, names the block, and writes no file", {
  file <- local_blocks_file(c(
    "blocks <- list(",
    "  est = writeit::block(function(results) return(results$estimates), \"ci\"),",
    "  broken = writeit::block(function(results) stop(\"no such table\"), \"ci\")",
    ")"
  ))
  path <- file.path(dirname(file), "blocks.qs2")
  expect_error(
    make_blocks(fake_results(), file, path),
    paste0(
      "block 2 \"broken\" failed, so writeit::make_blocks() wrote no file: ",
      "no such table"
    ),
    fixed = TRUE
  )
  expect_false(file.exists(path))
})

test_that("a block that calls an unknown function gets the hint to name the package", {
  file <- local_blocks_file(c(
    "blocks <- list(",
    "  est = writeit::block(function(results) return(no_such_fn_x7()), \"ci\")",
    ")"
  ))
  path <- file.path(dirname(file), "blocks.qs2")
  withr::local_language("en")
  expect_error(
    make_blocks(fake_results(), file, path),
    paste0(
      "block 1 \"est\" failed, so writeit::make_blocks() wrote no file: ",
      "could not find function \"no_such_fn_x7\". A block function MUST ",
      "name the package of each function that it calls, for example ",
      "data.table::data.table(), because writeit::make_blocks() does not ",
      "attach a package"
    ),
    fixed = TRUE
  )
  expect_false(file.exists(path))
})

test_that("make_blocks sets the options of R back after each block", {
  withr::local_options(writeit_test_option = NULL, digits = 7)
  file <- local_blocks_file(c(
    "blocks <- list(",
    "  first = writeit::block(function(results) {",
    "    options(writeit_test_option = 1, digits = 3)",
    "    return(data.frame(x = 1))",
    "  }, \"ci\"),",
    "  second = writeit::block(function(results) {",
    "    return(data.frame(",
    "      added = is.null(getOption(\"writeit_test_option\")),",
    "      digits = getOption(\"digits\")",
    "    ))",
    "  }, \"ci\")",
    ")"
  ))
  path <- file.path(dirname(file), "blocks.qs2")
  make_blocks(fake_results(), file, path)
  expect_identical(
    read_blocks(path)$second,
    data.frame(added = TRUE, digits = 7L)
  )
  expect_null(getOption("writeit_test_option"))
  expect_identical(getOption("digits"), 7L)
})

test_that("write_blocks keeps an attribute, so the read object is identical", {
  path <- withr::local_tempfile(fileext = ".qs2")
  values <- structure(
    list(est = fake_results()$estimates, txt = "a label"),
    writeit_fake = TRUE,
    note = "kept"
  )
  expect_identical(write_blocks(values, path), path)
  expect_true(identical(read_blocks(path), values))
  expect_identical(attr(qs2::qs_read(path), "note"), "kept")
})

test_that("write_blocks stops on values that are not a list with unique, non-empty, non-NA names", {
  path <- withr::local_tempfile(fileext = ".qs2")
  bad <- list(
    data.frame(a = 1),
    1,
    list(1),
    list(a = 1, a = 2),
    structure(list(1, 2), names = c("a", NA)),
    structure(list(1, 2), names = c("a", ""))
  )
  for (values in bad) {
    expect_error(
      write_blocks(values, path),
      paste0(
        "values MUST be a list, not a data.frame, with a unique name for ",
        "each element that is not NA and not empty."
      ),
      fixed = TRUE
    )
  }
  expect_false(file.exists(path))
})
