# The argument parts of block(): the counts of an exhaustive category add up to the total.

parts_all <- list(
  n = "n",
  total = "total",
  by = "variable",
  part = "level",
  levels = list(
    education = c("Low", "High", "Rare", "None", "Missing"),
    sex = c("Men", "Women")
  )
)

# The counts of two invented variables. One part is rare, one has no person, and one holds
# the missing data.
parts_value <- function() {
  return(data.frame(
    variable = rep(c("education", "sex"), c(5, 2)),
    level = c("Low", "High", "Rare", "None", "Missing", "Men", "Women"),
    n = c(60L, 30L, 2L, 0L, 8L, 45L, 55L),
    total = 100L
  ))
}

# What make_blocks() does with `value` in a block with the declaration `parts`, given as
# code: NULL when it writes the file, else its message after the name of the block.
made_with_parts <- function(value, parts = parts_all, digits = NULL) {
  dir <- normalizePath(withr::local_tempdir(), winslash = "/")
  file <- file.path(dir, "blocks.R")
  code <- paste(deparse(parts), collapse = "\n")
  more <- if (!is.null(digits)) paste0(", digits = ", digits)
  writeLines(
    c(
      "blocks <- list(cohort = writeit::block(",
      "  function(results) return(results$cohort),",
      paste0("  \"n_pct\"", more, ", parts = ", code),
      "))"
    ),
    file
  )
  write_test_results(file.path(dir, "results.qs2"), list(cohort = value))
  path <- file.path(dir, "blocks.qs2")
  error <- tryCatch(
    {
      make_blocks(file.path(dir, "results.qs2"), file, path, home = dir)
      NULL
    },
    error = conditionMessage
  )
  expect_identical(file.exists(path), is.null(error))
  start <- paste0(
    "block 1 \"cohort\" failed, so writeit::make_blocks() wrote no file: it has parts"
  )
  if (is.null(error)) {
    return(NULL)
  }
  expect_true(startsWith(error, start), info = error)
  return(substring(error, nchar(start) + 1))
}

in_education <- " that are not complete in the group variable = \"education\": "

test_that("make_blocks() writes counts that add up to their total, with a rare part, a part of 0 and missing data", {
  expect_null(made_with_parts(parts_value()))
  # The order of the rows and the class of the numbers do not count.
  value <- parts_value()[c(7, 3, 1, 5, 2, 4, 6), ]
  value$n <- as.double(value$n)
  expect_null(made_with_parts(value))
  # Without by, all rows are one group.
  expect_null(made_with_parts(
    parts_value()[1:5, ],
    list(n = "n", total = "total")
  ))
})

test_that("make_blocks() stops when a rare part is left out, also without levels", {
  value <- parts_value()[-3, ]
  expect_identical(
    made_with_parts(value, parts_all[c("n", "total", "by")]),
    paste0(in_education, "the sum of n is 98, and total is 100")
  )
  expect_identical(
    made_with_parts(value),
    paste0(
      in_education,
      "the column level has no \"Rare\". Give a part without persons the count 0"
    )
  )
})

test_that("make_blocks() stops when a part with the count 0 is left out, and only levels finds it", {
  value <- parts_value()[-4, ]
  expect_null(made_with_parts(value, parts_all[c("n", "total", "by")]))
  expect_identical(
    made_with_parts(value),
    paste0(
      in_education,
      "the column level has no \"None\". Give a part without persons the count 0"
    )
  )
})

test_that("make_blocks() stops when the missing data are left out", {
  expect_identical(
    made_with_parts(parts_value()[-5, ], parts_all[c("n", "total", "by")]),
    paste0(in_education, "the sum of n is 92, and total is 100")
  )
})

test_that("a masked, a missing or another count that is no whole number stops, and is never 0", {
  no_count <- function(col, text, row) {
    return(paste0(
      ", and its column ",
      col,
      " has ",
      text,
      " in row ",
      row,
      ", which is no count. A masked or a missing count is not 0, so the parts ",
      "cannot be added up. Give the whole number, or leave out parts"
    ))
  }
  # The other counts add up to the total, so a count read as 0 would pass.
  value <- parts_value()
  value$n[4] <- NA
  expect_identical(made_with_parts(value), no_count("n", "NA", 4))
  value$n <- as.character(parts_value()$n)
  value$n[4] <- "<5"
  expect_identical(made_with_parts(value), no_count("n", "\"<5\"", 4))
  value$n[4] <- NA
  expect_identical(made_with_parts(value), no_count("n", "NA", 4))
  for (bad in c(-1, 0.5, Inf)) {
    value <- parts_value()
    value$n[4] <- bad
    expect_identical(
      made_with_parts(value),
      no_count("n", paste0("\"", bad, "\""), 4)
    )
  }
  value <- parts_value()
  value$total[7] <- NA
  expect_identical(made_with_parts(value), no_count("total", "NA", 7))
  value <- parts_value()
  value$n <- as.character(value$n)
  expect_identical(
    made_with_parts(value),
    paste0(
      ", and its column n holds text or another class, not numbers. Return the ",
      "counts as numbers"
    )
  )
})

test_that("make_blocks() stops on an absent group, two totals in a group, an absent column and a value without rows", {
  expect_identical(
    made_with_parts(parts_value()[1:5, ]),
    " that are not complete: the column variable has no group \"sex\""
  )
  value <- parts_value()
  value$total[2] <- 99L
  expect_identical(
    made_with_parts(value),
    paste0(in_education, "the column total has more than one total, 100 and 99")
  )
  expect_identical(
    made_with_parts(parts_value()[-4]),
    " that name the column total, and its value has 0 columns with this name"
  )
  expect_identical(
    made_with_parts(parts_value()[0, ]),
    ", and its value has no row, so there is no part to add up"
  )
})

test_that("levels as a vector holds for each group, and by takes more than one column", {
  value <- data.frame(
    arm = rep(c("A", "B"), each = 2),
    year = 1L,
    level = c("Yes", "No", "Yes", "No"),
    n = c(3L, 7L, 0L, 5L),
    total = c(10L, 10L, 5L, 5L)
  )
  parts <- list(
    n = "n",
    total = "total",
    by = c("arm", "year"),
    part = "level",
    levels = c("Yes", "No")
  )
  expect_null(made_with_parts(value, parts))
  expect_identical(
    made_with_parts(value[-3, ], parts),
    paste0(
      " that are not complete in the group arm = \"B\", year = \"1\": the column ",
      "level has no \"Yes\". Give a part without persons the count 0"
    )
  )
})

test_that("the check reads the counts after digits", {
  value <- parts_value()[1:5, ]
  value$n <- c(601, 299, 20, 0, 80)
  value$total <- 1000
  parts <- list(n = "n", total = "total")
  expect_null(made_with_parts(value, parts))
  # With one digit, 601, 299 and 80 are 600, 300 and 80, and the total stays 1000.
  expect_null(made_with_parts(value, parts, digits = 1))
  # 640 is 600, so the numbers of the paper do not add up.
  value$n <- c(640, 260, 20, 0, 80)
  expect_null(made_with_parts(value, parts))
  value$n <- c(640, 240, 40, 0, 80)
  expect_identical(
    made_with_parts(value, parts, digits = 1),
    " that are not complete: the sum of n is 920, and total is 1000"
  )
})

test_that("a figure block that returns a list cannot have parts", {
  b <- block(
    function(results) return(list(a = data.frame(n = 1, total = 1))),
    figure = figure("fig_1_a", function(x) return(NULL)),
    parts = list(n = "n", total = "total")
  )
  expect_identical(
    block_value(b, list(), "")$error,
    "it has parts, and returned a list. Only a data.frame can have parts"
  )
})

test_that("block() keeps parts, and stops on a wrong declaration", {
  fn <- function(results) return(results$a)
  expect_identical(block(fn, "ci", parts = parts_all)$parts, parts_all)
  expect_null(block(fn, "ci")$parts)
  expect_false("parts" %in% names(block(fn, "ci")))
  expect_error_full(
    block(
      table = external("tab_1_x", "A note."),
      parts = list(n = "n", total = "total")
    ),
    "The block has parts and no fn, so it has no value with counts."
  )
  ok <- list(n = "n", total = "total")
  levels_text <- paste(
    "must have in the field levels the names of the parts, or a list of them",
    "with a name for each group, each name once"
  )
  both <- paste(
    "must have both levels and part, or neither: part is the column that holds",
    "the names of levels"
  )
  wrong <- list(
    list(
      "n",
      "must be a list with names, such as list(n = \"n\", total = \"total\")"
    ),
    list(
      list("n", "total"),
      "must be a list with names, such as list(n = \"n\", total = \"total\")"
    ),
    list(
      c(ok, group = "a"),
      "has the field group, and its fields are n, total, by, part, levels"
    ),
    list(c(ok, n = "m"), "must have each field once"),
    list(ok["n"], "needs the field total, the name of a column"),
    list(
      list(n = c("a", "b"), total = "t"),
      "must have one name of a column in the field n"
    ),
    list(
      c(ok, by = 1),
      "must have one or more names of columns in the field by"
    ),
    list(c(ok, list(levels = "a")), both),
    list(c(ok, part = "p"), both),
    list(c(ok, list(part = "p", levels = c("a", "a"))), levels_text),
    list(c(ok, list(by = "b", part = "p", levels = list("a"))), levels_text),
    list(
      c(ok, list(part = "p", levels = list(x = "a"))),
      "has a list in the field levels, and no field by that gives its names"
    )
  )
  for (w in wrong) {
    expect_error_full(
      block(fn, "ci", parts = w[[1]]),
      paste0("`parts` ", w[[2]], ".")
    )
  }
})

test_that("blocks.R holds parts as constants, blocks_list checks them, and the digest covers them", {
  lines <- function(parts = NULL) {
    return(paste0(
      "blocks <- list(a = writeit::block(function(results) results$a, \"ci\"",
      parts,
      "))"
    ))
  }
  code <- function(parts) {
    file <- withr::local_tempfile(fileext = ".R")
    writeLines(lines(parts), file)
    got <- blocks_code(file)
    return(if (is.null(got$fault)) got$md5 else sub("^.*:1: ", "", got$fault))
  }
  start <- "the element \"a\" of blocks"
  expect_identical(
    code(", parts = list(n = tolower(\"n\"), total = \"total\")"),
    paste0(
      start,
      " has parts that are not a list() of constants and c() of constants"
    )
  )
  expect_identical(
    code(", parts = list(n = \"n\")"),
    paste0(start, ": parts needs the field total, the name of a column")
  )
  md5 <- c(
    code(NULL),
    code(", parts = list(n = \"n\", total = \"total\")"),
    code(", parts = list(n = \"m\", total = \"total\")")
  )
  expect_match(md5, "^[0-9a-f]{32}$")
  expect_identical(anyDuplicated(md5), 0L)
})
