fn <- function(results) return(results$estimates)

test_that("check_blocks gives blocks_list and block_class, and passes a list of blocks", {
  found <- check_blocks(list(a = block(fn, "ci"), b = block(fn, "p")))
  expect_identical(
    found,
    data.frame(
      rule = c("blocks_list", "block_class"),
      status = c("PASS", "PASS"),
      detail = c(
        "blocks is a list of 2 blocks, each with a name of its own",
        "each of the 2 blocks is of the class writeit_block"
      )
    )
  )
  checkit::expect_rule_green("blocks_list", found)
  checkit::expect_rule_green("block_class", found)
})

test_that("a plain function fails block_class", {
  blocks <- list(
    a = block(function(results) return(results), "ci"),
    b = function(results) return(results)
  )
  found <- check_blocks(blocks)
  checkit::expect_rule_red("block_class", found)
  checkit::expect_rule_green("blocks_list", found)
  expect_identical(
    found$detail[found$rule == "block_class"],
    "these elements of blocks are not of the class writeit_block: b. Declare each block with writeit::block()"
  )
})

test_that("NULL fails blocks_list, and block_class gives SKIP", {
  found <- check_blocks(NULL)
  checkit::expect_rule_red("blocks_list", found)
  expect_identical(found$status, c("FAIL", "SKIP"))
  expect_identical(
    found$detail,
    c(
      "blocks is NULL, so there is no block",
      "blocks is not a list with 1 or more elements, so no block to check"
    )
  )
})

test_that("an NA name, an empty name, a name twice, and no names fail blocks_list", {
  blocks <- list(block(fn, "ci"), block(fn, "ci"))
  names(blocks) <- c("a", NA)
  found <- check_blocks(blocks)
  checkit::expect_rule_red("blocks_list", found)
  expect_identical(
    found$detail[1],
    "these elements of blocks have an NA or an empty name: element 2"
  )
  blocks <- list(a = fn, a = fn, 3, b = 1)
  found <- check_blocks(blocks)
  expect_identical(found$status, c("FAIL", "FAIL"))
  expect_identical(
    found$detail[1],
    paste0(
      "these elements of blocks have an NA or an empty name: element 3; ",
      "these names of blocks are there more than once: a"
    )
  )
  found <- check_blocks(list(fn))
  expect_identical(
    found$detail,
    c(
      "blocks has no names. Give each element a name",
      "these elements of blocks are not of the class writeit_block: element 1. Declare each block with writeit::block()"
    )
  )
  for (blocks in list(list(), fn, "a")) {
    found <- check_blocks(blocks)
    expect_identical(found$status, c("FAIL", "SKIP"))
    expect_identical(
      found$detail[1],
      "blocks MUST be a list with 1 or more elements"
    )
  }
})

test_that("a block of another class fails block_class", {
  other <- structure(
    list(fn = fn, format = "ci", items = character(0)),
    class = "pbn_block"
  )
  expect_identical(check_blocks(list(a = other))$status, c("PASS", "FAIL"))
})

test_that("check_blocks neither prints nor stops on odd input", {
  for (x in list(NULL, 1, "a", data.frame(a = 1), list(), list(1, 2))) {
    expect_silent(found <- check_blocks(x))
    expect_identical(found$rule, c("blocks_list", "block_class"))
  }
})
