# A blocks file with the lines `lines` inside list(), and a blocks file of
# the raw values `values`, both removed when the calling test ends. txt()
# parses the R file and does not run it, so a block need not be callable.
local_txt_files <- function(lines, values, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  blocks_file <- file.path(dir, "blocks.R")
  writeLines(c("blocks <- list(", lines, ")"), blocks_file)
  path <- file.path(dir, "blocks.qs2")
  if (!is.null(values)) {
    write_stamped(values, path, blocks_file)
  }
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

# formatters.R with a formatter that returns a data.frame of two columns.
wide <- "wide <- function(x) return(data.frame(a = paste0(\"n\", x$n), b = x$n))"

# Writes the lines `lines` to formatters.R beside the blocks file of `f`.
write_formatters <- function(f, lines) {
  file <- file.path(dirname(f$blocks_file), "formatters.R")
  writeLines(lines, file)
  return(invisible(file))
}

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

test_that("txt() stops on a block that another function declares", {
  f <- local_txt_files(txt_block_lines("pbn::block"), NULL)
  expect_error_full(
    txt("Effect", path = f$path, blocks_file = f$blocks_file),
    paste0(
      f$blocks_file,
      ":1: the element \"Effect\" of blocks is not a call ",
      "writeit::block(fn, format, items)."
    )
  )
})

test_that("a project formatter wins over the house formatter of the same name, from formatters.R beside blocks.R and from formatters_file", {
  f <- local_txt_files(txt_block_lines("writeit::block"), txt_values)
  file <- write_formatters(f, "ci <- function(x) return(paste0(\"own \", x$est))")
  expect_identical(
    txt(
      "Effect",
      path = f$path,
      blocks_file = f$blocks_file
    ),
    "own 0.8"
  )
  other <- file.path(dirname(file), "other.R")
  file.rename(file, other)
  expect_identical(
    txt("Effect", path = f$path, blocks_file = f$blocks_file, formatters_file = other),
    "own 0.8"
  )
  # The house formatter n_pct still formats the block Sample.
  expect_identical(
    txt("Sample", path = f$path, blocks_file = f$blocks_file, formatters_file = other),
    "1,037 (68.7%)"
  )
})

test_that("txt() selects the row and the column of a data.frame formatter, and stops on a missing row or column", {
  f <- local_txt_files(txt_block_lines("writeit::block"), txt_values)
  get_txt <- function(...) {
    return(txt("Table", ..., path = f$path, blocks_file = f$blocks_file))
  }
  write_formatters(f, wide)
  expect_identical(get_txt(row = 2, col = "a"), "n2")
  expect_identical(get_txt(row = 1, col = 1), "n1")
  write_formatters(f, "wide <- function(x) return(data.frame(a = paste0(\"m\", x$n)))")
  expect_identical(
    txt(
      "Table",
      row = 2,
      path = f$path,
      blocks_file = f$blocks_file
    ),
    "m2"
  )
  write_formatters(f, wide)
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
    paste0(f$path, ": the names of the values are \"Effect\", and the names of"),
    fixed = TRUE
  )
  missing <- paste0(f$path, ".absent")
  expect_error(
    txt("Effect", path = missing, blocks_file = f$blocks_file),
    paste0("There is no ", missing, ". Write it with writeit::make_blocks()."),
    fixed = TRUE
  )
})

test_that("txt() gives the message and the line of the parser for a blocks file that does not parse", {
  f <- local_txt_files(txt_block_lines("writeit::block"), txt_values)
  writeLines(c("f <- function(x) return(x)", "blocks <- list(]"), f$blocks_file)
  expect_error_full(
    txt("Effect", path = f$path, blocks_file = f$blocks_file),
    paste0(
      f$blocks_file,
      ":2: R cannot parse this file: 2:16: unexpected ']'."
    )
  )
})

test_that("txt() stops on a blocks file with no list blocks, on an unknown formatter and on a formatter of the wrong shape", {
  f <- local_txt_files(txt_block_lines("writeit::block"), txt_values)
  writeLines("other <- data.frame()", f$blocks_file)
  expect_error(
    txt("Effect", path = f$path, blocks_file = f$blocks_file),
    paste0(f$blocks_file, ":1: the top level of blocks.R holds `other <- data.frame()`"),
    fixed = TRUE
  )
  f <- local_txt_files(txt_block_lines("writeit::block"), txt_values)
  expect_error(
    txt("Table", path = f$path, blocks_file = f$blocks_file),
    paste(
      "There is no formatter wide. The house formatters are ci, p, effect,",
      "n_pct, mean_sd. A project formatter is a function in the file",
      "`formatters_file`, by default formatters.R beside the blocks file."
    ),
    fixed = TRUE
  )
  write_formatters(f, "wide <- function(x) return(\"one\")")
  expect_error(
    txt(
      "Table",
      path = f$path,
      blocks_file = f$blocks_file
    ),
    paste(
      "The formatter wide of the block \"Table\" MUST return a data.frame, or",
      "a character vector with one string for each of the 2 rows of the raw",
      "value."
    ),
    fixed = TRUE
  )
})

test_that("txt() stops on a block with a figure and no format", {
  f <- local_txt_files(
    c(
      "  curve = writeit::block(",
      "    function(results) return(results$curve),",
      "    figure = writeit::figure(\"fig_1_curve\", function(x) x)",
      "  )"
    ),
    list(curve = data.frame(surv = 1))
  )
  expect_error_full(
    txt("curve", path = f$path, blocks_file = f$blocks_file),
    paste0(
      "The block \"curve\" has a figure and no format, so it has no text ",
      "form. Give it a format in ",
      f$blocks_file,
      "."
    )
  )
})

# The contract of the values -------------------------------------------------------

# A project of the writeit layout: manuscript/blocks.R with the blocks timing
# and flow, results/v001/results.qs2 and results/v001/blocks.qs2 of
# make_blocks(). The names of the blocks hold no figure number.
contract_blocks <- function(timing = 1, flow = 2, factor = "") {
  return(c(
    "blocks <- list(",
    "  timing = writeit::block(",
    paste0("    function(results) {"),
    "      d <- results$timing",
    paste0("      d$est <- ", factor, "d$est"),
    "      return(d)",
    "    },",
    "    format = \"ci\",",
    paste0("    figure = writeit::figure(\"fig_", timing, "_timing\", function(x) {"),
    "      return(ggplot2::ggplot(x, ggplot2::aes(lo, est)) + ggplot2::geom_point())",
    "    })",
    "  ),",
    "  flow = writeit::block(",
    "    function(results) return(results$flow),",
    "    format = \"n_pct\",",
    paste0("    figure = writeit::figure(\"fig_", flow, "_flow\", function(x) {"),
    "      return(ggplot2::ggplot(x, ggplot2::aes(n, total)) + ggplot2::geom_point())",
    "    })",
    "  )",
    ")"
  ))
}

local_contract_project <- function(env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(home, "manuscript"))
  p <- list(
    home = home,
    blocks_file = file.path(home, "manuscript", "blocks.R"),
    results = file.path(home, "results", "v001", "results.qs2"),
    path = file.path(home, "results", "v001", "blocks.qs2"),
    output = file.path(home, "results", "v001", "output")
  )
  writeLines(contract_blocks(), p$blocks_file)
  write_test_results(
    p$results,
    list(
      timing = data.frame(est = 0.8, lo = 0.46, hi = 1.16),
      flow = data.frame(n = 12, total = 48)
    )
  )
  make_blocks(p$results, p$blocks_file, p$path, home = dirname(p$results))
  return(p)
}

test_that("a factor of 100 in a function of blocks.R, without a new make_blocks(), stops txt() and fails check_blocks", {
  p <- local_contract_project()
  expect_identical(
    txt("timing", path = p$path, blocks_file = p$blocks_file),
    "0.80 (95% CI 0.46 to 1.16)"
  )
  expect_identical(nrow(rule_check_blocks(p$home, list())), 0L)
  writeLines(contract_blocks(factor = "100 * "), p$blocks_file)
  expect_error_full(
    txt("timing", path = p$path, blocks_file = p$blocks_file),
    paste0(
      p$path,
      ": the code of the values in ",
      p$blocks_file,
      " changed after the values were made. Make the values again with ",
      "writeit::make_blocks()."
    )
  )
  found <- rule_check_blocks(p$home, list())
  expect_identical(
    found,
    data.frame(
      rule = "check_blocks",
      status = "FAIL",
      path = "results/v001/blocks.qs2",
      detail = paste0(
        "results/v001/blocks.qs2: the code of the values in ",
        "manuscript/blocks.R changed after the values were made. Make the ",
        "values again with writeit::make_blocks()"
      )
    )
  )
  make_blocks(p$results, p$blocks_file, p$path, home = dirname(p$results))
  expect_identical(
    txt("timing", path = p$path, blocks_file = p$blocks_file),
    "80.00 (95% CI 0.46 to 1.16)"
  )
  expect_identical(nrow(rule_check_blocks(p$home, list())), 0L)
})

test_that("two swapped figure numbers need a redraw and no make_blocks(), also with only the blocks, and the old files go", {
  skip_without_cairo()
  p <- local_contract_project()
  draw <- function(...) {
    return(basename(draw_blocks(p$path, p$blocks_file, p$output, home = dirname(p$results), ...)))
  }
  book <- "data_behind_figures.xlsx"
  expect_identical(draw(), c(book, "fig_1_timing.pdf", "fig_2_flow.pdf"))
  before <- tools::md5sum(p$path)
  writeLines(contract_blocks(timing = 2, flow = 1), p$blocks_file)
  unlink(p$results)
  expect_identical(
    draw(blocks_only = TRUE),
    c(book, "fig_1_flow.pdf", "fig_2_timing.pdf")
  )
  expect_identical(
    list.files(p$output, all.files = TRUE, no.. = TRUE),
    c(book, "fig_1_flow.pdf", "fig_2_timing.pdf")
  )
  expect_identical(
    openxlsx::getSheetNames(file.path(p$output, book)),
    c("fig_2_timing", "fig_1_flow")
  )
  expect_identical(tools::md5sum(p$path), before)
  expect_identical(
    txt(
      "timing",
      path = p$path,
      blocks_file = p$blocks_file,
      blocks_only = TRUE
    ),
    "0.80 (95% CI 0.46 to 1.16)"
  )
})

test_that("swapped figure numbers and a changed function at once stop txt(), draw_blocks() and check_blocks", {
  skip_without_cairo()
  p <- local_contract_project()
  draw_blocks(p$path, p$blocks_file, p$output, home = dirname(p$results))
  before <- tools::md5sum(list.files(p$output, full.names = TRUE))
  writeLines(
    contract_blocks(timing = 2, flow = 1, factor = "100 * "),
    p$blocks_file
  )
  changed <- "changed after the values were made"
  expect_error(
    txt("flow", path = p$path, blocks_file = p$blocks_file),
    changed,
    fixed = TRUE
  )
  expect_error(
    draw_blocks(p$path, p$blocks_file, p$output, home = dirname(p$results)),
    changed,
    fixed = TRUE
  )
  expect_identical(
    tools::md5sum(list.files(p$output, full.names = TRUE)),
    before
  )
  expect_identical(rule_check_blocks(p$home, list())$status, "FAIL")
})

test_that("a render with resources/ as the working directory reads the values through relative paths, and stops after a change of the results", {
  p <- local_contract_project()
  resources <- file.path(p$home, "manuscript/built/v001_m01/resources")
  dir.create(resources, recursive = TRUE)
  writeLines(
    c(
      "The effect was `r txt(\"timing\", path = \"../../../../results/v001/blocks.qs2\", blocks_file = \"../../../blocks.R\")`."
    ),
    file.path(resources, "paper.Rmd")
  )
  render <- function() {
    withr::local_dir(resources)
    env <- new.env()
    env$txt <- txt
    # An error in inline code stops the render, as in Quarto.
    knitr::knit("paper.Rmd", "paper.md", quiet = TRUE, envir = env)
    return(readLines("paper.md"))
  }
  expect_identical(render(), "The effect was 0.80 (95% CI 0.46 to 1.16).")
  write_test_results(
    p$results,
    list(
      timing = data.frame(est = 80, lo = 0.46, hi = 1.16),
      flow = data.frame(n = 12, total = 48)
    )
  )
  expect_error(render(), "because its md5 differs", fixed = TRUE)
})

test_that("with a different blocks.R in two folders, each reader checks against the path that it got", {
  skip_without_cairo()
  p <- local_contract_project()
  other <- file.path(p$home, "other", "blocks.R")
  dir.create(dirname(other))
  writeLines(contract_blocks(factor = "100 * "), other)
  changed <- paste("the code of the values in", other, "changed after")
  # The working directory holds the other file, and no reader takes it.
  withr::local_dir(dirname(other))
  expect_identical(
    txt("timing", path = p$path, blocks_file = p$blocks_file),
    "0.80 (95% CI 0.46 to 1.16)"
  )
  expect_silent(read_blocks(p$path, p$blocks_file))
  expect_length(draw_blocks(p$path, p$blocks_file, p$output, home = dirname(p$results)), 3)
  expect_error(
    txt("timing", path = p$path, blocks_file = other),
    changed,
    fixed = TRUE
  )
  expect_error(read_blocks(p$path, other), changed, fixed = TRUE)
  expect_error(draw_blocks(p$path, other, p$output, home = dirname(p$results)), changed, fixed = TRUE)
  expect_identical(
    rule_check_blocks(p$home, list(), blocks_file = "other/blocks.R")$status,
    "FAIL"
  )
  expect_identical(nrow(rule_check_blocks(p$home, list())), 0L)
})
