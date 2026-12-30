# A blocks file in a temporary folder with the lines `lines`. It returns its
# path.
local_blocks_file <- function(lines, env = parent.frame()) {
  # dirname() gives the separator "/" on Windows, and tempdir() gives "\\".
  dir <- withr::local_tempdir(.local_envir = env)
  file <- file.path(normalizePath(dir, winslash = "/"), "blocks.R")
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

# make_blocks() of the blocks file `file` on fake_results(), written to
# results.qs2 beside `path`.
# `own` are the lines of the analysis file own.R.
make_on_fake <- function(file, path, own = NULL, ...) {
  results <- file.path(dirname(path), "results.qs2")
  write_test_results(results, fake_results(), own = own)
  return(make_blocks(results, file, path, ..., home = dirname(path)))
}

test_that("make_blocks writes the raw value of each block, in the order of blocks, and read_blocks reads them back", {
  file <- local_blocks_file(c(
    "blocks <- list(",
    "  est = writeit::block(function(results) return(results$estimates), \"ci\"),",
    "  n = writeit::block(function(results) return(results$counts), \"n_pct\")",
    ")"
  ))
  path <- file.path(dirname(file), "blocks.qs2")
  expect_identical(make_on_fake(file, path), path)
  expect_invisible(make_on_fake(file, path))
  expect_identical(
    bare_values(read_blocks(path, file)),
    list(est = fake_results()$estimates, n = fake_results()$counts)
  )
  expect_identical(qs2::qs_read(path), read_blocks(path, file))
})

test_that("a block can call a function of an analysis file", {
  own <- "first_rows <- function(d) return(d[1, , drop = FALSE])"
  file <- local_blocks_file(c(
    "blocks <- list(",
    "  est = writeit::block(",
    "    function(results) return(first_rows(results$estimates)),",
    "    \"ci\"",
    "  )",
    ")"
  ))
  path <- file.path(dirname(file), "blocks.qs2")
  make_on_fake(file, path, own)
  expect_identical(
    bare_values(read_blocks(path, file)),
    list(est = fake_results()$estimates[1, , drop = FALSE])
  )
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
    make_on_fake(file, path),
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
    make_on_fake(file, path),
    paste0(
      "block 1 \"est\" failed, so writeit::make_blocks() wrote no file: it returned an object ",
      "of the class numeric, and a block of writeit::block() MUST return a ",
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
    make_on_fake(file, path),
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
    make_on_fake(file, path),
    paste0(
      "block 1 \"est\" failed, so writeit::make_blocks() wrote no file: ",
      "could not find function \"no_such_fn_x7\". A function of blocks.R ",
      "MUST name the package of each function that it calls, for example ",
      "data.table::data.table(), because writeit attaches no package. ",
      "writeit did not run run.R:1, because the top level holds more than ",
      "functions and constants."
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
  make_on_fake(file, path)
  expect_identical(
    read_blocks(path, file)$second,
    data.frame(added = TRUE, digits = 7L)
  )
  expect_null(getOption("writeit_test_option"))
  expect_identical(getOption("digits"), 7L)
})

test_that("a package that a block loads keeps the options that it sets", {
  skip_if_not_installed("data.table")
  # A new process, because data.table is loaded in the process of the tests.
  got <- callr::r(
    function(keep_options) {
      environment(keep_options) <- globalenv()
      restore <- keep_options()
      loadNamespace("data.table")
      options(digits = 3)
      restore()
      d <- data.table::data.table(x = 1:2)
      d[x == 1]
      return(list(
        set = !is.null(getOption("datatable.optimize")),
        digits = getOption("digits")
      ))
    },
    args = list(keep_options = keep_options)
  )
  expect_true(got$set)
  expect_identical(got$digits, 7L)
})

# The stamp -----------------------------------------------------------------

# Two blocks with names that hold no number, a helper of blocks.R and a helper
# that blocks.R does not hold.
stamp_lines <- c(
  "total <- function(d) return(sum(d$n))",
  "blocks <- list(",
  "  est = writeit::block(",
  "    fn = function(results) return(results$estimates),",
  "    format = \"ci\"",
  "  ),",
  "  n = writeit::block(",
  "    function(results) return(data.frame(n = total(results$counts))),",
  "    \"n_pct\",",
  "    items = c(\"guide:1a\"),",
  "    digits = 3",
  "  )",
  ")"
)

# code_md5 of a blocks file with the lines `lines`.
code_md5 <- function(lines) {
  file <- withr::local_tempfile(fileext = ".R")
  writeLines(lines, file)
  code <- blocks_code(file)
  expect_null(code$fault)
  return(code$md5)
}

# source_md5 of write_test_results() for the results file `file`.
run_md5 <- function(file) {
  return(c(run.R = unname(tools::md5sum(file.path(dirname(file), "run.R")))))
}

# `stamp_lines` with `from` changed to `to`. Expects that a line changed.
changed_lines <- function(from, to, lines = stamp_lines) {
  out <- sub(from, to, lines, fixed = TRUE)
  expect_false(identical(out, lines))
  return(out)
}

test_that("make_blocks stamps the values with the md5 of the results file and of the code, and with the version, scenario, sim and fake of the manifest", {
  file <- local_blocks_file(stamp_lines)
  results <- file.path(dirname(file), "results.qs2")
  path <- file.path(dirname(file), "blocks.qs2")
  write_test_results(results, fake_results())
  make_blocks(results, file, path, home = dirname(path))
  stamp <- attr(qs2::qs_read(path), "writeit_blocks")
  want <- list(
    schema = 2L,
    results_md5 = unname(tools::md5sum(results)),
    results_file = "results.qs2",
    code_md5 = code_md5(stamp_lines),
    source_md5 = run_md5(results),
    run_all = FALSE,
    version = "v001",
    scenario = NULL,
    sim = NULL,
    fake = FALSE,
    manifest_extra = list()
  )
  expect_identical(stamp, want)
  write_test_results(
    results,
    fake_results(),
    scenario = "null",
    sim = 2L,
    fake = TRUE
  )
  make_blocks(results, file, path, home = dirname(path))
  stamp <- attr(qs2::qs_read(path), "writeit_blocks")
  expect_identical(
    stamp[c("version", "scenario", "sim", "fake")],
    list(version = "v001", scenario = "null", sim = 2L, fake = TRUE)
  )
})

test_that("blocks_stamp gives the stamp that make_blocks writes, with each field of the manifest", {
  file <- local_blocks_file(stamp_lines)
  results <- file.path(dirname(file), "results.qs2")
  path <- file.path(dirname(file), "blocks.qs2")
  write_test_results(
    results,
    fake_results(),
    scenario = "null",
    sim = 2L,
    fake = TRUE,
    n_rows_data = 40L
  )
  stamp <- blocks_stamp(results, file)
  expect_identical(
    stamp,
    list(
      schema = 2L,
      results_md5 = unname(tools::md5sum(results)),
      results_file = "results.qs2",
      code_md5 = code_md5(stamp_lines),
      source_md5 = run_md5(results),
      run_all = FALSE,
      version = "v001",
      scenario = "null",
      sim = 2L,
      fake = TRUE,
      manifest_extra = list(n_rows_data = 40L)
    )
  )
  make_blocks(results, file, path, home = dirname(path))
  expect_identical(attr(qs2::qs_read(path), "writeit_blocks"), stamp)
})

test_that("a version NA in the manifest gives a stamp without a version, and make_blocks() and read_blocks() work", {
  file <- local_blocks_file(
    "blocks <- list(est = writeit::block(function(results) results$estimates, \"ci\"))"
  )
  results <- file.path(dirname(file), "results.qs2")
  writeLines("run_all()", file.path(dirname(file), "run.R"))
  write_results(
    list(estimates = data.frame(est = 1, lo = 0, hi = 2)),
    results,
    version = NA_character_,
    source_md5 = run_md5(results)
  )
  expect_no_error(stamp <- blocks_stamp(results, file))
  expect_identical(names(stamp), stamp_fields)
  expect_null(stamp$version)
  path <- file.path(dirname(file), "blocks.qs2")
  make_blocks(results, file, path, home = dirname(path))
  expect_identical(read_blocks(path, file)$est$est, 1)
})

test_that("make_blocks and blocks_stamp stop on an absent results file, a results file without a manifest and a bad manifest field", {
  file <- local_blocks_file(stamp_lines)
  results <- file.path(dirname(file), "results.qs2")
  path <- file.path(dirname(file), "blocks.qs2")
  absent <- paste0(
    "There is no results file ",
    results,
    ". Write it with writeit::write_results()."
  )
  expect_error_full(make_blocks(results, file, path, home = dirname(path)), absent)
  expect_error_full(blocks_stamp(results, file), absent)
  qs2::qs_save(fake_results(), results)
  bare <- paste0(
    results,
    " has no manifest. Write it again with writeit::write_results()."
  )
  expect_error_full(make_blocks(results, file, path, home = dirname(path)), bare)
  expect_error_full(blocks_stamp(results, file), bare)
  write_test_results(results, fake_results(), fake = "yes")
  expect_error_full(
    make_blocks(results, file, path, home = dirname(path)),
    paste0(
      "The manifest of ",
      results,
      " is not valid: the element fake of the stamp MUST be TRUE or FALSE"
    )
  )
  expect_false(file.exists(path))
})

test_that("code_md5 does not change with a comment, a line break, a format, items, a figure, a table or the name of a block", {
  want <- code_md5(stamp_lines)
  same <- list(
    comment = c("# A comment", append(stamp_lines, "  # one more", 6)),
    line_break = changed_lines("return(results$estimates)", "return(\n\n results$estimates )"),
    format = changed_lines("\"ci\"", "\"p\""),
    items = changed_lines("guide:1a", "guide:2b"),
    figure = changed_lines(
      "format = \"ci\"",
      "format = \"ci\", figure = writeit::figure(\"fig_1_a\", function(x) x)"
    ),
    table = changed_lines(
      "format = \"ci\"",
      "format = \"ci\", table = writeit::table_sheet(\"tab_1_x\")"
    ),
    name = changed_lines("  est = ", "  estimate = ")
  )
  for (case in names(same)) {
    expect_identical(code_md5(same[[case]]), want, info = case)
  }
})

test_that("code_md5 changes with the function of a block, its digits, the order, and a function of blocks.R", {
  by_name <- c(
    "get_est <- function(results) return(results$estimates)",
    changed_lines("function(results) return(results$estimates)", "get_est")
  )
  text <- changed_lines("total(results$counts)", "do.call(\"total\", list(results$counts))")
  pairs <- list(
    fn = list(stamp_lines, changed_lines("results$estimates", "results$counts")),
    constant = list(
      stamp_lines,
      changed_lines("total(results$counts)", "100 * total(results$counts)")
    ),
    digits = list(stamp_lines, changed_lines("digits = 3", "digits = 4")),
    helper = list(stamp_lines, changed_lines("sum(d$n)", "sum(d$n) + 1")),
    helper_as_text = list(text, changed_lines("sum(d$n)", "sum(d$n) + 1", text)),
    helper_of_helper = list(
      c("one <- function() return(1)", changed_lines("sum(d$n)", "sum(d$n) * one()")),
      c("one <- function() return(2)", changed_lines("sum(d$n)", "sum(d$n) * one()"))
    ),
    fn_by_name = list(by_name, changed_lines("results$estimates", "results$counts", by_name)),
    function_of_no_block = list(
      stamp_lines,
      c("other <- function(x) return(x)", stamp_lines)
    ),
    name_of_a_function = list(
      stamp_lines,
      changed_lines("total(results", "sum_n(results", changed_lines("total <-", "sum_n <-"))
    ),
    missing_text = list(
      changed_lines("results$estimates", "NA_character_"),
      changed_lines("results$estimates", "\"NA\"")
    ),
    empty_argument = list(
      changed_lines("results$estimates", "results$estimates[1, ]"),
      changed_lines("results$estimates", "results$estimates[, 1]")
    )
  )
  for (case in names(pairs)) {
    expect_false(
      identical(code_md5(pairs[[case]][[1]]), code_md5(pairs[[case]][[2]])),
      info = case
    )
  }
})

test_that("code_md5 tells two different constants of each type of the parser apart, also in the locale C", {
  pairs <- list(
    double = c("0.1", "0.10000000000000002"),
    double_large = c("9007199254740992", "9007199254740994"),
    double_small = c("4.9406564584124654e-324", "9.8813129168249309e-324"),
    double_hex = c("0x10", "0x11"),
    double_hex_fraction = c("0x1.8p3", "0x1.9p3"),
    # 1.7976931348623157e308 is Inf on a Mac with an Arm processor.
    infinite = c("Inf", "1.5e308"),
    not_a_number = c("NaN", "NA"),
    integer = c("100000L", "100001L"),
    integer_hex = c("0x10L", "0x11L"),
    integer_or_double = c("1L", "1"),
    imaginary = c("1i", "1.000000000000001i"),
    imaginary_hex = c("0x10i", "0x11i"),
    complex_or_double = c("0i", "0"),
    logical = c("TRUE", "FALSE"),
    null = c("NULL", "NA"),
    na_logical = c("NA", "NA_integer_"),
    na_integer = c("NA_integer_", "NA_real_"),
    na_double = c("NA_real_", "NA_complex_"),
    na_complex = c("NA_complex_", "NA_character_"),
    na_character = c("NA_character_", "\"NA\""),
    string = c("\"a\"", "\"b\""),
    string_empty = c("\"\"", "\" \""),
    string_or_name = c("\"a\"", "a"),
    string_or_number = c("\"1\"", "1"),
    string_or_integer = c("\"1\"", "1L"),
    string_or_logical = c("\"TRUE\"", "TRUE"),
    string_or_null = c("\"\"", "NULL"),
    escape_newline = c("\"a\\nb\"", "\"a\\\\nb\""),
    escape_tab = c("\"\\t\"", "\" \""),
    escape_byte = c("\"\\xe5\"", "\"<e5>\""),
    escape_octal = c("\"\\101\"", "\"\\102\""),
    escape_unicode = c("\"\\u00e5\"", "\"a\\u030a\""),
    raw_string = c("r\"(a\\nb)\"", "\"a\\nb\""),
    raw_string_brackets = c("r\"(a)\"", "r\"(a )\"")
  )
  # The same string in another notation has the same digest.
  same <- list(
    c("\"\\x41\"", "\"A\""),
    c("\"\\u00e5\"", "\"\\303\\245\""),
    c("r\"(a\\nb)\"", "'a\\\\nb'")
  )
  md5 <- function(constant) {
    return(code_md5(paste0(
      "blocks <- list(a = writeit::block(function(r) return(g(",
      constant,
      ")), \"ci\"))"
    )))
  }
  check <- function(info) {
    for (case in names(pairs)) {
      two <- pairs[[case]]
      # Two different values, by the parser itself.
      values <- lapply(two, function(x) return(parse(text = x)[[1]]))
      expect_false(
        identical(values[[1]], values[[2]], num.eq = FALSE, single.NA = FALSE),
        info = paste(info, case)
      )
      expect_false(identical(md5(two[1]), md5(two[2])), info = paste(info, case))
    }
    for (two in same) {
      expect_identical(md5(two[1]), md5(two[2]), info = paste(info, two[1]))
    }
    return(vapply(unlist(pairs), md5, character(1)))
  }
  utf8 <- check("this locale")
  withr::local_locale(LC_CTYPE = "C")
  expect_identical(check("C"), utf8)
})

test_that("code_md5 takes a number of a function from the text of the file, so it is the same on each platform", {
  md5 <- function(body) {
    return(code_md5(paste0(
      "blocks <- list(a = writeit::block(function(r) {", body, "}, \"ci\"))"
    )))
  }
  differ <- list(
    # R on a Mac with an Arm processor gives Inf for both.
    overflow = c("1.7976931348623157e308", "1.7976931348623159e308"),
    # The parser gives one value, and the last digit differs in the file.
    one_value = c("0.1", "0.10000000000000000001"),
    right_assign = c("3 -> x[2]", "x[3] <- 2"),
    pipe = c("2 |> f(1, y = _)", "f(2, y = 1)"),
    pipe_order = c("1 |> f(2, y = _)", "f(1, y = 2)")
  )
  for (case in names(differ)) {
    expect_false(
      identical(md5(differ[[case]][1]), md5(differ[[case]][2])),
      info = case
    )
  }
  expect_identical(md5("1 -> x"), md5("  1   ->\n x # 2\n"))
  # A number after a letter of two bytes, and of a second function in one line.
  other <- function(a, b, digits = "") {
    return(code_md5(paste0(
      "blocks <- list(a = writeit::block(function(r) g(\"\u00e5\", ", a,
      "), \"ci\"", digits, "), b = writeit::block(function(r) ", b, ", \"ci\"))"
    )))
  }
  all <- c(other(1, 1), other(2, 1), other(1, 2), other(1, 1, ", digits = 3"))
  expect_identical(anyDuplicated(all), 0L)
  withr::local_options(keep.parse.data = FALSE)
  expect_identical(other(1, 1), all[1])
})

test_that("number_text() gives a pinned text for each number, the same on each platform", {
  expect_identical(
    number_text(c(0.1, 1e5, -0, 2^-1074, 2^1023, Inf, -Inf, NaN, NA)),
    c(
      "0.10000000000000001", "100000", "-0", "4.9406564584124654e-324",
      "8.9884656743115795e+307", "Inf", "-Inf", "NaN", "NA"
    )
  )
  expect_identical(number_text(c(100000L, NA)), c("100000", "NA"))
  expect_identical(number_text(complex(real = 1, imaginary = -2)), "1 -2")
})

test_that("a constant outside a function has one digest for the two doubles that two platforms parse from one text", {
  # 747863 / 1e6 is the value of 0.747863 without long double, as on a Mac with an
  # Arm processor. With long double, the last bit differs.
  other <- 0.747863 * (1 + .Machine$double.eps)
  expect_false(other == 0.747863)
  expect_identical(code_tokens(other), code_tokens(747863 / 1e6))
  expect_identical(code_tokens(0.747863), code_tokens(747863 / 1e6))
  expect_false(identical(code_tokens(0.747863), code_tokens(0.747864)))
  # A value keeps each bit.
  expect_false(identical(value_tokens(other), value_tokens(0.747863)))
})

test_that("code_md5 and the digests of the formatters and the figures have a pinned value, with the line ends LF and CR LF", {
  blocks <- c(
    "# A comment.",
    "half <- function(x) {",
    "  note <- \"two",
    "lines\"",
    "  return(0.5 * x)",
    "}",
    "blocks <- list(",
    "  a = writeit::block(",
    "    function(r) return(data.frame(n = half(r$n))),",
    "    format = \"own\",",
    "    figure = writeit::figure(\"fig_1_a\", function(x) x, width = 4.5)",
    "  )",
    ")"
  )
  formatters <- c("own <- function(x) {", "  paste(\"a", "b\", 1e3)", "}")
  got <- lapply(c("\n", "\r\n"), function(end) {
    home <- withr::local_tempdir()
    write <- function(name, lines) {
      file <- file.path(home, name)
      writeBin(charToRaw(paste0(lines, end, collapse = "")), file)
      return(file)
    }
    b <- write("blocks.R", blocks)
    f <- write("formatters.R", formatters)
    # A power of 2 is exact. R parses 1e-300 to another double on a Mac with an Arm
    # processor, which has no long double.
    values <- structure(
      list(a = data.frame(n = c(0.1, 2^-1000), k = c(1L, NA), s = c("a", NA))),
      writeit_blocks = fake_stamp()
    )
    qs2::qs_save(values, file.path(home, "blocks.qs2"))
    results <- write_test_results(file.path(home, "r.qs2"), list(n = data.frame(n = 1)))
    expect_no_error(make_blocks(results, b, file.path(home, "made.qs2"), home = home))
    return(c(
      code = blocks_code(b)$md5,
      figure = drawn_items(values, b, f)$digest[1],
      pdf = drawn_items(values, b, f)$digest[2],
      formatters = tokens_md5(all_tokens(formatters_code(f)$tokens)),
      rendered = rendered_record(home, "blocks.R", "blocks.qs2", NULL)[["code"]],
      numbers = rendered_record(home, "blocks.R", "blocks.qs2", NULL)[["numbers"]]
    ))
  })
  expect_identical(got[[2]], got[[1]])
  # A platform or a version of R that gives another value breaks the check of a
  # draft that another computer built.
  expect_identical(
    got[[1]],
    c(
      code = "a8e627ded62c8374e9922df4d6c70359",
      figure = "16ddb3ed25df33a58e4d39b1eacaa542",
      pdf = "824d8a9a0d571eb32e97a8e66d8ff1c4",
      formatters = "a87a5a983adb7bab1591367cbd535daa",
      rendered = "5c13a3f2c9481d823bf8ef5b8aba6d2c",
      numbers = "4cd4a05964f65567747aef7a382299f1"
    )
  )
})

test_that("a change of the imaginary part of a constant changes the value, and the readers stop", {
  lines <- "blocks <- list(a = writeit::block(function(r) return(data.frame(est = as.numeric(Im(1i) > 1))), \"ci\"))"
  file <- local_blocks_file(lines)
  path <- file.path(dirname(file), "blocks.qs2")
  make_on_fake(file, path)
  expect_identical(read_blocks(path, file)$a$est, 0)
  writeLines(sub("1i", "1.000000000000001i", lines, fixed = TRUE), file)
  expect_error(read_blocks(path, file), "changed after the values were made", fixed = TRUE)
  make_on_fake(file, path)
  expect_identical(read_blocks(path, file)$a$est, 1)
})

test_that("code_md5 changes with the order of two blocks", {
  two <- function(a, b) {
    return(code_md5(c(
      "blocks <- list(",
      paste0("  x = writeit::block(function(r) r$", a, ", \"ci\"),"),
      paste0("  y = writeit::block(function(r) r$", b, ", \"ci\")"),
      ")"
    )))
  }
  expect_false(identical(two("a", "b"), two("b", "a")))
})

test_that("code_md5 is the same in this session, in Rscript with the locale C, with keep.source, with other options, in knitr and after the code ran byte-compiled", {
  lines <- changed_lines("sum(d$n)", "sum(d$n) * 100000 + 0.1 + 1e-15")
  lines <- changed_lines("results$estimates", "\"\u00e5 \u2265\"", lines)
  file <- local_blocks_file("")
  writeLines(enc2utf8(lines), file, useBytes = TRUE)
  want <- blocks_code(file)$md5
  withr::local_options(
    keep.source = TRUE,
    scipen = 50,
    digits = 3,
    OutDec = ",",
    warn = -1
  )
  expect_identical(blocks_code(file)$md5, want)
  withr::local_options(OutDec = ".")
  blocks <- sourced_blocks(file, globalenv())
  compiler <- asNamespace("compiler")
  compiled <- compiler$cmpfun(blocks$n$fn)
  expect_identical(compiled(fake_results())$n, 40 * 100000 + 0.1 + 1e-15)
  expect_identical(blocks_code(file)$md5, want)
  # In knitr.
  rmd <- file.path(dirname(file), "doc.Rmd")
  writeLines(c("```{r}", "got <- blocks_code(file)$md5", "```"), rmd)
  env <- list2env(list(blocks_code = blocks_code, file = file))
  knitr::knit(rmd, file.path(dirname(file), "doc.md"), quiet = TRUE, envir = env)
  expect_identical(env$got, want)
  # In a new R session. The function takes its helpers from the environment of
  # this package, so the test needs no installed copy.
  got <- callr::r(
    function(file, code) {
      env <- new.env()
      for (n in names(code)) {
        env[[n]] <- code[[n]]
        if (is.function(env[[n]])) {
          environment(env[[n]]) <- env
        }
      }
      return(env$blocks_code(file)$md5)
    },
    args = list(file = file, code = as.list(environment(blocks_code))),
    env = c(callr::rcmd_safe_env(), LC_ALL = "C")
  )
  expect_identical(got, want)
})

# The shape of blocks.R ------------------------------------------------------------

shape_own <- "f <- function(results) return(results$estimates)"
shape_blocks <- "blocks <- list(est = writeit::block(f, \"ci\"))"
shape_top <- "the top level of blocks.R holds "

# Each forbidden shape: its lines, the line of the fault and the text of the
# fault. R runs each file but the last two without an error, because own.R
# of the test holds f and elsewhere.
forbidden_shapes <- list(
  "a call such as rm(f)" = list(
    c(shape_own, "rm(f)", shape_blocks),
    2,
    paste0(shape_top, "`rm(f)`")
  ),
  "a call such as source()" = list(
    c(shape_own, "source(tempfile_of_test)", shape_blocks),
    2,
    paste0(shape_top, "`source(tempfile_of_test)`")
  ),
  "a constant that is a call of another function" = list(
    c("k <- Sys.time()", shape_own, shape_blocks),
    1,
    paste0(shape_top, "`k <- Sys.time()`")
  ),
  "a function that is no function(...)" = list(
    c("f <- identity", shape_blocks),
    1,
    paste0(shape_top, "`f <- identity`")
  ),
  "a change of a part of blocks" = list(
    c(shape_own, shape_blocks, "blocks$est$fn <- function(results) return(results$counts)"),
    3,
    paste0(shape_top, "`blocks$est$fn")
  ),
  "a definition with <<-" = list(
    c(sub("<-", "<<-", shape_own, fixed = TRUE), shape_blocks),
    1,
    paste0(shape_top, "`f <<-")
  ),
  "a second assignment of a name" = list(
    c(shape_own, "f <- function(results) return(results$counts)", shape_blocks),
    2,
    "f is assigned here and on line 1. Assign each name once"
  ),
  "a function after blocks" = list(
    c("# A comment.", shape_blocks, shape_own),
    2,
    "the element \"est\" of blocks has a fn that is not a function"
  ),
  "a second blocks" = list(
    c(shape_own, shape_blocks, shape_blocks),
    3,
    "blocks is assigned here and on line 2. Assign each name once"
  ),
  "a fn from another file" = list(
    "blocks <- list(est = writeit::block(elsewhere, \"ci\"))",
    1,
    "the element \"est\" of blocks has a fn that is not a function"
  ),
  "a function with the name of a builder" = list(
    c("list <- function(...) return(base::list(...))", shape_own, shape_blocks),
    1,
    "the top level of blocks.R assigns list, which builds blocks"
  ),
  "a figure that runs other code" = list(
    c(shape_own, sub("\"ci\"", "\"ci\", figure = {f <- elsewhere; NULL}", shape_blocks, fixed = TRUE)),
    2,
    "the element \"est\" of blocks has a figure or a table that is not a call writeit::figure()"
  ),
  "digits that are a name" = list(
    c(shape_own, sub("\"ci\"", "\"ci\", digits = three", shape_blocks, fixed = TRUE)),
    2,
    "the element \"est\" of blocks has digits that are not one whole number"
  ),
  "a format that is a name" = list(
    c(shape_own, sub("\"ci\"", "ci_name", shape_blocks, fixed = TRUE)),
    2,
    "the element \"est\" of blocks has a format that is not one string"
  ),
  "items that are a call" = list(
    c(shape_own, sub("\"ci\"", "\"ci\", items = character(0)", shape_blocks, fixed = TRUE)),
    2,
    "the element \"est\" of blocks has items that are not one literal string"
  ),
  "a block that is no call writeit::block()" = list(
    c(shape_own, sub("writeit::block", "block", shape_blocks, fixed = TRUE)),
    2,
    "the element \"est\" of blocks is not a call writeit::block("
  ),
  "a file without blocks" = list(
    shape_own,
    1,
    "this file has no assignment blocks <- list(...)"
  ),
  "a file that R cannot parse" = list(
    c(shape_own, "blocks <- list(]", shape_own),
    2,
    "R cannot parse this file: 2:16: unexpected ']'"
  )
)

# make_checklists() on blocks.R and blocks.qs2 of `home`, with a checklist whose
# one result item no block names, and a draft.
shape_checklist <- function(home) {
  write_lines(
    home,
    "guidelines/guide.yml",
    c(
      "id: guide",
      "title: A guide",
      "items:",
      "  - item: \"1\"",
      "    section: Results",
      "    topic: Effect",
      "    kind: result",
      "    text: Give the effect"
    )
  )
  write_lines(home, "draft/paper.md", c("# Results", "", "Text."))
  return(make_checklists(
    "draft",
    blocks_file = "blocks.R",
    blocks_values = "blocks.qs2",
    home = home,
    layout = "flat",
    rendered = FALSE
  ))
}

for (shape in names(forbidden_shapes)) {
  test_that(paste0("forbidden shape: ", shape, " stops make_blocks(), blocks_stamp() and each reader with its line, and fails blocks_list"), {
    bad <- forbidden_shapes[[shape]]
    own <- c(
      shape_own,
      "elsewhere <- function(results) return(results$estimates)",
      "block <- function(...) return(writeit::block(...))",
      "three <- 3",
      "ci_name <- \"ci\"",
      "tempfile_of_test <- file.path(R.home(\"doc\"), \"none.R\")"
    )
    file <- local_blocks_file(c(shape_own, shape_blocks))
    path <- file.path(dirname(file), "blocks.qs2")
    # The values of a file with the right shape, which the reader accepts.
    make_on_fake(file, path, own, run_all = TRUE)
    expect_silent(read_blocks(path, file))
    expect_identical(shape_checklist(dirname(file))$Status, "no block")
    before <- tools::md5sum(path)
    writeLines(bad[[1]], file)
    message <- paste0(file, ":", bad[[2]], ": ", bad[[3]])
    results <- file.path(dirname(file), "results.qs2")
    # Each call gives its own failure, so one call that does not stop hides no
    # other.
    calls <- list(
      make_blocks = function() return(make_on_fake(file, path, own, run_all = TRUE)),
      blocks_stamp = function() return(blocks_stamp(results, file)),
      read_blocks = function() return(read_blocks(path, file)),
      txt = function() return(txt("est", path = path, blocks_file = file)),
      draw_blocks = function() {
        return(draw_blocks(path, file, file.path(dirname(file), "output"), home = dirname(file)))
      },
      make_checklists = function() return(shape_checklist(dirname(file)))
    )
    for (call in names(calls)) {
      got <- tryCatch(
        {
          calls[[call]]()
          "no error"
        },
        error = function(e) return(conditionMessage(e))
      )
      expect_true(
        grepl(message, got, fixed = TRUE),
        info = paste0(call, "() gave: ", got)
      )
    }
    expect_identical(tools::md5sum(path), before)
    # The rule blocks_list.
    home <- dirname(file)
    dir.create(file.path(home, "results", "v001"), recursive = TRUE)
    found <- rule_blocks_list_static(
      home,
      list(code = character(0)),
      blocks_file = "blocks.R"
    )
    expect_identical(unique(found$status), "FAIL")
    expect_true(any(startsWith(
      found$detail,
      paste0("blocks.R:", bad[[2]], ": ", bad[[3]])
    )))
  })
}

test_that("blocks.R holds functions, comments and blocks, and make_blocks runs no line of a file of another shape", {
  lines <- c(
    "# A comment.",
    "helper = function(d) return(d[1, , drop = FALSE])",
    "draw_f <- function(x) return(x)",
    shape_own,
    "blocks <- list(",
    "  a = writeit::block(f, \"ci\", figure = writeit::figure(\"fig_1_a\", draw_f, formats = c(\"pdf\", \"png\"))),",
    "  b = writeit::block(function(results) return(helper(f(results))), \"ci\", table = writeit::table_sheet(\"tab_1_x\"))",
    ")",
    "later <- function(x) return(x)"
  )
  file <- local_blocks_file(lines)
  path <- file.path(dirname(file), "blocks.qs2")
  make_on_fake(file, path)
  expect_identical(names(read_blocks(path, file)), c("a", "b"))
  touched <- file.path(dirname(file), "touched")
  writeLines(c(paste0("file.create(\"", touched, "\")"), lines), file)
  err <- tryCatch(make_on_fake(file, path), error = function(e) return(e))
  expect_false(file.exists(touched))
  expect_match(conditionMessage(err), "`file.create(", fixed = TRUE)
})

test_that("a function list() of an analysis file does not build blocks", {
  own <- c(
    "list <- function(...) {",
    "  return(base::list(est = writeit::block(function(results) return(results$counts), \"ci\")))",
    "}"
  )
  file <- local_blocks_file(c(shape_own, shape_blocks))
  path <- file.path(dirname(file), "blocks.qs2")
  make_on_fake(file, path, own, run_all = TRUE)
  expect_identical(read_blocks(path, file)$est, fake_results()$estimates)
})

test_that("make_blocks and blocks_stamp stop on an absent blocks file", {
  absent <- file.path(withr::local_tempdir(), "none.R")
  path <- file.path(dirname(absent), "blocks.qs2")
  message <- paste0("there is no blocks file ", absent)
  expect_error_full(
    make_on_fake(absent, path),
    paste0(message, ", so writeit::make_blocks() wrote no file.")
  )
  expect_error_full(blocks_stamp("results.qs2", absent), message)
  expect_false(file.exists(path))
})

test_that("make_blocks rounds each double column of a block with digits, and keeps an integer column and a date", {
  file <- local_blocks_file(c(
    "blocks <- list(",
    "  a = writeit::block(",
    "    function(results) {",
    "      return(data.frame(",
    "        i = c(12345L, 2L),",
    "        x = c(1.23456, 98765.4),",
    "        d = as.Date(c(\"2026-12-21\", \"2026-12-22\"))",
    "      ))",
    "    },",
    "    \"ci\",",
    "    digits = 2",
    "  )",
    ")"
  ))
  path <- file.path(dirname(file), "blocks.qs2")
  make_on_fake(file, path)
  expect_identical(
    read_blocks(path, file)$a,
    data.frame(
      i = c(12345L, 2L),
      x = c(1.2, 99000),
      d = as.Date(c("2026-12-21", "2026-12-22"))
    )
  )
  d <- data.table::data.table(i = c(12345L, 2L), x = c(1.23456, 98765.4))
  expect_equal(
    round_doubles(d, 2),
    data.table::data.table(i = c(12345L, 2L), x = c(1.2, 99000))
  )
  expect_identical(d$x, c(1.23456, 98765.4))
})

test_that("write_blocks writes the stamp of the caller, and keeps another attribute", {
  path <- withr::local_tempfile(fileext = ".qs2")
  values <- structure(list(est = fake_results()$estimates), note = "kept")
  expect_identical(write_blocks(values, path, fake_stamp(sim = 3)), path)
  read <- qs2::qs_read(path)
  expect_identical(attr(read, "writeit_blocks"), fake_stamp(sim = 3))
  expect_identical(bare_values(read), values)
  # The stamp of the call replaces that of the values.
  write_blocks(read, path, fake_stamp(version = "v002"))
  expect_identical(attr(qs2::qs_read(path), "writeit_blocks")$version, "v002")
})

test_that("write_blocks stops on a stamp that is not valid", {
  path <- withr::local_tempfile(fileext = ".qs2")
  values <- list(a = data.frame(x = 1))
  expect_error(write_blocks(values, path), "\"stamp\" is missing", fixed = TRUE)
  expect_error_full(
    write_blocks(values, path, fake_stamp()[-1]),
    paste0(
      "the stamp MUST be a list with the elements schema, results_md5, ",
      "results_file, code_md5, source_md5, run_all, version, scenario, sim, ",
      "fake, manifest_extra, as writeit::blocks_stamp() gives."
    )
  )
  bad <- list(
    schema = 1L,
    results_md5 = "abc",
    results_file = "/results.qs2",
    code_md5 = NULL,
    source_md5 = c("ffeeddccbbaa99887766554433221100"),
    run_all = NA,
    version = 1,
    scenario = c("a", "b"),
    sim = 1.5,
    fake = NA,
    manifest_extra = list(1)
  )
  expect_identical(names(bad), stamp_fields)
  for (n in names(bad)) {
    stamp <- fake_stamp()
    stamp[n] <- list(bad[[n]])
    expect_error(
      write_blocks(values, path, stamp),
      paste("the element", n, "of the stamp MUST be"),
      fixed = TRUE
    )
  }
  expect_error_full(
    write_blocks(values, path, NULL),
    paste0(
      "the values have no attribute writeit_blocks, so nothing tells which ",
      "results and which code they come from. Make the values again with ",
      "writeit::make_blocks()."
    )
  )
  expect_false(file.exists(path))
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
      write_blocks(values, path, fake_stamp()),
      paste0(
        "values MUST be a list, not a data.frame, with a unique name for ",
        "each element that is not NA and not empty."
      ),
      fixed = TRUE
    )
  }
  expect_false(file.exists(path))
})
