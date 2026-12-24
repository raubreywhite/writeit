# figure(), table_sheet(), block(figure, digits, table), draw_blocks() and
# bin_counts(). The cases of figure(), table_sheet(), the drawing, the
# workbooks and bin_counts() come from the tests of pbn.

# The lines of blocks.R with the block est and its figure `figure`, the block
# rows with no figure, and the block tab with the table `table`. `extra` are
# more arguments of the figure, as code.
draw_lines <- function(figure = "fig_1_est", table = "tab_1_est", extra = "") {
  return(c(
    "blocks <- list(",
    "  est = writeit::block(",
    "    function(results) return(results$models),",
    "    format = \"wide\",",
    if (!is.null(figure)) {
      c(
        paste0("    figure = writeit::figure(\"", figure, "\", function(x) {"),
        "      return(ggplot2::ggplot(x, ggplot2::aes(term, est)) + ggplot2::geom_point())",
        paste0("    }, width = 4, height = 3", extra, ")")
      )
    } else {
      "    figure = NULL"
    },
    "  ),",
    "  rows = writeit::block(",
    "    function(results) return(data.frame(rows = nrow(results$models))),",
    "    format = \"wide\"",
    "  ),",
    "  tab = writeit::block(",
    "    function(results) return(results$models),",
    "    format = \"wide\",",
    if (!is.null(table)) {
      paste0("    table = writeit::table_sheet(\"", table, "\")")
    } else {
      "    figure = NULL"
    },
    "  )",
    ")"
  ))
}

# formatters.R with a formatter that returns a data.frame.
draw_formatters <- c(
  "wide <- function(x) {",
  "  return(data.frame(term = x$term, estimate = sprintf(\"%.2f\", x$est)))",
  "}"
)

draw_models <- data.frame(term = c("a", "b"), est = c(0.126, 0.5))

# A project with the blocks `lines`: the paths of blocks.R, results.qs2,
# blocks.qs2 and the output folder. `...` are manifest fields.
local_draw_project <- function(
  lines = draw_lines(),
  ...,
  env = parent.frame()
) {
  # figure() draws a PDF by default.
  skip_without_cairo()
  home <- withr::local_tempdir(.local_envir = env)
  p <- list(
    blocks_file = file.path(home, "blocks.R"),
    results = file.path(home, "results.qs2"),
    path = file.path(home, "blocks.qs2"),
    output = file.path(home, "output"),
    record = file.path(home, "output.drawn.tsv")
  )
  writeLines(lines, p$blocks_file)
  writeLines(draw_formatters, file.path(home, "formatters.R"))
  write_test_results(p$results, list(models = draw_models), ...)
  make_blocks(p$results, p$blocks_file, p$path, home = home)
  return(p)
}

# draw_blocks() on the project `p`, and the names of the files that it wrote.
draw_on <- function(p) {
  return(basename(draw_blocks(
    p$path,
    p$blocks_file,
    p$output,
    home = dirname(p$path)
  )))
}

# The names of the files in the output folder of `p`, hidden files too.
output_of <- function(p) {
  return(list.files(p$output, all.files = TRUE, no.. = TRUE))
}

# Each sheet of the workbook `file` as a data.frame, named by sheet.
read_book <- function(file) {
  sheets <- openxlsx::getSheetNames(file)
  out <- lapply(sheets, function(s) return(openxlsx::read.xlsx(file, s)))
  return(stats::setNames(out, sheets))
}

# The md5 of each file in the output folder of `p` and of the record.
state_of <- function(p) {
  files <- c(
    list.files(p$output, full.names = TRUE, all.files = TRUE, no.. = TRUE),
    p$record
  )
  return(tools::md5sum(files[file.exists(files)]))
}

figure_book <- "data_behind_figures.xlsx"

test_that("figure() returns a writeit_figure, and stops on a bad name, fn, size or format", {
  fn <- function(x) return(NULL)
  f <- figure("fig_1_est", fn)
  expect_identical(
    f,
    structure(
      list(name = "fig_1_est", fn = fn, width = 7, height = 5, formats = "pdf"),
      class = "writeit_figure"
    )
  )
  expect_s3_class(figure("fig_s2_a_b", fn), "writeit_figure")
  expect_s3_class(figure("fig_ed3_x", fn), "writeit_figure")
  bad <- list(
    "figure_1",
    "fig_0_x",
    "fig_1_X",
    "fig_1_",
    "fig_1-x",
    "fig_x",
    c("fig_1_a", "fig_2_b"),
    NA_character_,
    1
  )
  for (name in bad) {
    expect_error_full(
      figure(name, fn),
      paste0(
        "`name` must be one name fig_N_<name>, fig_sN_<name> or ",
        "fig_edN_<name>, with lower-case letters, digits and _ only."
      )
    )
  }
  # An Excel sheet name has at most 31 characters.
  expect_s3_class(
    figure(paste0("fig_1_", strrep("a", 25)), fn),
    "writeit_figure"
  )
  expect_error(
    figure(paste0("fig_1_", strrep("a", 26)), fn),
    "`name` has 32 characters",
    fixed = TRUE
  )
  expect_error(figure("fig_1_x", "plot"), "`fn` must be a function")
  expect_error(figure("fig_1_x", fn, width = 0), "`width` and `height`")
  expect_error(figure("fig_1_x", fn, height = NA), "`width` and `height`")
  expect_identical(
    figure("fig_1_x", fn, formats = c("pdf", "png"))$formats,
    c("pdf", "png")
  )
  for (formats in list("svg", character(0), c("pdf", "pdf"), NA_character_)) {
    expect_error_full(
      figure("fig_1_x", fn, formats = formats),
      "`formats` must be \"pdf\", \"png\" or both."
    )
  }
})

test_that("table_sheet() returns a writeit_table, and stops on a bad name", {
  expect_identical(
    table_sheet("tab_s2_est"),
    structure(list(name = "tab_s2_est"), class = "writeit_table")
  )
  form <- paste(
    "`name` must be tab_N_<name>, tab_sN_<name> or tab_edN_<name>, such as",
    "tab_1_weekly, with lower-case letters, digits and _ only."
  )
  bad <- list(
    "tab_1",
    "tab_s2",
    "tab_1_",
    "tab_1_A",
    "fig_1_x",
    "tab_0_x",
    NA_character_
  )
  for (name in bad) {
    expect_error_full(table_sheet(name), form)
  }
  long <- paste0("tab_1_", strrep("a", 25))
  expect_identical(table_sheet(long)$name, long)
  expect_error_full(
    table_sheet(paste0(long, "a")),
    paste(
      "`name` has 32 characters. It is the name of a sheet of tables.xlsx, and",
      "Excel allows at most 31."
    )
  )
})

test_that("draw_blocks() stops on two tables with one number", {
  p <- local_draw_project()
  lines <- draw_lines(table = "tab_1_est")
  at <- grep("rows = nrow", lines)
  lines[
    at + 1
  ] <- "    format = \"wide\", table = writeit::table_sheet(\"tab_1_rows\")"
  writeLines(lines, p$blocks_file)
  expect_error_full(
    draw_on(p),
    paste(
      "More than one table has the number of tab_1: tab_1_rows and tab_1_est.",
      "Give each table a number of its own."
    )
  )
})

test_that("block() takes a figure, digits and a table, and stops on another object", {
  fn <- function(results) return(results$x)
  f <- figure("fig_1_x", function(x) return(NULL))
  s <- table_sheet("tab_1_est")
  b <- block(fn, "ci", figure = f, digits = 3, table = s)
  expect_identical(
    names(b),
    c("fn", "format", "items", "figure", "digits", "table")
  )
  expect_identical(b$figure, f)
  expect_identical(b$digits, 3L)
  expect_identical(b$table, s)
  expect_error_full(
    block(fn, "ci", figure = function(x) return(NULL)),
    "`figure` must be a writeit::figure(), a writeit::external() or NULL."
  )
  expect_error_full(
    block(fn, "ci", table = "tab_1_est"),
    "`table` must be a writeit::table_sheet(), a writeit::external() or NULL."
  )
  for (digits in list(0, 2.5, "3", c(1, 2))) {
    expect_error_full(
      block(fn, "ci", digits = digits),
      "`digits` must be a whole number of 1 or more, or NULL."
    )
  }
})

test_that("draw_blocks() draws each figure, writes its raw value as a sheet, and writes the formatted value of each table as a sheet", {
  p <- local_draw_project()
  expect_invisible(draw_blocks(
    p$path,
    p$blocks_file,
    p$output,
    home = dirname(p$path)
  ))
  expect_identical(output_of(p), c(figure_book, "fig_1_est.pdf", "tables.xlsx"))
  # The raw numbers, not rounded.
  expect_equal(
    read_book(file.path(p$output, figure_book)),
    list(fig_1_est = data.frame(term = c("a", "b"), est = c(0.126, 0.5)))
  )
  expect_equal(
    read_book(file.path(p$output, "tables.xlsx")),
    list(
      tab_1_est = data.frame(term = c("a", "b"), estimate = c("0.13", "0.50"))
    )
  )
  expect_identical(
    rawToChar(readBin(file.path(p$output, "fig_1_est.pdf"), "raw", 4)),
    "%PDF"
  )
  # The names pass the rule of the output names.
  expect_true(all(is_output_name(output_of(p))))
})

# The names of the output files of `p` that draw_on() writes. The time of each
# file is set to 2020 before, because a workbook written twice in one second
# has the same md5.
drawn_again <- function(p) {
  Sys.setFileTime(
    list.files(p$output, full.names = TRUE),
    as.POSIXct("2020-01-01", tz = "UTC")
  )
  draw_on(p)
  files <- list.files(p$output, full.names = TRUE)
  return(basename(files[format(file.mtime(files), "%Y", tz = "UTC") != "2020"]))
}

test_that("a second draw_blocks() without a change leaves each file and the record as they are", {
  p <- local_draw_project()
  draw_on(p)
  before <- state_of(p)
  expect_identical(drawn_again(p), character(0))
  expect_identical(state_of(p), before)
  expect_identical(draw_on(p), c(figure_book, "fig_1_est.pdf", "tables.xlsx"))
})

test_that("draw_blocks() writes again the files whose digest changed and an absent file, and no other", {
  p <- local_draw_project()
  draw_on(p)
  # Another formatter changes the figure too, which can call a formatter.
  writeLines(
    sub("%.2f", "%.1f", draw_formatters, fixed = TRUE),
    file.path(dirname(p$blocks_file), "formatters.R")
  )
  every <- c(figure_book, "fig_1_est.pdf", "tables.xlsx")
  expect_identical(drawn_again(p), every)
  expect_identical(
    read_book(file.path(p$output, "tables.xlsx"))$tab_1_est$estimate,
    c("0.1", "0.5")
  )
  # Another figure function changes the figure and its workbook only.
  writeLines(
    sub("aes(term, est)", "aes(term, -est)", draw_lines(), fixed = TRUE),
    p$blocks_file
  )
  expect_identical(drawn_again(p), c(figure_book, "fig_1_est.pdf"))
  # An absent file comes back, and the others stay.
  unlink(file.path(p$output, "fig_1_est.pdf"))
  expect_identical(drawn_again(p), "fig_1_est.pdf")
})

test_that("value_tokens() tells values, types, names and attributes apart, and gives one result for a data.frame that qs2 read back", {
  x <- data.frame(a = c("x", NA), b = c(0.1, 2))
  different <- list(
    x,
    data.frame(a = c("x", "NA"), b = c(0.1, 2)),
    data.frame(a = c("x", NA), b = c(0.1 + 1e-16, 2) + 1e-15),
    data.frame(a = c("x", NA), c = c(0.1, 2)),
    data.frame(a = factor(c("x", NA)), b = c(0.1, 2)),
    data.frame(a = factor(c("x", NA), levels = c("y", "x")), b = c(0.1, 2)),
    data.frame(a = 1:2),
    data.frame(a = c(1, 2)),
    data.frame(a = c(TRUE, FALSE)),
    data.frame(a = as.Date(c(1, 2)))
  )
  md5 <- vapply(
    different,
    function(v) return(tokens_md5(value_tokens(v))),
    character(1)
  )
  expect_identical(anyDuplicated(md5), 0L)
  path <- withr::local_tempfile()
  skip_if_not_installed("data.table")
  for (v in c(different, list(data.table::data.table(a = 1:2)))) {
    qs2::qs_save(v, path)
    expect_identical(value_tokens(qs2::qs_read(path)), value_tokens(v))
  }
})

test_that("formats writes a PNG beside the PDF, and a format that is gone leaves no file", {
  p <- local_draw_project(draw_lines(extra = ", formats = c(\"pdf\", \"png\")"))
  expect_identical(
    draw_on(p),
    c(figure_book, "fig_1_est.pdf", "fig_1_est.png", "tables.xlsx")
  )
  expect_identical(
    readBin(file.path(p$output, "fig_1_est.png"), "raw", 8),
    as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a))
  )
  writeLines(draw_lines(), p$blocks_file)
  draw_on(p)
  expect_identical(output_of(p), c(figure_book, "fig_1_est.pdf", "tables.xlsx"))
})

# A workbook with the sheet `sheet`, as the analysis writes one.
analysis_book <- function(file, sheet) {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, sheet)
  openxlsx::writeData(wb, sheet, data.frame(mine = 1:2))
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  return(invisible(file))
}

test_that("a redraw removes the files and the sheets with an old number, and no file of the analysis", {
  p <- local_draw_project()
  dir.create(p$output)
  mine <- c("fig_9_map.pdf", "nonum_n.txt", ".hidden")
  for (f in mine) {
    writeLines("mine", file.path(p$output, f))
  }
  draw_on(p)
  writeLines(draw_lines("fig_2_est", "tab_2_est"), p$blocks_file)
  draw_on(p)
  expect_setequal(
    output_of(p),
    c(mine, figure_book, "tables.xlsx", "fig_2_est.pdf")
  )
  for (f in mine) {
    expect_identical(readLines(file.path(p$output, f)), "mine")
  }
  expect_identical(
    names(read_book(file.path(p$output, figure_book))),
    "fig_2_est"
  )
  expect_identical(
    names(read_book(file.path(p$output, "tables.xlsx"))),
    "tab_2_est"
  )
  # Without a figure and a table, only the files of the analysis stay.
  writeLines(draw_lines(NULL, NULL), p$blocks_file)
  expect_identical(draw_on(p), character(0))
  expect_setequal(output_of(p), mine)
  expect_false(file.exists(p$record))
})

test_that("a workbook goes when no block needs a sheet of it", {
  p <- local_draw_project()
  draw_on(p)
  writeLines(draw_lines(table = NULL), p$blocks_file)
  draw_on(p)
  expect_identical(output_of(p), c(figure_book, "fig_1_est.pdf"))
})

test_that("the record beside the output folder names each file with its md5, and draw_blocks() stops on a file that is no record", {
  p <- local_draw_project()
  draw_on(p)
  files <- c(figure_book, "fig_1_est.pdf", "tables.xlsx")
  expect_identical(
    readLines(p$record),
    c(
      "name\tmd5\titem\tdigest",
      paste(
        files,
        unname(tools::md5sum(file.path(p$output, files))),
        c("fig_1_est", "fig_1_est", "tab_1_est"),
        drawn_items(
          read_blocks(p$path, p$blocks_file),
          p$blocks_file,
          file.path(dirname(p$blocks_file), "formatters.R")
        )$digest,
        sep = "\t"
      )
    )
  )
  # A folder with a slash at its end has the same record.
  draw_blocks(
    p$path,
    p$blocks_file,
    paste0(p$output, "/"),
    home = dirname(p$path)
  )
  expect_identical(output_of(p), files)
  outside <- file.path(dirname(p$output), "mine.txt")
  writeLines("mine", outside)
  md5 <- unname(tools::md5sum(outside))
  bad <- list(
    "other",
    # The record of an older writeit.
    c("name\tmd5", paste0("fig_1_est.pdf\t", md5)),
    c(drawn_header, paste0("fig_1_est.pdf\tabc\tfig_1_est\t", md5)),
    c(drawn_header, paste("../mine.txt", md5, "fig_1_est", md5, sep = "\t"))
  )
  for (lines in bad) {
    writeLines(lines, p$record)
    before <- state_of(p)
    expect_error(
      draw_on(p),
      "is not a record of writeit::draw_blocks()",
      fixed = TRUE
    )
    expect_identical(state_of(p), before)
  }
  expect_true(file.exists(outside))
})

test_that("draw_blocks() stops on a figure or a workbook that something else replaced, names it, and changes no file", {
  replace <- list(
    fig_1_est.pdf = function(file) return(writeLines("mine", file)),
    tables.xlsx = function(file) return(analysis_book(file, "tab_1_est")),
    data_behind_figures.xlsx = function(file) {
      return(analysis_book(file, "fig_1_est"))
    }
  )
  # The file is still needed, or no block names it any more.
  blocks <- list(
    needed = draw_lines(),
    gone = draw_lines(NULL, NULL)
  )
  for (name in names(replace)) {
    for (case in names(blocks)) {
      p <- local_draw_project()
      draw_on(p)
      file <- file.path(p$output, name)
      replace[[name]](file)
      writeLines(blocks[[case]], p$blocks_file)
      before <- state_of(p)
      expect_error_full(
        draw_on(p),
        paste0(
          file,
          " changed after writeit::draw_blocks() wrote it: its md5 is not ",
          "that of ",
          p$record,
          ". writeit::draw_blocks() changed no file. Move or delete that ",
          "file, and call it again."
        )
      )
      expect_identical(state_of(p), before, info = paste(name, case))
      # Without that file, the call goes on.
      unlink(file)
      expect_silent(draw_on(p))
    }
  }
})

test_that("draw_blocks() stops on a file that it did not write, also on a workbook of the analysis with another sheet, and changes no file", {
  for (name in c("fig_1_est.pdf", "tables.xlsx", figure_book)) {
    p <- local_draw_project()
    dir.create(p$output)
    file <- analysis_book(file.path(p$output, name), "tab_9_est")
    before <- state_of(p)
    expect_error_full(
      draw_on(p),
      paste0(
        file,
        " does not come from writeit::draw_blocks(): it is not in ",
        p$record,
        ". writeit::draw_blocks() changed no file. Move or delete that file, ",
        "and call it again."
      )
    )
    expect_identical(state_of(p), before, info = name)
  }
  # A workbook that no block needs stays.
  p <- local_draw_project(draw_lines(table = NULL))
  dir.create(p$output)
  file <- analysis_book(file.path(p$output, "tables.xlsx"), "tab_9_est")
  before <- tools::md5sum(file)
  draw_on(p)
  expect_identical(tools::md5sum(file), before)
})

test_that("a call after a stop between the write of the record and the last file still knows each file", {
  p <- local_draw_project()
  draw_on(p)
  writeLines(draw_lines("fig_2_est"), p$blocks_file)
  testthat::with_mocked_bindings(
    expect_error(draw_on(p), "stopped here"),
    remove_files = function(files) stop("stopped here")
  )
  expect_true("fig_1_est.pdf" %in% output_of(p))
  draw_on(p)
  expect_identical(output_of(p), c(figure_book, "fig_2_est.pdf", "tables.xlsx"))
})

test_that("in an output folder with a wildcard in its name, a redraw removes its own old file, and no file of a folder that the name matches", {
  p <- local_draw_project()
  other <- file.path(dirname(p$output), "out1")
  p$output <- file.path(dirname(p$output), "out[1]")
  draw_on(p)
  dir.create(other)
  file.copy(file.path(p$output, "fig_1_est.pdf"), other)
  writeLines(draw_lines("fig_2_est"), p$blocks_file)
  err <- tryCatch(draw_on(p), error = function(e) return(e))
  expect_identical(list.files(other), "fig_1_est.pdf")
  expect_false(inherits(err, "error"))
  expect_identical(output_of(p), c(figure_book, "fig_2_est.pdf", "tables.xlsx"))
})

test_that("draw_blocks() stops on a figure that stops or returns no ggplot, names the block, and changes no file", {
  p <- local_draw_project()
  draw_on(p)
  before <- tools::md5sum(list.files(p$output, full.names = TRUE))
  lines <- draw_lines()
  i <- grep("ggplot2::ggplot(x", lines, fixed = TRUE)
  lines[i] <- "      stop(\"no such column\")"
  writeLines(lines, p$blocks_file)
  expect_error_full(
    draw_on(p),
    "The figure fig_1_est of the block \"est\" failed: no such column"
  )
  lines[i] <- "      return(1)"
  writeLines(lines, p$blocks_file)
  expect_error_full(
    draw_on(p),
    paste(
      "The figure fig_1_est of the block \"est\" returned an object of the",
      "class numeric. It MUST return a ggplot, a patchwork or a grob, such as a",
      "gtable."
    )
  )
  expect_identical(
    tools::md5sum(list.files(p$output, full.names = TRUE)),
    before
  )
})

test_that("draw_blocks() stops on a table whose formatter returns a vector", {
  p <- local_draw_project()
  expect_error_full(
    {
      writeLines(
        "wide <- function(x) return(format(x$est))",
        file.path(dirname(p$blocks_file), "formatters.R")
      )
      draw_on(p)
    },
    paste(
      "The table tab_1_est of the block \"tab\" needs a formatter that returns a",
      "data.frame."
    )
  )
})

# draw_lines() with the code `more` as one more argument of the block rows.
rows_with <- function(more) {
  lines <- draw_lines()
  i <- grep("rows = nrow", lines, fixed = TRUE) + 1
  lines[i] <- paste0("    format = \"wide\", ", more)
  return(lines)
}

test_that("draw_blocks() stops on two blocks with one figure name", {
  p <- local_draw_project()
  writeLines(
    rows_with("figure = writeit::figure(\"fig_1_est\", function(x) x)"),
    p$blocks_file
  )
  expect_error_full(
    draw_on(p),
    paste(
      "More than one block has the figure fig_1_est. Give each figure a name",
      "of its own."
    )
  )
})

test_that("draw_blocks() stops on two blocks with one table name", {
  p <- local_draw_project()
  writeLines(
    rows_with("table = writeit::table_sheet(\"tab_1_est\")"),
    p$blocks_file
  )
  expect_error_full(
    draw_on(p),
    "More than one block has the table tab_1_est. Give each table a name of its own."
  )
})

test_that("draw_blocks() stops on an output that is no folder name, and on a folder that it cannot write or remove in", {
  p <- local_draw_project()
  for (bad in list(NA_character_, "", c("a", "b"), 1)) {
    expect_error_full(
      draw_blocks(p$path, p$blocks_file, bad, home = dirname(p$path)),
      "`output` must be one string, a folder."
    )
  }
  writeLines("a file", p$output)
  # file.copy() gives a warning for each file too.
  suppressWarnings(
    expect_error(draw_on(p), "R could not write ", fixed = TRUE)
  )
  expect_identical(readLines(p$output), "a file")
  # unlink() removes no folder, so the path is still there.
  folder <- withr::local_tempdir()
  expect_error_full(
    remove_files(folder),
    paste0("R could not remove ", folder, ".")
  )
})

test_that("bin_counts() counts each bin, closed on the left and on the right of the last bin, and stops on a value outside the breaks", {
  expect_identical(
    bin_counts(c(0, 0.5, 1, 1, 2, 3, NA), breaks = c(0, 1, 2, 3)),
    data.frame(
      lo = c(0, 1, 2),
      hi = c(1, 2, 3),
      n = c(2L, 2L, 2L),
      density = c(1, 1, 1) / 3
    )
  )
  # One person in a bin is a count of 1, and gives no warning.
  expect_silent(bin_counts(c(0.5, 1.5, 1.6), breaks = c(0, 1, 2)))
  expect_error(
    bin_counts(c(0.5, 4), breaks = c(0, 1, 2)),
    "1 value is outside the breaks"
  )
  expect_error(bin_counts("a", breaks = c(0, 1)), "`x` must be numeric")
  expect_error(bin_counts(1, breaks = c(1, 0)), "`breaks` must be")
})

# The format of a workbook ---------------------------------------------------------

# The writer of 2026.12.29, which gave no format.
old_write_book <- function(sheets, book, dir) {
  wb <- openxlsx::createWorkbook()
  for (sheet in names(sheets)) {
    openxlsx::addWorksheet(wb, sheet)
    x <- sheets[[sheet]]
    openxlsx::writeData(wb, sheet, without_undefined(x))
    for (col in which(vapply(x, is.double, logical(1)))) {
      for (row in which(is.infinite(x[[col]]))) {
        text <- if (x[[col]][row] > 0) "Inf" else "-Inf"
        openxlsx::writeData(wb, sheet, text, startCol = col, startRow = row + 1)
      }
    }
  }
  return(openxlsx::saveWorkbook(wb, file.path(dir, book)))
}

# The parts of the workbook `file` as XML: `sheet`, `styles` and `shared`, the texts.
book_parts <- function(file, sheet = 1) {
  folder <- tempfile("book")
  utils::unzip(file, exdir = folder)
  read <- function(name) {
    return(xml2::xml_ns_strip(xml2::read_xml(file.path(folder, "xl", name))))
  }
  shared <- xml2::xml_text(xml2::xml_find_all(
    read("sharedStrings.xml"),
    "//si"
  ))
  return(list(
    sheet = read(paste0("worksheets/sheet", sheet, ".xml")),
    styles = read("styles.xml"),
    shared = shared
  ))
}

# The address, the type, the value and the number format of each cell of `parts`.
book_cell_values <- function(parts) {
  cells <- xml2::xml_find_all(parts$sheet, "//c")
  type <- xml2::xml_attr(cells, "t")
  value <- xml2::xml_text(xml2::xml_find_first(cells, "v"))
  text <- type %in% "s"
  value[text] <- parts$shared[as.integer(value[text]) + 1]
  return(data.frame(
    at = xml2::xml_attr(cells, "r"),
    type = type,
    value = value,
    format = xml2::xml_attr(
      xml2::xml_find_all(parts$styles, "//cellXfs/xf"),
      "numFmtId"
    )[
      cell_style(cells)
    ]
  ))
}

# The number of the style of each cell of `cells`, from 1.
cell_style <- function(cells) {
  s <- as.integer(xml2::xml_attr(cells, "s"))
  s[is.na(s)] <- 0L
  return(s + 1)
}

mixed_sheet <- function() {
  return(data.frame(
    id = 1:4,
    size = c(1.5, NA, Inf, -Inf),
    yes = c(TRUE, FALSE, NA, TRUE),
    day = as.Date("2020-01-01") + 0:3,
    text = c("007", NA, "1.50", "a\nlonger line"),
    long = c("x", strrep("w ", 40), strrep("b", 60), strrep("c", 59)),
    group = factor(c("a", "b", "a", "b")),
    `A header of a column that is longer than sixty characters in all` = 4:1,
    middle = strrep("m", 20),
    check.names = FALSE
  ))
}

test_that("write_book() writes each value and each type as the old writer did", {
  folder <- withr::local_tempdir()
  sheets <- list(one = mixed_sheet(), none = data.frame(a = character(0)))
  old_write_book(sheets, "old.xlsx", folder)
  write_book(sheets, "new.xlsx", folder)
  for (i in 1:2) {
    old <- book_cell_values(book_parts(file.path(folder, "old.xlsx"), i))
    new <- book_cell_values(book_parts(file.path(folder, "new.xlsx"), i))
    expect_identical(new, old)
  }
  expect_identical(
    openxlsx::read.xlsx(
      file.path(folder, "new.xlsx"),
      "one",
      detectDates = TRUE
    ),
    openxlsx::read.xlsx(
      file.path(folder, "old.xlsx"),
      "one",
      detectDates = TRUE
    )
  )
})

test_that("a column of a workbook has the width of its longest line and its header, from 8 to 60", {
  folder <- withr::local_tempdir()
  write_book(list(one = mixed_sheet()), "new.xlsx", folder)
  parts <- book_parts(file.path(folder, "new.xlsx"))
  width <- as.numeric(xml2::xml_attr(
    xml2::xml_find_all(parts$sheet, "//col"),
    "width"
  ))
  # The day has 10 characters, the longest line of text 11 and middle 20.
  expect_equal(width, c(8, 8, 8, 11, 12, 60, 8, 60, 21))
})

test_that("a workbook has a bold header that wraps and stays in view, and only a long text wraps", {
  folder <- withr::local_tempdir()
  write_book(list(one = mixed_sheet()), "new.xlsx", folder)
  parts <- book_parts(file.path(folder, "new.xlsx"))
  pane <- xml2::xml_find_first(parts$sheet, "//pane")
  expect_identical(xml2::xml_attr(pane, "ySplit"), "1")
  expect_identical(xml2::xml_attr(pane, "state"), "frozen")
  cells <- xml2::xml_find_all(parts$sheet, "//c")
  at <- xml2::xml_attr(cells, "r")
  xf <- xml2::xml_find_all(parts$styles, "//cellXfs/xf")
  style <- cell_style(cells)
  wraps <- xml2::xml_attr(
    xml2::xml_find_first(xf, "alignment"),
    "wrapText"
  ) %in%
    "1"
  wraps <- wraps[style]
  fonts <- xml2::xml_find_all(parts$styles, "//fonts/font")
  is_bold <- vapply(
    fonts,
    function(f) return(length(xml2::xml_find_all(f, "b")) > 0),
    NA
  )
  bold <- is_bold[as.integer(xml2::xml_attr(xf, "fontId")) + 1][style]
  header <- paste0(LETTERS[1:9], 1)
  expect_setequal(at[bold], header)
  expect_true(all(header %in% at[wraps]))
  # The text with a new line, and those of 80 and 60 characters.
  expect_setequal(setdiff(at[wraps], header), c("E5", "F3", "F4"))
})
