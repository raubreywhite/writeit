#' Give one formatted number of a block
#'
#' `txt()` formats the raw value of a block from the blocks file and returns
#' one cell as a string. The text of a paper calls it for each number.
#'
#' @param name One string: the name of the block.
#' @param row One whole number of 1 or more: the row of the formatted value.
#' @param col `NULL`, or the name or the number of a column. Give it only
#'   when the formatter returns a data.frame. `NULL` takes the one column of
#'   a data.frame with one column.
#' @param path The path of the blocks file that [make_blocks()] wrote.
#' @param blocks_file The path of the R file that assigns `blocks`. `txt()`
#'   parses this file and does not run it.
#' @param formatters_file The path of the R file of the project formatters.
#'   `NULL` takes `formatters.R` beside `blocks_file` when it is there.
#' @param results_file,blocks_only As in [read_blocks()].
#' @details
#' `txt()` does these steps, in this order:
#' 1. It parses `blocks_file`, which MUST have the shape of [blocks_stamp()]
#'    and hold a block `name`. The message on another shape gives the line.
#' 2. It reads the values with [read_blocks()] from `path`. So it stops when
#'    the results file or the value code changed after [make_blocks()] wrote
#'    `path`.
#' 3. It takes the formatter `format` from the file of project formatters,
#'    and else from [house_formatters()].
#' 4. It calls the formatter on the raw value of `name`. The formatter MUST
#'    return a data.frame, or a character vector with one string for each
#'    row of the raw value.
#' 5. It returns the cell of `row` and `col`.
#'
#' `txt()` stops when one of these steps fails. It also stops in these
#' cases:
#' - The block has no `format` or no `fn`, so it has no text form.
#' - The raw value holds a formatted number, as in [make_blocks()].
#' - The cell is not a string.
#'
#' `txt()` formats at each call, so a change of a formatter needs no new
#' blocks file. The R session keeps `blocks_file`, `formatters_file` and the values
#' in memory, each with the md5 of its bytes. Each call compares the md5, so a changed
#' file is read again.
#'
#' @section The file of project formatters:
#' The top level of the file holds only assignments of a function or a constant,
#' each name once. A constant has the form of [blocks_stamp()]. A block names a
#' function that takes its raw value. The other functions are helpers, and a
#' figure MAY call each one. A project formatter wins over the house formatter of the same name. `txt()`,
#' [draw_blocks()], [make_checklists()] and the rules of [check_all()] read
#' this file, and stop or fail on another shape with the line.
#' @return One string.
#' @examples
#' folder <- tempfile()
#' dir.create(folder)
#' blocks_file <- file.path(folder, "blocks.R")
#' writeLines(
#'   c(
#'     "blocks <- list(",
#'     "  effect = writeit::block(",
#'     "    function(results) return(results$effect),",
#'     "    format = \"ci\"",
#'     "  )",
#'     ")"
#'   ),
#'   blocks_file
#' )
#' results_file <- file.path(folder, "results.qs2")
#' run <- file.path(folder, "run.R")
#' writeLines("# The run script.", run)
#' write_results(
#'   list(effect = data.frame(est = 0.8, lo = 0.46, hi = 1.16)),
#'   results_file,
#'   version = "v001",
#'   source_md5 = c(run.R = unname(tools::md5sum(run)))
#' )
#' path <- file.path(folder, "blocks.qs2")
#' make_blocks(results_file, blocks_file, path, home = folder)
#' txt("effect", path = path, blocks_file = blocks_file)
#' unlink(folder, recursive = TRUE)
#' @family blocks
#' @export
txt <- function(
  name,
  row = 1,
  col = NULL,
  path,
  blocks_file,
  formatters_file = NULL,
  results_file = NULL,
  blocks_only = FALSE
) {
  if (!is_formatter_name(name)) {
    stop("`name` must be one string, the name of a block.", call. = FALSE)
  }
  if (!is_count(row)) {
    stop("`row` must be one whole number of 1 or more.", call. = FALSE)
  }
  got <- read_block(
    name,
    path,
    blocks_file,
    formatters_file,
    results_file,
    blocks_only
  )
  value <- format_block(name, got$format, got$value, got$formatters)
  return(txt_cell(value, name, row, col))
}

# What txt() and word_table() read of the block `name`: a list with its `format`, its raw
# `value` and the project `formatters`. The arguments are those of txt().
read_block <- function(
  name,
  path,
  blocks_file,
  formatters_file,
  results_file,
  blocks_only
) {
  format <- txt_format(name, blocks_file)
  formatters <- read_formatters(formatters_path(formatters_file, blocks_file))
  # read_blocks() stops unless the values have the names of `blocks`.
  values <- read_blocks(path, blocks_file, results_file, blocks_only)
  return(list(
    format = format,
    value = values[[name]],
    formatters = formatters
  ))
}

# The format of the block `name` of the file `file`, read without running
# the file. Stops as checked_shape() does, when the file has no block `name`,
# and when that block has no format.
txt_format <- function(name, file) {
  elements <- checked_shape(file)$elements
  if (!name %in% names(elements)) {
    stop("There is no block \"", name, "\" in ", file, ".", call. = FALSE)
  }
  format <- elements[[name]]$format
  if (is.null(elements[[name]]$args[["fn"]])) {
    stop(
      "The block \"",
      name,
      "\" has no fn in ",
      file,
      ", so it has no value and no text form.",
      call. = FALSE
    )
  }
  if (is.null(format)) {
    stop(
      "The block \"",
      name,
      "\" has a figure and no format, so it has no text form. Give it a ",
      "format in ",
      file,
      ".",
      call. = FALSE
    )
  }
  return(format)
}

# The value of blocks_shape() for a reader. Stops with the file and the line
# when the file has another shape. So each element is a call writeit::block()
# with literal items, and with a string format or a figure.
checked_shape <- function(file) {
  code <- blocks_code(file)
  if (!is.null(code$fault)) {
    stop(code$fault, ".", call. = FALSE)
  }
  return(code$shape)
}

# The elements of the list `blocks` that the file `file` assigns once at its
# top level, read without running code: a named list with one element for
# each block. Each holds `call`, the code of the element; `is_block`, TRUE
# for a call of writeit::block();
# `args`, the arguments of that call matched to block(), or NULL when they
# do not match; and `format`, the string format or NULL. NULL when the file
# does not parse or does not assign blocks to list(...) exactly once, or
# when the names of the elements are not unique and non-empty.
blocks_elements_of_file <- function(file) {
  value <- blocks_value_of_file(file)
  if (!is.call(value) || !identical(value[[1]], as.name("list"))) {
    return(NULL)
  }
  parts <- as.list(value)[-1]
  if (
    length(parts) == 0 ||
      length(blocks_name_failures(names(parts), length(parts))) > 0
  ) {
    return(NULL)
  }
  return(lapply(parts, block_element))
}

# The parts of the element `x` of the list blocks, as
# blocks_elements_of_file() returns them.
block_element <- function(x) {
  out <- list(
    call = x,
    is_block = is.call(x) && identical(x[[1]], quote(writeit::block)),
    args = NULL,
    format = NULL
  )
  if (!out$is_block) {
    return(out)
  }
  args <- tryCatch(
    as.list(match.call(block, x))[-1],
    error = function(e) return(NULL)
  )
  out["args"] <- list(args)
  if (!is.null(args) && is_formatter_name(args[["format"]])) {
    out$format <- args[["format"]]
  }
  return(out)
}

# The code of the value that the file `file` assigns to blocks at its top
# level, or NULL when the file is absent, does not parse, or does not assign
# blocks exactly once.
blocks_value_of_file <- function(file) {
  exprs <- if (is_one_string(file) && file.exists(file)) {
    parse_or_null(file)
  } else {
    NULL
  }
  found <- Filter(function(e) return(is_assignment_to(e, "blocks")), exprs)
  if (length(found) != 1) {
    return(NULL)
  }
  return(found[[1]][[3]])
}

# TRUE when `e` assigns to the name `name` with <-, = or <<-.
is_assignment_to <- function(e, name) {
  return(
    is.call(e) &&
      length(e) == 3 &&
      is.symbol(e[[1]]) &&
      as.character(e[[1]]) %in% c("<-", "=", "<<-") &&
      identical(e[[2]], as.name(name))
  )
}

# The expressions of the file `file`, or NULL when it does not parse.
parse_or_null <- function(file) {
  return(tryCatch(
    parse(file, keep.source = FALSE, encoding = "UTF-8"),
    error = function(e) return(NULL)
  ))
}

# TRUE when `x` is one whole number of 1 or more.
is_count <- function(x) {
  if (!is.numeric(x) || length(x) != 1 || is.na(x)) {
    return(FALSE)
  }
  return(is.finite(x) && x >= 1 && x == round(x))
}

# The cell of the row `row` and the column `col` of the formatted value
# `value` of the block `name`, as txt() returns it.
txt_cell <- function(value, name, row, col) {
  n <- if (is.data.frame(value)) nrow(value) else length(value)
  if (row > n) {
    stop(
      "The block \"",
      name,
      "\" has ",
      n,
      if (n == 1) " row" else " rows",
      ", so it has no row ",
      row,
      ".",
      call. = FALSE
    )
  }
  if (is.data.frame(value)) {
    value <- value[[txt_column(value, name, col)]]
  } else if (!is.null(col)) {
    stop(
      "The formatter of the block \"",
      name,
      "\" returns a character vector, so col MUST be NULL.",
      call. = FALSE
    )
  }
  cell <- value[[row]]
  if (!is_one_string(cell)) {
    stop(
      "The cell of row ",
      row,
      " of the block \"",
      name,
      "\" is not a string. A formatter formats each number as a string.",
      call. = FALSE
    )
  }
  return(cell)
}

# The column `col` of the formatted data.frame `value` of the block `name`:
# the one column when `col` is NULL, and else a name or a number of a
# column of `value`.
txt_column <- function(value, name, col) {
  if (is.null(col)) {
    if (ncol(value) != 1) {
      stop(
        "The formatter of the block \"",
        name,
        "\" returns ",
        ncol(value),
        " columns. Give the column as col.",
        call. = FALSE
      )
    }
    return(1L)
  }
  ok <- (is_one_string(col) && col %in% names(value)) ||
    (is_count(col) && col <= ncol(value))
  if (!ok) {
    stop(
      "The formatted value of the block \"",
      name,
      "\" has no column ",
      format(col),
      ".",
      call. = FALSE
    )
  }
  return(col)
}
