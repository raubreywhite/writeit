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
#' @param formatters The project formatters: a named list or an environment
#'   of functions. A project formatter wins over the house formatter of the
#'   same name.
#' @param block_call One string: the function that declares a block in
#'   `blocks_file`, such as `"writeit::block"`.
#' @param fake_attribute As in [read_blocks()].
#' @param messages As in [check_results()].
#' @details
#' `txt()` does these steps, in this order:
#' 1. It parses `blocks_file`. The file MUST hold one top-level assignment
#'    `blocks <- list(...)` with a unique name for each element. The element
#'    `name` MUST be a call of `block_call` with a string `format`.
#' 2. It reads the values with [read_blocks()] from `path`.
#' 3. It takes the formatter `format` from `formatters`, and else from
#'    [house_formatters()].
#' 4. It calls the formatter on the raw value of `name`. The formatter MUST
#'    return a data.frame, or a character vector with one string for each
#'    row of the raw value.
#' 5. It returns the cell of `row` and `col`.
#'
#' `txt()` stops when one of these steps fails. It also stops in these
#' cases:
#' - `path` is absent.
#' - The values hold no element `name`.
#' - The raw value holds a formatted number, as in [make_blocks()].
#' - The cell is not a string.
#'
#' `txt()` formats at each call, so a change of a formatter needs no new
#' blocks file.
#' @return One string.
#' @examples
#' blocks_file <- tempfile(fileext = ".R")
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
#' results <- list(effect = data.frame(est = 0.8, lo = 0.46, hi = 1.16))
#' path <- tempfile(fileext = ".qs2")
#' make_blocks(results, blocks_file, path)
#' txt("effect", path = path, blocks_file = blocks_file)
#' unlink(c(blocks_file, path))
#' @family blocks
#' @export
txt <- function(
  name,
  row = 1,
  col = NULL,
  path,
  blocks_file,
  formatters = list(),
  block_call = "writeit::block",
  fake_attribute = "writeit_fake",
  messages = writeit_messages()
) {
  if (!is_formatter_name(name)) {
    stop("`name` must be one string, the name of a block.", call. = FALSE)
  }
  if (!is_count(row)) {
    stop("`row` must be one whole number of 1 or more.", call. = FALSE)
  }
  if (!is.list(formatters) && !is.environment(formatters)) {
    stop(
      "`formatters` must be a named list or an environment of functions.",
      call. = FALSE
    )
  }
  format <- txt_format(name, blocks_file, block_call)
  values <- txt_values(path, fake_attribute, messages)
  if (!name %in% names(values)) {
    stop(
      path,
      " holds no block \"",
      name,
      "\". Write it again with ",
      message_text(messages, "make_blocks"),
      ".",
      call. = FALSE
    )
  }
  value <- format_block(name, format, values[[name]], formatters, messages)
  return(txt_cell(value, name, row, col))
}

# The values of the blocks file `path`, read with read_blocks(). Stops when
# the file is absent.
txt_values <- function(path, fake_attribute, messages) {
  if (!is_one_string(path) || !file.exists(path)) {
    stop(
      "There is no ",
      format(path),
      ". Write it with ",
      message_text(messages, "make_blocks"),
      ".",
      call. = FALSE
    )
  }
  return(read_blocks(path, fake_attribute))
}

# The format of the block `name` of the file `file`, read without running
# the file. Stops when the file gives no list blocks, when it has no element
# `name`, or when that element is not a call of `block_call` with a string
# format.
txt_format <- function(name, file, block_call) {
  if (!is_formatter_name(block_call)) {
    stop("`block_call` must be one string, such as \"writeit::block\".",
      call. = FALSE
    )
  }
  elements <- blocks_elements_of_file(file, str2lang(block_call))
  if (is.null(elements)) {
    stop(
      "There is no list blocks to read in ",
      format(file),
      ". It needs one assignment blocks <- list(...) in a file that parses.",
      call. = FALSE
    )
  }
  if (!name %in% names(elements)) {
    stop("There is no block \"", name, "\" in ", file, ".", call. = FALSE)
  }
  e <- elements[[name]]
  if (!e$is_block || !is_formatter_name(e$format)) {
    stop(
      "The block \"",
      name,
      "\" of ",
      file,
      " is not a call ",
      block_call,
      "() with a string format.",
      call. = FALSE
    )
  }
  return(e$format)
}

# The elements of the list `blocks` that the file `file` assigns once at its
# top level, read without running code: a named list with one element for
# each block. Each holds `call`, the code of the element; `is_block`, TRUE
# for a call of the function `fn`, a name or a call such as writeit::block;
# `args`, the arguments of that call matched to block(), or NULL when they
# do not match; and `format`, the string format or NULL. NULL when the file
# does not parse or does not assign blocks to list(...) exactly once, or
# when the names of the elements are not unique and non-empty.
blocks_elements_of_file <- function(file, fn) {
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
  return(lapply(parts, block_element, fn = fn))
}

# The parts of the element `x` of the list blocks, as
# blocks_elements_of_file() returns them, for the block function `fn`.
block_element <- function(x, fn) {
  out <- list(
    call = x,
    is_block = is.call(x) && identical(x[[1]], fn),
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
    parse(file, keep.source = FALSE),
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
