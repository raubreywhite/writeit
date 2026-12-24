#' Declare a block of numbers for the paper
#'
#' `block()` joins a function of the results object to the formatter, the
#' figure or the table that shows its value. [make_blocks()] evaluates the
#' function and writes its raw value to the blocks file.
#'
#' @param fn A function of one argument, the results object. It MUST return
#'   a data.frame of numbers, or a named list of them for a `figure` of more than
#'   one table. A character or a factor column MAY hold labels,
#'   but no cell of it holds a formatted number, such as `"1.2"` or `"5%"`. A digit
#'   that follows a letter without a space starts no number, so `"IL6 (interleukin 6)"`
#'   is a label. `NULL`
#'   is for a block with only an [external()], which has no value.
#' @param format One string that is not `NA` and not empty: the name of a
#'   formatter, as in [txt()]. `NULL` is for a block with a `figure` or an
#'   [external()], and no [table_sheet()]. Such a block has no text form, and
#'   [txt()] stops on it.
#' @param items A character vector of `"<id>:<item>"` strings, without
#'   names. In `blocks.R`, it is one string or `c()` of one or more strings. An `<id>` holds lower-case letters, digits and `-`. An `<item>`
#'   holds no space and no `:`. Each string comes once.
#' @param figure A [figure()], an [external()], or `NULL` for a block without a
#'   figure.
#' @param digits The significant digits of each double column of the raw
#'   value, a whole number of 1 or more, or `NULL` for no rounding. In
#'   `blocks.R`, it MUST be a number in the call.
#' @param table A [table_sheet()], an [external()], or `NULL` for a block without a
#'   table.
#' @param parts `NULL`, or a list that names the counts that MUST add up to their total. The
#'   section "Parts and their total" gives its fields.
#' @details
#' [draw_blocks()] draws `figure` from the raw value of the block, and writes
#' the formatted value of the block as the sheet `table`.
#'
#' With `digits`, [make_blocks()] rounds each double column with [signif()]
#' before it writes the raw value. An integer column keeps its value.
#'
#' Give a block a name without a figure or a table number, such as `timing`.
#' A new number then changes only `figure` or `table`, and the values stay
#' current.
#' @section Parts and their total:
#' The parts of an exhaustive category, such as the levels of education and the persons with
#' missing data, add up to the number of persons. Declare it, and [make_blocks()] checks it:
#'
#' ```r
#' cohort = writeit::block(
#'   function(results) return(results$cohort),
#'   format = "cohort",
#'   table = writeit::table_sheet("tab_1_cohort"),
#'   parts = list(
#'     n = "n",
#'     total = "total",
#'     by = "variable",
#'     part = "level",
#'     levels = list(education = c("Low", "High", "Missing"))
#'   )
#' )
#' ```
#'
#' The fields of `parts` are:
#' - `n` and `total`: the columns of the raw value with the count of each part and with the
#'   total. The total stands in each row.
#' - `by`: one or more columns. The rows with the same values in them are one group. Without
#'   `by`, all rows are one group.
#' - `levels` and `part`: the parts that MUST be there, and the column that holds their names.
#'   `levels` is a character vector for each group. It MAY also be a list with one vector for
#'   each value of the first column of `by`.
#'
#' `make_blocks()` stops when the sum of `n` in a group is not `total`, or when a group has more
#' than one total. A part with the count 0 does not change the sum, so only `levels` finds that it
#' is absent. A list in `levels` also finds an absent group.
#'
#' Each count MUST be a whole number of 0 or more. `make_blocks()` stops on `NA`, on a masked
#' count such as `"<5"` and on a negative number, and never counts one as 0. The check reads the
#' value before `digits` and after it, and not the text that the formatter makes from it.
#' @return A list with the elements `fn`, `format` and `items`, of the class
#'   `writeit_block`. `items` has no names. The list also holds `figure`,
#'   `digits`, `table` and `parts` when they are given. `format` MAY be `NULL`.
#' @examples
#' b <- block(
#'   function(results) return(results$estimates),
#'   format = "ci",
#'   items = "guide:4a"
#' )
#' class(b)
#' @family blocks
#' @export
block <- function(
  fn = NULL,
  format = NULL,
  items = character(0),
  figure = NULL,
  digits = NULL,
  table = NULL,
  parts = NULL
) {
  if (!is.null(fn) && !is.function(fn)) {
    stop("`fn` must be a function of results.", call. = FALSE)
  }
  if (!is.null(format) && !is_formatter_name(format)) {
    stop(
      "`format` must be one string, the name of a formatter.",
      call. = FALSE
    )
  }
  figure <- check_shown(figure, "figure")
  table <- check_shown(table, "table")
  stop_on_problem(
    "The block",
    block_arguments_problem(fn, format, digits, figure, table, parts)
  )
  stop_on_problem("`items` ", items_problem(items))
  out <- list(fn = fn, format = format, items = unname(items))
  out$figure <- figure
  if (!is.null(digits)) {
    if (!is_count(digits)) {
      stop(
        "`digits` must be a whole number of 1 or more, or NULL.",
        call. = FALSE
      )
    }
    out$digits <- as.integer(digits)
  }
  out$table <- table
  if (!is.null(parts)) {
    stop_on_problem("`parts` ", parts_problem(parts))
    out$parts <- parts
  }
  return(structure(out, class = "writeit_block"))
}

# Stops with the sentence that `start` and `problem` make, unless `problem` is NULL.
stop_on_problem <- function(start, problem) {
  if (!is.null(problem)) {
    stop(start, problem, ".", call. = FALSE)
  }
  return(invisible(NULL))
}

# What is wrong with the arguments of a block together, as the end of a sentence
# that starts with the block, or NULL. Each is an argument of block(), or its code. A
# NULL is an absent argument.
block_arguments_problem <- function(fn, format, digits, figure, table, parts) {
  if (is.null(fn)) {
    if (!is.null(parts)) {
      return(" has parts and no fn, so it has no value with counts")
    }
    return(no_fn_problem(format, digits, figure, table))
  }
  if (!is.null(format)) {
    return(NULL)
  }
  if (!is.null(table) && !is_external(table)) {
    return(" has a table and no format. A formatter makes the table")
  }
  if (is.null(figure) && is.null(table)) {
    return(" has no format and no figure. Give it one of them")
  }
  return(NULL)
}

# block_arguments_problem() for a block without fn. It has no value, so nothing else of
# it can need one.
no_fn_problem <- function(format, digits, figure, table) {
  shown <- Filter(Negate(is.null), list(figure, table))
  if (
    length(shown) == 0 ||
      !all(vapply(shown, is_external, logical(1))) ||
      !is.null(format) ||
      !is.null(digits)
  ) {
    return(paste0(
      " has no fn, so it has no value. Only a block with a writeit::external(), ",
      "and with no format, no digits, no writeit::figure() and no ",
      "writeit::table_sheet(), MAY have no fn"
    ))
  }
  return(NULL)
}

# TRUE when `x` is one string that is not NA and not empty.
is_formatter_name <- function(x) {
  return(is.character(x) && length(x) == 1 && !is.na(x) && nzchar(x))
}

# The pattern of one tag "<id>:<item>". The item holds no space and no colon.
tag_pattern <- "^[a-z0-9-]+:[^[:space:]:]+$"

# What is wrong with the items `items` of block(), as the end of a sentence
# that starts with "`items`", or NULL. NULL is wrong: no item is
# character(0).
items_problem <- function(items) {
  if (!is.character(items) || !is.null(attributes(items))) {
    return(
      "must be a character vector of \"<id>:<item>\" strings, without names"
    )
  }
  bad <- is.na(items) | !grepl(tag_pattern, items)
  if (any(bad)) {
    return(paste0(
      "must be \"<id>:<item>\" strings, such as \"guide:1a\", and ",
      if (is.na(items[bad][1])) {
        "NA"
      } else {
        encodeString(items[bad][1], quote = "\"")
      },
      " is not"
    ))
  }
  if (anyDuplicated(items) > 0) {
    return(paste0(
      "must name each item once, and ",
      encodeString(items[duplicated(items)][1], quote = "\""),
      " comes more than once"
    ))
  }
  return(NULL)
}

# The patterns of a formatted number in a label cell of a raw value.
# A digit that follows a letter without a space starts no number, so the label
# "IL6 (interleukin 6)" matches no pattern.
number_start <- "(?<![\\p{L}0-9])(?<![0-9][.,])[0-9]+"
formatted_number_patterns <- c(
  paste0(number_start, "[.,][0-9]"),
  paste0(number_start, "([.,][0-9]+)*%"),
  paste0(number_start, "([.,][0-9]+)* \\("),
  "\\b[nNpP] ?[=<>] ?[0-9]"
)

# What is wrong with the raw value `value` of a block, as
# the end of a sentence that starts with the block, or NULL. A raw value is
# a data.frame or a data.table. In a character or a factor column, no cell
# matches a pattern of formatted_number_patterns. The text names the column,
# the row and the cell of the first match, column by column. A raw value MAY also be
# a named list of such tables, for a figure of more than one table.
raw_value_problem <- function(value) {
  if (is_value_list(value)) {
    for (name in names(value)) {
      problem <- raw_table_problem(value[[name]])
      if (!is.null(problem)) {
        return(paste0(
          "returned a list whose element ",
          encodeString(name, quote = "\""),
          " is not valid: it ",
          problem
        ))
      }
    }
    return(NULL)
  }
  return(raw_table_problem(value))
}

# TRUE when `value` is a list of one or more elements, not a data.frame and of no
# class, with a unique name for each element.
is_value_list <- function(value) {
  return(is_named_list(value) && length(value) > 0 && !is.object(value))
}

# What is wrong with the table `value` of a raw value, as raw_value_problem()
# gives it.
raw_table_problem <- function(value) {
  if (!is.data.frame(value)) {
    return(paste0(
      "returned an object of the class ",
      class(value)[1],
      ", and a block of writeit::block() MUST return a data.frame or a data.table of numbers"
    ))
  }
  for (col in names(value)) {
    i <- first_formatted_cell(value[[col]])
    if (!is.na(i)) {
      return(paste0(
        "holds a formatted number in the column ",
        col,
        ", row ",
        i,
        ": ",
        encodeString(as.character(value[[col]][i]), quote = "\""),
        ". A block of writeit::block() returns numbers, and its formatter formats them"
      ))
    }
  }
  return(NULL)
}

# The row of the first cell of the column `cells` that holds a formatted
# number, or NA. Only a character or a factor column can hold one.
first_formatted_cell <- function(cells) {
  if (!is.character(cells) && !is.factor(cells)) {
    return(NA_integer_)
  }
  cells <- as.character(cells)
  hit <- rep(FALSE, length(cells))
  for (pattern in formatted_number_patterns) {
    hit <- hit | grepl(pattern, cells, perl = TRUE)
  }
  hit[is.na(cells)] <- FALSE
  return(which(hit)[1])
}
