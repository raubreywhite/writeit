#' Declare a block of numbers for the paper
#'
#' `block()` joins a function of the results object to the name of the
#' formatter that formats its value. [make_blocks()] evaluates the function
#' and writes its raw value to the blocks file.
#'
#' @param fn A function of one argument, the results object. It MUST return
#'   a data.frame of numbers. A character or a factor column MAY hold labels,
#'   but no cell of it holds a formatted number, such as `"1.2"` or `"5%"`.
#' @param format One string that is not `NA` and not empty: the name of a
#'   formatter.
#' @param items A character vector of `"<id>:<item>"` strings, without
#'   names. An `<id>` holds lower-case letters, digits and `-`. An `<item>`
#'   holds no space and no `:`. Each string comes once.
#' @return A list with the elements `fn`, `format` and `items`, of the class
#'   `writeit_block`. `items` has no names.
#' @examples
#' b <- block(
#'   function(results) return(results$estimates),
#'   format = "ci",
#'   items = "guide:4a"
#' )
#' class(b)
#' @family blocks
#' @export
block <- function(fn, format, items = character(0)) {
  if (!is.function(fn)) {
    stop("`fn` must be a function of results.", call. = FALSE)
  }
  if (!is_formatter_name(format)) {
    stop(
      "`format` must be one string, the name of a formatter.",
      call. = FALSE
    )
  }
  problem <- items_problem(items)
  if (!is.null(problem)) {
    stop("`items` ", problem, ".", call. = FALSE)
  }
  return(structure(
    list(fn = fn, format = format, items = unname(items)),
    class = "writeit_block"
  ))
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
      "must be \"<id>:<item>\" strings, such as \"strobe:13a\", and ",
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
formatted_number_patterns <- c(
  "[0-9][.,][0-9]",
  "[0-9]%",
  "[0-9] \\(",
  "\\b[nNpP] ?[=<>] ?[0-9]"
)

# What is wrong with the raw value `value` of a block of the block class, as
# the end of a sentence that starts with the block, or NULL. A raw value is
# a data.frame or a data.table. In a character or a factor column, no cell
# matches a pattern of formatted_number_patterns. The text names the column,
# the row and the cell of the first match, column by column. `messages`
# gives the name of the function that declares a block.
raw_value_problem <- function(value, messages = writeit_messages()) {
  block_fn <- message_text(messages, "block")
  if (!is.data.frame(value)) {
    return(paste0(
      "returned an object of the class ",
      class(value)[1],
      ", and a block of ",
      block_fn,
      " MUST return a data.frame or a data.table of numbers"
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
        ". A block of ",
        block_fn,
        " returns numbers, and its formatter formats them"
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
    hit <- hit | grepl(pattern, cells)
  }
  hit[is.na(cells)] <- FALSE
  return(which(hit)[1])
}
