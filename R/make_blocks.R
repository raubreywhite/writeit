#' Make the values of the blocks and write the blocks file
#'
#' `make_blocks()` evaluates each block of a blocks file on a results object.
#' It writes the raw values with [write_blocks()] only when each block gives
#' a valid value.
#'
#' @param results The results object, the argument of each block function.
#' @param blocks_file The path of an R file that assigns the object `blocks`,
#'   a named list of blocks.
#' @param path The path of the blocks file to write.
#' @param envir The environment that is the parent of the environment in
#'   which `blocks_file` runs. A block can call each function that `envir`
#'   holds or finds.
#' @param block_class,require_block,messages As in [check_blocks()].
#' @details
#' `make_blocks()` does these steps, in this order:
#' 1. It runs `blocks_file` with `sys.source()` in a new environment whose
#'    parent is `envir`. It stops when that environment holds no object
#'    `blocks`.
#' 2. It stops when [check_blocks()] gives a FAIL on `blocks`. The message
#'    gives the rule and the detail of each FAIL.
#' 3. It calls the function of each block on `results`, in the order of
#'    `blocks`. The function of a block of the class `block_class` is its
#'    element `fn`. A plain function is the block itself. After each call,
#'    it sets the options of R back to the options before the call.
#' 4. It stops at the first block that gives an error or an invalid value.
#'    A plain function MUST return a data.frame or a character vector. A
#'    block of the class `block_class` MUST return a data.frame. No
#'    character or factor cell of that data.frame holds a formatted number,
#'    such as `"1.2"`, `"5%"` or `"p < 0.05"`. The message gives the number and the
#'    name of the block.
#' 5. It calls [write_blocks()] with a list of the raw values, named as
#'    `blocks` and in its order.
#'
#' A stop in steps 1 to 4 comes before the write, so `make_blocks()` then
#' writes no file. No formatter runs: the blocks file holds raw values.
#' @return `path`, invisibly.
#' @examples
#' blocks_file <- tempfile(fileext = ".R")
#' writeLines(
#'   c(
#'     "blocks <- list(",
#'     "  estimates = writeit::block(",
#'     "    function(results) return(results$estimates),",
#'     "    format = \"ci\"",
#'     "  )",
#'     ")"
#'   ),
#'   blocks_file
#' )
#' results <- list(estimates = data.frame(term = "x", estimate = 1.2))
#' path <- tempfile(fileext = ".qs2")
#' make_blocks(results, blocks_file, path)
#' read_blocks(path)
#' unlink(c(blocks_file, path))
#' @family blocks
#' @export
make_blocks <- function(
  results,
  blocks_file,
  path,
  envir = globalenv(),
  block_class = "writeit_block",
  require_block = TRUE,
  messages = writeit_messages()
) {
  maker <- message_text(messages, "make_blocks")
  e <- new.env(parent = envir)
  sys.source(blocks_file, envir = e)
  if (!exists("blocks", envir = e, inherits = FALSE)) {
    stop(
      blocks_file,
      " assigns no object blocks, so ",
      maker,
      " wrote no file.",
      call. = FALSE
    )
  }
  blocks <- get("blocks", envir = e, inherits = FALSE)
  found <- check_blocks(blocks, block_class, require_block, messages)
  failed <- found[found$status == "FAIL", , drop = FALSE]
  if (nrow(failed) > 0) {
    stop(
      "blocks of ",
      blocks_file,
      " fails check_blocks(), so ",
      maker,
      " wrote no file:\n",
      paste0("- ", failed$rule, ": ", failed$detail, collapse = "\n"),
      call. = FALSE
    )
  }
  values <- vector("list", length(blocks))
  names(values) <- names(blocks)
  for (k in seq_along(blocks)) {
    got <- block_value(blocks[[k]], results, block_class, messages)
    if (!is.null(got$error)) {
      stop(
        "block ",
        k,
        " \"",
        names(blocks)[k],
        "\" failed, so ",
        maker,
        " wrote no file: ",
        got$error,
        call. = FALSE
      )
    }
    values[k] <- list(got$value)
  }
  return(write_blocks(values, path))
}

#' Write the blocks file
#'
#' `write_blocks()` writes a named list of block values to `path` with
#' `qs2::qs_save()`. It is the only function of writeit that writes a
#' blocks file.
#'
#' @param values A list that is not a data.frame. Each element has a name
#'   that is not `NA` and not empty, and no name is there twice. An empty
#'   list is allowed.
#' @param path The path of the blocks file.
#' @details
#' `write_blocks()` calls `qs2::qs_save(values, path)` with the defaults of
#' qs2. The file keeps the attributes of `values`, so [read_blocks()] reads
#' back an object identical to `values`.
#' @return `path`, invisibly.
#' @examples
#' path <- tempfile(fileext = ".qs2")
#' write_blocks(list(estimates = data.frame(term = "x", estimate = 1.2)), path)
#' read_blocks(path)
#' unlink(path)
#' @family blocks
#' @export
write_blocks <- function(values, path) {
  if (!is_named_list(values)) {
    stop(
      "values MUST be a list, not a data.frame, with a unique name for ",
      "each element that is not NA and not empty.",
      call. = FALSE
    )
  }
  qs2::qs_save(values, path)
  return(invisible(path))
}

# The raw value of the block `b` on `results`, as list(value, error). `error`
# is NULL, the error of the block function, or the fault of its value. The
# options of R are set back after the call.
block_value <- function(b, results, block_class, messages) {
  is_block <- inherits(b, block_class)
  fn <- if (is_block) b$fn else b
  value <- call_keeping_options(fn, results)
  if (inherits(value, "error")) {
    return(list(value = NULL, error = block_error(value, messages)))
  }
  problem <- if (is_block) {
    raw_value_problem(value, messages)
  } else {
    plain_value_problem(value)
  }
  if (!is.null(problem)) {
    return(list(value = NULL, error = paste0("it ", problem)))
  }
  return(list(value = value, error = NULL))
}

# What is wrong with the value `value` of a plain block function, as the end
# of a sentence that starts with "it", or NULL.
plain_value_problem <- function(value) {
  if (is.data.frame(value) || is.character(value)) {
    return(NULL)
  }
  return(paste0(
    "returned an object of the class ",
    class(value)[1],
    ", and a block MUST return a data.frame or a character vector"
  ))
}

# The message of the error `e` of a block function. When R found no
# function, it adds that a block MUST name the package of each call,
# because make_blocks() does not attach a package.
block_error <- function(e, messages) {
  msg <- conditionMessage(e)
  english <- "could not find function \"%s\""
  starts <- sub("%s.*$", "", c(english, gettext(english, domain = "R")))
  if (any(startsWith(msg, starts[nzchar(starts)]))) {
    msg <- paste0(
      msg,
      ". A block function MUST name the package of each function that it ",
      "calls, for example data.table::data.table(), because ",
      message_text(messages, "make_blocks"),
      " does not attach a package"
    )
  }
  return(msg)
}

# The value of fn(results), or its error. The options of R are set back
# after the call, also when it stops.
call_keeping_options <- function(fn, results) {
  restore <- keep_options()
  on.exit(restore(), add = TRUE)
  return(tryCatch(fn(results), error = function(e) return(e)))
}

# Records the options of R now, and returns a function that sets them back
# and removes each option that was added since.
keep_options <- function() {
  before <- options()
  return(function() {
    added <- setdiff(names(options()), names(before))
    options(structure(rep(list(NULL), length(added)), names = added))
    options(before)
    return(invisible(NULL))
  })
}
