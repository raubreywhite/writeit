#' Make the values of the blocks and write the blocks file
#'
#' `make_blocks()` evaluates each block of a blocks file on the results file.
#' It writes the raw values with [write_blocks()], with a stamp that binds
#' them to the results file and to the code of the blocks.
#'
#' @param results_file The path of the results file, from [write_results()].
#'   Its object is the argument of each block function.
#' @param blocks_file The path of an R file that assigns the object `blocks`,
#'   a named list of blocks.
#' @param path The path of the blocks file to write. The readers look for
#'   `results.qs2` beside it, unless their argument `results_file` names
#'   another file.
#' @param envir The environment that is the parent of the environment in
#'   which `blocks_file` runs. A block can call each function that `envir`
#'   holds or finds.
#' @details
#' `make_blocks()` does these steps, in this order:
#' 1. It checks the shape of `blocks_file`, see [blocks_stamp()], and stops
#'    before it runs a file of another shape.
#' 2. It makes the stamp, and reads `results_file`.
#' 3. It runs `blocks_file` with `sys.source()` in a new environment whose
#'    parent is `envir`.
#' 4. It calls the function of each block on the results object, in the order
#'    of `blocks`. After each call, it sets the options of R back to the
#'    options before the call. It rounds the value to the `digits` of the
#'    block.
#' 5. It stops at the first block that gives an error or an invalid value. A
#'    block MUST return a data.frame. No character or factor cell of it holds
#'    a formatted number, such as `"1.2"`, `"5%"` or `"p < 0.05"`. The message
#'    gives the number and the name of the block.
#' 6. It calls [write_blocks()] with a list of the raw values, named as
#'    `blocks` and in its order.
#'
#' A stop in steps 1 to 5 comes before the write, so `make_blocks()` then
#' writes no file. No formatter runs: the blocks file holds raw values.
#'
#' Run `make_blocks()` again after a change of the results file or of a block
#' function. The readers stop until then. They do not see a change of a
#' function or a constant in another file. So put a constant that a block needs
#' inside its function.
#' @return `path`, invisibly.
#' @inherit read_blocks examples
#' @family blocks
#' @export
make_blocks <- function(
  results_file,
  blocks_file,
  path,
  envir = globalenv()
) {
  wrote_none <- ", so writeit::make_blocks() wrote no file"
  # The digest and the md5 come before the code runs and the results are
  # read. A file that changes in between gives a stamp that no reader accepts.
  code <- blocks_code(blocks_file)
  if (!is.null(code$fault)) {
    stop(code$fault, wrote_none, ".", call. = FALSE)
  }
  read <- read_with_md5(results_file)
  blocks <- sourced_blocks(blocks_file, envir)
  stamp <- stamp_of(read, code$md5, results_file)
  values <- vector("list", length(blocks))
  names(values) <- names(blocks)
  for (k in seq_along(blocks)) {
    got <- block_value(blocks[[k]], read$results)
    if (!is.null(got$error)) {
      stop(
        "block ",
        k,
        " \"",
        names(blocks)[k],
        "\" failed",
        wrote_none,
        ": ",
        got$error,
        call. = FALSE
      )
    }
    values[k] <- list(got$value)
  }
  return(write_blocks(values, path, stamp))
}

#' Write the blocks file
#'
#' `write_blocks()` writes a named list of block values and their stamp to
#' `path` with `qs2::qs_save()`. It is the only function of writeit that
#' writes a blocks file.
#'
#' @param values A list that is not a data.frame. Each element has a name
#'   that is not `NA` and not empty, and no name is there twice. An empty
#'   list is allowed.
#' @param path The path of the blocks file.
#' @param stamp The stamp of [blocks_stamp()]. Give the stamp that was made
#'   with the values. A project whose values come from a server has no results
#'   file, so the stamp MUST come from the server with the values.
#' @details
#' The file holds `values` with `stamp` as the attribute `writeit_blocks`.
#' A stamp that `values` has already is replaced. `write_blocks()` stops on a
#' stamp that is not valid, and compares it with no file.
#' @return `path`, invisibly.
#' @examples
#' stamp <- list(
#'   schema = 1L,
#'   results_md5 = "00112233445566778899aabbccddeeff",
#'   code_md5 = "ffeeddccbbaa99887766554433221100",
#'   version = "v001",
#'   scenario = NULL,
#'   sim = NULL,
#'   fake = FALSE
#' )
#' path <- tempfile(fileext = ".qs2")
#' write_blocks(list(estimates = data.frame(est = 1.2)), path, stamp)
#' unlink(path)
#' @family blocks
#' @export
write_blocks <- function(values, path, stamp) {
  force(stamp)
  if (is.list(values)) {
    attr(values, stamp_attribute) <- stamp
  }
  fault <- values_fault(values, stamp_only = TRUE)
  if (!is.null(fault)) {
    stop(fault, ".", call. = FALSE)
  }
  qs2::qs_save(values, path)
  return(invisible(path))
}

# The object `blocks` that the file `file` assigns, run in a new environment
# with the parent `envir`. The caller checked the file with blocks_code(). The
# functions that build blocks are those of R, also when `envir` has another
# function of the same name.
sourced_blocks <- function(file, envir) {
  e <- list2env(mget(blocks_builders, envir = baseenv()), parent = envir)
  sys.source(file, envir = e)
  return(e[["blocks"]])
}

# The raw value of the block `b` on `results`, as list(value, error). `error`
# is NULL, the error of the block function, or the fault of its value. The
# options of R are set back after the call.
block_value <- function(b, results) {
  value <- call_keeping_options(b[["fn"]], results)
  if (inherits(value, "error")) {
    return(list(value = NULL, error = block_error(value)))
  }
  problem <- raw_value_problem(value)
  if (!is.null(problem)) {
    return(list(value = NULL, error = paste0("it ", problem)))
  }
  if (!is.null(b[["digits"]])) {
    value <- round_doubles(value, b[["digits"]])
  }
  return(list(value = value, error = NULL))
}

# The data.frame `value` with each double column rounded to `digits`
# significant digits. An integer column keeps its value, and so does a date,
# which is a double with a class.
round_doubles <- function(value, digits) {
  for (col in seq_along(value)) {
    x <- value[[col]]
    if (is.double(x) && !is.object(x)) {
      value[[col]] <- signif(x, digits)
    }
  }
  return(value)
}

# The message of the error `e` of a block function. When R found no
# function, it adds that a block MUST name the package of each call,
# because make_blocks() does not attach a package.
block_error <- function(e) {
  msg <- conditionMessage(e)
  english <- "could not find function \"%s\""
  starts <- sub("%s.*$", "", c(english, gettext(english, domain = "R")))
  if (any(startsWith(msg, starts[nzchar(starts)]))) {
    msg <- paste0(
      msg,
      ". A block function MUST name the package of each function that it ",
      "calls, for example data.table::data.table(), because ",
      "writeit::make_blocks()",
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
