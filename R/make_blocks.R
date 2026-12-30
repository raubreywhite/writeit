#' Make the values of the blocks and write the blocks file
#'
#' `make_blocks()` evaluates each block of a blocks file on the results file.
#' It writes the raw values with [write_blocks()]. Their stamp binds them to the
#' results file, to the value code and to the analysis files.
#'
#' @param results_file The path of the results file, from [write_results()].
#'   Its object is the argument of each block function.
#' @param blocks_file The path of an R file that assigns the object `blocks`,
#'   a named list of blocks.
#' @param path The path of the blocks file to write. Its folder MUST exist. The
#'   stamp names `results_file` relative to this folder, and the readers find it
#'   there.
#' @param home The folder of the project. The names of `source_md5` in the
#'   manifest are paths relative to it.
#' @param run_all `FALSE` runs an analysis file only when its top level holds
#'   functions and constants. `TRUE` also runs a file that assigns another value,
#'   see the section "The analysis files". Give `TRUE` only when you know that such
#'   a file holds definitions.
#' @details
#' A definition of `blocks.R` is drawing code when its name starts with `draw_`, in
#' any case, such as `draw_theme()` or `DRAW_COLOURS`. Each other definition is
#' value code.
#'
#' `make_blocks()` does these steps, in this order:
#' 1. It checks the shape of `blocks_file`, see [blocks_stamp()], and stops
#'    before it runs a file of another shape.
#' 2. It makes the stamp, and reads `results_file`.
#' 3. It compares the analysis files with the manifest and runs them, as the next
#'    section tells. Then it runs `blocks_file` in a new environment that finds
#'    their functions and constants.
#' 4. It calls the function of each block on the results object, in the order
#'    of `blocks`. After each call, it sets each option of R that
#'    existed before the call back to its earlier value. It removes the options that
#'    the call added, unless the call loaded a package. Then all added options stay,
#'    because the package can need them. It rounds the value to the `digits` of the
#'    block.
#' 5. It stops at the first block that gives an error or an invalid value. A
#'    block MUST return a data.frame. A block with a [figure()] MAY return a named
#'    list of data.frames. No character or factor cell holds a formatted number,
#'    such as `"1.2"`, `"5%"` or `"p < 0.05"`. The counts of a block with `parts` add up to
#'    their total, see [block()]. The message gives the number and
#'    the name of the block.
#' 6. It calls [write_blocks()] with a list of the raw values, named as
#'    `blocks` and in its order. A block with only an [external()] has no value.
#'
#' A stop in steps 1 to 5 comes before the write, so `make_blocks()` then
#' writes no file. No formatter runs: the blocks file holds raw values.
#'
#' Run `make_blocks()` again after a change of the results file or of the value
#' code, see [blocks_stamp()]. The readers stop until then.
#'
#' @section The analysis files:
#' The analysis files are those that `source_md5` of the manifest names.
#' `make_blocks()` and [draw_blocks()] stop when one of them is absent or has
#' another md5. So the code that runs is the code of the stamp.
#'
#' They then run each `.R` file whose top level holds only functions and constants,
#' in the order of `source_md5`. When two files assign one name, the last one wins.
#' The files run in a new environment that does not find the objects of your
#' workspace. So a constant that you changed in your session cannot reach a value.
#' Both functions stop when `attach()` put a list, a data.frame or a file on the
#' search path. The message gives the call of `detach()`.
#'
#' A file with another expression at the top level is a script, such as the run
#' script, and they do not run it.
#'
#' An analysis file MAY build a constant in steps, such as `CFG <- list()` and then
#' `CFG$a$b <- 3`. The expression of a constant holds literals, names, formulas,
#' operators and calls of these functions only:
#' - `c()`, `list()`, `data.frame()`, `data.table::data.table()`, `matrix()`,
#'   `factor()`, `character()`, `numeric()`, `integer()` and `logical()`.
#' - `as.character()`, `as.numeric()`, `as.integer()`, `as.logical()` and
#'   `as.Date()`.
#' - `rep()`, `rep_len()`, `seq()`, `seq_len()`, `seq_along()`, `rev()`, `sort()`,
#'   `unique()`, `length()`, `names()`, `unname()`, `unlist()`, `setNames()` and
#'   `utils::modifyList()`.
#' - `isTRUE()`, `isFALSE()`, `is.null()`, `is.na()`, `nchar()`, `sum()`, `min()`,
#'   `max()`, `exp()`, `log()`, `log10()`, `sqrt()` and `round()`.
#' - `paste()`, `paste0()`, `sprintf()`, `sub()`, `gsub()`, `toupper()`,
#'   `tolower()` and `file.path()`.
#'
#' With another call, such as `lapply()` or one of your own functions, the whole file
#' does not run. A call inside a `function(...)` does not count. A file that assigns
#' the name of one of these functions, such as `c`, does not run either.
#'
#' With `run_all = TRUE`, an assignment MAY call any function, such as
#' `LEVELS <- make_levels()`. A file with a top-level call that is no assignment,
#' such as `library()` or `run_plan()`, is still a script. It does not run, so the
#' manifest MAY name the run script. The stamp holds `run_all`, and
#' [draw_blocks()] takes it from there. So the values and the drawings run the same
#' files.
#'
#' The error of a block that does not find a function or a constant names each file
#' that did not run.
#' @return `path`, invisibly.
#' @inherit read_blocks examples
#' @family blocks
#' @export
make_blocks <- function(
  results_file,
  blocks_file,
  path,
  home = ".",
  run_all = FALSE
) {
  check_run_all(run_all)
  wrote_none <- ", so writeit::make_blocks() wrote no file"
  # The digest and the md5 come before the code runs and the results are
  # read. A file that changes in between gives a stamp that no reader accepts.
  code <- blocks_code(blocks_file)
  if (!is.null(code$fault)) {
    stop(code$fault, wrote_none, ".", call. = FALSE)
  }
  read <- read_with_md5(results_file)
  stamp <- stamp_of(read, code$md5, results_file, path, run_all)
  analysis <- analysis_env(stamp$source_md5, home, run_all)
  blocks <- sourced_blocks(blocks_file, analysis$env)
  values <- list()
  for (k in seq_along(blocks)) {
    if (is.null(blocks[[k]][["fn"]])) {
      next
    }
    got <- block_value(blocks[[k]], read$results, analysis$skipped)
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
    values[names(blocks)[k]] <- list(got$value)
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
#'   schema = 2L,
#'   results_md5 = "00112233445566778899aabbccddeeff",
#'   results_file = "results.qs2",
#'   code_md5 = "ffeeddccbbaa99887766554433221100",
#'   source_md5 = c(run.R = "fedcba9876543210fedcba9876543210"),
#'   run_all = FALSE,
#'   version = "v001",
#'   scenario = NULL,
#'   sim = NULL,
#'   fake = FALSE,
#'   manifest_extra = list()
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
# options of R are set back after the call. `skipped` as in analysis_env().
block_value <- function(b, results, skipped) {
  value <- call_keeping_options(b[["fn"]], results)
  if (inherits(value, "error")) {
    return(list(value = NULL, error = block_error(value, skipped)))
  }
  problem <- raw_value_problem(value)
  if (is.null(problem) && is_value_list(value)) {
    problem <- if (!inherits(b[["figure"]], "writeit_figure")) {
      paste(
        "returned a list, and only a block with a figure MAY return a named",
        "list of data.frames"
      )
    } else {
      sheets_problem(value_sheets(b[["figure"]]$name, value))
    }
  }
  if (!is.null(problem)) {
    return(list(value = NULL, error = paste0("it ", problem)))
  }
  raw <- value
  if (!is.null(b[["digits"]])) {
    value <- round_doubles(value, b[["digits"]])
  }
  if (!is.null(b[["parts"]])) {
    # A rounded count is always whole, so the counts are checked before digits. The paper
    # shows the rounded ones, and they add up too.
    problem <- c(
      parts_value_problem(raw, b[["parts"]]),
      parts_value_problem(value, b[["parts"]])
    )
    if (length(problem) > 0) {
      return(list(value = NULL, error = paste0("it ", problem[1])))
    }
  }
  return(list(value = value, error = NULL))
}

# The data.frame `value` with each double column rounded to `digits`
# significant digits. An integer column keeps its value, and so does a date,
# which is a double with a class. In a list of data.frames, it rounds each one.
round_doubles <- function(value, digits) {
  if (!is.data.frame(value)) {
    return(lapply(value, round_doubles, digits = digits))
  }
  for (col in seq_along(value)) {
    x <- value[[col]]
    if (is.double(x) && !is.object(x)) {
      value[[col]] <- signif(x, digits)
    }
  }
  return(value)
}

# The message of the error `e` of a function of blocks.R. When R found no
# function, it adds that the code MUST name the package of each call, because
# writeit attaches no package. When R found no function or no object, it also gives
# the text `skipped` of analysis_env() on the files that can hold it.
block_error <- function(e, skipped) {
  msg <- conditionMessage(e)
  no_function <- says(msg, "could not find function \"%s\"")
  if (no_function) {
    msg <- paste0(
      msg,
      ". A function of blocks.R MUST name the package of each function that ",
      "it calls, for example data.table::data.table(), because writeit ",
      "attaches no package"
    )
  }
  if (no_function || says(msg, "object '%s' not found")) {
    msg <- paste(c(msg, skipped), collapse = "")
  }
  return(msg)
}

# TRUE when the text `msg` holds the message `english` of R, in English or in the
# language of the session, up to its first name.
says <- function(msg, english) {
  starts <- sub("%s.*$", "", c(english, gettext(english, domain = "R")))
  starts <- unique(starts[nzchar(starts)])
  return(any(vapply(starts, grepl, logical(1), x = msg, fixed = TRUE)))
}

# The value of fn(results), or its error. The options of R are set back
# after the call, also when it stops.
call_keeping_options <- function(fn, results) {
  restore <- keep_options()
  on.exit(restore(), add = TRUE)
  return(tryCatch(fn(results), error = function(e) return(e)))
}

# Records the options of R now, and returns a function that sets them back
# and removes each option that was added since. When a package was loaded since,
# the added options stay: a package such as data.table sets its options only
# when it loads, and fails without them.
keep_options <- function() {
  before <- options()
  loaded <- loadedNamespaces()
  return(function() {
    if (length(setdiff(loadedNamespaces(), loaded)) == 0) {
      added <- setdiff(names(options()), names(before))
      options(structure(rep(list(NULL), length(added)), names = added))
    }
    options(before)
    return(invisible(NULL))
  })
}
