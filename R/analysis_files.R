# The analysis files: the files of manifest$source_md5. make_blocks() and
# draw_blocks() run blocks.R on their functions and constants, so both compare
# each file with its md5 first.

# A new environment with the functions and the constants of the analysis, as
# list(env, skipped). It stops when a file that `source_md5` names is absent from
# the folder `home`, or has another md5.
#
# It runs each file of analysis_definitions(), in the order of `source_md5`. The
# parent has the packages of the session and not its workspace, and
# check_search_path() finds no attached data. So no object of the session can reach a
# value, only the code that the md5 values bind.
#
# `skipped` is the end of an error message on the R files that did not run, or
# character(0) when each one ran.
analysis_env <- function(source_md5, home, run_all) {
  if (!is_nonempty_string(home) || !dir.exists(home)) {
    stop("`home` must be the path of one existing folder.", call. = FALSE)
  }
  check_search_path()
  check_source_md5(source_md5, home)
  files <- names(source_md5)
  files <- files[grepl("\\.[Rr]$", files)]
  found <- lapply(file.path(home, files), analysis_definitions, run_all)
  line <- vapply(found, function(f) return(f$line), integer(1))
  runs <- is.na(line)
  env <- new.env(parent = parent.env(globalenv()))
  run_definitions(found[runs], files[runs], env)
  return(list(
    env = env,
    skipped = skipped_text(paste0(files, ":", line)[!runs], run_all)
  ))
}

# The entries of search() that R and development tools make, apart from packages.
# R CMD check runs the examples of a package with the entry CheckExEnv.
search_entries <- c(
  c(".GlobalEnv", "Autoloads", "CheckExEnv"),
  c("devtools_shims", "renv:shims", "org:r-lib", "ESSR")
)

# Stops when the search path `entries` holds a list, a data.frame or a file that
# attach() put there, because a value could take an object from it.
check_search_path <- function(entries = search()) {
  known <- entries %in% search_entries | grepl("^(package|tools):", entries)
  if (all(known)) {
    return(invisible(NULL))
  }
  first <- encodeString(entries[!known][1], quote = "\"")
  stop(
    "attach() put ",
    first,
    " on the search path, so a value could take an object from it. Run ",
    "detach(",
    first,
    ", character.only = TRUE).",
    call. = FALSE
  )
}

# Stops unless `run_all` is TRUE or FALSE.
check_run_all <- function(run_all) {
  if (!isTRUE(run_all) && !isFALSE(run_all)) {
    stop("`run_all` must be TRUE or FALSE.", call. = FALSE)
  }
  return(invisible(NULL))
}

# The value `skipped` of analysis_env() for the places `places`.
skipped_text <- function(places, run_all) {
  if (length(places) == 0) {
    return(character(0))
  }
  return(paste0(
    ". writeit did not run ",
    paste(places, collapse = ", "),
    ", because the top level holds more than ",
    if (run_all) {
      "assignments"
    } else {
      paste0(
        "functions and constants. When the file holds definitions only, give ",
        "writeit::make_blocks() the argument run_all = TRUE"
      )
    }
  ))
}

# Stops unless each file that `source_md5` names is in `home` with its md5.
check_source_md5 <- function(source_md5, home) {
  now <- unname(tools::md5sum(file.path(home, names(source_md5))))
  bad <- is.na(now) | now != source_md5
  if (!any(bad)) {
    return(invisible(NULL))
  }
  first <- which(bad)[1]
  stop(
    file.path(home, names(source_md5)[first]),
    if (is.na(now[first])) " is absent" else " changed after the analysis ran",
    ", so the code of the analysis is not the code that made the results. ",
    "Run the analysis again, or give the folder of the project as `home`.",
    call. = FALSE
  )
}

# The expressions of the R file `file`, as list(exprs, line). `line` is NA when the
# top level holds only definitions, and else the line of the first other
# expression. Such a file is a script, and writeit never runs it. A definition is
# an assignment of a function or a constant, and with `run_all` TRUE any assignment.
# A file that does not parse has the line of the fault.
analysis_definitions <- function(file, run_all = FALSE) {
  exprs <- parse_kept(file)
  if (is.null(exprs)) {
    return(list(exprs = NULL, line = parse_fault(file)$line))
  }
  is_one <- if (run_all) is_plain_assignment else is_analysis_definition
  ok <- vapply(exprs, is_one, logical(1))
  return(list(exprs = exprs, line = expr_lines(exprs)[!ok][1]))
}

# TRUE when the top-level expression `e` assigns with <- or =.
is_plain_assignment <- function(e) {
  return(is_assignment_call(e) && !identical(e[[1]], as.name("<<-")))
}

# TRUE when the top-level expression `e` assigns with <- or = a function or a
# constant to a name, or to a part of one, such as CFG$a$b. The name MUST NOT be one
# of analysis_constant_calls, because then a constant could call another function.
is_analysis_definition <- function(e) {
  if (!is_plain_assignment(e)) {
    return(FALSE)
  }
  target <- e[[2]]
  while (is.call(target)) {
    if (
      !as.character(target[[1]])[1] %in% c("$", "[[", "[", "names") ||
        !all_constant(as.list(target)[-(1:2)])
    ) {
      return(FALSE)
    }
    target <- target[[2]]
  }
  if (!is.symbol(target)) {
    return(FALSE)
  }
  own <- sub("<-$", "", as.character(target))
  return(!own %in% analysis_constant_calls && is_analysis_constant(e[[3]]))
}

# The functions that the expression of a constant of an analysis file can call.
# None of them reads a file, the clock or a random number, and none calls a function
# that it gets as an argument. ?make_blocks names them.
analysis_constant_calls <- c(
  c("(", "{", "[", "[[", "$", ":", "+", "-", "*", "/", "^", "%%", "%/%"),
  c("%in%", "==", "!=", "<", ">", "<=", ">=", "!", "&", "&&", "|", "||"),
  c("if", "c", "list", "data.frame", "factor", "matrix"),
  c("character", "numeric", "integer", "logical"),
  c("as.character", "as.numeric", "as.integer", "as.logical", "as.Date"),
  c("rep", "rep_len", "seq", "seq_len", "seq_along", "rev", "sort", "unique"),
  c("length", "names", "unname", "unlist", "setNames", "stats::setNames"),
  c("isTRUE", "isFALSE", "is.null", "is.na", "nchar", "sum", "min", "max"),
  c("exp", "log", "log10", "sqrt", "round", "paste", "paste0", "sprintf"),
  c("sub", "gsub", "toupper", "tolower", "file.path"),
  c("utils::modifyList", "data.table::data.table")
)

# TRUE when the code `x` is the expression of a constant: literals, names, a
# formula, function(...), and calls of the functions above. The code in function(...)
# does not run here.
is_analysis_constant <- function(x) {
  if (!is.call(x) || is_function_code(x)) {
    return(TRUE)
  }
  head <- paste(deparse(x[[1]]), collapse = "")
  if (head == "~") {
    return(TRUE)
  }
  # A name such as `[[` has backticks in the text of deparse().
  head <- gsub("`", "", head, fixed = TRUE)
  return(head %in% analysis_constant_calls && all_constant(as.list(x)[-1]))
}

# TRUE when each element of `parts` is the expression of a constant. An empty
# argument, as in x[, 1], is one.
all_constant <- function(parts) {
  for (i in seq_along(parts)) {
    empty <- identical(parts[[i]], quote(expr = ))
    if (!empty && !is_analysis_constant(parts[[i]])) {
      return(FALSE)
    }
  }
  return(TRUE)
}

# Runs the expressions of each element of `found`, the values of
# analysis_definitions() for the files `files`, in the environment `env`.
run_definitions <- function(found, files, env) {
  for (i in seq_along(found)) {
    tryCatch(
      for (e in as.list(found[[i]]$exprs)) {
        eval(e, env)
      },
      error = function(e) {
        stop(
          "The analysis file ",
          files[i],
          " gave an error: ",
          conditionMessage(e),
          ". writeit runs the files in the order of manifest$source_md5",
          call. = FALSE
        )
      }
    )
  }
  return(invisible(NULL))
}
