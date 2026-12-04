# Compares the manuscript functions of writeit with those of pbn 2026.12.20
# on the inputs of the tests of pbn, and lists the differences that the
# design of writeit intends.
#
# Run it from the top folder of writeit:
#
#   Rscript compat/manuscript_parity.R --pbn <pbn checkout> --lib <library> \
#     [--study <project folder>] [--only <section>]
#
# <library> MUST hold pbn, built from `git archive b4d9bb5` of the pbn
# checkout, checkit and the writeit to test. The script puts <library>
# first in .libPaths(), and stops when pbn, checkit or writeit loads from
# another library. It exports b4d9bb5 of the pbn checkout to a temporary
# folder, and sources its tests/testthat/helper-*.R into an environment
# whose parent is the namespace of pbn.
#
# The sections, each run by --only <section>, or all without --only:
# - figures: plot_dag(), plot_path_model() and panel_numbers() on each
#   input that test-plot_diagrams.R and test-panel_numbers.R of pbn pass to
#   them. Where pbn stops, the two messages MUST be identical(). Where pbn
#   gives a plot, the two plots MUST have the same number of layers, and
#   ggplot2::layer_data(p, i) MUST be identical() for each layer i.
# - guidelines: read_guidelines(), rule_guidelines_valid() and
#   rule_guidelines_covered() on each call that the test_that() blocks of
#   test-rules_2026_11_26.R, test-rules_2026_11_28.R and the blocks of
#   test-rules_2026_12_02.R whose label names reported_in make, directly or
#   through the rule runner of pbn. Each call of pbn is compared at once,
#   while its project folder exists. A rule of pbn gets the set of the
#   project; writeit gets the keys of that set, from guideline_set_keys() of
#   pbn, and the layout parameters of pbn. read_guidelines() of writeit gets
#   the keys that pbn got. The value, or the message of the error, MUST be
#   identical(). A rule MUST give findings (FAIL or WARN) on one call and
#   PASS (no row) on another, and read_guidelines() MUST stop on one call
#   and give a value on another.
#
# A difference MUST be in the table `intended` below, with the clause of the
# Decisions section of the plan contract, or the resolution of pbn#2, that
# explains it. The script exits 1 on a difference that no entry explains, on
# a difference that two entries explain, on an entry that explains no
# difference, on a test of pbn that fails with pbn, and on a function that
# the section compares on 0 inputs, on no input where pbn stops or on no
# input where pbn gives a plot.
#
# This version reads --study and checks that the folder exists, but no
# section reads it yet.
#
# The choices of this script:
# - An input is each distinct list of arguments that a test_that() block
#   passes to one of the functions. The script evaluates the body of each
#   block from the export, with each function replaced by a function that
#   keeps its arguments and then calls pbn. So the inputs are the objects
#   of pbn's tests, not copies typed again. The expectations of the tests
#   run too, and a failed one is a fault. A block that passes more than one
#   input gives one input for each, with its number in brackets after the
#   label. An input that a block passes twice counts once.
# - A difference names the function, the layer and the columns of
#   layer_data() that differ, so a change of one value is visible.
# - A table entry matches a difference by kind, rule, a part of the name
#   of the input ("*": any input), the exact pbn value and the exact
#   writeit value.

started <- proc.time()[["elapsed"]]
args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(flag, required = TRUE) {
  at <- match(flag, args)
  if (is.na(at) || at == length(args)) {
    if (!required) {
      return(NULL)
    }
    stop("Give ", flag, " <value>.", call. = FALSE)
  }
  return(args[[at + 1]])
}
pbn_checkout <- normalizePath(arg_value("--pbn"), mustWork = TRUE)
lib <- normalizePath(arg_value("--lib"), mustWork = TRUE)
study <- arg_value("--study", required = FALSE)
if (!is.null(study)) {
  study <- normalizePath(study, mustWork = TRUE)
}
all_sections <- c("figures", "guidelines")
only <- arg_value("--only", required = FALSE)
if (!is.null(only) && !only %in% all_sections) {
  stop(
    "--only MUST be one of: ",
    paste(all_sections, collapse = ", "),
    ". Got: ",
    only,
    ".",
    call. = FALSE
  )
}
sections <- if (is.null(only)) all_sections else only
.libPaths(c(lib, .libPaths()))
for (pkg in c("pbn", "checkit", "writeit")) {
  loadNamespace(pkg)
  where <- dirname(getNamespaceInfo(asNamespace(pkg), "path"))
  if (!identical(normalizePath(where), lib)) {
    stop(pkg, " loads from ", where, ", not from ", lib, call. = FALSE)
  }
  cat(
    pkg,
    " ",
    as.character(utils::packageVersion(pkg, lib.loc = lib)),
    " from ",
    where,
    "\n",
    sep = ""
  )
}
# The bodies of the tests of pbn call the expectations of testthat.
suppressPackageStartupMessages(library(testthat))
pbn_ns <- asNamespace("pbn")
pbn_fn <- function(name) return(get(name, envir = pbn_ns))
writeit_fn <- function(name) return(get(name, envir = asNamespace("writeit")))

# The tests of pbn at b4d9bb5 ------------------------------------------------

export <- tempfile("pbn_b4d9bb5_")
dir.create(export)
tar_file <- file.path(export, "pbn.tar")
status <- system2(
  "git",
  c("-C", shQuote(pbn_checkout), "archive", "-o", shQuote(tar_file), "b4d9bb5")
)
if (status != 0) {
  stop("git archive b4d9bb5 failed in ", pbn_checkout, call. = FALSE)
}
utils::untar(tar_file, exdir = export)
tests <- file.path(export, "tests", "testthat")

helpers <- new.env(parent = pbn_ns)
for (h in sort(list.files(tests, "^helper-.*\\.R$", full.names = TRUE))) {
  sys.source(h, envir = helpers)
}

# The environment of the test file `file`: each top-level assignment of the
# file, evaluated with the helpers as the parent.
test_file_env <- function(file) {
  env <- new.env(parent = helpers)
  exprs <- parse(file.path(tests, file), keep.source = FALSE)
  for (e in exprs) {
    is_assign <- is.call(e) &&
      as.character(e[[1]]) %in% c("<-", "=") &&
      is.symbol(e[[2]])
    if (is_assign) {
      eval(e, envir = env)
    }
  }
  return(env)
}

# The value of `expr`, or an object of the class "stopped" with the message
# of its error.
value_or_stop <- function(expr) {
  return(tryCatch(expr, error = function(e) {
    return(structure(list(message = conditionMessage(e)), class = "stopped"))
  }))
}
stopped <- function(x) return(inherits(x, "stopped"))

# The records of the run ----------------------------------------------------

# Each difference: the kind of the comparison, the input, the rule or the
# item, and the values of pbn and of writeit as text.
differences <- list()
add_difference <- function(kind, fixture, rule, pbn, writeit) {
  differences[[length(differences) + 1]] <<- data.frame(
    kind = kind,
    fixture = fixture,
    rule = rule,
    pbn = pbn,
    writeit = writeit
  )
  return(invisible(NULL))
}
# The faults of the script itself, such as a pbn test that failed.
faults <- character(0)

# figures ---------------------------------------------------------------------

figure_functions <- c("plot_dag", "plot_path_model", "panel_numbers")
figure_tests <- c(
  "test-plot_diagrams.R" = 14L,
  "test-panel_numbers.R" = 3L
)

# Inputs: every list of arguments that the test file `file` passes to one
# of `figure_functions`, test_that() block by test_that() block. Each input
# is a list with the function name `fn`, the arguments `args` and the name
# `name`.
figure_test_inputs <- function(file) {
  env <- test_file_env(file)
  kept <- list()
  keep <- function(fn, a) {
    for (k in kept) {
      if (identical(k$fn, fn) && identical(k$args, a)) {
        return(invisible(NULL))
      }
    }
    kept[[length(kept) + 1]] <<- list(fn = fn, args = a)
    return(invisible(NULL))
  }
  wrap <- function(fn) {
    force(fn)
    return(function(...) {
      keep(fn, list(...))
      return(pbn_fn(fn)(...))
    })
  }
  for (fn in figure_functions) {
    assign(fn, wrap(fn), envir = env)
  }
  out <- list()
  n_tests <- 0L
  exprs <- parse(file.path(tests, file), keep.source = FALSE)
  for (e in exprs) {
    if (!is.call(e) || !identical(e[[1]], as.name("test_that"))) {
      next
    }
    n_tests <- n_tests + 1L
    label <- eval(e[[2]], envir = env)
    kept <- list()
    body_env <- new.env(parent = env)
    # expect_error() returns the error it caught, so the value of a body
    # can be an error object; only the handler marks a failed body.
    failed <- NULL
    tryCatch(
      eval(e[[3]], envir = body_env),
      error = function(err) {
        failed <<- conditionMessage(err)
        return(NULL)
      }
    )
    suppressMessages(withr::deferred_run(body_env))
    if (!is.null(failed)) {
      faults <<- c(
        faults,
        paste0(file, " \"", label, "\" failed with pbn: ", failed)
      )
    }
    for (k in seq_along(kept)) {
      name <- paste0(file, ": ", label)
      if (length(kept) > 1) {
        name <- paste0(name, " [", k, "]")
      }
      kept[[k]]$name <- name
      out[[length(out) + 1]] <- kept[[k]]
    }
  }
  if (n_tests != figure_tests[[file]]) {
    faults <<- c(
      faults,
      paste0(
        file,
        " has ",
        n_tests,
        " test_that() blocks, not ",
        figure_tests[[file]]
      )
    )
  }
  return(out)
}

# The names of the columns of two data.frames `a` and `b` that are not
# identical, or "<columns>" when the two have different names.
differing_columns <- function(a, b) {
  if (!identical(names(a), names(b))) {
    return("<columns>")
  }
  bad <- names(a)[!vapply(
    names(a),
    function(n) return(identical(a[[n]], b[[n]])),
    logical(1)
  )]
  if (length(bad) == 0) {
    return("<attributes>")
  }
  return(paste(bad, collapse = ", "))
}

# Compares pbn and writeit on one input. Returns "stop" when pbn stops and
# "plot" when pbn gives a plot.
compare_figure <- function(input) {
  old <- value_or_stop(do.call(pbn_fn(input$fn), input$args))
  new <- value_or_stop(do.call(writeit_fn(input$fn), input$args))
  if (stopped(old) || stopped(new)) {
    old_text <- if (stopped(old)) paste("stopped:", old$message) else "plot"
    new_text <- if (stopped(new)) paste("stopped:", new$message) else "plot"
    if (!identical(old_text, new_text)) {
      add_difference("figures", input$name, input$fn, old_text, new_text)
    }
    return(if (stopped(old)) "stop" else "plot")
  }
  n_old <- length(old$layers)
  n_new <- length(new$layers)
  if (!identical(n_old, n_new)) {
    add_difference(
      "figures",
      input$name,
      paste(input$fn, "layers"),
      paste(n_old, "layers"),
      paste(n_new, "layers")
    )
    return("plot")
  }
  for (i in seq_len(n_old)) {
    a <- ggplot2::layer_data(old, i)
    b <- ggplot2::layer_data(new, i)
    if (!identical(a, b)) {
      add_difference(
        "figures",
        input$name,
        paste0(input$fn, " layer ", i),
        "layer_data",
        paste("differs in", differing_columns(a, b))
      )
    }
  }
  return("plot")
}

section_figures <- function() {
  cat("\nSection figures\n")
  inputs <- list()
  for (file in names(figure_tests)) {
    inputs <- c(inputs, figure_test_inputs(file))
  }
  # A plot of a pbn test that draws a grob opens a device; close it.
  grDevices::graphics.off()
  outcome <- vapply(inputs, compare_figure, character(1))
  fns <- vapply(inputs, function(x) return(x$fn), character(1))
  cat("Inputs compared, by function (pbn stops / pbn gives a plot):\n")
  for (fn in figure_functions) {
    n <- sum(fns == fn)
    n_stop <- sum(fns == fn & outcome == "stop")
    n_plot <- sum(fns == fn & outcome == "plot")
    cat(sprintf("- %-16s %3d inputs (%d stop, %d plot)\n", fn, n, n_stop, n_plot))
    if (n == 0) {
      faults <<- c(faults, paste("figures compared 0 inputs of", fn))
    }
    if (n_stop == 0 || n_plot == 0) {
      faults <<- c(
        faults,
        paste("figures has no input of", fn, "where pbn stops or gives a plot")
      )
    }
  }
  for (input in inputs) {
    cat("    ", input$fn, ": ", input$name, "\n", sep = "")
  }
  return(invisible(NULL))
}

# guidelines ------------------------------------------------------------------

guideline_tests <- c(
  "test-rules_2026_11_26.R" = 19L,
  "test-rules_2026_11_28.R" = 16L,
  "test-rules_2026_12_02.R" = 20L
)
# Of test-rules_2026_12_02.R, only the blocks whose label holds this text.
guideline_label_filter <- c("test-rules_2026_12_02.R" = "reported_in")
# The layout of pbn, as parameters of the rules of writeit (D4).
pbn_layout <- list(
  versions = "v*_functions",
  version_pattern = "^(v[0-9]{2})_functions$",
  blocks_file = "{version}_functions/blocks.R",
  block_call = "pbn::block"
)
guideline_functions <- c(
  "read_guidelines",
  "rule_guidelines_valid",
  "rule_guidelines_covered"
)
# The outcome of each comparison: the function and "open" (pbn gives a
# FAIL or a WARN, or stops) or "pass" (pbn gives no row, or a value).
guideline_outcomes <- data.frame(fn = character(0), outcome = character(0))
# The name of the test block that runs now, and the count of its calls.
guideline_current <- new.env()

# The findings of a rule as text, one line "status | path | detail" each.
findings_text <- function(x) {
  if (stopped(x)) {
    return(paste("stopped:", x$message))
  }
  if (!is.data.frame(x)) {
    return(paste("not a data.frame:", class(x)[1]))
  }
  return(paste(x$status, x$path, x$detail, sep = " | "))
}

# Records the differences of one comparison. For read_guidelines(), a value
# is compared whole, and a stop by its message. For a rule, each finding of
# pbn is compared with the finding of writeit in the same place.
compare_guideline <- function(fn, old, new) {
  guideline_current$n <- guideline_current$n + 1L
  name <- paste0(guideline_current$name, " [", guideline_current$n, "]")
  open <- if (fn == "read_guidelines") {
    stopped(old)
  } else {
    !stopped(old) && nrow(old) > 0
  }
  guideline_outcomes <<- rbind(
    guideline_outcomes,
    data.frame(fn = fn, outcome = if (open) "open" else "pass")
  )
  if (identical(old, new)) {
    return(invisible(NULL))
  }
  if (fn == "read_guidelines") {
    old_text <- if (stopped(old)) paste("stopped:", old$message) else "value"
    new_text <- if (stopped(new)) paste("stopped:", new$message) else "value"
    if (identical(old_text, new_text)) {
      old_text <- "value"
      new_text <- paste("value differs in", differing_columns(old, new))
    }
    add_difference("guidelines", name, fn, old_text, new_text)
    return(invisible(NULL))
  }
  a <- findings_text(old)
  b <- findings_text(new)
  if (length(a) != length(b) || identical(a, b)) {
    add_difference(
      "guidelines",
      name,
      fn,
      paste(a, collapse = "\n"),
      paste(b, collapse = "\n")
    )
    return(invisible(NULL))
  }
  for (i in which(a != b)) {
    add_difference("guidelines", name, fn, a[i], b[i])
  }
  return(invisible(NULL))
}

# The functions that replace the three functions in the namespace of pbn:
# each calls pbn, then writeit on the same project, compares the two, and
# gives the value of pbn, or stops with its error.
guideline_wrappers <- function(originals) {
  set_keys <- pbn_fn("guideline_set_keys")
  finish <- function(old) {
    if (stopped(old)) {
      stop(old$condition)
    }
    return(old)
  }
  run <- function(expr) {
    return(tryCatch(expr, error = function(e) {
      return(structure(
        list(message = conditionMessage(e), condition = e),
        class = "stopped"
      ))
    }))
  }
  return(list(
    read_guidelines = function(home, keys = character(0)) {
      old <- run(originals$read_guidelines(home, keys))
      new <- run(writeit_fn("read_guidelines")(home, "guidelines", keys))
      compare_guideline("read_guidelines", old, new)
      return(finish(old))
    },
    rule_guidelines_valid = function(path, set = "house_2026_11_26") {
      old <- run(originals$rule_guidelines_valid(path, set))
      new <- run(writeit_fn("rule_guidelines_valid")(
        path,
        list(),
        guidelines = "guidelines",
        keys = set_keys(set)
      ))
      compare_guideline("rule_guidelines_valid", old, new)
      return(finish(old))
    },
    rule_guidelines_covered = function(path, set = "house_2026_11_26") {
      old <- run(originals$rule_guidelines_covered(path, set))
      new <- run(do.call(
        writeit_fn("rule_guidelines_covered"),
        c(
          list(path, list(), guidelines = "guidelines", keys = set_keys(set)),
          pbn_layout
        )
      ))
      compare_guideline("rule_guidelines_covered", old, new)
      return(finish(old))
    }
  ))
}

# Puts `fns` in the namespace of pbn in place of the functions of the same
# names, and gives the functions that were there.
swap_pbn <- function(fns) {
  old <- lapply(names(fns), pbn_fn)
  names(old) <- names(fns)
  for (n in names(fns)) {
    unlockBinding(n, pbn_ns)
    assign(n, fns[[n]], envir = pbn_ns)
    lockBinding(n, pbn_ns)
  }
  return(old)
}

# Runs the test_that() blocks of the test file `file` that the filter
# keeps, with the wrapped functions. Returns the number of blocks run.
run_guideline_tests <- function(file) {
  env <- test_file_env(file)
  n_tests <- 0L
  n_run <- 0L
  exprs <- parse(file.path(tests, file), keep.source = FALSE)
  for (e in exprs) {
    if (!is.call(e) || !identical(e[[1]], as.name("test_that"))) {
      next
    }
    n_tests <- n_tests + 1L
    label <- eval(e[[2]], envir = env)
    filter <- guideline_label_filter[file]
    if (!is.na(filter) && !grepl(filter, label, fixed = TRUE)) {
      next
    }
    n_run <- n_run + 1L
    guideline_current$name <- paste0(file, ": ", label)
    guideline_current$n <- 0L
    body_env <- new.env(parent = env)
    failed <- NULL
    tryCatch(
      eval(e[[3]], envir = body_env),
      error = function(err) {
        failed <<- conditionMessage(err)
        return(NULL)
      }
    )
    suppressMessages(withr::deferred_run(body_env))
    if (!is.null(failed)) {
      faults <<- c(
        faults,
        paste0(file, " \"", label, "\" failed with pbn: ", failed)
      )
    }
  }
  if (n_tests != guideline_tests[[file]]) {
    faults <<- c(
      faults,
      paste0(
        file,
        " has ",
        n_tests,
        " test_that() blocks, not ",
        guideline_tests[[file]]
      )
    )
  }
  return(n_run)
}

section_guidelines <- function() {
  cat("\nSection guidelines\n")
  originals <- stats::setNames(
    lapply(guideline_functions, pbn_fn),
    guideline_functions
  )
  swap_pbn(guideline_wrappers(originals))
  on.exit(swap_pbn(originals), add = TRUE)
  for (file in names(guideline_tests)) {
    n <- run_guideline_tests(file)
    cat("- ", file, ": ", n, " test_that() blocks run\n", sep = "")
  }
  cat("Calls compared, by function (pbn gives findings or stops / passes):\n")
  for (fn in guideline_functions) {
    hit <- guideline_outcomes$fn == fn
    n_open <- sum(hit & guideline_outcomes$outcome == "open")
    n_pass <- sum(hit & guideline_outcomes$outcome == "pass")
    cat(sprintf(
      "- %-24s %3d calls (%d open, %d pass)\n",
      fn,
      sum(hit),
      n_open,
      n_pass
    ))
    if (n_open == 0 || n_pass == 0) {
      faults <<- c(
        faults,
        paste("guidelines has no call of", fn, "with findings, or none without")
      )
    }
  }
  return(invisible(NULL))
}

# The intended differences ----------------------------------------------------

entry <- function(kind, fixture, rule, pbn, writeit, reason) {
  return(data.frame(
    kind = kind,
    fixture = fixture,
    rule = rule,
    pbn = pbn,
    writeit = writeit,
    reason = reason
  ))
}
# The table starts empty: the figures of writeit are a copy of those of pbn.
intended <- entry(
  character(0),
  character(0),
  character(0),
  character(0),
  character(0),
  character(0)
)

# The run ---------------------------------------------------------------

for (s in sections) {
  switch(
    s,
    figures = section_figures(),
    guidelines = section_guidelines()
  )
}

# The differences against the table -----------------------------------------

d <- if (length(differences) > 0) {
  do.call(rbind, differences)
} else {
  data.frame(
    kind = character(0),
    fixture = character(0),
    rule = character(0),
    pbn = character(0),
    writeit = character(0)
  )
}
used <- integer(nrow(intended))
unexplained <- 0L
for (i in seq_len(nrow(d))) {
  hit <- which(
    intended$kind == d$kind[i] &
      intended$rule == d$rule[i] &
      vapply(
        intended$fixture,
        function(f) {
          return(f == "*" || grepl(f, d$fixture[i], fixed = TRUE))
        },
        logical(1)
      ) &
      intended$pbn == d$pbn[i] &
      intended$writeit == d$writeit[i]
  )
  used[hit] <- used[hit] + 1L
  if (length(hit) != 1) {
    unexplained <- unexplained + 1L
    cat(
      if (length(hit) == 0) "\nUNLISTED DIFFERENCE" else "\nTWO ENTRIES",
      "\n  kind:    ",
      d$kind[i],
      "\n  fixture: ",
      d$fixture[i],
      "\n  rule:    ",
      d$rule[i],
      "\n  pbn:     ",
      d$pbn[i],
      "\n  writeit: ",
      d$writeit[i],
      "\n",
      sep = ""
    )
  }
}
cat("\nThe intended differences\n")
for (j in seq_len(nrow(intended))) {
  cat(sprintf(
    "- entry %d, %s, %s, fixture %s: %d differences. %s\n",
    j,
    intended$kind[j],
    intended$rule[j],
    intended$fixture[j],
    used[j],
    intended$reason[j]
  ))
  # An entry of a section that did not run is not stale.
  if (used[j] == 0 && intended$kind[j] %in% sections) {
    faults <- c(
      faults,
      paste0(
        "the table entry ",
        j,
        " (",
        intended$kind[j],
        ", ",
        intended$rule[j],
        ", ",
        intended$writeit[j],
        ") explains no difference"
      )
    )
  }
}

cat(
  "\n",
  nrow(d),
  " differences, ",
  nrow(d) - unexplained,
  " in the table, ",
  unexplained,
  " not.\n",
  sep = ""
)
for (f in faults) {
  cat("FAULT: ", f, "\n", sep = "")
}
cat(sprintf("Elapsed: %.0f s\n", proc.time()[["elapsed"]] - started))
if (unexplained > 0 || length(faults) > 0) {
  cat("RESULT: FAIL\n")
  quit(status = 1)
}
cat("RESULT: PASS\n")
