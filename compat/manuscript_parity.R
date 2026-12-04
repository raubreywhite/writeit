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
# - checklists: make_checklists() on each call of the test_that() blocks of
#   test-checklists.R. pbn runs on the project folder, and writeit on a copy
#   of that folder taken before the call, with the arguments that the
#   version, the rule set and the layout of the project give pbn. The value
#   or the message of the error, the warnings, and the bytes of every file
#   of the two folders after the call MUST be identical().
# - outputs: copy_outputs() on each call of the test_that() blocks of
#   test-rules_2026_12_01.R that call it, in the same way. The value or the
#   message, and the names and the bytes of the files of the draft folder,
#   MUST be identical().
# - render: render_built_with() on each call of test-render_built.R, with
#   the fake render of the test. The value or the message, the calls of the
#   render, and the bytes of every file of the two folders MUST be
#   identical().
# - study: with --study <project folder>, the files that git ls-files
#   lists there and each results.qs2 and blocks.qs2 under v02_results/ are
#   copied to a temporary folder. make_checklists() of pbn and of writeit
#   run on two copies of it, and each checklist_* file MUST be identical.
#   render_built() of pbn and of writeit run with Quarto on two more copies,
#   and each .md file in resources/ after the render MUST be identical.
#   Without --study the section is skipped. It exits 2 when Pandoc or
#   Quarto is absent.
# - built: rule_built_layout(), rule_built_outputs_current() and
#   rule_built_reads_own_version() on each call that the test_that() blocks
#   of test-rules_2026_11_20.R, test-rules_2026_12_01.R and
#   test-rules_2026_12_02.R make, directly or through the rule runner of
#   pbn. Each call of pbn is compared at once with writeit, which gets the
#   parity values of the plan contract and the checkit scope of the
#   project. The argument calls of built_reads_own_version holds
#   pbn::txt and pbn::read_blocks only when needs_pbn_blocks() of pbn is
#   TRUE for the set (D3). The findings MUST be identical(). Each rule MUST
#   give findings on one call and PASS (no row) on another.
#
# - display: rule_display_numbering() on each call that the test_that()
#   blocks of test-rules_2026_11_27.R, test-rules_display_ed.R and the
#   blocks of test-rules_2026_12_02.R whose label holds "resources/" make,
#   directly or through the rule runner of pbn. writeit gets the parity
#   values of the plan contract, the checkit scope of the project, and
#   `rendered` TRUE from the set house_2026_12_02 of pbn (D3). The findings
#   MUST be identical(). The rule MUST give a FAIL on one call and a PASS
#   on another.
# - plots: rule_no_plot_title(), rule_no_plot_subtitle() and
#   rule_no_plot_caption() on each call of the test_that() blocks of
#   test-rules_2026_11_25.R. writeit gets the files of code_files() of pbn
#   for the project as `files$code`, so the two read the same files. The
#   findings MUST be identical(). Each rule MUST give findings on one call
#   and PASS (no row) on another.
# - handover: rule_results_contract(), rule_results_current() and
#   rule_blocks_list() on each call that the test_that() blocks of
#   test-check_project.R, test-rules_2026_11_28.R and
#   test-check_rules_code.R make, directly or through the rule runner of
#   pbn. writeit gets the parity values of the plan contract and the
#   checkit scope of the project; results_current gets as `inert` the
#   files that manifest_md5_of() of pbn leaves out for the set of the call,
#   and blocks_list gets as files$code the files of code_files() of pbn and
#   others "{version}_functions/*.R". The findings MUST be identical(). For
#   each rule, pbn MUST give a FAIL on one call and no row on another, and
#   so MUST writeit.
# - composed: each call of project_findings() or project_report() in the
#   test_that() blocks of test-check_project.R, test-check_rules_code.R,
#   test-rules_2026_11_20.R, test-rules_2026_11_25.R and
#   test-rules_2026_11_26.R, on a project with the folder manuscript. pbn
#   runs project_report(). writeit runs one checkit::folder_findings() on a
#   copy of the project, with compose_rules(writeit_rules(), general_rules()
#   with the texts of pbn). writeit_rules() gets the messages of pbn and
#   nothing else. Its set is a temporary writeit_2026_12_03.yml with the
#   rules and the levels of the set of the project, and the parity values
#   of the plan contract for each moved rule. Its config file takes the
#   name pbn.yml and the allowed paths and the ignored folders of pbn. The
#   scope is checkit's, with code_files() of pbn as files$code. For each
#   moved rule that pbn runs, the rule and the status of each row MUST be
#   identical(), and for a FAIL or a WARN the detail without the appended
#   ". Fix: <fix>.". A pass detail and a fix are the wording of each
#   package, and test-registry.R pins those of writeit. pbn MUST give each
#   compared rule a FAIL or a WARN on one
#   call and a PASS on another. Only test-check_rules_code.R and the three
#   files of the sets give blocks_list, built_reads_own_version, the
#   guideline rules and the rules no_plot_* a finding.
#
# In a message, each copy of the project folder reads "<home>", so a
# message of pbn and one of writeit compare. The drafts sections MUST each
# compare a call where pbn stops and a call where it gives a value.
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
all_sections <- c(
  "figures",
  "guidelines",
  "checklists",
  "outputs",
  "render",
  "study",
  "built",
  "display",
  "plots",
  "handover",
  "composed"
)
# --only MAY come more than once; each names one section.
at_only <- which(args == "--only")
if (any(at_only == length(args))) {
  stop("Give --only <section>.", call. = FALSE)
}
only <- args[at_only + 1]
bad_only <- setdiff(only, all_sections)
if (length(bad_only) > 0) {
  stop(
    "--only MUST be one of: ",
    paste(all_sections, collapse = ", "),
    ". Got: ",
    paste(bad_only, collapse = ", "),
    ".",
    call. = FALSE
  )
}
sections <- if (length(only) == 0) all_sections else unique(only)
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
  bad <- names(a)[
    !vapply(
      names(a),
      function(n) return(identical(a[[n]], b[[n]])),
      logical(1)
    )
  ]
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
    cat(sprintf(
      "- %-16s %3d inputs (%d stop, %d plot)\n",
      fn,
      n,
      n_stop,
      n_plot
    ))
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

# The drafts: shared parts ----------------------------------------------------

# The texts of pbn in a message of writeit (D12).
pbn_messages <- list(
  program = "pbn",
  writer = "pbn::write_results()",
  block = "pbn::block()",
  make_blocks = "pbn::update_blocks()",
  read_blocks = "pbn::read_blocks()",
  formatters_file = "vNN_functions/formatters.R",
  make_checklists = "pbn::make_checklists()",
  render_built = "pbn::render_built()",
  copy_outputs = "pbn::copy_outputs()",
  source_md5_out = "pbn leaves {file} out of manifest$source_md5",
  block_needed = "The rule set house_2026_11_26 needs it for each block"
)

# Pandoc writes the same .docx twice only with a fixed time.
Sys.setenv(SOURCE_DATE_EPOCH = "1764547200")

is_string <- function(x) {
  return(is.character(x) && length(x) == 1 && !is.na(x) && nzchar(x))
}

# A copy of the folder `from` in a new temporary folder: its normalised path.
copy_tree <- function(from) {
  to <- tempfile("parity_copy_")
  dir.create(to)
  parts <- list.files(from, all.files = TRUE, no.. = TRUE, full.names = TRUE)
  if (length(parts) > 0) {
    ok <- file.copy(parts, to, recursive = TRUE, copy.date = TRUE)
    if (!all(ok)) {
      stop("R could not copy ", from, " to ", to, call. = FALSE)
    }
  }
  return(normalizePath(to, winslash = "/"))
}

# The bytes of each file under the folder `home`, named by the path
# relative to `home`, in radix order. An empty list when there is no folder.
tree_bytes <- function(home) {
  if (!is_string(home) || !dir.exists(home)) {
    return(list())
  }
  files <- sort(
    list.files(home, recursive = TRUE, all.files = TRUE, no.. = TRUE),
    method = "radix"
  )
  out <- lapply(file.path(home, files), function(f) {
    return(readBin(f, "raw", n = file.size(f)))
  })
  names(out) <- files
  return(out)
}

# Records the differences of the files `a` and `b` of tree_bytes(): a file
# in one only, and a file whose bytes differ.
compare_trees <- function(kind, name, rule, a, b) {
  for (f in setdiff(names(a), names(b))) {
    add_difference(kind, name, paste(rule, "files"), f, "absent")
  }
  for (f in setdiff(names(b), names(a))) {
    add_difference(kind, name, paste(rule, "files"), "absent", f)
  }
  for (f in intersect(names(a), names(b))) {
    if (!identical(a[[f]], b[[f]])) {
      add_difference(kind, name, paste(rule, "files"), f, "bytes differ")
    }
  }
  return(invisible(NULL))
}

# The text `x` with each path of `homes` replaced by "<home>".
home_text <- function(x, homes) {
  for (h in homes[vapply(homes, is_string, logical(1))]) {
    x <- gsub(h, "<home>", x, fixed = TRUE)
  }
  return(x)
}

# The value of `expr` with the messages of its warnings as `warnings`, or a
# "stopped" object. With `muffle = FALSE` each warning goes on to the
# caller, so the expect_warning() of a pbn test still sees it.
run_call <- function(expr, muffle) {
  warned <- character(0)
  visible <- TRUE
  value <- withCallingHandlers(
    tryCatch(
      {
        got <- withVisible(expr)
        visible <- got$visible
        got$value
      },
      error = function(e) {
        return(structure(
          list(message = conditionMessage(e), condition = e),
          class = "stopped"
        ))
      }
    ),
    warning = function(w) {
      warned <<- c(warned, conditionMessage(w))
      if (muffle) {
        invokeRestart("muffleWarning")
      }
    }
  )
  return(list(value = value, warnings = warned, visible = visible))
}

# Records the differences of the results `old` and `new` of run_call() of
# one call, with the paths of `homes` as "<home>". Returns "stop" when pbn
# stops and "value" when it gives a value.
compare_call <- function(kind, name, rule, old, new, homes) {
  text <- function(x) {
    if (stopped(x)) {
      return(paste("stopped:", home_text(x$message, homes)))
    }
    return("value")
  }
  a <- text(old$value)
  b <- text(new$value)
  if (!identical(a, b)) {
    add_difference(kind, name, rule, a, b)
  } else if (!stopped(old$value)) {
    va <- old$value
    vb <- new$value
    if (is.character(va) && is.character(vb)) {
      va <- home_text(va, homes)
      vb <- home_text(vb, homes)
    }
    if (!identical(va, vb)) {
      add_difference(kind, name, rule, "value", "value differs")
    }
    if (!identical(old$visible, new$visible)) {
      add_difference(
        kind,
        name,
        paste(rule, "visible"),
        old$visible,
        new$visible
      )
    }
  }
  wa <- paste(home_text(old$warnings, homes), collapse = "\n")
  wb <- paste(home_text(new$warnings, homes), collapse = "\n")
  if (!identical(wa, wb)) {
    add_difference(kind, name, paste(rule, "warnings"), wa, wb)
  }
  return(if (stopped(old$value)) "stop" else "value")
}

# Gives the value of pbn in `old`, or stops with its error.
finish_call <- function(old) {
  if (stopped(old$value)) {
    stop(old$value$condition)
  }
  if (!old$visible) {
    return(invisible(old$value))
  }
  return(old$value)
}

# The record of the calls of the drafts sections: the function, the name of
# the call and the outcome of pbn ("stop" or "value").
draft_calls <- data.frame(fn = character(0), outcome = character(0))
draft_current <- new.env()
next_call_name <- function() {
  draft_current$n <- draft_current$n + 1L
  return(paste0(draft_current$name, " [", draft_current$n, "]"))
}
record_call <- function(fn, outcome) {
  draft_calls <<- rbind(draft_calls, data.frame(fn = fn, outcome = outcome))
  return(invisible(NULL))
}

# Runs the test_that() blocks of the test file `file` with the functions
# `wrappers` in place of those of pbn. `keep` is NULL to run every block, or
# a function of the code of a block that gives TRUE for a block to run.
# `label` is NULL, or a text that the label of a block to run holds.
# Returns the number of blocks run. `expected` is the number of blocks of
# the file.
run_draft_tests <- function(
  file,
  expected,
  wrappers,
  keep = NULL,
  label_has = NULL
) {
  env <- test_file_env(file)
  for (n in names(wrappers)) {
    assign(n, wrappers[[n]], envir = env)
  }
  n_tests <- 0L
  n_run <- 0L
  exprs <- parse(file.path(tests, file), keep.source = FALSE)
  for (e in exprs) {
    if (!is.call(e) || !identical(e[[1]], as.name("test_that"))) {
      next
    }
    n_tests <- n_tests + 1L
    label <- eval(e[[2]], envir = env)
    if (!is.null(keep) && !keep(e[[3]])) {
      next
    }
    if (!is.null(label_has) && !grepl(label_has, label, fixed = TRUE)) {
      next
    }
    n_run <- n_run + 1L
    draft_current$name <- paste0(file, ": ", label)
    draft_current$n <- 0L
    body_env <- new.env(parent = env)
    failed <- NULL
    tryCatch(
      eval(e[[3]], envir = body_env),
      skip = function(sk) {
        cat("  skipped: ", label, ": ", conditionMessage(sk), "\n", sep = "")
        return(NULL)
      },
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
  if (n_tests != expected) {
    faults <<- c(
      faults,
      paste0(file, " has ", n_tests, " test_that() blocks, not ", expected)
    )
  }
  return(n_run)
}

# Prints the calls of `fns` and faults a function with no call, or with no
# call where pbn stops or none where it gives a value.
report_draft_calls <- function(section, fns) {
  cat("Calls compared, by function (pbn stops / pbn gives a value):\n")
  for (fn in fns) {
    hit <- draft_calls$fn == fn
    n_stop <- sum(hit & draft_calls$outcome == "stop")
    n_value <- sum(hit & draft_calls$outcome == "value")
    cat(sprintf(
      "- %-18s %3d calls (%d stop, %d value)\n",
      fn,
      sum(hit),
      n_stop,
      n_value
    ))
    if (n_stop == 0 || n_value == 0) {
      faults <<- c(
        faults,
        paste(
          section,
          "has no call of",
          fn,
          "where pbn stops, or none where it gives a value"
        )
      )
    }
  }
  return(invisible(NULL))
}

# TRUE when the code `x` holds a call of the function `fn`.
calls_fn <- function(x, fn) {
  if (is.call(x)) {
    if (identical(x[[1]], as.name(fn))) {
      return(TRUE)
    }
    return(any(vapply(as.list(x), calls_fn, logical(1), fn = fn)))
  }
  return(FALSE)
}

# checklists ------------------------------------------------------------------

# The rule set of pbn.yml of `home`, or NULL when pbn cannot read it.
pbn_set <- function(home) {
  return(tryCatch(pbn_fn("read_rules")(home)$set, error = function(e) {
    return(NULL)
  }))
}

# The arguments of writeit's make_checklists() that the call
# make_checklists(version, manuscript, home) of pbn implies, with the copy
# `copy` of `home`. They are read from `home` before pbn runs.
checklist_args <- function(version, manuscript, home, copy) {
  valid <- is_string(version) && grepl("^v[0-9]{2}$", version)
  out <- list(
    blocks_file = paste0(version, "_functions/blocks.R"),
    blocks_values = paste0(version, "_results/real/blocks.qs2"),
    home = if (is.null(copy)) home else copy,
    manuscript = manuscript,
    keys = c("not_applicable", "reported_in"),
    layout = "flat",
    rendered = FALSE,
    formatters = list(),
    envir = emptyenv(),
    block_call = "pbn::block",
    fake_attribute = "pbn_fake",
    messages = pbn_messages
  )
  if (!is.null(version)) {
    out <- c(
      list(
        folder = if (valid) {
          file.path("manuscript", "built", version)
        } else {
          version
        }
      ),
      out
    )
  }
  if (is.null(copy) || !valid) {
    return(out)
  }
  if (is_string(manuscript) && startsWith(manuscript, paste0(home, "/"))) {
    out$manuscript <- paste0(copy, substring(manuscript, nchar(home) + 1))
  }
  source_file <- tryCatch(
    pbn_fn("blocks_source_file")(version, home),
    error = function(e) return(NULL)
  )
  if (is_string(source_file)) {
    out$blocks_values <- substring(source_file, nchar(home) + 2)
  }
  set <- pbn_set(home)
  if (!is.null(set)) {
    out$keys <- pbn_fn("guideline_set_keys")(set)
  }
  resources <- file.path(home, "manuscript", "built", version, "resources")
  if (
    dir.exists(resources) &&
      !is.null(set) &&
      pbn_fn("set_is_from")(set, "house_2026_12_02")
  ) {
    out$layout <- "resources"
    out$rendered <- TRUE
  }
  formatters <- tryCatch(
    pbn_fn("formatters_of")(copy, version),
    error = function(e) return(NULL)
  )
  if (is.environment(formatters)) {
    out$formatters <- as.list(formatters, all.names = TRUE)
  }
  return(out)
}

# The function that replaces make_checklists() in the tests of pbn: it
# copies the project, calls pbn on it and writeit on the copy, compares the
# two, and gives the value of pbn, or stops with its error.
checklist_wrapper <- function(version = NULL, manuscript = NULL, home = NULL) {
  name <- next_call_name()
  copy <- if (is_string(home) && dir.exists(home)) copy_tree(home) else NULL
  args <- checklist_args(version, manuscript, home, copy)
  old <- run_call(
    pbn_fn("make_checklists")(version, manuscript, home),
    muffle = FALSE
  )
  new <- run_call(
    do.call(writeit_fn("make_checklists"), args),
    muffle = TRUE
  )
  homes <- c(if (is_string(home)) home, copy)
  outcome <- compare_call(
    "checklists",
    name,
    "make_checklists",
    old,
    new,
    homes
  )
  record_call("make_checklists", outcome)
  if (!is.null(copy)) {
    compare_trees(
      "checklists",
      name,
      "make_checklists",
      tree_bytes(home),
      tree_bytes(copy)
    )
    unlink(copy, recursive = TRUE)
  }
  return(finish_call(old))
}

section_checklists <- function() {
  cat("\nSection checklists\n")
  n <- run_draft_tests(
    "test-checklists.R",
    22L,
    list(make_checklists = checklist_wrapper)
  )
  cat("- test-checklists.R: ", n, " test_that() blocks run\n", sep = "")
  report_draft_calls("checklists", "make_checklists")
  return(invisible(NULL))
}

# outputs ---------------------------------------------------------------------

# The function that replaces copy_outputs() in the tests of pbn. writeit
# gets the folders that pbn takes from the version.
outputs_wrapper <- function(version, home = ".") {
  name <- next_call_name()
  copy <- if (is_string(home) && dir.exists(home)) copy_tree(home) else NULL
  from <- paste0(version, "_results/real/output")
  to <- paste0("manuscript/built/", version)
  old <- run_call(pbn_fn("copy_outputs")(version, home), muffle = FALSE)
  new <- run_call(
    writeit_fn("copy_outputs")(from, to, if (is.null(copy)) home else copy),
    muffle = TRUE
  )
  homes <- c(if (is_string(home)) home, copy)
  outcome <- compare_call("outputs", name, "copy_outputs", old, new, homes)
  record_call("copy_outputs", outcome)
  if (!is.null(copy)) {
    compare_trees(
      "outputs",
      name,
      "copy_outputs",
      tree_bytes(file.path(home, to)),
      tree_bytes(file.path(copy, to))
    )
    unlink(copy, recursive = TRUE)
  }
  return(finish_call(old))
}

section_outputs <- function() {
  cat("\nSection outputs\n")
  n <- run_draft_tests(
    "test-rules_2026_12_01.R",
    19L,
    list(copy_outputs = outputs_wrapper),
    keep = function(body) return(calls_fn(body, "copy_outputs"))
  )
  cat(
    "- test-rules_2026_12_01.R: ",
    n,
    " test_that() blocks that call copy_outputs() run\n",
    sep = ""
  )
  report_draft_calls("outputs", "copy_outputs")
  return(invisible(NULL))
}

# render ----------------------------------------------------------------------

# The function that replaces render_built_with() in the tests of pbn. The
# fake render of a test records its calls in the environment `seen` and
# reads their count, so writeit starts from the record that pbn started
# from, and the record of pbn is put back after.
render_wrapper <- function(version, home, render) {
  name <- next_call_name()
  copy <- if (is_string(home) && dir.exists(home)) copy_tree(home) else NULL
  seen <- environment(render)[["seen"]]
  start <- if (is.environment(seen)) seen$calls else NULL
  old <- run_call(
    pbn_fn("render_built_with")(version, home, render),
    muffle = FALSE
  )
  old_calls <- if (is.environment(seen)) seen$calls else NULL
  if (is.environment(seen)) {
    seen$calls <- start
  }
  folder <- paste0("manuscript/built/", version)
  new <- run_call(
    writeit_fn("render_built_with")(
      folder,
      if (is.null(copy)) home else copy,
      file.path(folder, "built.frozen.md5"),
      render,
      pbn_messages
    ),
    muffle = TRUE
  )
  homes <- c(if (is_string(home)) home, copy)
  if (is.environment(seen)) {
    a <- home_text(old_calls, homes)
    b <- home_text(seen$calls, homes)
    if (!identical(a, b)) {
      add_difference(
        "render",
        name,
        "render_built_with calls",
        paste(a, collapse = "\n"),
        paste(b, collapse = "\n")
      )
    }
    seen$calls <- old_calls
  }
  outcome <- compare_call("render", name, "render_built_with", old, new, homes)
  record_call("render_built_with", outcome)
  if (!is.null(copy)) {
    compare_trees(
      "render",
      name,
      "render_built_with",
      tree_bytes(home),
      tree_bytes(copy)
    )
    unlink(copy, recursive = TRUE)
  }
  return(finish_call(old))
}

section_render <- function() {
  cat("\nSection render\n")
  n <- run_draft_tests(
    "test-render_built.R",
    6L,
    list(render_built_with = render_wrapper)
  )
  cat("- test-render_built.R: ", n, " test_that() blocks run\n", sep = "")
  report_draft_calls("render", "render_built_with")
  return(invisible(NULL))
}

# study -----------------------------------------------------------------------

# The files of the study for the section study: each file that git
# ls-files lists, and each results.qs2 and blocks.qs2 under v02_results/.
study_files <- function(study) {
  listed <- system2("git", c("-C", shQuote(study), "ls-files"), stdout = TRUE)
  extra <- list.files(
    file.path(study, "v02_results"),
    pattern = "^(results|blocks)\\.qs2$",
    recursive = TRUE
  )
  return(unique(c(listed, file.path("v02_results", extra))))
}

# A copy of the files `files` of `study` in a new temporary folder.
copy_study <- function(study, files) {
  to <- normalizePath(tempfile("parity_study_"), mustWork = FALSE)
  dir.create(to)
  for (f in files) {
    dir.create(
      dirname(file.path(to, f)),
      recursive = TRUE,
      showWarnings = FALSE
    )
    if (!file.copy(file.path(study, f), file.path(to, f), copy.date = TRUE)) {
      stop("R could not copy ", f, " of the study.", call. = FALSE)
    }
  }
  return(normalizePath(to, winslash = "/"))
}

section_study <- function() {
  cat("\nSection study\n")
  if (is.null(study)) {
    cat("Skipped: give --study <project folder> to run it.\n")
    return(invisible(NULL))
  }
  pandoc <- requireNamespace("rmarkdown", quietly = TRUE) &&
    rmarkdown::pandoc_available()
  if (!pandoc || !nzchar(Sys.which("quarto"))) {
    cat("The section study needs Pandoc and Quarto.\n")
    quit(status = 2)
  }
  begun <- proc.time()[["elapsed"]]
  # Quarto starts its own R, which MUST find pbn in the library.
  Sys.setenv(R_LIBS = paste(c(lib, .libPaths()), collapse = .Platform$path.sep))
  files <- study_files(study)
  base <- copy_study(study, files)
  on.exit(unlink(base, recursive = TRUE), add = TRUE)
  cat("- ", length(files), " files of the study copied\n", sep = "")
  draft <- "manuscript/built/v02"

  # make_checklists().
  a <- copy_tree(base)
  b <- copy_tree(base)
  old <- run_call(pbn_fn("make_checklists")("v02", home = a), muffle = TRUE)
  new <- run_call(
    writeit_fn("make_checklists")(
      folder = draft,
      blocks_file = "v02_functions/blocks.R",
      blocks_values = "v02_results/real/blocks.qs2",
      home = b,
      keys = c("not_applicable", "reported_in"),
      layout = "resources",
      rendered = TRUE,
      block_call = "pbn::block",
      fake_attribute = "pbn_fake",
      formatters = as.list(pbn_fn("formatters_of")(b, "v02"), all.names = TRUE),
      envir = emptyenv(),
      manifest = NULL,
      messages = pbn_messages
    ),
    muffle = TRUE
  )
  outcome <- compare_call("study", "v02", "make_checklists", old, new, c(a, b))
  record_call("study make_checklists", outcome)
  if (outcome == "stop") {
    faults <<- c(
      faults,
      paste("study: make_checklists() of pbn stopped:", old$value$message)
    )
  }
  checklist_names <- function(home) {
    all <- names(tree_bytes(file.path(home, draft)))
    return(all[grepl("(^|/)checklist_", all)])
  }
  ta <- tree_bytes(file.path(a, draft))
  tb <- tree_bytes(file.path(b, draft))
  keep_a <- checklist_names(a)
  keep_b <- checklist_names(b)
  compare_trees("study", "v02", "make_checklists", ta[keep_a], tb[keep_b])
  cat(
    "- make_checklists(): ",
    length(keep_a),
    " checklist files compared: ",
    paste(keep_a, collapse = ", "),
    "\n",
    sep = ""
  )
  if (length(keep_a) == 0) {
    faults <<- c(faults, "study compared no checklist file")
  }

  # render_built() with Quarto.
  c_home <- copy_tree(base)
  d_home <- copy_tree(base)
  on.exit(unlink(c(a, b, c_home, d_home), recursive = TRUE), add = TRUE)
  old <- run_call(pbn_fn("render_built")("v02", home = c_home), muffle = TRUE)
  new <- run_call(
    writeit_fn("render_built")(
      draft,
      home = d_home,
      manifest = NULL,
      messages = pbn_messages
    ),
    muffle = TRUE
  )
  outcome <- compare_call(
    "study",
    "v02",
    "render_built",
    old,
    new,
    c(c_home, d_home)
  )
  record_call("study render_built", outcome)
  if (outcome == "stop") {
    faults <<- c(
      faults,
      paste("study: render_built() of pbn stopped:", old$value$message)
    )
  }
  res <- file.path(draft, "resources")
  md_of <- function(home) {
    return(sort(
      list.files(file.path(home, res), pattern = "\\.md$"),
      method = "radix"
    ))
  }
  mc <- md_of(c_home)
  md <- md_of(d_home)
  bytes <- function(home, names) {
    out <- lapply(file.path(home, res, names), function(f) {
      return(readBin(f, "raw", n = file.size(f)))
    })
    names(out) <- names
    return(out)
  }
  compare_trees(
    "study",
    "v02",
    "render_built",
    bytes(c_home, mc),
    bytes(d_home, md)
  )
  cat(
    "- render_built(): ",
    length(mc),
    " .md files of resources/ compared: ",
    paste(mc, collapse = ", "),
    "\n",
    sep = ""
  )
  if (!stopped(old$value)) {
    cat(
      "  moved: ",
      paste(home_text(old$value, c_home), collapse = ", "),
      "\n",
      sep = ""
    )
  }
  if (length(mc) == 0) {
    faults <<- c(faults, "study compared no rendered .md file")
  }
  cat(sprintf(
    "Section study elapsed: %.0f s\n",
    proc.time()[["elapsed"]] - begun
  ))
  return(invisible(NULL))
}

# built -----------------------------------------------------------------------

built_tests <- c(
  "test-rules_2026_11_20.R" = 15L,
  "test-rules_2026_12_01.R" = 19L,
  "test-rules_2026_12_02.R" = 20L
)
built_functions <- c(
  "rule_built_layout",
  "rule_built_outputs_current",
  "rule_built_reads_own_version"
)
# The parity values of the table "Rule parameters" of the plan contract
# (D4). The draft folder is the default of writeit, manuscript/built/{version}.
pbn_built <- list(
  versions = "v*_run.R",
  version_pattern = "^(v[0-9]{2})_run\\.R$",
  analysis_pattern = "^(v[0-9]{2})$",
  draft = "manuscript/built/{version}"
)
# The outcome of each comparison: the function and "open" (pbn gives a
# finding, or stops) or "pass" (pbn gives no row).
built_outcomes <- data.frame(fn = character(0), outcome = character(0))

# The argument calls of built_reads_own_version for the set `set` of pbn
# (D3): the three read functions of pbn from house_2026_11_26, as
# needs_pbn_blocks() says, and read_results() only before it.
built_calls <- function(set) {
  calls <- c("pbn::read_results" = "version")
  if (pbn_fn("needs_pbn_blocks")(set)) {
    calls <- c(calls, "pbn::txt" = "version", "pbn::read_blocks" = "version")
  }
  return(calls)
}

# The checkit scope of the project in `path`, with the folders that pbn.yml
# of the project leaves out, as the runner of pbn leaves them out.
built_scope <- function(path) {
  ignore <- tryCatch(
    pbn_fn("ignored_folders")(path),
    error = function(e) return(character(0))
  )
  return(checkit::default_scope(path, ignore = ignore))
}

# Records the differences of one comparison of the rule function `fn`:
# each finding of pbn against the finding of writeit in the same place.
compare_built <- function(fn, old, new) {
  name <- next_call_name()
  open <- stopped(old) || nrow(old) > 0
  built_outcomes <<- rbind(
    built_outcomes,
    data.frame(fn = fn, outcome = if (open) "open" else "pass")
  )
  if (identical(old, new)) {
    return(invisible(NULL))
  }
  a <- findings_text(old)
  b <- findings_text(new)
  if (length(a) != length(b) || identical(a, b)) {
    add_difference(
      "built",
      name,
      fn,
      paste(a, collapse = "\n"),
      paste(b, collapse = "\n")
    )
    return(invisible(NULL))
  }
  for (i in which(a != b)) {
    add_difference("built", name, fn, a[i], b[i])
  }
  return(invisible(NULL))
}

# The functions that replace the three rule functions in the namespace of
# pbn: each calls pbn, then writeit on the same project with the parity
# values, compares the two, and gives the value of pbn, or stops with its
# error.
built_wrappers <- function(originals) {
  run <- function(expr) {
    return(tryCatch(expr, error = function(e) {
      return(structure(
        list(message = conditionMessage(e), condition = e),
        class = "stopped"
      ))
    }))
  }
  finish <- function(old) {
    if (stopped(old)) {
      stop(old$condition)
    }
    return(old)
  }
  return(list(
    rule_built_layout = function(path) {
      old <- run(originals$rule_built_layout(path))
      new <- run(do.call(
        writeit_fn("rule_built_layout"),
        c(
          list(path, built_scope(path)),
          pbn_built[c("versions", "version_pattern", "draft")],
          list(resources = "resources", messages = pbn_messages)
        )
      ))
      compare_built("rule_built_layout", old, new)
      return(finish(old))
    },
    rule_built_outputs_current = function(path) {
      old <- run(originals$rule_built_outputs_current(path))
      new <- run(do.call(
        writeit_fn("rule_built_outputs_current"),
        c(
          list(path, built_scope(path)),
          pbn_built,
          list(outputs = "{analysis}_results/real/output")
        )
      ))
      compare_built("rule_built_outputs_current", old, new)
      return(finish(old))
    },
    rule_built_reads_own_version = function(path, set = "house_2026_11_17") {
      old <- run(originals$rule_built_reads_own_version(path, set))
      new <- run(do.call(
        writeit_fn("rule_built_reads_own_version"),
        c(
          list(path, built_scope(path)),
          pbn_built,
          list(calls = built_calls(set))
        )
      ))
      compare_built("rule_built_reads_own_version", old, new)
      return(finish(old))
    }
  ))
}

section_built <- function() {
  cat("\nSection built\n")
  # testthat runs a test in the C collation; two tests of pbn that do not
  # call these rules sort() file names and need it.
  withr::local_collate("C")
  originals <- stats::setNames(lapply(built_functions, pbn_fn), built_functions)
  swap_pbn(built_wrappers(originals))
  on.exit(swap_pbn(originals), add = TRUE)
  for (file in names(built_tests)) {
    n <- run_draft_tests(file, built_tests[[file]], list())
    cat("- ", file, ": ", n, " test_that() blocks run\n", sep = "")
  }
  cat("Calls compared, by function (pbn gives findings or stops / passes):\n")
  for (fn in built_functions) {
    hit <- built_outcomes$fn == fn
    n_open <- sum(hit & built_outcomes$outcome == "open")
    n_pass <- sum(hit & built_outcomes$outcome == "pass")
    cat(sprintf(
      "- %-30s %3d calls (%d open, %d pass)\n",
      fn,
      sum(hit),
      n_open,
      n_pass
    ))
    if (n_open == 0 || n_pass == 0) {
      faults <<- c(
        faults,
        paste("built has no call of", fn, "with findings, or none without")
      )
    }
  }
  return(invisible(NULL))
}

# display ---------------------------------------------------------------------

display_tests <- c(
  "test-rules_2026_11_27.R" = 18L,
  "test-rules_display_ed.R" = 8L,
  "test-rules_2026_12_02.R" = 20L
)
# Of test-rules_2026_12_02.R, only the blocks whose label holds this text.
display_label_filter <- c("test-rules_2026_12_02.R" = "resources/")
# The parity values of the table "Rule parameters" of the plan contract
# (D4). The element of match_order that ends in * is the first folder
# output_fake_data of the label in radix order.
pbn_display <- list(
  versions = "v*_run.R",
  version_pattern = "^(v[0-9]{2})_run\\.R$",
  outputs = c(
    "{version}_results/*/output",
    "{version}_results/*/output_fake_data"
  ),
  match_order = c(
    "{version}_results/real/output",
    "{version}_results/*/output_fake_data*"
  ),
  name_prefix = "fake_data_",
  manual = "manuscript/manual",
  manual_pattern = "^v([0-9]{2})_[A-Z]{2,4}[0-9]?(_si)?\\.docx$",
  si_pattern = "_si\\.docx$",
  built_md = "^manuscript/built/v([0-9]{2})/(resources/)?[^/]+\\.md$"
)
# The outcome of each comparison of a rule function: "open" (pbn gives a
# FAIL or a WARN, or stops) or "pass" (pbn gives no row or a PASS row).
rule_outcomes <- data.frame(fn = character(0), outcome = character(0))

# Records the differences of one comparison of the rule function `fn` in
# the section `kind`: each finding of pbn against the finding of writeit in
# the same place.
compare_rule <- function(kind, fn, old, new) {
  name <- next_call_name()
  open <- stopped(old) || any(old$status %in% c("FAIL", "WARN"))
  rule_outcomes <<- rbind(
    rule_outcomes,
    data.frame(fn = fn, outcome = if (open) "open" else "pass")
  )
  if (identical(old, new)) {
    return(invisible(NULL))
  }
  a <- findings_text(old)
  b <- findings_text(new)
  if (length(a) != length(b) || identical(a, b)) {
    add_difference(
      kind,
      name,
      fn,
      paste(a, collapse = "\n"),
      paste(b, collapse = "\n")
    )
    return(invisible(NULL))
  }
  for (i in which(a != b)) {
    add_difference(kind, name, fn, a[i], b[i])
  }
  return(invisible(NULL))
}

# The value of `expr`, or a "stopped" object that keeps the condition.
run_rule <- function(expr) {
  return(tryCatch(expr, error = function(e) {
    return(structure(
      list(message = conditionMessage(e), condition = e),
      class = "stopped"
    ))
  }))
}

# Gives the findings of pbn in `old`, or stops with its error.
finish_rule <- function(old) {
  if (stopped(old)) {
    stop(old$condition)
  }
  return(old)
}

# The function that replaces rule_display_numbering() in the namespace of
# pbn: it calls pbn, then writeit on the same project with the parity
# values, compares the two, and gives the value of pbn.
display_wrappers <- function(originals) {
  return(list(
    rule_display_numbering = function(path, set = "house_2026_12_01") {
      old <- run_rule(originals$rule_display_numbering(path, set))
      rendered <- pbn_fn("set_is_from")(set, "house_2026_12_02")
      new <- run_rule(do.call(
        writeit_fn("rule_display_numbering"),
        c(
          list(path, built_scope(path)),
          pbn_display,
          list(rendered = rendered)
        )
      ))
      compare_rule("display", "rule_display_numbering", old, new)
      return(finish_rule(old))
    }
  ))
}

# Prints the calls of the rule functions `fns` and faults a function
# without a call that gives findings, or without one that passes.
report_rule_calls <- function(section, fns) {
  cat("Calls compared, by function (pbn gives findings or stops / passes):\n")
  for (fn in fns) {
    hit <- rule_outcomes$fn == fn
    n_open <- sum(hit & rule_outcomes$outcome == "open")
    n_pass <- sum(hit & rule_outcomes$outcome == "pass")
    cat(sprintf(
      "- %-30s %3d calls (%d open, %d pass)\n",
      fn,
      sum(hit),
      n_open,
      n_pass
    ))
    if (n_open == 0 || n_pass == 0) {
      faults <<- c(
        faults,
        paste(section, "has no call of", fn, "with findings, or none without")
      )
    }
  }
  return(invisible(NULL))
}

section_display <- function() {
  cat("\nSection display\n")
  withr::local_collate("C")
  originals <- list(rule_display_numbering = pbn_fn("rule_display_numbering"))
  swap_pbn(display_wrappers(originals))
  on.exit(swap_pbn(originals), add = TRUE)
  for (file in names(display_tests)) {
    filter <- display_label_filter[file]
    n <- run_draft_tests(
      file,
      display_tests[[file]],
      list(),
      label_has = if (is.na(filter)) NULL else filter[[1]]
    )
    cat("- ", file, ": ", n, " test_that() blocks run\n", sep = "")
  }
  report_rule_calls("display", "rule_display_numbering")
  return(invisible(NULL))
}

# plots -----------------------------------------------------------------------

plot_tests <- c("test-rules_2026_11_25.R" = 7L)
plot_functions <- c(
  "rule_no_plot_title",
  "rule_no_plot_subtitle",
  "rule_no_plot_caption"
)

# The functions that replace the three plot rules in the namespace of pbn:
# each calls pbn, then writeit with the files of code_files() of pbn as
# `files$code`, compares the two, and gives the value of pbn.
plot_wrappers <- function(originals) {
  wrap <- function(fn) {
    force(fn)
    return(function(path) {
      old <- run_rule(originals[[fn]](path))
      code <- pbn_fn("code_files")(path)
      new <- run_rule(writeit_fn(fn)(path, list(code = code)))
      compare_rule("plots", fn, old, new)
      return(finish_rule(old))
    })
  }
  return(stats::setNames(lapply(plot_functions, wrap), plot_functions))
}

section_plots <- function() {
  cat("\nSection plots\n")
  withr::local_collate("C")
  originals <- stats::setNames(lapply(plot_functions, pbn_fn), plot_functions)
  swap_pbn(plot_wrappers(originals))
  on.exit(swap_pbn(originals), add = TRUE)
  for (file in names(plot_tests)) {
    n <- run_draft_tests(file, plot_tests[[file]], list())
    cat("- ", file, ": ", n, " test_that() blocks run\n", sep = "")
  }
  report_rule_calls("plots", plot_functions)
  return(invisible(NULL))
}

# handover --------------------------------------------------------------------

handover_tests <- c(
  "test-check_project.R" = 43L,
  "test-rules_2026_11_28.R" = 16L,
  "test-check_rules_code.R" = 12L
)
handover_functions <- c(
  "rule_results_contract",
  "rule_results_current",
  "rule_blocks_list"
)
# The parity values of the table "Rule parameters" of the plan contract
# (D4), and the name of the writeit function of each pbn rule.
pbn_results <- list(
  versions = "v*_run.R",
  version_pattern = "^(v[0-9]{2})_run\\.R$",
  results = c(
    "{version}_results/*/results.qs2",
    "{version}_results/*/sim_*/results.qs2"
  )
)
pbn_blocks <- list(
  versions = "v*_functions",
  version_pattern = "^(v[0-9]{2})_functions$",
  blocks_file = "{version}_functions/blocks.R",
  formatters_file = "{version}_functions/formatters.R",
  script = "{version}_run.R",
  block_call = "pbn::block",
  others = "{version}_functions/*.R"
)
handover_writeit <- c(
  rule_results_contract = "rule_results_contract",
  rule_results_current = "rule_results_current_files",
  rule_blocks_list = "rule_blocks_list_static"
)
# The outcome of each comparison for writeit: "open" (a FAIL) or "pass"
# (no row).
handover_new_outcomes <- data.frame(fn = character(0), outcome = character(0))

# The scope of pbn for the project in `path`: the checkit scope, with the
# folders that pbn.yml leaves out, and files$code the files of
# code_files() of pbn. The parameter others of blocks_list selects the .R
# files of the newest functions folder from it, as rule_blocks_list() of
# pbn reads them.
handover_scope <- function(path) {
  scope <- built_scope(path)
  scope$code <- pbn_fn("code_files")(path)
  return(scope)
}

# The names of source_md5 that manifest_md5_of() of pbn leaves out for the
# newest version of `path` under the set `set`.
handover_inert <- function(path, set) {
  newest <- pbn_fn("newest_version")(path)
  if (length(newest) == 0) {
    return(character(0))
  }
  return(pbn_fn("inert_source_files")(path, newest, set))
}

# Records the outcome of writeit for the rule function `fn`.
record_handover <- function(fn, new) {
  open <- stopped(new) || any(new$status == "FAIL")
  pass <- !stopped(new) && nrow(new) == 0
  handover_new_outcomes <<- rbind(
    handover_new_outcomes,
    data.frame(
      fn = fn,
      outcome = if (open) {
        "open"
      } else if (pass) {
        "pass"
      } else {
        "other"
      }
    )
  )
  return(invisible(NULL))
}

# The functions that replace the three rule functions in the namespace of
# pbn: each calls pbn, then writeit on the same project with the parity
# values, compares the two, and gives the value of pbn.
handover_wrappers <- function(originals) {
  return(list(
    rule_results_contract = function(path) {
      old <- run_rule(originals$rule_results_contract(path))
      new <- run_rule(do.call(
        writeit_fn(handover_writeit[["rule_results_contract"]]),
        c(
          list(path, built_scope(path)),
          pbn_results,
          list(messages = pbn_messages)
        )
      ))
      compare_rule("handover", "rule_results_contract", old, new)
      record_handover("rule_results_contract", new)
      return(finish_rule(old))
    },
    rule_results_current = function(path, set = "house_2026_11_28") {
      old <- run_rule(originals$rule_results_current(path, set))
      new <- run_rule(do.call(
        writeit_fn(handover_writeit[["rule_results_current"]]),
        c(
          list(path, built_scope(path)),
          pbn_results,
          list(inert = handover_inert(path, set), messages = pbn_messages)
        )
      ))
      compare_rule("handover", "rule_results_current", old, new)
      record_handover("rule_results_current", new)
      return(finish_rule(old))
    },
    rule_blocks_list = function(path, set = "house_2026_11_17") {
      old <- run_rule(originals$rule_blocks_list(path, set))
      new <- run_rule(do.call(
        writeit_fn(handover_writeit[["rule_blocks_list"]]),
        c(
          list(path, handover_scope(path)),
          pbn_blocks,
          list(messages = pbn_messages)
        )
      ))
      compare_rule("handover", "rule_blocks_list", old, new)
      record_handover("rule_blocks_list", new)
      return(finish_rule(old))
    }
  ))
}

section_handover <- function() {
  cat("\nSection handover\n")
  withr::local_collate("C")
  originals <- stats::setNames(
    lapply(handover_functions, pbn_fn),
    handover_functions
  )
  swap_pbn(handover_wrappers(originals))
  on.exit(swap_pbn(originals), add = TRUE)
  for (file in names(handover_tests)) {
    n <- run_draft_tests(file, handover_tests[[file]], list())
    cat("- ", file, ": ", n, " test_that() blocks run\n", sep = "")
  }
  report_rule_calls("handover", handover_functions)
  cat("Calls of writeit, by function (a FAIL / no row / other rows):\n")
  for (fn in handover_functions) {
    hit <- handover_new_outcomes$fn == fn
    n_open <- sum(hit & handover_new_outcomes$outcome == "open")
    n_pass <- sum(hit & handover_new_outcomes$outcome == "pass")
    cat(sprintf(
      "- %-30s %3d calls (%d FAIL, %d no row, %d other)\n",
      fn,
      sum(hit),
      n_open,
      n_pass,
      sum(hit) - n_open - n_pass
    ))
    if (n_open == 0 || n_pass == 0) {
      faults <<- c(
        faults,
        paste(
          "handover has no call where writeit gives",
          fn,
          "a FAIL, or none where it gives no row"
        )
      )
    }
  }
  return(invisible(NULL))
}

# composed --------------------------------------------------------------------

# No fixture of test-check_project.R gives blocks_list, built_reads_own_version,
# guidelines_valid, guidelines_covered or a rule no_plot_* a finding. The
# other files hold the fixtures that do.
composed_tests <- c(
  "test-check_project.R" = 43L,
  "test-check_rules_code.R" = 12L,
  "test-rules_2026_11_20.R" = 15L,
  "test-rules_2026_11_25.R" = 7L,
  "test-rules_2026_11_26.R" = 19L
)
# The moved rules of pbn that the composed run compares, each with the
# parity values of the table "Rule parameters" of the plan contract (D4).
# A function gives the values for the project in `path` and the set `set`.
composed_params <- list(
  results_contract = function(path, set) return(pbn_results),
  results_current = function(path, set) {
    return(c(pbn_results, list(inert = handover_inert(path, set))))
  },
  blocks_list = function(path, set) return(pbn_blocks),
  built_layout = function(path, set) {
    return(c(
      pbn_built[c("versions", "version_pattern", "draft")],
      list(resources = "resources")
    ))
  },
  built_outputs_current = function(path, set) {
    return(c(pbn_built, list(outputs = "{analysis}_results/real/output")))
  },
  built_reads_own_version = function(path, set) {
    return(c(pbn_built, list(calls = built_calls(set))))
  },
  display_numbering = function(path, set) {
    rendered <- pbn_fn("set_is_from")(set, "house_2026_12_02")
    return(c(pbn_display, list(rendered = rendered)))
  },
  guidelines_valid = function(path, set) {
    return(list(
      guidelines = "guidelines",
      keys = pbn_fn("guideline_set_keys")(set)
    ))
  },
  guidelines_covered = function(path, set) {
    return(c(
      list(
        guidelines = "guidelines",
        keys = pbn_fn("guideline_set_keys")(set)
      ),
      pbn_layout
    ))
  },
  no_plot_title = function(path, set) return(list()),
  no_plot_subtitle = function(path, set) return(list()),
  no_plot_caption = function(path, set) return(list())
)
composed_moved <- c(
  "results_contract",
  "results_current",
  "blocks_list",
  "built_layout",
  "built_outputs_current",
  "built_reads_own_version",
  "display_numbering",
  "guidelines_valid",
  "guidelines_covered",
  "no_plot_title",
  "no_plot_subtitle",
  "no_plot_caption"
)
# The texts of the general rules of pbn, as compat/rules_parity.R of
# checkit gives them to checkit::general_rules().
composed_general <- c(
  "lower_case_names",
  "frozen_versions_unchanged",
  "changelog_with_code",
  "gitexclude_not_tracked",
  "loc_per_file",
  "cyclomatic_complexity",
  "comment_share",
  "no_environment_variables",
  "no_local_assign",
  "no_escape_hatches",
  "no_absolute_paths"
)
composed_texts <- function() {
  defs <- pbn_fn("project_rules")()
  frozen_fix <- function(detail) {
    if (grepl(pbn_fn("frozen_missing_pattern"), detail)) {
      return(pbn_fn("frozen_missing_fix")(detail))
    }
    return(pbn_fn("frozen_fix"))
  }
  texts <- lapply(
    stats::setNames(composed_general, composed_general),
    function(name) {
      return(list(pass_detail = defs[[name]][[2]], fix = defs[[name]][[3]]))
    }
  )
  texts$frozen_versions_unchanged$fix <- frozen_fix
  texts$frozen_versions_unchanged$writer <- "pbn::freeze_version()"
  texts$gitexclude_not_tracked$holds <- "data for each person"
  texts$gitexclude_not_tracked$locked_reason <-
    pbn_fn("locked_reasons")[["gitexclude_not_tracked"]]
  texts$no_absolute_paths$exempt_calls <- c(pbn = "initialize_project")
  return(texts)
}
# The outcome of each compared rule on each call: the rule, the status of
# pbn and the status of writeit (FAIL, PASS, or the other statuses joined).
composed_outcomes <- data.frame(
  rule = character(0),
  pbn = character(0),
  writeit = character(0)
)
composed_calls <- new.env()
composed_calls$n <- 0L

# TRUE when the project in `path` holds a manuscript: it has the folder
# manuscript, where pbn keeps the drafts. local_project() of pbn makes
# manuscript/built/v01/, and some tests delete manuscript/manual/v01_AB.docx.
holds_manuscript <- function(path) {
  return(dir.exists(file.path(path, "manuscript")))
}

# The status of the findings `x` of one rule: "FAIL" when one is a FAIL,
# else "WARN" when one is a WARN, "PASS" when each is a PASS, and else the
# statuses joined.
composed_status <- function(x) {
  for (s in c("FAIL", "WARN")) {
    if (any(x$status == s)) {
      return(s)
    }
  }
  if (length(x$status) > 0 && all(x$status == "PASS")) {
    return("PASS")
  }
  return(paste(unique(x$status), collapse = "+"))
}

# The findings of writeit for a copy of the project in `path`: one call of
# checkit::folder_findings() with the composed registry of writeit and the
# general rules of checkit, a set of the levels of the pbn set `rules` and
# the parity values, and the scope of the handover section.
composed_writeit <- function(path, rules) {
  copy <- copy_tree(path)
  on.exit(unlink(copy, recursive = TRUE), add = TRUE)
  # The registry of writeit as it is, with the texts of pbn in `messages`
  # (D12). A pass detail and a fix are the wording of writeit, which the
  # comparison leaves out.
  ours <- writeit_fn("writeit_rules")(messages = pbn_messages)
  registry <- checkit::compose_rules(
    ours,
    checkit::general_rules(composed_texts())
  )
  run <- intersect(names(registry), names(rules$rules))
  missing <- setdiff(
    intersect(run, composed_moved),
    names(composed_params)
  )
  if (length(missing) > 0) {
    stop(
      "The set ",
      rules$set,
      " has the moved rules ",
      paste(missing, collapse = ", "),
      ", and the section composed has no parity values for them.",
      call. = FALSE
    )
  }
  set <- lapply(stats::setNames(run, run), function(name) {
    entry <- rules$rules[[name]]
    out <- list(level = entry$level)
    if (isTRUE(entry$locked)) {
      out$locked <- TRUE
    }
    if (name %in% names(composed_params)) {
      # yaml writes a named vector without its names; a list keeps them.
      params <- lapply(composed_params[[name]](copy, rules$set), function(v) {
        if (is.character(v) && !is.null(names(v))) {
          return(as.list(v))
        }
        return(v)
      })
      return(c(out, params))
    }
    return(c(out, entry[setdiff(names(entry), c("level", "locked"))]))
  })
  sets <- tempfile("composed_sets_")
  dir.create(sets)
  on.exit(unlink(sets, recursive = TRUE), add = TRUE)
  yaml::write_yaml(set, file.path(sets, "writeit_2026_12_03.yml"))
  # The config file of writeit takes the name, the allowed paths and the
  # ignored folders of pbn.yml, so a level OFF, an allowed finding and the
  # scope read as pbn gives them.
  config <- list(extends = "writeit_2026_12_03")
  allow <- rules$allow[rules$allow$rule %in% run, , drop = FALSE]
  if (nrow(allow) > 0) {
    config$allow <- lapply(
      split(allow$written, factor(allow$rule, unique(allow$rule))),
      as.list
    )
  }
  if (length(rules$ignore) > 0) {
    config$ignore <- as.list(rules$ignore)
  }
  yaml::write_yaml(config, file.path(copy, "pbn.yml"))
  code <- pbn_fn("code_files")(path)
  found <- checkit::folder_findings(
    copy,
    config = "pbn.yml",
    rules = registry,
    sets = sets,
    scope = function(p, ignore) {
      scope <- checkit::default_scope(p, ignore = ignore)
      scope$code <- code
      return(scope)
    },
    set_pattern = "^writeit_([0-9]{4})_([0-9]{2})_([0-9]{2})$"
  )
  found$detail <- home_text(found$detail, c(copy, path))
  return(found)
}

# The findings `x` of one rule as text for the comparison: the status of
# each row, and for a FAIL or a WARN the detail without the ". Fix: <fix>."
# that the runner appends. A pass detail and a fix are the wording of each
# package, so they are left out.
composed_text <- function(x) {
  open <- x$status %in% c("FAIL", "WARN")
  detail <- ifelse(open, sub("\\. Fix: .*$", "", x$detail), "")
  return(ifelse(open, paste(x$status, detail, sep = " | "), x$status))
}

# Compares the findings of pbn, `old`, with those of writeit for each moved
# rule that pbn ran, and records the differences and the outcomes.
compare_composed <- function(path, rules, old) {
  name <- next_call_name()
  composed_calls$n <- composed_calls$n + 1L
  new <- run_rule(composed_writeit(path, rules))
  if (stopped(new)) {
    add_difference("composed", name, "folder_findings", "", findings_text(new))
    return(invisible(NULL))
  }
  old$detail <- home_text(old$detail, path)
  for (rule in intersect(composed_moved, unique(old$rule))) {
    a <- old[old$rule == rule, c("rule", "status", "detail")]
    b <- new[new$rule == rule, c("rule", "status", "detail")]
    rownames(a) <- NULL
    rownames(b) <- NULL
    composed_outcomes <<- rbind(
      composed_outcomes,
      data.frame(
        rule = rule,
        pbn = composed_status(a),
        writeit = composed_status(b)
      )
    )
    ta <- composed_text(a)
    tb <- composed_text(b)
    if (identical(ta, tb)) {
      next
    }
    if (length(ta) != length(tb)) {
      add_difference(
        "composed",
        name,
        rule,
        paste(ta, collapse = "\n"),
        paste(tb, collapse = "\n")
      )
      next
    }
    for (i in which(ta != tb)) {
      add_difference("composed", name, rule, ta[i], tb[i])
    }
  }
  return(invisible(NULL))
}

# The functions that replace project_findings() and project_report() in
# the test bodies: each runs project_report() of pbn, then, when the
# project holds a manuscript, writeit on a copy of it, and gives the value
# of pbn.
composed_wrappers <- function() {
  report <- function(path, rules) {
    if (is.null(rules)) {
      rules <- pbn_fn("read_rules")(path)
    }
    out <- pbn_fn("project_report")(path, rules)
    if (holds_manuscript(path)) {
      compare_composed(path, rules, attr(out, "findings"))
    }
    return(out)
  }
  return(list(
    project_findings = function(path, rules = NULL) {
      return(attr(report(path, rules), "findings"))
    },
    project_report = function(path, rules = NULL) {
      return(report(path, rules))
    }
  ))
}

section_composed <- function() {
  cat("\nSection composed\n")
  withr::local_collate("C")
  for (file in names(composed_tests)) {
    n <- run_draft_tests(file, composed_tests[[file]], composed_wrappers())
    cat("- ", file, ": ", n, " test_that() blocks run\n", sep = "")
  }
  cat(
    "Calls of project_report() on a project with a manuscript: ",
    composed_calls$n,
    "\n",
    sep = ""
  )
  cat("Moved rules compared, by rule (pbn FAIL or WARN / PASS / other):\n")
  for (rule in unique(composed_outcomes$rule)) {
    hit <- composed_outcomes$rule == rule
    n_fail <- sum(hit & composed_outcomes$pbn %in% c("FAIL", "WARN"))
    n_pass <- sum(hit & composed_outcomes$pbn == "PASS")
    cat(sprintf(
      "- %-24s %3d calls (%d FAIL or WARN, %d PASS, %d other); writeit %d FAIL or WARN, %d PASS\n",
      rule,
      sum(hit),
      n_fail,
      n_pass,
      sum(hit) - n_fail - n_pass,
      sum(hit & composed_outcomes$writeit %in% c("FAIL", "WARN")),
      sum(hit & composed_outcomes$writeit == "PASS")
    ))
    if (n_fail == 0 || n_pass == 0) {
      faults <<- c(
        faults,
        paste(
          "composed has no call where pbn gives",
          rule,
          "a FAIL or a WARN, or none where it gives a PASS"
        )
      )
    }
  }
  if (composed_calls$n == 0) {
    faults <<- c(faults, "composed compares no project with a manuscript")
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
# The faults of the nine bad checklist files of one guidelines fixture.
guideline_schema_lines <- paste(
  "- guidelines/a_parse.yml: it is not valid YAML: Parser error: while parsing a flow sequence at line 2, column 8 did not find expected ',' or ']' at line 3, column 1",
  "- guidelines/b_keys.yml: the key desing is not a key of the schema",
  "- guidelines/c_design.yml: the key design is not one of the key designs",
  "- guidelines/d_dup.yml: item 1: the item id comes more than once",
  "- guidelines/e_dup_design.yml: item 15: the item id comes more than once for the design cohort",
  "- guidelines/f_entry.yml: the id F has a character other than a-z, 0-9 and -",
  "- guidelines/g_many.yml: item 1: the key kind is missing or not one string",
  "- guidelines/h_empty.yml: it is not a YAML map with the keys id, title and items",
  "- guidelines/z_copy.yml: the id strobe is also the id of guidelines/strobe.yml",
  sep = "\n"
)
# The table starts empty: the figures of writeit are a copy of those of pbn.
intended <- rbind(
  entry(
    character(0),
    character(0),
    character(0),
    character(0),
    character(0),
    character(0)
  ),
  # guidelines.
  entry(
    "guidelines",
    "a file with kind: maybe fails guidelines_valid [3]",
    "read_guidelines",
    paste0(
      "stopped: These checklist files break the schema of ?check_project:\n",
      "- guidelines/mini.yml: item 2: the kind maybe is not result, prose or author"
    ),
    paste0(
      "stopped: These checklist files break the schema of ?read_guidelines:\n",
      "- guidelines/mini.yml: item 2: the kind maybe is not result, prose or author"
    ),
    "D12: the error names the help page of writeit, ?read_guidelines"
  ),
  entry(
    "guidelines",
    "guidelines_valid gives one FAIL for each file that breaks the schema, also a file that does not parse [3]",
    "read_guidelines",
    paste0(
      "stopped: These checklist files break the schema of ?check_project:\n",
      guideline_schema_lines
    ),
    paste0(
      "stopped: These checklist files break the schema of ?read_guidelines:\n",
      guideline_schema_lines
    ),
    "D12: the error names the help page of writeit, ?read_guidelines"
  ),
  entry(
    "guidelines",
    "under house_2026_11_27 the key not_applicable fails guidelines_valid as before, and guidelines_covered gives the file no finding [5]",
    "read_guidelines",
    paste0(
      "stopped: These checklist files break the schema of ?check_project:\n",
      "- guidelines/mini.yml: item 1: the key not_applicable is not a key of an item"
    ),
    paste0(
      "stopped: These checklist files break the schema of ?read_guidelines:\n",
      "- guidelines/mini.yml: item 1: the key not_applicable is not a key of an item"
    ),
    "D12: the error names the help page of writeit, ?read_guidelines"
  ),
  # checklists.
  entry(
    "checklists",
    "make_checklists() of a one-file project reads real/blocks.qs2 when it exists, and fake/ with a warning when it does not [2]",
    "make_checklists warnings",
    "The numbers of v01 are fake: there is no <home>/v01_results/real/blocks.qs2, because pbn::import_blocks() has not run. pbn returns <home>/v01_results/fake/blocks.qs2.",
    "",
    "D4: writeit reads the file blocks_values that the call names, so it has no fallback to another scenario and no warning about one"
  ),
  entry(
    "checklists",
    "make_checklists() checks its arguments, and NULL is the default only [1]",
    "make_checklists",
    "stopped: Give pbn::make_checklists() the version, as in version = \"v01\", or call pbn::initialize_project() first.",
    "stopped: argument \"folder\" is missing, with no default",
    "D4: the draft folder is an argument with no default; writeit has no session state"
  ),
  entry(
    "checklists",
    "make_checklists() checks its arguments, and NULL is the default only [2]",
    "make_checklists",
    "stopped: `version` must be \"v\" and two digits, for example \"v01\".",
    "stopped: There is no .md file in <home>/1 other than checklist_*.md. Build the manuscript there, or give it as `manuscript`.",
    "D4: writeit takes a folder, not a version vNN, so the folder \"1\" is a folder without a manuscript"
  ),
  entry(
    "checklists",
    "make_checklists() checks its arguments, and NULL is the default only [3]",
    "make_checklists",
    "stopped: `version` must be \"v\" and two digits, for example \"v01\".",
    "stopped: `folder` must be one string, the draft folder relative to `home`.",
    "D4: writeit takes a folder, not a version vNN"
  ),
  entry(
    "checklists",
    "make_checklists() stops on a missing blocks.qs2, a missing block, and a block whose items it cannot read [2]",
    "make_checklists",
    "stopped: There is no <home>/v01_results/real/blocks.qs2. Write it with pbn::update_blocks() or with a run.",
    "stopped: There is no <home>/v01_results/real/blocks.qs2. Write it with pbn::update_blocks().",
    "D4 and D12: writeit reads blocks_values as txt() reads its path, and names the writer from messages; a run script is a pbn layout"
  ),
  entry(
    "checklists",
    "under house_2026_12_01, make_checklists() stops on an entry with reported_in, and names guidelines_valid [1]",
    "make_checklists",
    "stopped: guidelines/mini.yml: item 3 has the key reported_in, and the rule guidelines_valid of the set house_2026_12_01 fails it. Use extends: house_2026_12_02 or later in pbn.yml, or remove the key.",
    "stopped: guidelines/mini.yml: item 3 has the key reported_in, and `keys` does not name it. Add \"reported_in\" to `keys`, or remove the key.",
    "D3: writeit reads no rule set; the argument keys names the extra keys, and the text names the argument"
  ),
  # outputs.
  entry(
    "outputs",
    "copy_outputs creates the built folder, and stops without real output [1]",
    "copy_outputs",
    "stopped: There is no file in <home>/v01_results/real/output. Run v01_run.R on the real data, so pbn::make_outputs() writes it.",
    "stopped: There is no file in <home>/v01_results/real/output.",
    "D4 and D12: copy_outputs() takes the folder `from`, so it names no run script of a version and no pbn function"
  ),
  entry(
    "outputs",
    "copy_outputs creates the built folder, and stops without real output [2]",
    "copy_outputs",
    "stopped: There is no file in <home>/v01_results/real/output. Run v01_run.R on the real data, so pbn::make_outputs() writes it.",
    "stopped: There is no file in <home>/v01_results/real/output.",
    "D4 and D12: copy_outputs() takes the folder `from`, so it names no run script of a version and no pbn function"
  ),
  entry(
    "outputs",
    "copy_outputs creates the built folder, and stops without real output [4]",
    "copy_outputs",
    "stopped: `version` MUST be one string vNN, such as \"v01\".",
    "stopped: There is no file in <home>/1_results/real/output.",
    "D4: copy_outputs() takes folders, not a version vNN, so the folder 1_results/real/output is a folder without files"
  ),
  # built.
  entry(
    "built",
    "a project on house_2026_11_19 runs none of the three rules",
    "rule_built_reads_own_version",
    "FAIL | manuscript/built/v09/numbers.R | manuscript/built/v09/numbers.R: a manuscript in manuscript/built/v09/ reads only the version \"v09\", and these calls do not: read_results(\"v01\")",
    "PASS |  | each call of pbn::read_results in the newest draft folder manuscript/built/v03 reads the analysis version of the draft",
    "D4: a rule reads the draft folder of the newest label only, here manuscript/built/v03 of v03_run.R; pbn reads each folder manuscript/built/vNN/. With no finding, writeit gives its own PASS row, which names the draft (F9 of plan 2d)"
  ),
  entry(
    "built",
    "under house_2026_11_26 a pbn::txt() call in manuscript/built/v02/",
    "rule_built_reads_own_version",
    "FAIL | manuscript/built/v02/text.qmd | manuscript/built/v02/text.qmd: a manuscript in manuscript/built/v02/ reads only the version \"v02\", and these calls do not: pbn::txt(\"x\", version = \"v01\")",
    "PASS |  | each call of pbn::read_results and pbn::txt and pbn::read_blocks in the newest draft folder manuscript/built/v01 reads the analysis version of the draft",
    "D4: a rule reads the draft folder of the newest label only, here manuscript/built/v01 of v01_run.R; pbn reads each folder manuscript/built/vNN/. With no finding, writeit gives its own PASS row, which names the draft (F9 of plan 2d)"
  ),
  entry(
    "built",
    "built_outputs_current fails a run script without pbn::copy_outputs() of its own version",
    "rule_built_outputs_current",
    "FAIL | v01_run.R | v01_run.R: no call pbn::copy_outputs(\"v01\")",
    "PASS |  | each file of v01_results/real/output has a copy with the same md5 in the newest draft folder manuscript/built/v01, and no other file there has an output name",
    "D9 and resolution 10: the run-script part of built_outputs_current (copy_call_row) stays in pbn; writeit checks the copies only. With no finding, writeit gives its own PASS row, which names the draft (F9 of plan 2d)"
  ),
  entry(
    "built",
    "built_outputs_current fails a call of pbn::copy_outputs() before pbn::make_outputs()",
    "rule_built_outputs_current",
    "FAIL | v01_run.R | v01_run.R: the call pbn::copy_outputs(\"v01\") comes before the call pbn::make_outputs(), so it copies the output of the run before",
    "PASS |  | each file of v01_results/real/output has a copy with the same md5 in the newest draft folder manuscript/built/v01, and no other file there has an output name",
    "D9 and resolution 10: the run-script part of built_outputs_current (copy_call_row) stays in pbn; writeit checks the copies only. With no finding, writeit gives its own PASS row, which names the draft (F9 of plan 2d)"
  ),
  entry(
    "built",
    "built_outputs_current fails a run script with pbn::copy_outputs() and no pbn::make_outputs()",
    "rule_built_outputs_current",
    "FAIL | v01_run.R | v01_run.R: no call pbn::make_outputs() before the call pbn::copy_outputs(\"v01\")",
    "PASS |  | each file of v01_results/real/output has a copy with the same md5 in the newest draft folder manuscript/built/v01, and no other file there has an output name",
    "D9 and resolution 10: the run-script part of built_outputs_current (copy_call_row) stays in pbn; writeit checks the copies only. With no finding, writeit gives its own PASS row, which names the draft (F9 of plan 2d)"
  ),
  entry(
    "built",
    "*",
    "rule_built_layout",
    "",
    "PASS |  | the top of the newest draft folder manuscript/built/v01 holds only the .docx files, the copies of pbn::copy_outputs() and the folder resources",
    "F9 of plan 2d: with a draft and no finding, writeit gives its own PASS row, whose detail names the draft folder with {version} and {analysis} filled in; pbn gives no row"
  ),
  entry(
    "built",
    "*",
    "rule_built_outputs_current",
    "",
    "PASS |  | each file of v01_results/real/output has a copy with the same md5 in the newest draft folder manuscript/built/v01, and no other file there has an output name",
    "F9 of plan 2d: with a draft and no finding, writeit gives its own PASS row, whose detail names the draft folder with {version} and {analysis} filled in; pbn gives no row"
  ),
  entry(
    "built",
    "*",
    "rule_built_reads_own_version",
    "",
    "PASS |  | each call of pbn::read_results and pbn::txt and pbn::read_blocks in the newest draft folder manuscript/built/v01 reads the analysis version of the draft",
    "F9 of plan 2d: with a draft and no finding, writeit gives its own PASS row, whose detail names the draft folder with {version} and {analysis} filled in; pbn gives no row"
  ),
  entry(
    "built",
    "*",
    "rule_built_reads_own_version",
    "",
    "PASS |  | each call of pbn::read_results in the newest draft folder manuscript/built/v01 reads the analysis version of the draft",
    "F9 of plan 2d: with a draft and no finding, writeit gives its own PASS row, whose detail names the draft folder with {version} and {analysis} filled in; pbn gives no row"
  ),
  entry(
    "built",
    "*",
    "rule_built_reads_own_version",
    "",
    "PASS |  | each call of pbn::read_results in the newest draft folder manuscript/built/v02 reads the analysis version of the draft",
    "F9 of plan 2d: with a draft and no finding, writeit gives its own PASS row, whose detail names the draft folder with {version} and {analysis} filled in; pbn gives no row"
  ),
  entry(
    "built",
    "*",
    "rule_built_reads_own_version",
    "",
    "PASS |  | each call of pbn::read_results in the newest draft folder manuscript/built/v03 reads the analysis version of the draft",
    "F9 of plan 2d: with a draft and no finding, writeit gives its own PASS row, whose detail names the draft folder with {version} and {analysis} filled in; pbn gives no row"
  ),
  entry(
    "built",
    "test-rules_2026_11_20.R: manual_not_ahead passes manual versions below the newest run, a name of another pattern, and a project without a run script [4]",
    "rule_built_reads_own_version",
    "",
    "SKIP |  | there is no draft, because no entry v*_run.R matches ^(v[0-9]{2})_run\\.R$",
    "2c E1: no draft gives SKIP, never PASS; pbn gives no row"
  ),
  # handover.
  entry(
    "handover",
    "*",
    "rule_results_contract",
    "",
    "SKIP |  | no results file for v01",
    "D9 and D1: no results file gives SKIP, never PASS; pbn gives no row"
  ),
  entry(
    "handover",
    "version_items_complete fails on a run script without functions",
    "rule_results_contract",
    "",
    "SKIP |  | no results file for v02",
    "D9 and D1: no results file gives SKIP, never PASS; pbn gives no row"
  ),
  entry(
    "handover",
    "results_contract fails on a results file that fails check_results",
    "rule_results_contract",
    "FAIL | v01_results/real/results.qs2 | v01_results/real/results.qs2: exclusions_table: n_before - n_excluded != n_after on these rows: 2",
    "",
    "D9 and resolution 10: the checks of scenarios, simulations, the private part, exclusions_table and the other rules of the check_results() of pbn stay in pbn (results_contract_pbn)"
  ),
  entry(
    "handover",
    "results_contract fails on a results file directly in vNN_results/",
    "rule_results_contract",
    "FAIL | v01_results/results.qs2 | v01_results/results.qs2: a results file in the old place. pbn writes vNN_results/<scenario>/results.qs2",
    "SKIP |  | no results file for v01",
    "D9 and D4: the templates of results find {version}_results/*/results.qs2 and sim_*/results.qs2 only; the old place is a pbn check"
  ),
  entry(
    "handover",
    "results_contract fails on a results file without the scenario in its manifest",
    "rule_results_contract",
    "FAIL | v01_results/real/results.qs2 | v01_results/real/results.qs2: manifest_scenario: manifest has no scenario",
    "",
    "D9 and resolution 10: the checks of scenarios, simulations, the private part, exclusions_table and the other rules of the check_results() of pbn stay in pbn (results_contract_pbn)"
  ),
  entry(
    "handover",
    "results_contract checks the file of each simulation",
    "rule_results_contract",
    "FAIL | v01_results/null/sim_0002/results.qs2 | v01_results/null/sim_0002/results.qs2: exclusions_table: n_before - n_excluded != n_after on these rows: 2",
    "",
    "D9 and resolution 10: the checks of scenarios, simulations, the private part, exclusions_table and the other rules of the check_results() of pbn stay in pbn (results_contract_pbn)"
  ),
  entry(
    "handover",
    "results_contract checks each file of sims_gitexclude/ that git ignores, and needs none in a clone",
    "rule_results_contract",
    "FAIL | v01_results/null/sims_gitexclude/sim_0002.qs2 | v01_results/null/sims_gitexclude/sim_0002.qs2: exclusions_table: n_before - n_excluded != n_after on these rows: 2",
    "",
    "D9 and resolution 10: the checks of scenarios, simulations, the private part, exclusions_table and the other rules of the check_results() of pbn stay in pbn (results_contract_pbn)"
  ),
  entry(
    "handover",
    "results_contract checks each file of sims_gitexclude/ that git ignores, and needs none in a clone",
    "rule_results_contract",
    "FAIL | v01_results/null/sims_gitexclude/sim_0002.qs2 | v01_results/null/sims_gitexclude/sim_0002.qs2: the manifest of sim_0002.qs2 names no analysis kind in sim_0002_gitexclude.qs2, so the file is from another run. Delete it, or run the scenario again",
    "",
    "D9 and resolution 10: the checks of scenarios, simulations, the private part, exclusions_table and the other rules of the check_results() of pbn stay in pbn (results_contract_pbn)"
  ),
  entry(
    "handover",
    "*",
    "rule_results_contract",
    "FAIL | v01_results/real/results.qs2 | v01_results/real/results.qs2: element_names: there is no element other than manifest; manifest_scenario: manifest has no scenario, sim, sims; manifest_data: manifest has neither data_files nor fake_md5",
    "",
    "D9 and resolution 10: the checks of scenarios, simulations, the private part, exclusions_table and the other rules of the check_results() of pbn stay in pbn (results_contract_pbn)"
  ),
  entry(
    "handover",
    "*",
    "rule_results_current",
    "",
    "SKIP |  | no results file for v01",
    "D9 and D1: no results file gives SKIP, never PASS; pbn gives no row"
  ),
  entry(
    "handover",
    "results_current passes results whose manifest holds the md5 of the code on the disk now",
    "rule_results_contract",
    "FAIL | v01_results/known/results.qs2 | v01_results/known/results.qs2: element_names: there is no element other than manifest; manifest_scenario: manifest has no scenario, sim, sims; manifest_data: manifest has neither data_files nor fake_md5\nFAIL | v01_results/real/results.qs2 | v01_results/real/results.qs2: element_names: there is no element other than manifest; manifest_scenario: manifest has no scenario, sim, sims; manifest_data: manifest has neither data_files nor fake_md5; the manifest of results.qs2 names no analysis kind in results_gitexclude.qs2, so the file is from another run. Delete it, or run the scenario again",
    "",
    "D9 and resolution 10: the checks of scenarios, simulations, the private part, exclusions_table and the other rules of the check_results() of pbn stay in pbn (results_contract_pbn)"
  ),
  entry(
    "handover",
    "results_current fails results whose manifest differs from the code on the disk now, and names the scenario and the first file that differs",
    "rule_results_contract",
    "FAIL | v01_results/known/results.qs2 | v01_results/known/results.qs2: element_names: there is no element other than manifest; manifest_scenario: manifest has no scenario, sim, sims; manifest_data: manifest has neither data_files nor fake_md5\nFAIL | v01_results/real/results.qs2 | v01_results/real/results.qs2: element_names: there is no element other than manifest; manifest_scenario: manifest has no scenario, sim, sims; manifest_data: manifest has neither data_files nor fake_md5",
    "",
    "D9 and resolution 10: the checks of scenarios, simulations, the private part, exclusions_table and the other rules of the check_results() of pbn stay in pbn (results_contract_pbn)"
  ),
  entry(
    "handover",
    "results_current fails results whose manifest differs from the code on the disk now, and names the scenario and the first file that differs",
    "rule_results_current",
    "FAIL | v01_results/known/results.qs2 | v01_results/known/results.qs2: the results of the scenario known come from other code than the files on the disk now. The first file that differs is v01_functions/double_it.R",
    "FAIL | v01_results/known/results.qs2 | v01_results/known/results.qs2: these files differ from their md5 in the manifest: v01_functions/double_it.R, v01_functions/get_data.R",
    "D9: writeit gives the detail of the 2a sub-rule results_current, which names each file that differs; pbn names the scenario and the first file"
  ),
  entry(
    "handover",
    "results_current fails results whose manifest differs from the code on the disk now, and names the scenario and the first file that differs",
    "rule_results_current",
    "FAIL | v01_results/real/results.qs2 | v01_results/real/results.qs2: the results of the scenario real come from other code than the files on the disk now. The first file that differs is v01_functions/double_it.R",
    "FAIL | v01_results/real/results.qs2 | v01_results/real/results.qs2: these files differ from their md5 in the manifest: v01_functions/double_it.R, v01_functions/get_data.R",
    "D9: writeit gives the detail of the 2a sub-rule results_current, which names each file that differs; pbn names the scenario and the first file"
  ),
  entry(
    "handover",
    "results_current names a file that is only in the manifest, or only on the disk",
    "rule_results_current",
    "FAIL | v01_results/real/results.qs2 | v01_results/real/results.qs2: the results of the scenario real come from other code than the files on the disk now. The first file that differs is v01_functions/aaa_gone.R",
    "SKIP | v01_results/real/results.qs2 | v01_results/real/results.qs2: these files are not in home: v01_functions/aaa_gone.R, so not every md5 was compared",
    "D9: the 2a sub-rule results_current gives SKIP when a file of the manifest is not in home"
  ),
  entry(
    "handover",
    "results_current names a file that is only in the manifest, or only on the disk",
    "rule_results_current",
    "FAIL | v01_results/real/results.qs2 | v01_results/real/results.qs2: the results of the scenario real come from other code than the files on the disk now. The first file that differs is v01_functions/aab_new.R",
    "",
    "D9: the 2a sub-rule results_current compares the files that the manifest names, so a file only on the disk is not compared"
  ),
  entry(
    "handover",
    "results_current ignores the stale results of an older version",
    "rule_results_contract",
    "FAIL | v02_results/real/results.qs2 | v02_results/real/results.qs2: element_names: there is no element other than manifest; manifest_scenario: manifest has no scenario, sim, sims; manifest_data: manifest has neither data_files nor fake_md5",
    "",
    "D9 and resolution 10: the checks of scenarios, simulations, the private part, exclusions_table and the other rules of the check_results() of pbn stay in pbn (results_contract_pbn)"
  ),
  entry(
    "handover",
    "results_current ignores the stale results of an older version",
    "rule_results_current",
    "FAIL | v02_results/real/results.qs2 | v02_results/real/results.qs2: the results of the scenario real come from other code than the files on the disk now. The first file that differs is v02_functions/_cfg.R",
    "FAIL | v02_results/real/results.qs2 | v02_results/real/results.qs2: these files differ from their md5 in the manifest: v02_run.R",
    "D9: writeit gives the detail of the 2a sub-rule results_current, which names each file that differs; pbn names the scenario and the first file"
  ),
  entry(
    "handover",
    "results_current reads the results of the disk, also when git ignores them",
    "rule_results_current",
    "FAIL | v01_results/real/results.qs2 | v01_results/real/results.qs2: the results of the scenario real come from other code than the files on the disk now. The first file that differs is v01_functions/_cfg.R",
    "FAIL | v01_results/real/results.qs2 | v01_results/real/results.qs2: these files differ from their md5 in the manifest: v01_run.R",
    "D9: writeit gives the detail of the 2a sub-rule results_current, which names each file that differs; pbn names the scenario and the first file"
  ),
  entry(
    "handover",
    "results_current fails a manifest that names a file twice, also when its first md5 is current",
    "rule_results_contract",
    "FAIL | v01_results/real/results.qs2 | v01_results/real/results.qs2: element_names: there is no element other than manifest; manifest_scenario: manifest has no scenario, sim, sims; manifest_data: manifest has neither data_files nor fake_md5",
    "FAIL | v01_results/real/results.qs2 | v01_results/real/results.qs2: manifest_source: manifest$source_md5 names a file more than once: v01_functions/double_it.R",
    "D9 and resolution 10: the checks of scenarios, simulations, the private part, exclusions_table and the other rules of the check_results() of pbn stay in pbn (results_contract_pbn)"
  ),
  entry(
    "handover",
    "results_current fails a manifest that names a file twice, also when its first md5 is current",
    "rule_results_current",
    "FAIL | v01_results/real/results.qs2 | v01_results/real/results.qs2: the results of the scenario real come from other code than the files on the disk now. The first file that differs is v01_functions/double_it.R",
    "FAIL | v01_results/real/results.qs2 | v01_results/real/results.qs2: these files differ from their md5 in the manifest: v01_functions/double_it.R",
    "D9: writeit gives the detail of the 2a sub-rule results_current, which names each file that differs; pbn names the scenario and the first file"
  ),
  entry(
    "handover",
    "*",
    "rule_blocks_list",
    "",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:2: the element \"Table 1\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "handover",
    "blocks_list passes no blocks and a named list of functions, and fails every other blocks",
    "rule_blocks_list",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:1: the element \"b\" of blocks is not a function, or the name of a function of the functions folder",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:1: the element \"a\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "handover",
    "blocks_list passes no blocks and a named list of functions, and fails every other blocks",
    "rule_blocks_list",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:1: the element \"a\" of blocks is not a function, or the name of a function of the functions folder",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:1: the element \"a\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "handover",
    "blocks_list passes no blocks and a named list of functions, and fails every other blocks",
    "rule_blocks_list",
    "FAIL | v01_functions/more.R | v01_functions/more.R:2: blocks is assigned here. Assign it in v01_functions/blocks.R only, because pbn leaves that file out of manifest$source_md5",
    "FAIL | v01_functions/more.R | v01_functions/more.R:2: blocks is assigned here. Assign it in v01_functions/blocks.R only, because pbn leaves that file out of manifest$source_md5\nFAIL | v01_functions/blocks.R | v01_functions/blocks.R:1: the element \"a\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "handover",
    "blocks_list fails a name of blocks.R that another file of the folder or the run script uses, with its file and line, and passes a name after $ and an argument name",
    "rule_blocks_list",
    "FAIL | v01_functions/report.R | v01_functions/report.R:4: uses fmt, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move fmt to another file",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:2: the element \"Table 1\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block\nFAIL | v01_functions/report.R | v01_functions/report.R:4: uses fmt, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move fmt to another file",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "handover",
    "blocks_list fails a name of blocks.R that another file of the folder or the run script uses, with its file and line, and passes a name after $ and an argument name",
    "rule_blocks_list",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:1: the top level of blocks.R holds `CFG$labels <- c(x = \"X\")`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5\nFAIL | v01_functions/blocks.R | v01_functions/blocks.R:1: CFG is assigned here and at v01_functions/_cfg.R:1. A name of blocks.R MUST NOT be assigned in another file, because pbn leaves blocks.R out of manifest$source_md5\nFAIL | v01_functions/analyses.R | v01_functions/analyses.R:2: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file\nFAIL | v01_functions/get_data.R | v01_functions/get_data.R:2: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file\nFAIL | v01_functions/get_data.R | v01_functions/get_data.R:3: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file\nFAIL | v01_functions/get_data.R | v01_functions/get_data.R:10: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file\nFAIL | v01_run.R | v01_run.R:2: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file\nFAIL | v01_run.R | v01_run.R:7: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file\nFAIL | v01_run.R | v01_run.R:8: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:2: the element \"Table 1\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block\nFAIL | v01_functions/blocks.R | v01_functions/blocks.R:1: the top level of blocks.R holds `CFG$labels <- c(x = \"X\")`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5\nFAIL | v01_functions/blocks.R | v01_functions/blocks.R:1: CFG is assigned here and at v01_functions/_cfg.R:1. A name of blocks.R MUST NOT be assigned in another file, because pbn leaves blocks.R out of manifest$source_md5\nFAIL | v01_functions/analyses.R | v01_functions/analyses.R:2: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file\nFAIL | v01_functions/get_data.R | v01_functions/get_data.R:2: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file\nFAIL | v01_functions/get_data.R | v01_functions/get_data.R:3: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file\nFAIL | v01_functions/get_data.R | v01_functions/get_data.R:10: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file\nFAIL | v01_run.R | v01_run.R:2: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file\nFAIL | v01_run.R | v01_run.R:7: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file\nFAIL | v01_run.R | v01_run.R:8: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "handover",
    "blocks_list fails each top-level expression of blocks.R that is not an assignment of a name to function(...) or of blocks to list(...), and a name that another file assigns too, with both places",
    "rule_blocks_list",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:2: the top level of blocks.R holds `library(stats4)`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:1: the element \"Table 1\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block\nFAIL | v01_functions/blocks.R | v01_functions/blocks.R:2: the top level of blocks.R holds `library(stats4)`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "handover",
    "blocks_list fails each top-level expression of blocks.R that is not an assignment of a name to function(...) or of blocks to list(...), and a name that another file assigns too, with both places",
    "rule_blocks_list",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:2: the top level of blocks.R holds `options(contrasts = c(\"contr.sum\", \"cont...`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:1: the element \"Table 1\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block\nFAIL | v01_functions/blocks.R | v01_functions/blocks.R:2: the top level of blocks.R holds `options(contrasts = c(\"contr.sum\", \"cont...`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "handover",
    "blocks_list fails each top-level expression of blocks.R that is not an assignment of a name to function(...) or of blocks to list(...), and a name that another file assigns too, with both places",
    "rule_blocks_list",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:2: the top level of blocks.R holds `set.seed(1)`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:1: the element \"Table 1\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block\nFAIL | v01_functions/blocks.R | v01_functions/blocks.R:2: the top level of blocks.R holds `set.seed(1)`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "handover",
    "blocks_list fails each top-level expression of blocks.R that is not an assignment of a name to function(...) or of blocks to list(...), and a name that another file assigns too, with both places",
    "rule_blocks_list",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:2: the top level of blocks.R holds `if (TRUE) x <- 1`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:1: the element \"Table 1\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block\nFAIL | v01_functions/blocks.R | v01_functions/blocks.R:2: the top level of blocks.R holds `if (TRUE) x <- 1`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "handover",
    "blocks_list fails each top-level expression of blocks.R that is not an assignment of a name to function(...) or of blocks to list(...), and a name that another file assigns too, with both places",
    "rule_blocks_list",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:2: the top level of blocks.R holds `1 + 1`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:1: the element \"Table 1\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block\nFAIL | v01_functions/blocks.R | v01_functions/blocks.R:2: the top level of blocks.R holds `1 + 1`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "handover",
    "blocks_list fails each top-level expression of blocks.R that is not an assignment of a name to function(...) or of blocks to list(...), and a name that another file assigns too, with both places",
    "rule_blocks_list",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:2: the top level of blocks.R holds `fmt <- sprintf`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:1: the element \"Table 1\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block\nFAIL | v01_functions/blocks.R | v01_functions/blocks.R:2: the top level of blocks.R holds `fmt <- sprintf`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "handover",
    "blocks_list fails each top-level expression of blocks.R that is not an assignment of a name to function(...) or of blocks to list(...), and a name that another file assigns too, with both places",
    "rule_blocks_list",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:2: the top level of blocks.R holds `fmt <<- function(x) return(x)`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:1: the element \"Table 1\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block\nFAIL | v01_functions/blocks.R | v01_functions/blocks.R:2: the top level of blocks.R holds `fmt <<- function(x) return(x)`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "handover",
    "blocks_list fails each top-level expression of blocks.R that is not an assignment of a name to function(...) or of blocks to list(...), and a name that another file assigns too, with both places",
    "rule_blocks_list",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:3: double_it is assigned here and at v01_functions/double_it.R:1. A name of blocks.R MUST NOT be assigned in another file, because pbn leaves blocks.R out of manifest$source_md5",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:1: the element \"Table 1\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block\nFAIL | v01_functions/blocks.R | v01_functions/blocks.R:3: double_it is assigned here and at v01_functions/double_it.R:1. A name of blocks.R MUST NOT be assigned in another file, because pbn leaves blocks.R out of manifest$source_md5",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "handover",
    "blocks_list fails each top-level expression of blocks.R that is not an assignment of a name to function(...) or of blocks to list(...), and a name that another file assigns too, with both places",
    "rule_blocks_list",
    "",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:1: the element \"Table 1\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "handover",
    "under house_2026_11_26 blocks_list passes pbn::block() with a string format and literal items, and fails a plain function, a bad format and items that are not literal",
    "rule_blocks_list",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:1: the element \"Effect\" of blocks has a fn that is not a function, or the name of a function of the functions folder",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:1: the element \"Effect\" of blocks has a fn that is not a function, or the name of a function that the code assigns",
    "D4: writeit has no functions folder; the fn of a block names a function that the code assigns"
  ),
  entry(
    "handover",
    "under house_2026_11_26 blocks_list passes pbn::block() with a string format and literal items, and fails a plain function, a bad format and items that are not literal",
    "rule_blocks_list",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:1: the element \"Effect\" of blocks: items must be \"<id>:<item>\" strings, such as \"strobe:13a\", and \"strobe 17\" is not",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:1: the element \"Effect\" of blocks: items must be \"<id>:<item>\" strings, such as \"guide:1a\", and \"strobe 17\" is not",
    "D12: the item check is that of block() of writeit, whose example tag is guide:1a"
  ),
  entry(
    "handover",
    "under each older set blocks_list passes a plain function, and does not check formatters.R",
    "rule_blocks_list",
    "",
    "FAIL | v01_functions/blocks.R | v01_functions/blocks.R:1: the element \"Effect\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block\nFAIL | v01_functions/formatters.R | v01_functions/formatters.R:1: the top level of formatters.R holds `options(digits = 3)`. It MUST hold only assignments of a name to function(...), because pbn leaves it out of manifest$source_md5\nFAIL | v01_functions/uses.R | v01_functions/uses.R:1: uses own, which v01_functions/formatters.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move own to another file",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  # composed: the findings of the moved rules in one run of the composed
  # registry, against project_report() of pbn.
  entry(
    "composed",
    "*",
    "results_contract",
    "PASS",
    "SKIP",
    "D9, D4 and D1: without a results file for the newest label, or without a label, writeit gives SKIP, never PASS; pbn gives a PASS line"
  ),
  entry(
    "composed",
    "test-check_project.R: results_contract fails on a results file that fails check_results [1]",
    "results_contract",
    "FAIL | v01_results/real/results.qs2: exclusions_table: n_before - n_excluded != n_after on these rows: 2",
    "PASS",
    "D9 and resolution 10: the checks of scenarios, simulations, the private part, exclusions_table and the other rules of the check_results() of pbn stay in pbn (results_contract_pbn)"
  ),
  entry(
    "composed",
    "test-check_project.R: results_contract fails on a results file directly in vNN_results/ [1]",
    "results_contract",
    "FAIL | v01_results/results.qs2: a results file in the old place. pbn writes vNN_results/<scenario>/results.qs2",
    "SKIP",
    "D9 and D4: the templates of results find {version}_results/*/results.qs2 and sim_*/results.qs2 only; the old place is a pbn check"
  ),
  entry(
    "composed",
    "test-check_project.R: results_contract fails on a results file without the scenario in its manifest [1]",
    "results_contract",
    "FAIL | v01_results/real/results.qs2: manifest_scenario: manifest has no scenario",
    "PASS",
    "D9 and resolution 10: the checks of scenarios, simulations, the private part, exclusions_table and the other rules of the check_results() of pbn stay in pbn (results_contract_pbn)"
  ),
  entry(
    "composed",
    "test-check_project.R: results_contract checks the file of each simulation [2]",
    "results_contract",
    "FAIL | v01_results/null/sim_0002/results.qs2: exclusions_table: n_before - n_excluded != n_after on these rows: 2",
    "PASS",
    "D9 and resolution 10: the checks of scenarios, simulations, the private part, exclusions_table and the other rules of the check_results() of pbn stay in pbn (results_contract_pbn)"
  ),
  entry(
    "composed",
    "test-check_project.R: results_contract checks each file of sims_gitexclude/ that git ignores, and needs none in a clone [2]",
    "results_contract",
    "FAIL | v01_results/null/sims_gitexclude/sim_0002.qs2: exclusions_table: n_before - n_excluded != n_after on these rows: 2",
    "PASS",
    "D9 and resolution 10: the checks of scenarios, simulations, the private part, exclusions_table and the other rules of the check_results() of pbn stay in pbn (results_contract_pbn)"
  ),
  entry(
    "composed",
    "*",
    "results_contract",
    "FAIL | v01_results/null/sims_gitexclude/sim_0002.qs2: the manifest of sim_0002.qs2 names no analysis kind in sim_0002_gitexclude.qs2, so the file is from another run. Delete it, or run the scenario again",
    "PASS",
    "D9 and resolution 10: the checks of scenarios, simulations, the private part, exclusions_table and the other rules of the check_results() of pbn stay in pbn (results_contract_pbn)"
  ),
  entry(
    "composed",
    "*",
    "blocks_list",
    "PASS",
    "FAIL | v01_functions/blocks.R:2: the element \"Table 1\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "composed",
    "test-check_rules_code.R: blocks_list passes no blocks and a named list of functions, and fails every other blocks [7]",
    "blocks_list",
    "FAIL | v01_functions/blocks.R:1: the element \"b\" of blocks is not a function, or the name of a function of the functions folder",
    "FAIL | v01_functions/blocks.R:1: the element \"a\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "composed",
    "test-check_rules_code.R: blocks_list passes no blocks and a named list of functions, and fails every other blocks [8]",
    "blocks_list",
    "FAIL | v01_functions/blocks.R:1: the element \"a\" of blocks is not a function, or the name of a function of the functions folder",
    "FAIL | v01_functions/blocks.R:1: the element \"a\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "composed",
    "test-check_rules_code.R: blocks_list passes no blocks and a named list of functions, and fails every other blocks [9]",
    "blocks_list",
    "FAIL | v01_functions/more.R:2: blocks is assigned here. Assign it in v01_functions/blocks.R only, because pbn leaves that file out of manifest$source_md5",
    "FAIL | v01_functions/more.R:2: blocks is assigned here. Assign it in v01_functions/blocks.R only, because pbn leaves that file out of manifest$source_md5\nFAIL | v01_functions/blocks.R:1: the element \"a\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "composed",
    "test-check_rules_code.R: blocks_list fails a name of blocks.R that another file of the folder or the run script uses, with its file and line, and passes a name after $ and an argument name [2]",
    "blocks_list",
    "FAIL | v01_functions/report.R:4: uses fmt, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move fmt to another file",
    "FAIL | v01_functions/blocks.R:2: the element \"Table 1\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block\nFAIL | v01_functions/report.R:4: uses fmt, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move fmt to another file",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "composed",
    "test-check_rules_code.R: blocks_list fails a name of blocks.R that another file of the folder or the run script uses, with its file and line, and passes a name after $ and an argument name [4]",
    "blocks_list",
    "FAIL | v01_functions/blocks.R:1: the top level of blocks.R holds `CFG$labels <- c(x = \"X\")`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5\nFAIL | v01_functions/blocks.R:1: CFG is assigned here and at v01_functions/_cfg.R:1. A name of blocks.R MUST NOT be assigned in another file, because pbn leaves blocks.R out of manifest$source_md5\nFAIL | v01_functions/analyses.R:2: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file\nFAIL | v01_functions/get_data.R:2: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file\nFAIL | v01_functions/get_data.R:3: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file\nFAIL | v01_functions/get_data.R:10: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file\nFAIL | v01_run.R:2: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file\nFAIL | v01_run.R:7: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file\nFAIL | v01_run.R:8: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file",
    "FAIL | v01_functions/blocks.R:2: the element \"Table 1\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block\nFAIL | v01_functions/blocks.R:1: the top level of blocks.R holds `CFG$labels <- c(x = \"X\")`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5\nFAIL | v01_functions/blocks.R:1: CFG is assigned here and at v01_functions/_cfg.R:1. A name of blocks.R MUST NOT be assigned in another file, because pbn leaves blocks.R out of manifest$source_md5\nFAIL | v01_functions/analyses.R:2: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file\nFAIL | v01_functions/get_data.R:2: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file\nFAIL | v01_functions/get_data.R:3: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file\nFAIL | v01_functions/get_data.R:10: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file\nFAIL | v01_run.R:2: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file\nFAIL | v01_run.R:7: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file\nFAIL | v01_run.R:8: uses CFG, which v01_functions/blocks.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move CFG to another file",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "composed",
    "test-check_rules_code.R: blocks_list fails each top-level expression of blocks.R that is not an assignment of a name to function(...) or of blocks to list(...), and a name that another file assigns too, with both places [1]",
    "blocks_list",
    "FAIL | v01_functions/blocks.R:2: the top level of blocks.R holds `library(stats4)`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "FAIL | v01_functions/blocks.R:1: the element \"Table 1\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block\nFAIL | v01_functions/blocks.R:2: the top level of blocks.R holds `library(stats4)`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "composed",
    "test-check_rules_code.R: blocks_list fails each top-level expression of blocks.R that is not an assignment of a name to function(...) or of blocks to list(...), and a name that another file assigns too, with both places [2]",
    "blocks_list",
    "FAIL | v01_functions/blocks.R:2: the top level of blocks.R holds `options(contrasts = c(\"contr.sum\", \"cont...`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "FAIL | v01_functions/blocks.R:1: the element \"Table 1\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block\nFAIL | v01_functions/blocks.R:2: the top level of blocks.R holds `options(contrasts = c(\"contr.sum\", \"cont...`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "composed",
    "test-check_rules_code.R: blocks_list fails each top-level expression of blocks.R that is not an assignment of a name to function(...) or of blocks to list(...), and a name that another file assigns too, with both places [3]",
    "blocks_list",
    "FAIL | v01_functions/blocks.R:2: the top level of blocks.R holds `set.seed(1)`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "FAIL | v01_functions/blocks.R:1: the element \"Table 1\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block\nFAIL | v01_functions/blocks.R:2: the top level of blocks.R holds `set.seed(1)`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "composed",
    "test-check_rules_code.R: blocks_list fails each top-level expression of blocks.R that is not an assignment of a name to function(...) or of blocks to list(...), and a name that another file assigns too, with both places [4]",
    "blocks_list",
    "FAIL | v01_functions/blocks.R:2: the top level of blocks.R holds `if (TRUE) x <- 1`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "FAIL | v01_functions/blocks.R:1: the element \"Table 1\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block\nFAIL | v01_functions/blocks.R:2: the top level of blocks.R holds `if (TRUE) x <- 1`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "composed",
    "test-check_rules_code.R: blocks_list fails each top-level expression of blocks.R that is not an assignment of a name to function(...) or of blocks to list(...), and a name that another file assigns too, with both places [5]",
    "blocks_list",
    "FAIL | v01_functions/blocks.R:2: the top level of blocks.R holds `1 + 1`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "FAIL | v01_functions/blocks.R:1: the element \"Table 1\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block\nFAIL | v01_functions/blocks.R:2: the top level of blocks.R holds `1 + 1`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "composed",
    "test-check_rules_code.R: blocks_list fails each top-level expression of blocks.R that is not an assignment of a name to function(...) or of blocks to list(...), and a name that another file assigns too, with both places [6]",
    "blocks_list",
    "FAIL | v01_functions/blocks.R:2: the top level of blocks.R holds `fmt <- sprintf`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "FAIL | v01_functions/blocks.R:1: the element \"Table 1\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block\nFAIL | v01_functions/blocks.R:2: the top level of blocks.R holds `fmt <- sprintf`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "composed",
    "test-check_rules_code.R: blocks_list fails each top-level expression of blocks.R that is not an assignment of a name to function(...) or of blocks to list(...), and a name that another file assigns too, with both places [7]",
    "blocks_list",
    "FAIL | v01_functions/blocks.R:2: the top level of blocks.R holds `fmt <<- function(x) return(x)`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "FAIL | v01_functions/blocks.R:1: the element \"Table 1\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block\nFAIL | v01_functions/blocks.R:2: the top level of blocks.R holds `fmt <<- function(x) return(x)`. It MUST hold only assignments of a name to function(...), and blocks <- list(...), because pbn leaves it out of manifest$source_md5",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "composed",
    "test-check_rules_code.R: blocks_list fails each top-level expression of blocks.R that is not an assignment of a name to function(...) or of blocks to list(...), and a name that another file assigns too, with both places [8]",
    "blocks_list",
    "FAIL | v01_functions/blocks.R:3: double_it is assigned here and at v01_functions/double_it.R:1. A name of blocks.R MUST NOT be assigned in another file, because pbn leaves blocks.R out of manifest$source_md5",
    "FAIL | v01_functions/blocks.R:1: the element \"Table 1\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block\nFAIL | v01_functions/blocks.R:3: double_it is assigned here and at v01_functions/double_it.R:1. A name of blocks.R MUST NOT be assigned in another file, because pbn leaves blocks.R out of manifest$source_md5",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "composed",
    "test-check_rules_code.R: blocks_list fails each top-level expression of blocks.R that is not an assignment of a name to function(...) or of blocks to list(...), and a name that another file assigns too, with both places [9]",
    "blocks_list",
    "PASS",
    "FAIL | v01_functions/blocks.R:1: the element \"Table 1\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "composed",
    "test-check_rules_code.R: under house_2026_11_26 blocks_list passes pbn::block() with a string format and literal items, and fails a plain function, a bad format and items that are not literal [8]",
    "blocks_list",
    "FAIL | v01_functions/blocks.R:1: the element \"Effect\" of blocks has a fn that is not a function, or the name of a function of the functions folder",
    "FAIL | v01_functions/blocks.R:1: the element \"Effect\" of blocks has a fn that is not a function, or the name of a function that the code assigns",
    "D4: writeit has no functions folder; the fn of a block names a function that the code assigns"
  ),
  entry(
    "composed",
    "test-check_rules_code.R: under house_2026_11_26 blocks_list passes pbn::block() with a string format and literal items, and fails a plain function, a bad format and items that are not literal [19]",
    "blocks_list",
    "FAIL | v01_functions/blocks.R:1: the element \"Effect\" of blocks: items must be \"<id>:<item>\" strings, such as \"strobe:13a\", and \"strobe 17\" is not",
    "FAIL | v01_functions/blocks.R:1: the element \"Effect\" of blocks: items must be \"<id>:<item>\" strings, such as \"guide:1a\", and \"strobe 17\" is not",
    "D12: the item check is that of block() of writeit, whose example tag is guide:1a"
  ),
  entry(
    "composed",
    "*",
    "blocks_list",
    "PASS",
    "FAIL | v01_functions/blocks.R:1: the element \"Effect\" of blocks is not a call pbn::block(fn, format, items). The rule set house_2026_11_26 needs it for each block\nFAIL | v01_functions/formatters.R:1: the top level of formatters.R holds `options(digits = 3)`. It MUST hold only assignments of a name to function(...), because pbn leaves it out of manifest$source_md5\nFAIL | v01_functions/uses.R:1: uses own, which v01_functions/formatters.R assigns. pbn leaves that file out of manifest$source_md5, so the run MUST NOT use it. Move own to another file",
    "D3: writeit reads no rule-set name, so the block checks that pbn runs from house_2026_11_26 on always run; this project is on an older set"
  ),
  entry(
    "composed",
    "test-rules_2026_11_20.R: a project on house_2026_11_19 runs none of the three rules, needs no section for a manual version, and its pbn.yml cannot name a new rule [2]",
    "built_reads_own_version",
    "FAIL | manuscript/built/v09/numbers.R: a manuscript in manuscript/built/v09/ reads only the version \"v09\", and these calls do not: read_results(\"v01\")",
    "PASS",
    "D4: a rule reads the draft folder of the newest label only; pbn reads each folder manuscript/built/vNN/"
  ),
  entry(
    "composed",
    "test-rules_2026_11_20.R: under house_2026_11_26 a pbn::txt() call in manuscript/built/v02/ with another version fails built_reads_own_version, and under house_2026_11_20 it is not read [2]",
    "built_reads_own_version",
    "FAIL | manuscript/built/v02/text.qmd: a manuscript in manuscript/built/v02/ reads only the version \"v02\", and these calls do not: pbn::txt(\"x\", version = \"v01\")",
    "PASS",
    "D4: a rule reads the draft folder of the newest label only; pbn reads each folder manuscript/built/vNN/"
  ),
  entry(
    "composed",
    "test-rules_2026_11_20.R: manual_not_ahead passes manual versions below the newest run, a name of another pattern, and a project without a run script [4]",
    "built_reads_own_version",
    "PASS",
    "SKIP",
    "2c E1: no draft gives SKIP, never PASS; pbn gives PASS"
  )
)

# The run ---------------------------------------------------------------

for (s in sections) {
  switch(
    s,
    figures = section_figures(),
    guidelines = section_guidelines(),
    checklists = section_checklists(),
    outputs = section_outputs(),
    render = section_render(),
    study = section_study(),
    built = section_built(),
    display = section_display(),
    plots = section_plots(),
    handover = section_handover(),
    composed = section_composed()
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
