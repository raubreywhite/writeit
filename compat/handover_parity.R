# Compares the functions of writeit with those of pbn 2026.12.20 on the test
# fixtures of pbn, and lists the differences that the design of writeit
# intends.
#
# Run it from the top folder of writeit:
#
#   Rscript compat/handover_parity.R --pbn <pbn checkout> --lib <library> \
#     [--study <project folder>]
#
# <library> MUST hold pbn, built from `git archive b4d9bb5` of the pbn
# checkout, checkit 2026.12.3 and the writeit to test. The script puts
# <library> first in .libPaths(), and stops when pbn, checkit or writeit
# loads from another library. It exports b4d9bb5 of the pbn checkout to a
# temporary folder, and sources its tests/testthat/helper-*.R into an
# environment whose parent is the namespace of pbn.
#
# The comparisons, each with identical():
# - check_results(): each rule of both packages on each results fixture,
#   the status and the detail of writeit against those of pbn.
# - write_results(): on each results.qs2 that pbn writes, the object
#   without its manifest, written again with the core fields of the pbn
#   manifest and the rest of it as manifest_extra. Each element other than
#   manifest is identical, new$manifest[names(old$manifest)] is identical
#   to old$manifest, and the only new name is writer.
# - check_blocks(): each blocks fixture, with block_class = "pbn_block" and
#   require_block = pbn:::needs_pbn_blocks(<the set of the fixture>). The
#   internal check_blocks() of pbn stops if and only if writeit has a FAIL.
# - make_blocks(): the blocks.R of each blocks project, with envir =
#   pbn:::functions_env(home, version), on the results of sim 1 that
#   save_blocks() of pbn reads, against the blocks.qs2 of pbn of the same
#   scenario, without the attribute pbn_fake. make_blocks() stops on a
#   scenario if and only if save_results() of pbn stops.
# - write_blocks(): the bytes of a file written from the values of each
#   blocks.qs2 of pbn, against that file.
# - txt(): each block, row and column of each blocks project and of the
#   study, with block_call = "pbn::block", fake_attribute = "pbn_fake" and
#   the formatters of pbn:::formatters_of(). Where pbn stops, writeit MUST
#   stop, and where pbn gives a string, writeit MUST give the same one.
# - house_formatters(): each formatter on one grid of inputs.
#
# A difference MUST be in the table `intended` below, with the clause of the
# Design section of the plan contract, or the resolution of pbn#2, that
# explains it. The script exits 1 on a difference that no entry explains, on
# a difference that two entries explain, and on an entry that explains no
# difference. It prints, for each of the 8 rules of check_results() and
# check_blocks(), the fixtures where writeit gives FAIL and PASS, and exits
# 1 when either count is 0.
#
# With --study, the script reads the project at <project folder>, version
# v02, for txt() only, and writes nothing there. It prints only counts and
# the number of a block, a row and a column for that project.
#
# The choices of this script:
# - A fixture of test-check_results.R is each distinct object that a
#   test_that() block passes to check_results() or to
#   rule_no_row_per_person(). The script evaluates the body of each block
#   from the export, with these two functions replaced by functions that
#   keep their argument and then call pbn. So the fixtures are the objects
#   of pbn's tests, not copies typed again. The expectations of the tests
#   run too, and a failed one stops the script.
# - A blocks project under house_2026_11_17 holds plain functions, and one
#   under house_2026_12_02 holds pbn::block(). A test that writes the set
#   house_2026_11_26 gets house_2026_12_02 here, as the contract asks.
# - A fixture with more than one state gives one fixture for each state,
#   with the state in brackets after the label.
# - The withr frame of each fixture is the global environment, and
#   withr::deferred_run(globalenv()) at the end removes the folders.
# - A table entry matches a difference by kind, rule, a part of the name
#   of the fixture ("*": any fixture), the exact pbn value and the exact
#   writeit value. So an entry pins the output of writeit, and a change of a detail
#   of writeit is a difference that no entry explains.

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
pbn_state <- pbn_fn("state")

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

# The function `f` with the environment `env`, so that it sees the helpers
# of a test file.
in_env <- function(f, env) {
  environment(f) <- env
  return(f)
}

# Empties the state of pbn, so that txt() reads the files of the project.
clean_pbn_state <- function() {
  rm(list = ls(pbn_state, all.names = TRUE), envir = pbn_state)
  return(invisible(NULL))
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

# Each difference: the kind of the comparison, the fixture, the rule or
# the item, and the values of pbn and of writeit as text.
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
# The count of comparisons of each kind.
compared <- integer(0)
count_comparison <- function(kind) {
  compared[kind] <<- if (is.na(compared[kind])) 1L else compared[kind] + 1L
  return(invisible(NULL))
}
# Each row of writeit: the fixture, the rule and the status.
statuses <- list()
add_statuses <- function(fixture, found) {
  statuses[[length(statuses) + 1]] <<- data.frame(
    fixture = fixture,
    rule = found$rule,
    status = found$status
  )
  return(invisible(NULL))
}
# The fixtures, by kind.
fixture_names <- list()
add_fixture <- function(kind, name) {
  fixture_names[[kind]] <<- c(fixture_names[[kind]], name)
  return(invisible(NULL))
}
# The faults of the script itself, such as a pbn test that failed.
faults <- character(0)

row_text <- function(found, rule) {
  if (identical(found$rule, "stopped")) {
    return(paste0("STOPPED: ", found$detail))
  }
  r <- found[found$rule == rule, , drop = FALSE]
  if (nrow(r) != 1) {
    return("<no row>")
  }
  return(paste0(r$status, ": ", r$detail))
}

# check_results() --------------------------------------------------------------

shared_rules <- c(
  "element_names",
  "allowed_objects",
  "no_row_per_person",
  "manifest_data",
  "manifest_source"
)

# The rows of check_results() of `expr`, or, when it stops, one row with the
# rule "stopped" and the message as its detail.
rows_or_stop <- function(expr) {
  return(tryCatch(expr, error = function(e) {
    return(data.frame(
      rule = "stopped",
      status = "STOPPED",
      detail = conditionMessage(e)
    ))
  }))
}

# Compares check_results() of both packages on the results object `x`, the
# fixture `fixture`, with `home` for writeit.
compare_check_results <- function(fixture, x, home = NULL) {
  add_fixture("results", fixture)
  old <- rows_or_stop(pbn::check_results(x))
  new <- rows_or_stop(writeit::check_results(x, home = home))
  add_statuses(fixture, new)
  for (rule in shared_rules) {
    count_comparison("check_results")
    a <- old[old$rule == rule, c("status", "detail")]
    b <- new[new$rule == rule, c("status", "detail")]
    rownames(a) <- NULL
    rownames(b) <- NULL
    if (!identical(a, b)) {
      add_difference(
        "check_results",
        fixture,
        rule,
        row_text(old, rule),
        row_text(new, rule)
      )
    }
  }
  return(invisible(new))
}

# Fixtures: every object that test-check_results.R passes to check_results()
# or rule_no_row_per_person(), test_that() block by test_that() block.
results_test_fixtures <- function() {
  env <- test_file_env("test-check_results.R")
  kept <- list()
  keep <- function(x) {
    for (k in kept) {
      if (identical(k, x)) {
        return(invisible(NULL))
      }
    }
    kept[[length(kept) + 1]] <<- x
    return(invisible(NULL))
  }
  env$check_results <- function(x) {
    keep(x)
    return(pbn::check_results(x))
  }
  env$rule_no_row_per_person <- function(x) {
    keep(x)
    return(pbn_fn("rule_no_row_per_person")(x))
  }
  out <- list()
  exprs <- parse(file.path(tests, "test-check_results.R"), keep.source = FALSE)
  for (e in exprs) {
    if (!is.call(e) || !identical(e[[1]], as.name("test_that"))) {
      next
    }
    label <- eval(e[[2]], envir = env)
    kept <- list()
    run <- tryCatch(
      eval(e[[3]], envir = new.env(parent = env)),
      error = function(err) return(err)
    )
    if (inherits(run, "error")) {
      faults <<- c(
        faults,
        paste0(
          "test-check_results.R \"",
          label,
          "\" failed with pbn: ",
          conditionMessage(run)
        )
      )
    }
    for (k in seq_along(kept)) {
      name <- paste0("test-check_results.R: ", label)
      if (length(kept) > 1) {
        name <- paste0(name, " [", k, "]")
      }
      out[[name]] <- kept[[k]]
    }
  }
  return(out)
}

# Fixture: valid_results() of helper-project.R, as the test_that() block
# "check_results passes a valid object on every rule" of
# test-check_results.R builds it.
fixture_valid_results <- function() {
  return(helpers$valid_results())
}

# Fixture: a legacy result, written before the manifest: valid_results()
# without its manifest, as the case no_manifest of the test_that() block
# "element_names fails a missing or second manifest, no other element, a
# missing, non-syntactic or repeated name" of test-check_results.R.
fixture_legacy_results <- function() {
  x <- helpers$valid_results()
  x$manifest <- NULL
  return(x)
}

# Fixture: the project of local_project() run and saved, as the test_that()
# block "the manifest names the run, the data, the rows of the data and the
# analysis kinds" of test-save_results.R does. The results.qs2 of the real
# scenario, of the fake scenario known (1 simulation) and of the fake
# scenario null (3 simulations, stacked).
fixture_saved_project <- in_env(
  function() {
    p <- local_project(env = globalenv())
    run <- run_project(p)
    quiet_save(run)
    clean_pbn_state()
    return(p)
  },
  test_file_env("test-save_results.R")
)

# write_results() ----------------------------------------------------------------

# Writes the object of the pbn file `file` again with write_results(), and
# compares it with the object of that file.
compare_write_results <- function(fixture, file) {
  add_fixture("write_results", fixture)
  old <- qs2::qs_read(file)
  m <- old$manifest
  core <- c("r_version", "packages", "run_date", "version", "source_md5")
  path <- tempfile(fileext = ".qs2")
  got <- value_or_stop(writeit::write_results(
    old[setdiff(names(old), "manifest")],
    path,
    version = m$version,
    source_md5 = m$source_md5,
    data_files = m$data_files,
    packages = m$packages,
    manifest_extra = m[setdiff(names(m), c(core, "data_files"))]
  ))
  count_comparison("write_results")
  if (stopped(got)) {
    add_difference(
      "write_results",
      fixture,
      "write",
      "written",
      paste("stopped:", got$message)
    )
    return(invisible(NULL))
  }
  new <- qs2::qs_read(path)
  unlink(path)
  checks <- list(
    elements = identical(
      new[setdiff(names(new), "manifest")],
      old[setdiff(names(old), "manifest")]
    ),
    manifest = identical(new$manifest[names(m)], m),
    new_names = identical(setdiff(names(new$manifest), names(m)), "writer")
  )
  for (item in names(checks)) {
    count_comparison("write_results")
    if (!checks[[item]]) {
      add_difference("write_results", fixture, item, "identical", "differs")
    }
  }
  return(invisible(NULL))
}

# results_current ---------------------------------------------------------

# The trio of results_current on the real results.qs2 of the project `p`:
# PASS as written, FAIL after a change of a source file, SKIP after it is
# deleted. Each state is also a results fixture of check_results().
compare_results_current <- function(p) {
  file <- file.path(p$home, "v01_results", "real", "results.qs2")
  x <- qs2::qs_read(file)
  source_file <- "v01_functions/double_it.R"
  if (!source_file %in% names(x$manifest$source_md5)) {
    faults <<- c(faults, paste(source_file, "is not in source_md5"))
  }
  label <- paste(
    "test-save_results.R: the manifest names the run, the data, the rows",
    "of the data and the analysis kinds, results_current"
  )
  trio <- list(
    list(state = "as written", want = "PASS", change = function() {
      return(invisible(NULL))
    }),
    list(
      state = "a source file changed",
      want = "FAIL",
      change = function() {
        cat("# changed\n", file = file.path(p$home, source_file), append = TRUE)
        return(invisible(NULL))
      }
    ),
    list(
      state = "a source file deleted",
      want = "SKIP",
      change = function() {
        unlink(file.path(p$home, source_file))
        return(invisible(NULL))
      }
    )
  )
  for (t in trio) {
    t$change()
    fixture <- paste0(label, " [", t$state, "]")
    found <- compare_check_results(fixture, x, home = p$home)
    count_comparison("results_current")
    got <- found$status[found$rule == "results_current"]
    if (!identical(got, t$want)) {
      add_difference(
        "results_current",
        fixture,
        "results_current",
        t$want,
        row_text(found, "results_current")
      )
    }
  }
  return(invisible(NULL))
}

# Blocks ------------------------------------------------------------------

# Compares check_blocks() of both packages on the blocks `blocks` under the
# rule set `set`.
compare_check_blocks <- function(fixture, blocks, set) {
  add_fixture("blocks", fixture)
  assign("rule_set", set, envir = pbn_state)
  old <- value_or_stop(pbn_fn("check_blocks")(blocks, "v01"))
  new <- writeit::check_blocks(
    blocks,
    block_class = "pbn_block",
    require_block = pbn_fn("needs_pbn_blocks")(set)
  )
  add_statuses(fixture, new)
  count_comparison("check_blocks")
  if (stopped(old) != any(new$status == "FAIL")) {
    add_difference(
      "check_blocks",
      fixture,
      "stop",
      if (stopped(old)) "stopped" else "passed",
      paste(paste0(new$rule, ": ", new$status), collapse = ", ")
    )
  }
  return(invisible(new))
}

# The scenarios of a project of save_run(): `only`, or all three.
scenarios_of <- function(only) {
  if (is.null(only)) {
    return(c("real", "known", "null"))
  }
  return(only)
}

# The scenarios of the run `run` of save_run(), in the order in which
# save_blocks() of pbn evaluates them, or `only` when the run holds none.
run_order <- function(run, only) {
  if (is.data.frame(run$scenarios) && "scenario" %in% names(run$scenarios)) {
    return(as.character(run$scenarios$scenario))
  }
  return(scenarios_of(only))
}

# Where the stop `message` of pbn's save_results() or of writeit's
# make_blocks() stopped: "block <k> \"<name>\"" for a block that failed,
# "check_blocks" for a stop of the check of the list blocks, and "another
# error" for any other stop. `scenario` is the scenario that pbn names, or
# NA. pbn names the block as `block k "name" failed on scenario s:`, and
# writeit as `block k "name" failed, so`.
stop_place <- function(message, package) {
  pattern <- if (package == "pbn") {
    "^block ([0-9]+) (\"[^\"]*\") failed on scenario ([^:]+): "
  } else {
    "^block ([0-9]+) (\"[^\"]*\") failed, so "
  }
  if (grepl(pattern, message)) {
    return(list(
      what = sub(paste0(pattern, ".*$"), "block \\1 \\2", message),
      scenario = if (package == "pbn") {
        sub(paste0(pattern, ".*$"), "\\3", message)
      } else {
        NA_character_
      }
    ))
  }
  check <- if (package == "pbn") {
    startsWith(message, "blocks MUST be a list of functions") ||
      grepl("^The block \"[^\"]*\" is a function\\. The rule set ", message)
  } else {
    grepl("fails check_blocks(), so ", message, fixed = TRUE)
  }
  return(list(
    what = if (check) "check_blocks" else "another error",
    scenario = NA_character_
  ))
}

# Compares make_blocks() and write_blocks() with save_results() of pbn on
# the project `p` that save_run(p, only) ran, with the result `run`.
# Where pbn stops, writeit MUST stop on the same scenario, and on the same
# block, by number and name. pbn checks the list blocks before the first
# scenario, so a stop of that check is a stop on the first scenario. Where
# pbn writes, writeit MUST write identical values on each scenario.
compare_make_blocks <- function(fixture, p, only, run) {
  home <- p$home
  blocks_file <- file.path(home, "v01_functions", "blocks.R")
  set <- pbn_state$rule_set
  scenarios <- run_order(run, only)
  envir <- pbn_fn("functions_env")(home, "v01")
  pbn_files <- file.path(home, "v01_results", scenarios, "blocks.qs2")
  old_outcome <- if (inherits(run$err, "error")) {
    place <- stop_place(conditionMessage(run$err), "pbn")
    where <- if (is.na(place$scenario)) scenarios[1] else place$scenario
    paste0("stopped on ", where, " at ", place$what)
  } else if (!any(file.exists(pbn_files))) {
    "wrote no blocks.qs2"
  } else {
    "wrote"
  }
  new_outcome <- "wrote"
  for (k in seq_along(scenarios)) {
    s <- scenarios[k]
    results <- pbn::read_results("v01", s, sim = 1, home = home)
    path <- tempfile(fileext = ".qs2")
    got <- value_or_stop(writeit::make_blocks(
      results,
      blocks_file,
      path,
      envir = envir,
      block_class = "pbn_block",
      require_block = pbn_fn("needs_pbn_blocks")(set)
    ))
    if (stopped(got) && new_outcome == "wrote") {
      new_outcome <- paste0(
        "stopped on ",
        s,
        " at ",
        stop_place(got$message, "writeit")$what
      )
    }
    if (!stopped(got) && old_outcome == "wrote") {
      count_comparison("make_blocks")
      old <- qs2::qs_read(pbn_files[k])
      attr(old, "pbn_fake") <- NULL
      if (!identical(qs2::qs_read(path), old)) {
        add_difference("make_blocks", fixture, s, "values", "differ")
      }
    }
    unlink(path)
    if (file.exists(pbn_files[k])) {
      compare_write_blocks(paste0(fixture, " [", s, "]"), pbn_files[k])
    }
  }
  count_comparison("make_blocks")
  if (!identical(old_outcome, new_outcome)) {
    add_difference("make_blocks", fixture, "stop", old_outcome, new_outcome)
  }
  return(invisible(NULL))
}

# Compares the bytes of the pbn file `file` with those of write_blocks() on
# its values.
compare_write_blocks <- function(fixture, file) {
  add_fixture("write_blocks", fixture)
  path <- tempfile(fileext = ".qs2")
  writeit::write_blocks(qs2::qs_read(file), path)
  count_comparison("write_blocks")
  same <- identical(
    readBin(file, "raw", file.size(file)),
    readBin(path, "raw", file.size(path))
  )
  unlink(path)
  if (!same) {
    add_difference("write_blocks", fixture, "bytes", "pbn file", "differ")
  }
  return(invisible(NULL))
}

# txt() of both packages on the block `name`, the row `row` and the column
# `col` of the version `version` in `home`. Each is a string or "stopped".
txt_pair <- function(name, row, col, version, home) {
  clean_pbn_state()
  old <- value_or_stop(suppressWarnings(pbn::txt(
    name,
    row = row,
    col = col,
    version = version,
    home = home
  )))
  new <- value_or_stop(suppressWarnings(writeit::txt(
    name,
    row = row,
    col = col,
    path = pbn_fn("blocks_source_file")(version, home),
    blocks_file = file.path(home, paste0(version, "_functions"), "blocks.R"),
    formatters = pbn_fn("formatters_of")(home, version),
    block_call = "pbn::block",
    fake_attribute = "pbn_fake"
  )))
  return(list(old = old, new = new))
}

# Each block, row and column of txt() for the version `version` in `home`:
# for each block of blocks.R and of blocks.qs2, and a missing one, each row
# of its formatted value and one more, and each column of a formatted
# data.frame by name and by number, NULL and a missing column.
txt_cases <- function(version, home) {
  blocks_file <- file.path(home, paste0(version, "_functions"), "blocks.R")
  elements <- pbn_fn("blocks_elements_of_file")(blocks_file)
  qs_file <- pbn_fn("blocks_source_file")(version, home)
  values <- if (file.exists(qs_file)) qs2::qs_read(qs_file) else list()
  formatters <- value_or_stop(pbn_fn("formatters_of")(home, version))
  names <- c(union(names(elements), names(values)), "No such block")
  cases <- list()
  for (name in names) {
    formatted <- NULL
    e <- elements[[name]]
    if (
      !is.null(e) &&
        isTRUE(e$is_block) &&
        !is.null(e$format) &&
        name %in% names(values) &&
        !stopped(formatters)
    ) {
      formatted <- value_or_stop(pbn_fn("format_block")(
        name,
        list(format = e$format),
        values[[name]],
        formatters
      ))
    }
    # A plain-function block, or a block whose formatter stops, has no
    # formatted value: its rows and columns are those of its raw value.
    if (is.null(formatted) || stopped(formatted)) {
      formatted <- values[[name]]
    }
    rows <- 1L
    cols <- list(NULL)
    if (is.data.frame(formatted)) {
      rows <- seq_len(nrow(formatted) + 1L)
      cols <- c(
        list(NULL),
        as.list(names(formatted)),
        as.list(seq_len(ncol(formatted))),
        list("no_such_column")
      )
    } else if (is.character(formatted)) {
      rows <- seq_len(length(formatted) + 1L)
      cols <- list(NULL, "no_such_column")
    }
    for (row in rows) {
      for (col in cols) {
        cases[[length(cases) + 1]] <- list(name = name, row = row, col = col)
      }
    }
  }
  return(cases)
}

# Compares txt() of both packages on each case of txt_cases(). With
# `private = TRUE`, a difference names the block by its number only.
compare_txt <- function(fixture, version, home, private = FALSE) {
  add_fixture("txt", fixture)
  cases <- txt_cases(version, home)
  block_names <- unique(vapply(cases, function(k) return(k$name), character(1)))
  for (k in cases) {
    got <- txt_pair(k$name, k$row, k$col, version, home)
    count_comparison("txt")
    same <- if (stopped(got$old)) {
      stopped(got$new)
    } else {
      identical(got$old, got$new)
    }
    if (same) {
      next
    }
    where <- paste0(
      if (private) {
        paste("block", match(k$name, block_names))
      } else {
        encodeString(k$name, quote = "\"")
      },
      ", row ",
      k$row,
      ", col ",
      if (is.null(k$col)) "NULL" else k$col
    )
    shown <- function(v) {
      if (private) {
        return(if (stopped(v)) "stopped" else "a string")
      }
      return(if (stopped(v)) paste("stopped:", v$message) else v)
    }
    add_difference("txt", fixture, where, shown(got$old), shown(got$new))
  }
  return(invisible(NULL))
}

# Runs each comparison of blocks on the blocks project `p`, saved with
# save_run(p, only) into `run`. `states` is a named list of functions,
# each of which changes the project for one more comparison of txt().
compare_blocks_project <- function(fixture, p, only, run, states = list()) {
  blocks <- get0("blocks", envir = pbn_state$env, inherits = FALSE)
  set <- pbn_state$rule_set
  # A version with no blocks gives NULL, which both packages check too.
  compare_check_blocks(fixture, blocks, set)
  compare_make_blocks(fixture, p, only, run)
  assign("rule_set", set, envir = pbn_state)
  compare_txt(fixture, "v01", p$home)
  for (state in names(states)) {
    states[[state]]()
    compare_txt(paste0(fixture, " [", state, "]"), "v01", p$home)
  }
  clean_pbn_state()
  return(invisible(NULL))
}

# The pbn.yml of the project `p` extends the set `set`.
use_set <- function(p, set) {
  helpers$write_lines(p$home, "pbn.yml", paste("extends:", set))
  return(invisible(p))
}

blocks_qs2_env <- test_file_env("test-blocks_qs2.R")
formatters_env <- test_file_env("test-formatters.R")
rules_code_env <- test_file_env("test-check_rules_code.R")

# Each blocks project: a function that builds the project, runs it with
# save_run() and runs the comparisons. Each names its test file and its
# test_that() block.
blocks_projects <- list(
  # test-blocks_qs2.R: "a version with no blocks passes, and writes no
  # blocks.qs2", under house_2026_11_17, as local_project() writes it.
  no_blocks = in_env(
    function() {
      label <- paste(
        "test-blocks_qs2.R: a version with no blocks passes, and writes no",
        "blocks.qs2"
      )
      p <- local_project(env = globalenv())
      use_set(p, "house_2026_11_17")
      run <- save_run(p, env = globalenv())
      compare_blocks_project(label, p, NULL, run)
      return(invisible(NULL))
    },
    blocks_qs2_env
  ),
  # test-blocks_qs2.R: "a good block writes blocks.qs2 in every scenario,
  # and its value equals the output of the block"
  good_blocks = in_env(
    function() {
      label <- paste(
        "test-blocks_qs2.R: a good block writes blocks.qs2 in every",
        "scenario, and its value equals the output of the block"
      )
      p <- local_project(env = globalenv())
      use_set(p, "house_2026_11_17")
      write_blocks(
        p,
        c(
          good_blocks[1:2],
          paste0(good_blocks[3], ","),
          paste0(
            "  \"Sets an option\" = function(results) {",
            "options(pbn_blocks_qs2_probe = TRUE); \"set\"}"
          )
        )
      )
      run <- save_run(p, env = globalenv())
      compare_blocks_project(label, p, NULL, run)
      return(invisible(NULL))
    },
    blocks_qs2_env
  ),
  # test-blocks_qs2.R: "a block that errors makes save_results() stop, the
  # message names the block and the scenario, and no blocks.qs2 stays",
  # each of its three states.
  errors = in_env(
    function() {
      label <- paste(
        "test-blocks_qs2.R: a block that errors makes save_results() stop,",
        "the message names the block and the scenario, and no blocks.qs2",
        "stays"
      )
      states <- list(
        "fails on null" = c(
          "  \"Table 1\" = function(results) results$table1,",
          paste0(
            "  \"Broken\" = function(results) if (results$manifest$scenario == ",
            "\"null\") stop(\"no such table\") else \"fine\""
          )
        ),
        "not a table" = "  \"Not a table\" = function(results) 1",
        "no name" = "  function(results) \"no name\""
      )
      for (state in names(states)) {
        p <- local_project(env = globalenv())
        use_set(p, "house_2026_11_17")
        write_blocks(p, states[[state]])
        run <- save_run(p, env = globalenv())
        compare_blocks_project(paste0(label, " [", state, "]"), p, NULL, run)
      }
      return(invisible(NULL))
    },
    blocks_qs2_env
  ),
  # test-blocks_qs2.R: "on a scenario with 2 sims, the saved value is the
  # block on sim 1, and not on the stacked results"
  two_sims = in_env(
    function() {
      label <- paste(
        "test-blocks_qs2.R: on a scenario with 2 sims, the saved value is",
        "the block on sim 1, and not on the stacked results"
      )
      p <- local_project(env = globalenv())
      use_set(p, "house_2026_11_17")
      write_lines(
        p$home,
        "v01_functions/_cfg.R",
        sub("sims = c(1, 1, 3)", "sims = c(1, 1, 2)", cfg_lines(), fixed = TRUE)
      )
      write_lines(
        p$home,
        "v01_functions/expect_null.R",
        sub(
          "n_sims == 3",
          "n_sims == 2",
          sub("c(\"3\",", "c(\"2\",", expect_null_lines(), fixed = TRUE),
          fixed = TRUE
        )
      )
      write_blocks(p, good_blocks)
      run <- save_run(p, only = "null", env = globalenv())
      compare_blocks_project(label, p, "null", run)
      return(invisible(NULL))
    },
    blocks_qs2_env
  ),
  # test-blocks_qs2.R: "under house_2026_11_17 a plain block that returns
  # formatted strings passes blocks_list, and save_results() writes it as
  # before"
  formatted_plain = in_env(
    function() {
      label <- paste(
        "test-blocks_qs2.R: under house_2026_11_17 a plain block that",
        "returns formatted strings passes blocks_list, and save_results()",
        "writes it as before"
      )
      p <- local_project(env = globalenv())
      use_set(p, "house_2026_11_17")
      write_lines(
        p$home,
        "v01_functions/blocks.R",
        c(fmt_ci_helper, "blocks <- list(", formatted_plain_blocks, ")")
      )
      only <- c("real", "known")
      run <- save_run(p, only = only, env = globalenv())
      compare_blocks_project(label, p, only, run)
      return(invisible(NULL))
    },
    blocks_qs2_env
  ),
  # test-blocks_qs2.R: "a block that formats through a helper outside the
  # block stops save_results() and update_blocks() with the block, the
  # column and the cell, and writes no blocks.qs2"
  helper_formats = in_env(
    function() {
      label <- paste(
        "test-blocks_qs2.R: a block that formats through a helper outside",
        "the block stops save_results() and update_blocks() with the block,",
        "the column and the cell, and writes no blocks.qs2"
      )
      p <- local_project(env = globalenv())
      write_new_blocks(p, fmt_ci_block, fmt_ci_helper)
      use_set(p, "house_2026_12_02")
      only <- c("real", "known")
      run <- save_run(p, only = only, env = globalenv())
      compare_blocks_project(label, p, only, run)
      return(invisible(NULL))
    },
    blocks_qs2_env
  ),
  # test-blocks_qs2.R: "a helper that returns the label cell n = 3 stops
  # save_results() with the block, the column and the cell"
  label_cell = in_env(
    function() {
      label <- paste(
        "test-blocks_qs2.R: a helper that returns the label cell n = 3",
        "stops save_results() with the block, the column and the cell"
      )
      p <- local_project(env = globalenv())
      write_new_blocks(
        p,
        c(
          "  \"Sample\" = pbn::block(",
          "    function(results) data.frame(group = n_label(3), n = 3, total = 4),",
          "    format = \"n_pct\"",
          "  )"
        ),
        "n_label <- function(n) return(paste(\"n =\", n))"
      )
      use_set(p, "house_2026_12_02")
      only <- c("real", "known")
      run <- save_run(p, only = only, env = globalenv())
      compare_blocks_project(label, p, only, run)
      return(invisible(NULL))
    },
    blocks_qs2_env
  ),
  # test-blocks_qs2.R: "a block that builds lookup names with paste0() and
  # returns numbers passes blocks_list, and save_results() writes its raw
  # value"
  paste0_names = in_env(
    function() {
      label <- paste(
        "test-blocks_qs2.R: a block that builds lookup names with paste0()",
        "and returns numbers passes blocks_list, and save_results() writes",
        "its raw value"
      )
      p <- local_project(env = globalenv())
      write_new_blocks(p, paste0_block)
      use_set(p, "house_2026_12_02")
      only <- c("real", "known")
      run <- save_run(p, only = only, env = globalenv())
      compare_blocks_project(label, p, only, run)
      return(invisible(NULL))
    },
    blocks_qs2_env
  ),
  # test-blocks_qs2.R: "under house_2026_11_26 a plain function in blocks
  # stops save_results() and names the block", under house_2026_12_02. A
  # FAIL of block_class.
  plain_function = in_env(
    function() {
      label <- paste(
        "test-blocks_qs2.R: under house_2026_11_26 a plain function in",
        "blocks stops save_results() and names the block"
      )
      p <- local_project(env = globalenv())
      write_new_blocks(p, "  \"Table 1\" = function(results) results$table1")
      use_set(p, "house_2026_12_02")
      only <- c("real", "known")
      run <- save_run(p, only = only, env = globalenv())
      compare_blocks_project(label, p, only, run)
      return(invisible(NULL))
    },
    blocks_qs2_env
  ),
  # test-formatters.R: "txt() returns the project formatter's string when
  # formatters.R defines ci, in the session and from the files"
  own_ci = in_env(
    function() {
      label <- paste(
        "test-formatters.R: txt() returns the project formatter's string",
        "when formatters.R defines ci, in the session and from the files"
      )
      p <- local_project(env = globalenv())
      write_new_blocks(
        p,
        numeric_blocks,
        c("ci <- function(x) {", "  return(paste0(\"own \", x$est))", "}")
      )
      use_set(p, "house_2026_12_02")
      only <- c("real", "known")
      run <- save_run(p, only = only, env = globalenv())
      compare_blocks_project(label, p, only, run)
      return(invisible(NULL))
    },
    formatters_env
  ),
  # test-formatters.R: "a project formatter that reads CFG and a function of
  # the functions folder gives one string through txt() from the files,
  # show_block() and the file of to_one_file()", and the state of "txt()
  # from the files evaluates only the top-level assignments of the
  # functions folder, so a top-level call there does not run".
  cfg_formatter = in_env(
    function() {
      label <- paste(
        "test-formatters.R: a project formatter that reads CFG and a",
        "function of the functions folder gives one string through txt()",
        "from the files, show_block() and the file of to_one_file()"
      )
      p <- local_project(env = globalenv())
      write_new_blocks(p, cfg_block, cfg_formatter)
      use_set(p, "house_2026_12_02")
      only <- c("real", "known")
      run <- save_run(p, only = only, env = globalenv())
      side <- function() {
        write_lines(
          p$home,
          "v01_functions/side.R",
          c("side_value <- 1", "cat(\"SIDE\\n\")")
        )
        return(invisible(NULL))
      }
      compare_blocks_project(
        label,
        p,
        only,
        run,
        list(
          "txt() from the files evaluates only the top-level assignments" = side
        )
      )
      return(invisible(NULL))
    },
    formatters_env
  ),
  # test-formatters.R: "txt() formats at each call, and stops on a missing
  # block, row, column or blocks.qs2", each of its states.
  txt_states = in_env(
    function() {
      label <- paste(
        "test-formatters.R: txt() formats at each call, and stops on a",
        "missing block, row, column or blocks.qs2"
      )
      p <- local_project(env = globalenv())
      write_new_blocks(
        p,
        c(
          paste0(numeric_blocks, c(rep("", 8), ",")),
          "  \"Table\" = pbn::block(",
          "    function(results) data.frame(n = 1:2),",
          "    format = \"wide\"",
          "  )"
        ),
        "wide <- function(x) return(data.frame(a = paste0(\"n\", x$n), b = x$n))"
      )
      use_set(p, "house_2026_12_02")
      only <- c("real", "known")
      run <- save_run(p, only = only, env = globalenv())
      formatters <- function(line) {
        return(function() {
          write_lines(p$home, "v01_functions/formatters.R", line)
          return(invisible(NULL))
        })
      }
      compare_blocks_project(
        label,
        p,
        only,
        run,
        list(
          "a new formatter, one column" = formatters(
            "wide <- function(x) return(data.frame(a = paste0(\"m\", x$n)))"
          ),
          "a new formatter, two columns" = formatters(paste(
            "wide <- function(x) return(data.frame(a = paste0(\"m\", x$n),",
            "b = x$n))"
          )),
          "no blocks.qs2" = function() {
            unlink(file.path(p$home, "v01_results", "real", "blocks.qs2"))
            return(invisible(NULL))
          }
        )
      )
      return(invisible(NULL))
    },
    formatters_env
  )
)

# Fixtures of check_blocks() only: the blocks of test-check_rules_code.R,
# "blocks_list passes no blocks and a named list of functions, and fails
# every other blocks", each evaluated as R code under the set of
# local_project(), house_2026_11_17. The case unknown_name names a function
# that does not exist, so it does not evaluate, and the script leaves it
# out.
blocks_list_fixtures <- function() {
  label <- paste(
    "test-check_rules_code.R: blocks_list passes no blocks and a named list",
    "of functions, and fails every other blocks"
  )
  cases <- list(
    pass = c(
      "table_one <- function(results) return(results$table1)",
      "blocks <- list(",
      "  \"Table 1\" = table_one,",
      "  \"Results para 1: models\" = function(results) results$models",
      ")"
    ),
    not_list = "blocks <- c(a = function(results) 1)",
    empty = "blocks <- list()",
    unnamed = "blocks <- list(a = function(results) 1, function(results) 2)",
    twice = "blocks <- list(a = function(results) 1, a = function(results) 2)",
    not_function = "blocks <- list(a = function(results) 1, b = 2)"
  )
  for (case in names(cases)) {
    env <- new.env(parent = globalenv())
    eval(parse(text = cases[[case]], keep.source = FALSE), envir = env)
    compare_check_blocks(
      paste0(label, " [", case, "]"),
      env$blocks,
      "house_2026_11_17"
    )
  }
  return(invisible(NULL))
}

# house_formatters() ------------------------------------------------------

# One grid of inputs: a negative number, a number that rounds to zero, NA,
# a p-value below 0.001, numbers with a thousands mark, and the column
# digits. The grid without digits gives the default decimals.
formatter_grid <- data.frame(
  est = c(-0.456, -0.001, NA, 1234.5, 0.8),
  lo = c(-1.2, -0.004, 0.1, 1000.25, 0.46),
  hi = c(0.3, 0.002, 0.2, 2000.75, 1.16),
  p = c(0.0004, 0.0499, NA, 0.0474, 0.2),
  unit = c("points", "", NA, "kg", "points"),
  n = c(1037, 0, NA, 12345, 12),
  total = c(1509, 10, 5, 20000, 1509),
  mean = c(-0.04, 30.7, NA, 1234.56, -2.5),
  sd = c(4.8, 0.001, 1, 10.25, 1),
  digits = c(2, 1, 0, 3, 2)
)

compare_house_formatters <- function() {
  old <- pbn_fn("house_formatters")()
  new <- writeit::house_formatters()
  add_fixture("formatters", "the grid, with and without digits")
  count_comparison("house_formatters")
  if (!identical(names(old), names(new))) {
    add_difference(
      "house_formatters",
      "the grid",
      "names",
      paste(names(old), collapse = ", "),
      paste(names(new), collapse = ", ")
    )
  }
  grids <- list(
    "with digits" = formatter_grid,
    "without digits" = formatter_grid[names(formatter_grid) != "digits"]
  )
  for (f in intersect(names(old), names(new))) {
    for (g in names(grids)) {
      count_comparison("house_formatters")
      a <- value_or_stop(old[[f]](grids[[g]]))
      b <- value_or_stop(new[[f]](grids[[g]]))
      if (!identical(a, b)) {
        add_difference(
          "house_formatters",
          paste("the grid", g),
          f,
          paste(format(a), collapse = " | "),
          paste(format(b), collapse = " | ")
        )
      }
    }
  }
  return(invisible(NULL))
}

# The intended differences --------------------------------------------------

# Each entry explains the differences of one kind and one rule, on the
# fixtures whose name holds `fixture` ("*": each fixture), where pbn gives
# exactly `pbn` and writeit gives exactly `writeit`. `reason` names the
# clause of the Design section of the plan contract, or the resolution of
# pbn#2, that explains it. Each row is "<status>: <detail>".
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
intended <- rbind(
  entry(
    "check_results",
    "*",
    "allowed_objects",
    "PASS: each element is a data.frame, an atomic vector, NULL or a plain list of these",
    "PASS: each element is a data.frame, an atomic vector, NULL or a list of these",
    "Design, check_results() rule 2 allowed_objects, resolution 1: the walk goes into a list of any S3 class, so the PASS detail says a list, not a plain list"
  ),
  entry(
    "check_results",
    "*",
    "manifest_data",
    "PASS: the manifest has data_files and fake_real_data for \"real\", or fake_md5 for a fake scenario",
    "PASS: manifest$data_files names each data file once, with its size and mtime",
    "Design, check_results() rule 4 manifest_data: it checks data_files only; the scenario, fake_md5 and fake_real_data are pbn's (fake scenario)"
  ),
  entry(
    "check_results",
    "*",
    "manifest_source",
    "PASS: the manifest has source_md5, with the md5 of the run script",
    "PASS: the manifest has source_md5, with the md5 of each source file",
    "Design, check_results() rule 5 manifest_source: no run-script name is required"
  ),
  entry(
    "check_results",
    "test-check_results.R: element_names fails a missing or second manifest, no other element, a missing, non-syntactic or repeated name [1]",
    "element_names",
    "FAIL: manifest MUST be there exactly once",
    "SKIP: x has no manifest, so it was written before the manifest. Write it again with writeit::write_results() to check this rule",
    "Design, check_results() rule 1 element_names: a list with no manifest is a legacy result, SKIP"
  ),
  entry(
    "check_results",
    "legacy: valid_results() without manifest, as the case no_manifest of test-check_results.R",
    "element_names",
    "FAIL: manifest MUST be there exactly once",
    "SKIP: x has no manifest, so it was written before the manifest. Write it again with writeit::write_results() to check this rule",
    "Design, check_results() rule 1 element_names: a list with no manifest is a legacy result, SKIP"
  ),
  entry(
    "check_results",
    "test-check_results.R: element_names fails a missing or second manifest, no other element, a missing, non-syntactic or repeated name [1]",
    "manifest_data",
    "FAIL: manifest is not a list",
    "SKIP: x has no manifest, so it was written before the manifest. Write it again with writeit::write_results() to check this rule",
    "Design, check_results() rule 4 manifest_data: legacy SKIP"
  ),
  entry(
    "check_results",
    "legacy: valid_results() without manifest, as the case no_manifest of test-check_results.R",
    "manifest_data",
    "FAIL: manifest is not a list",
    "SKIP: x has no manifest, so it was written before the manifest. Write it again with writeit::write_results() to check this rule",
    "Design, check_results() rule 4 manifest_data: legacy SKIP"
  ),
  entry(
    "check_results",
    "test-check_results.R: element_names fails a missing or second manifest, no other element, a missing, non-syntactic or repeated name [1]",
    "manifest_source",
    "FAIL: manifest is not a list",
    "SKIP: x has no manifest, so it was written before the manifest. Write it again with writeit::write_results() to check this rule",
    "Design, check_results() rule 5 manifest_source: legacy SKIP"
  ),
  entry(
    "check_results",
    "legacy: valid_results() without manifest, as the case no_manifest of test-check_results.R",
    "manifest_source",
    "FAIL: manifest is not a list",
    "SKIP: x has no manifest, so it was written before the manifest. Write it again with writeit::write_results() to check this rule",
    "Design, check_results() rule 5 manifest_source: legacy SKIP"
  ),
  entry(
    "check_results",
    "test-check_results.R: element_names fails a missing or second manifest, no other element, a missing, non-syntactic or repeated name [2]",
    "element_names",
    "FAIL: manifest MUST be there exactly once; more than once: manifest",
    "FAIL: manifest MUST NOT be there more than once; more than once: manifest",
    "Design, check_results() rule 1 element_names: it holds at most one manifest"
  ),
  entry(
    "check_results",
    "test-check_results.R: element_names fails a missing or second manifest, no other element, a missing, non-syntactic or repeated name [3]",
    "element_names",
    "FAIL: there is no element other than manifest",
    "PASS: manifest, and each other element with a unique syntactic name",
    "Design, check_results() rule 1 element_names: it does not require a second element (the private-part exemption is pbn's)"
  ),
  entry(
    "check_results",
    "test-check_results.R: element_names passes a manifest alone when the manifest puts kinds in results_gitexclude.qs2, and fails it otherwise [1]",
    "element_names",
    "FAIL: there is no element other than manifest",
    "PASS: manifest, and each other element with a unique syntactic name",
    "Design, check_results() rule 1 element_names: it does not require a second element (the private-part exemption is pbn's)"
  ),
  entry(
    "check_results",
    "test-check_results.R: allowed_objects fails each disallowed object with its path and class [5]",
    "allowed_objects",
    "FAIL: not allowed: x$extra$item (class my_summary): convert it to a data.frame or a plain list",
    "PASS: each element is a data.frame, an atomic vector, NULL or a list of these",
    "Design, check_results() rule 2 allowed_objects, resolution 1: the walk goes into a list of any S3 class and FAILs only the objects inside it"
  ),
  entry(
    "check_results",
    "test-check_results.R: allowed_objects gives the advice for each common object [5]",
    "allowed_objects",
    "FAIL: not allowed: x$extra$item (class my_summary): convert it to a data.frame or a plain list",
    "PASS: each element is a data.frame, an atomic vector, NULL or a list of these",
    "Design, check_results() rule 2 allowed_objects, resolution 1: the walk goes into a list of any S3 class and FAILs only the objects inside it"
  ),
  entry(
    "check_results",
    "test-check_results.R: allowed_objects gives the advice for each common object [1]",
    "allowed_objects",
    "FAIL: not allowed: x$extra$item (class htest): save data.frame(statistic = , p_value = , ...) of the test",
    "PASS: each element is a data.frame, an atomic vector, NULL or a list of these",
    "Design, check_results() rule 2 allowed_objects, resolution 1: the walk goes into a list of any S3 class and FAILs only the objects inside it"
  ),
  entry(
    "check_results",
    "test-check_results.R: allowed_objects gives the advice for each common object [4]",
    "allowed_objects",
    "FAIL: not allowed: x$extra$item (class sfc_POINT/sfc): drop the geometry with sf::st_drop_geometry()",
    "PASS: each element is a data.frame, an atomic vector, NULL or a list of these",
    "Design, check_results() rule 2 allowed_objects, resolution 1: the walk goes into a list of any S3 class and FAILs only the objects inside it"
  ),
  entry(
    "check_results",
    "test-check_results.R: allowed_objects gives the advice for each common object [2]",
    "allowed_objects",
    "FAIL: not allowed: x$extra$item (class POSIXlt/POSIXt): convert it with as.POSIXct()",
    "PASS: each element is a data.frame, an atomic vector, NULL or a list of these",
    "Design, check_results() rule 2 allowed_objects, resolution 1: the walk goes into a list of any S3 class and FAILs only the objects inside it; the walk takes each element with .subset2(), so the class is walked as a plain list"
  ),
  entry(
    "check_results",
    "test-check_results.R: allowed_objects gives the advice for each common object [3]",
    "allowed_objects",
    "FAIL: not allowed: x$extra$item (class package_version/numeric_version): convert it with as.character()",
    "PASS: each element is a data.frame, an atomic vector, NULL or a list of these",
    "Design, check_results() rule 2 allowed_objects, resolution 1: the walk goes into a list of any S3 class and FAILs only the objects inside it; the walk takes each element with .subset2(), so the class is walked as a plain list"
  ),
  entry(
    "check_results",
    "*",
    "manifest_data",
    "PASS: the manifest has data_files and fake_real_data for \"real\", or fake_md5 for a fake scenario",
    "PASS: the manifest names no data files, so nothing to check",
    "Design, check_results() rule 4 manifest_data: without data_files, PASS with a detail that says the manifest names no data files; the scenario, fake_md5 and data_md5 are pbn's (fake scenario)"
  ),
  entry(
    "check_results",
    "test-check_results.R: manifest_data fails a manifest with neither or both of data_files and fake_md5, and the data_md5 of an older pbn [1]",
    "manifest_data",
    "FAIL: manifest has neither data_files nor fake_md5",
    "PASS: the manifest names no data files, so nothing to check",
    "Design, check_results() rule 4 manifest_data: without data_files, PASS with a detail that says the manifest names no data files; the scenario, fake_md5 and data_md5 are pbn's (fake scenario)"
  ),
  entry(
    "check_results",
    "test-check_results.R: manifest_data fails a manifest with neither or both of data_files and fake_md5, and the data_md5 of an older pbn [2]",
    "manifest_data",
    "FAIL: manifest has neither data_files nor fake_md5",
    "PASS: the manifest names no data files, so nothing to check",
    "Design, check_results() rule 4 manifest_data: without data_files, PASS with a detail that says the manifest names no data files; the scenario, fake_md5 and data_md5 are pbn's (fake scenario)"
  ),
  entry(
    "check_results",
    "test-check_results.R: manifest_data fails a manifest with neither or both of data_files and fake_md5, and the data_md5 of an older pbn [3]",
    "manifest_data",
    "FAIL: manifest has both data_files and fake_md5",
    "PASS: manifest$data_files names each data file once, with its size and mtime",
    "Design, check_results() rule 4 manifest_data: it checks data_files only; the scenario, fake_md5 and fake_real_data are pbn's (fake scenario)"
  ),
  entry(
    "check_results",
    "test-check_results.R: manifest_data fails a manifest with neither or both of data_files and fake_md5, and the data_md5 of an older pbn [4]",
    "manifest_data",
    "FAIL: manifest has both data_files and fake_md5",
    "PASS: manifest$data_files names each data file once, with its size and mtime",
    "Design, check_results() rule 4 manifest_data: it checks data_files only; the scenario, fake_md5 and fake_real_data are pbn's (fake scenario)"
  ),
  entry(
    "check_results",
    "test-check_results.R: manifest_data fails a manifest with neither or both of data_files and fake_md5, and the data_md5 of an older pbn [5]",
    "manifest_data",
    "FAIL: manifest has data_md5, the md5 of the data files that an older pbn wrote. pbn now writes data_files: run the scenario again",
    "PASS: the manifest names no data files, so nothing to check",
    "Design, check_results() rule 4 manifest_data: without data_files, PASS with a detail that says the manifest names no data files; the scenario, fake_md5 and data_md5 are pbn's (fake scenario)"
  ),
  entry(
    "check_results",
    "test-check_results.R: manifest_data fails fake_md5 for real and data_files for a fake scenario [1]",
    "manifest_data",
    "FAIL: manifest has fake_md5, but the scenario \"real\" needs data_files",
    "PASS: the manifest names no data files, so nothing to check",
    "Design, check_results() rule 4 manifest_data: without data_files, PASS with a detail that says the manifest names no data files; the scenario, fake_md5 and data_md5 are pbn's (fake scenario)"
  ),
  entry(
    "check_results",
    "test-check_results.R: manifest_data fails fake_md5 for real and data_files for a fake scenario [2]",
    "manifest_data",
    "FAIL: manifest has data_files, but the fake scenario \"null\" needs fake_md5",
    "PASS: manifest$data_files names each data file once, with its size and mtime",
    "Design, check_results() rule 4 manifest_data: it checks data_files only; the scenario, fake_md5 and fake_real_data are pbn's (fake scenario)"
  ),
  entry(
    "check_results",
    "*",
    "manifest_data",
    "FAIL: manifest$fake_md5 is not one md5: a string of 32 lower-case hex digits",
    "PASS: the manifest names no data files, so nothing to check",
    "Design, check_results() rule 4 manifest_data: without data_files, PASS with a detail that says the manifest names no data files; the scenario, fake_md5 and data_md5 are pbn's (fake scenario)"
  ),
  entry(
    "check_results",
    "*",
    "manifest_data",
    "FAIL: manifest$data_files is not a data.frame with the columns file, size and mtime: each file once and named, each size a number of 0 or more, and each mtime a number",
    "FAIL: manifest$data_files is not a data.frame with the columns file, size and mtime, or file, size, mtime and md5: each file once and named, each size a number of 0 or more, each mtime a number, and each md5 32 lower-case hex digits or NA",
    "Design, check_results() rule 4 manifest_data: data_files MAY have the column md5"
  ),
  entry(
    "check_results",
    "test-check_results.R: manifest_source fails a missing, malformed or incomplete source_md5 [1]",
    "manifest_source",
    "FAIL: manifest has no source_md5. An older pbn wrote this file: run the scenarios again",
    "FAIL: manifest has no source_md5. Write the results again with writeit::write_results()",
    "Design, messages = writeit_messages(): the detail names the writer of messages, not an older pbn"
  ),
  entry(
    "check_results",
    "test-check_results.R: manifest_source fails a missing, malformed or incomplete source_md5 [8]",
    "manifest_source",
    "FAIL: manifest$source_md5 does not name the run script vNN_run.R",
    "PASS: the manifest has source_md5, with the md5 of each source file",
    "Design, check_results() rule 5 manifest_source: no run-script name is required"
  ),
  entry(
    "check_results",
    "test-check_results.R: manifest_source fails a missing, malformed or incomplete source_md5 [9]",
    "manifest_source",
    "FAIL: manifest$source_md5 does not name the run script vNN_run.R",
    "PASS: the manifest has source_md5, with the md5 of each source file",
    "Design, check_results() rule 5 manifest_source: no run-script name is required"
  ),
  entry(
    "check_results",
    "test-check_results.R: no_row_per_person checks a stacked object for each simulation: 400 simulations of a 1-row table pass, and a table with a row for each person in one simulation fails [1]",
    "no_row_per_person",
    "PASS: in each of the 400 simulations with 2 or more rows of data, no data.frame has the rows of that data, and no vector or matrix has that many values in one dimension",
    "PASS: n_rows_data is NA, so nothing to check",
    "Design, check_results() rule 3 no_row_per_person: stacked results (n_rows_by_sim) are the rule results_contract_pbn of pbn"
  ),
  entry(
    "check_results",
    "test-check_results.R: no_row_per_person checks a stacked object for each simulation: 400 simulations of a 1-row table pass, and a table with a row for each person in one simulation fails [2]",
    "no_row_per_person",
    "FAIL: x$estimates in simulation 3 (a data.frame with 400 rows), x$extra$draws in simulation 7 (length 400) has one value for each row of the data. Save a summary of it instead. If it is an aggregate that has this size by chance, change its shape so that the size differs, for example to a long data.frame with an explicit grouping column, and say so in a comment",
    "PASS: n_rows_data is NA, so nothing to check",
    "Design, check_results() rule 3 no_row_per_person: stacked results (n_rows_by_sim) are the rule results_contract_pbn of pbn"
  ),
  entry(
    "check_results",
    "test-check_results.R: no_row_per_person checks nothing on a stacked object without n_rows_by_sim, as pbn 2026.11.22 wrote it [2]",
    "no_row_per_person",
    "PASS: n_rows_data is NA, 0 or 1 in each simulation, so nothing to check",
    "PASS: n_rows_data is NA, so nothing to check",
    "Design, check_results() rule 3 no_row_per_person: stacked results (n_rows_by_sim) are the rule results_contract_pbn of pbn"
  ),
  entry(
    "check_results",
    "test-save_results.R: the manifest names the run, the data, the rows of the data and the analysis kinds [null results.qs2]",
    "no_row_per_person",
    "PASS: in each of the 3 simulations with 2 or more rows of data, no data.frame has the rows of that data, and no vector or matrix has that many values in one dimension",
    "PASS: n_rows_data is NA, so nothing to check",
    "Design, check_results() rule 3 no_row_per_person: stacked results (n_rows_by_sim) are the rule results_contract_pbn of pbn"
  ),
  entry(
    "make_blocks",
    "test-blocks_qs2.R: a version with no blocks passes, and writes no blocks.qs2",
    "stop",
    "wrote no blocks.qs2",
    "stopped on real at another error",
    "Design, make_blocks(): it sources blocks_file and takes its object blocks, and check_blocks() FAILs NULL, so with no blocks.R it stops and writes no file; skipping a version with no blocks stays in pbn's save_blocks(), the caller"
  )
)

# The run ---------------------------------------------------------------

cat("\nFixtures\n")
for (f in names(blocks_projects)) {
  blocks_projects[[f]]()
}
blocks_list_fixtures()

results_fixtures <- c(
  results_test_fixtures(),
  list(
    "helper-project.R: valid_results()" = fixture_valid_results(),
    "legacy: valid_results() without manifest, as the case no_manifest of test-check_results.R" = fixture_legacy_results()
  )
)
saved <- fixture_saved_project()
saved_label <- paste(
  "test-save_results.R: the manifest names the run, the data, the rows of",
  "the data and the analysis kinds"
)
for (s in c("real", "known", "null")) {
  file <- file.path(saved$home, "v01_results", s, "results.qs2")
  results_fixtures[[paste0(saved_label, " [", s, " results.qs2]")]] <-
    qs2::qs_read(file)
}
for (f in names(results_fixtures)) {
  compare_check_results(f, results_fixtures[[f]])
}
for (s in c("real", "known", "null")) {
  compare_write_results(
    paste0(saved_label, " [", s, " results.qs2]"),
    file.path(saved$home, "v01_results", s, "results.qs2")
  )
}
compare_results_current(saved)
compare_house_formatters()
if (!is.null(study)) {
  compare_txt("study v02", "v02", study, private = TRUE)
}
withr::deferred_run(globalenv())

for (kind in names(fixture_names)) {
  cat("- ", kind, ": ", length(fixture_names[[kind]]), " fixtures\n", sep = "")
  for (f in fixture_names[[kind]]) {
    cat("    ", f, "\n", sep = "")
  }
}

cat("\nComparisons\n")
for (kind in names(compared)) {
  cat("- ", kind, ": ", compared[[kind]], "\n", sep = "")
}

# The rules of writeit, FAIL and PASS --------------------------------------

all_rules <- c(
  "element_names",
  "allowed_objects",
  "no_row_per_person",
  "manifest_data",
  "manifest_source",
  "results_current",
  "blocks_list",
  "block_class"
)
st <- do.call(rbind, statuses)
cat("\nThe fixtures where each rule of writeit gives FAIL and PASS\n")
for (rule in all_rules) {
  n_fail <- sum(st$rule == rule & st$status == "FAIL")
  n_pass <- sum(st$rule == rule & st$status == "PASS")
  cat(sprintf("- %-18s FAIL %3d  PASS %3d\n", rule, n_fail, n_pass))
  if (n_fail == 0 || n_pass == 0) {
    faults <- c(faults, paste("the rule", rule, "has no FAIL or no PASS"))
  }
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
  if (used[j] == 0) {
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
