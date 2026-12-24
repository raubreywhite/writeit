# What makes a number, a figure and a table old: the digest of the value code, the
# digest of the drawings, the analysis files and the stamp. The change of an
# external image is a case of external(), which writeit does not have yet.

# blocks.R: value code with a helper of a helper and a constant, drawing code with a
# theme, two constants and a helper, and a table.
digest_blocks <- c(
  "SCALE <- 10",
  "DRAW_PALETTE <- stats::setNames(c(\"red\", \"blue\"), c(\"a\", \"b\"))",
  "DRAW_SIZES <- list(point = 2 * (1 + 1), line = -1)",
  "times <- function(x) return(x * SCALE)",
  "scaled <- function(d) return(transform(d, est = times(est) * CFG$data$factor))",
  "draw_theme <- function() {",
  "  return(ggplot2::theme(text = ggplot2::element_text(colour = DRAW_PALETTE[[\"a\"]])))",
  "}",
  "draw_big <- function(p) return(p + ggplot2::labs(x = \"big\"))",
  "draw_est <- function(x) {",
  "  p <- ggplot2::ggplot(x, ggplot2::aes(term, est)) +",
  "    ggplot2::geom_point(size = DRAW_SIZES$point) +",
  "    ggplot2::labs(y = shout(CFG$label)) +",
  "    draw_theme()",
  "  return(draw_big(p))",
  "}",
  "blocks <- list(",
  "  est = writeit::block(",
  "    function(results) return(scaled(results$models)),",
  "    figure = writeit::figure(\"fig_1_est\", draw_est, width = 3, height = 3)",
  "  ),",
  "  tab = writeit::block(",
  "    function(results) return(results$models),",
  "    format = \"wide\",",
  "    table = writeit::table_sheet(\"tab_1_x\")",
  "  )",
  ")"
)

digest_formatters <- c(
  "MARK <- \"!\"",
  "shout <- function(x) return(paste0(x, MARK))",
  "wide <- function(x) return(data.frame(term = shout(x$term)))"
)

# CFG in several assignments. run.R is a script, which writeit MUST NOT run.
digest_cfg <- c(
  "CFG <- list()",
  "CFG$label <- paste0(\"Est\", \"imate\")",
  "CFG$data <- list()",
  "CFG$data$factor <- 2"
)

digest_files <- c("R/cfg.R", "R/helpers.R", "run.R")

# Writes the results of `home` to results/v001/<name>, for the analysis files as
# they are now. `est` are the estimates.
digest_results <- function(home, est = c(1, 2), name = "sim_1/results.qs2") {
  md5 <- tools::md5sum(file.path(home, digest_files))
  return(write_results(
    list(models = data.frame(term = c("a", "b"), est = est)),
    file.path(home, "results/v001", name),
    version = "v001",
    source_md5 = stats::setNames(unname(md5), digest_files),
    manifest_extra = list(scenario = "real", sim = 1L, n_rows_data = 40L)
  ))
}

digest_make <- function(home, ...) {
  return(make_blocks(
    file.path(home, "results/v001/sim_1/results.qs2"),
    file.path(home, "manuscript/blocks.R"),
    file.path(home, "results/v001/blocks.qs2"),
    ...,
    home = home
  ))
}

digest_draw <- function(home, ...) {
  # figure() draws a PDF by default.
  skip_without_cairo()
  return(draw_blocks(
    file.path(home, "results/v001/blocks.qs2"),
    file.path(home, "manuscript/blocks.R"),
    file.path(home, "results/v001/output"),
    ...,
    home = home
  ))
}

digest_read <- function(home, ...) {
  return(read_blocks(
    file.path(home, "results/v001/blocks.qs2"),
    file.path(home, "manuscript/blocks.R"),
    ...
  ))
}

# A project whose numbers and drawings are current.
digest_project <- function(blocks = digest_blocks, env = parent.frame()) {
  home <- digest_sources(blocks, env)
  digest_make(home)
  digest_draw(home)
  return(home)
}

# A project before make_blocks(). The results of a stack of simulations are in
# results/v001/results.qs2, and those of simulation 1 in sim_1/.
digest_sources <- function(blocks = digest_blocks, env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  home <- normalizePath(home, winslash = "/")
  write_lines(home, "R/cfg.R", digest_cfg)
  write_lines(home, "R/helpers.R", "helper <- function(x) return(x + 1)")
  write_lines(home, "run.R", c("x <- 1", "stop(\"writeit ran run.R\")"))
  write_lines(home, "manuscript/blocks.R", blocks)
  write_lines(home, "manuscript/formatters.R", digest_formatters)
  digest_results(home, est = c(7, 8), name = "results.qs2")
  digest_results(home)
  return(home)
}

# The message of the error of `code`, or "no error". A test then fails at its own
# expectation, whatever the code gives.
stop_text <- function(code) {
  return(tryCatch(
    {
      force(code)
      "no error"
    },
    error = function(e) return(conditionMessage(e))
  ))
}

# Replaces `from` with `to` in the file `rel` of `home`.
digest_change <- function(home, rel, from, to) {
  lines <- readLines(file.path(home, rel))
  changed <- sub(from, to, lines, fixed = TRUE)
  stopifnot(!identical(lines, changed))
  return(writeLines(changed, file.path(home, rel)))
}

# What is old in `home`: "numbers" when check_blocks or results_current fails, and
# the item of each old file of draw_blocks().
old_items <- function(home, ...) {
  numbers <- rbind(
    rule_check_blocks(home, list(), ...),
    rule_results_current_files(
      home,
      list(),
      results = "results/{version}/sim_1/results.qs2",
      ...
    )
  )
  drawn <- rule_drawings_current(home, list())
  return(c(
    if ("FAIL" %in% numbers$status) "numbers",
    if (any(grepl("fig_1_est", drawn$path))) "figure",
    if (any(grepl("tables.xlsx", drawn$path))) "table"
  ))
}

drawings <- c("figure", "table")
everything <- c("numbers", drawings)

test_that("a new project has nothing old, and a second draw writes no file", {
  home <- digest_project()
  expect_null(old_items(home))
  expect_identical(digest_read(home)$est$est, c(20, 40))
  files <- list.files(file.path(home, "results/v001/output"), full.names = TRUE)
  expect_length(files, 3)
  # A file written again has the time of now, also with the same bytes.
  Sys.setFileTime(files, as.POSIXct("2020-01-01", tz = "UTC"))
  before <- file.mtime(files)
  digest_draw(home)
  expect_identical(file.mtime(files), before)
})

test_that("a changed colour of the theme makes the drawings old and no number, and a redraw needs no make_blocks()", {
  home <- digest_project()
  before <- tools::md5sum(file.path(home, "results/v001/blocks.qs2"))
  digest_change(home, "manuscript/blocks.R", "\"red\"", "\"green\"")
  expect_identical(old_items(home), drawings)
  expect_silent(digest_read(home))
  digest_draw(home)
  expect_null(old_items(home))
  expect_identical(tools::md5sum(names(before)), before)
})

test_that("a changed value helper that another helper calls makes the numbers old", {
  home <- digest_project()
  digest_change(home, "manuscript/blocks.R", "x * SCALE", "x * SCALE + 1")
  expect_identical(old_items(home), everything)
  expect_error(digest_read(home), "the code of the values in", fixed = TRUE)
  digest_make(home)
  digest_draw(home)
  expect_null(old_items(home))
  expect_identical(digest_read(home)$est$est, c(22, 42))
})

test_that("a changed constant that a value helper names makes the numbers old, also in its last digit", {
  home <- digest_project()
  digest_change(home, "manuscript/blocks.R", "SCALE <- 10", "SCALE <- 10.000000000000002")
  expect_identical(old_items(home), everything)
})

test_that("a changed draw_ helper makes the drawings old and no number, also when only do.call(paste0()) calls it", {
  for (call in c("draw_big(p)", "do.call(paste0(\"draw_\", \"big\"), list(p))")) {
    home <- digest_project(sub("draw_big(p))", paste0(call, ")"), digest_blocks, fixed = TRUE))
    digest_change(home, "manuscript/blocks.R", "x = \"big\"", "x = \"small\"")
    expect_identical(old_items(home), drawings, info = call)
  }
})

test_that("a change of only the inline function of a figure makes that figure old and no number", {
  inline <- "function(x) draw_est(x) + ggplot2::labs(x = \"one\")"
  home <- digest_project(sub("draw_est, width", paste0(inline, ", width"), digest_blocks, fixed = TRUE))
  digest_change(home, "manuscript/blocks.R", "\"one\"", "\"two\"")
  expect_identical(old_items(home), "figure")
  expect_identical(stop_text(digest_read(home)), "no error")
  digest_draw(home)
  expect_null(old_items(home))
})

test_that("a changed helper without draw_ makes the numbers old, whatever way value code or a figure calls it", {
  calls <- c(
    "times(est)",
    "do.call(paste0(\"ti\", \"mes\"), list(est))",
    "unlist(lapply(list(est), \"times\"))",
    "unlist(lapply(list(est), paste0(\"ti\", \"mes\")))",
    "eval(parse(text = \"times(est)\"))",
    "get(\"times\")(est)"
  )
  for (call in calls) {
    lines <- sub("times(est)", call, digest_blocks, fixed = TRUE)
    # The figure calls it by its name too.
    lines <- sub("size = DRAW_SIZES$point", "size = times(0.1)", lines, fixed = TRUE)
    home <- digest_project(lines)
    expect_identical(digest_read(home)$est$est, c(20, 40), info = call)
    digest_change(home, "manuscript/blocks.R", "x * SCALE", "x * SCALE * 2")
    expect_identical(old_items(home), everything, info = call)
    expect_match(stop_text(digest_read(home)), "the code of the values in", fixed = TRUE, info = call)
  }
})

# The error of make_blocks() and draw_blocks() on the changed file R/cfg.R of `home`.
cfg_changed <- function(home) {
  return(paste0(
    file.path(home, "R/cfg.R"),
    " changed after the analysis ran, so the code of the analysis is not the ",
    "code that made the results. Run the analysis again, or give the folder of ",
    "the project as `home`."
  ))
}

test_that("a changed CFG first fails results_current on the values, and after the new run each drawing is old until its redraw", {
  home <- digest_project()
  digest_change(home, "R/cfg.R", "factor <- 2", "factor <- 3")
  # The first moment: nothing ran again, and the check names the changed file.
  expect_identical(old_items(home), "numbers")
  found <- rule_results_current_files(
    home,
    list(),
    results = "results/{version}/sim_1/results.qs2"
  )
  expect_identical(found$status, "FAIL")
  expect_match(found$detail, "differ from their md5 in the manifest: R/cfg.R", fixed = TRUE)
  # The second moment: the analysis and make_blocks() ran again.
  digest_results(home)
  digest_make(home)
  expect_identical(old_items(home), drawings)
  digest_draw(home)
  expect_null(old_items(home))
  expect_identical(digest_read(home)$est$est, c(30, 60))
})

test_that("make_blocks() stops on a changed analysis file, and writes no file", {
  home <- digest_project()
  path <- file.path(home, "results/v001/blocks.qs2")
  before <- tools::md5sum(path)
  digest_change(home, "R/cfg.R", "factor <- 2", "factor <- 3")
  expect_identical(stop_text(digest_make(home)), cfg_changed(home))
  expect_identical(stop_text(digest_make(home, run_all = TRUE)), cfg_changed(home))
  expect_identical(tools::md5sum(path), before)
})

test_that("draw_blocks() stops on a changed analysis file", {
  home <- digest_project()
  digest_change(home, "R/cfg.R", "factor <- 2", "factor <- 3")
  expect_identical(stop_text(digest_draw(home)), cfg_changed(home))
})

test_that("a changed CFG that no value shows makes the drawings old after a new run", {
  home <- digest_project()
  digest_change(home, "R/cfg.R", "imate", "imates")
  digest_results(home)
  digest_make(home)
  expect_identical(old_items(home), drawings)
})

test_that("with blocks_only: true, results_current fails a stamp whose source file changed, and leaves out the files of inert", {
  home <- digest_project()
  unlink(file.path(home, "results/v001/sim_1"), recursive = TRUE)
  current <- function(...) {
    return(rule_results_current_files(
      home,
      list(),
      results = "results/{version}/sim_1/results.qs2",
      blocks_only = TRUE,
      ...
    ))
  }
  expect_identical(current()$status, "SKIP")
  expect_identical(old_items(home, blocks_only = TRUE), NULL)
  digest_change(home, "R/cfg.R", "factor <- 2", "factor <- 3")
  found <- current()
  expect_identical(found$status, c("SKIP", "FAIL"))
  expect_identical(found$path[2], "results/v001/blocks.qs2")
  expect_identical(
    found$detail[2],
    paste0(
      "results/v001/blocks.qs2: these files differ from their md5 in the ",
      "manifest: R/cfg.R"
    )
  )
  expect_identical(old_items(home, blocks_only = TRUE), "numbers")
  expect_identical(current(inert = "R/cfg.R")$status, "SKIP")
  # After a new run, the values are current again and each drawing is old.
  digest_results(home)
  digest_make(home)
  unlink(file.path(home, "results/v001/sim_1"), recursive = TRUE)
  expect_identical(old_items(home, blocks_only = TRUE), drawings)
  qs2::qs_save(list(est = 1), file.path(home, "results/v001/blocks.qs2"))
  expect_match(current()$detail[2], "the stamp MUST be a list", fixed = TRUE)
})

test_that("a changed formatter helper or formatter constant makes the drawings old and no number", {
  for (change in list(c("paste0(x, MARK)", "paste0(x, x, MARK)"), c("\"!\"", "\"?\""))) {
    home <- digest_project()
    digest_change(home, "manuscript/formatters.R", change[1], change[2])
    expect_identical(old_items(home), drawings)
    digest_draw(home)
    expect_null(old_items(home))
  }
})

test_that("a reader finds the file of simulation 1 through the stamp, and not the stack beside the blocks file", {
  home <- digest_sources()
  digest_make(home)
  expect_identical(stop_text(digest_read(home)), "no error")
  # The stack changes, and no number is old.
  digest_results(home, est = c(9, 9), name = "results.qs2")
  expect_identical(stop_text(digest_read(home)), "no error")
  # Simulation 1 changes.
  digest_results(home, est = c(3, 4))
  expect_match(stop_text(digest_read(home)), "sim_1/results.qs2 as it is now", fixed = TRUE)
  expect_identical(rule_check_blocks(home, list())$status, "FAIL")
})

test_that("the digest of a drawing covers the raw value, the declaration, the drawing code, formatters.R and source_md5", {
  home <- digest_project()
  digests <- function(change_values = identity) {
    items <- drawn_items(
      change_values(qs2::qs_read(file.path(home, "results/v001/blocks.qs2"))),
      file.path(home, "manuscript/blocks.R"),
      file.path(home, "manuscript/formatters.R")
    )
    return(stats::setNames(items$digest, items$name))
  }
  want <- digests()
  stamped <- function(f) {
    return(function(values) {
      stamp <- attr(values, "writeit_blocks")
      attr(values, "writeit_blocks")$source_md5 <- f(stamp$source_md5)
      return(values)
    })
  }
  expect_false(any(digests(stamped(function(x) return(x[-1]))) == want))
  one <- function(values) {
    values$est$est[1] <- 0
    return(values)
  }
  expect_identical(names(want)[digests(one) != want], names(want)[1:2])
  digest_change(home, "manuscript/blocks.R", "width = 3", "width = 4")
  expect_identical(names(want)[digests() != want], names(want)[1:2])
})

# The results of `home` for the analysis files `order`, in that order.
digest_ordered <- function(home, order) {
  md5 <- tools::md5sum(file.path(home, order))
  return(write_results(
    list(models = data.frame(term = c("a", "b"), est = c(1, 2))),
    file.path(home, "results/v001/sim_1/results.qs2"),
    version = "v001",
    source_md5 = stats::setNames(unname(md5), order)
  ))
}

test_that("the last of two analysis files that assign one name wins, in the order of source_md5", {
  home <- digest_sources()
  write_lines(home, "R/other.R", "CFG <- list(label = \"Other\", data = list(factor = 3))")
  digest_ordered(home, c("R/cfg.R", "R/other.R", "run.R"))
  digest_make(home)
  expect_identical(digest_read(home)$est$est, c(30, 60))
  digest_ordered(home, c("R/other.R", "R/cfg.R", "run.R"))
  digest_make(home)
  expect_identical(digest_read(home)$est$est, c(20, 40))
})

test_that("another order of two analysis files that assign one name makes the drawings old", {
  home <- digest_project()
  write_lines(home, "R/other.R", "CFG <- list(label = \"Other\", data = list(factor = 2))")
  digest_ordered(home, c("R/cfg.R", "R/other.R", "run.R"))
  digest_make(home)
  digest_draw(home)
  expect_null(old_items(home))
  digest_ordered(home, c("R/other.R", "R/cfg.R", "run.R"))
  digest_make(home)
  expect_identical(old_items(home), drawings)
})

test_that("a block calls a helper of an analysis file", {
  lines <- sub("scaled(results$models)", "helper(results$models[\"est\"])", digest_blocks, fixed = TRUE)
  home <- digest_sources(lines)
  expect_identical(stop_text(digest_make(home)), "no error")
  expect_identical(digest_read(home)$est$est, c(2, 3))
})

test_that("the values and the drawings run the same files, and another run_all makes the drawings old", {
  # Only the figure uses LABEL, and R/helpers.R assigns it a second time with a call
  # that run_all = FALSE does not run.
  home <- digest_sources(sub("CFG$label", "LABEL", digest_blocks, fixed = TRUE))
  write_lines(home, "R/cfg.R", c(digest_cfg, "LABEL <- \"1\""))
  write_lines(home, "R/helpers.R", "LABEL <- toString(2)")
  digest_results(home)
  digest_make(home)
  digest_draw(home)
  expect_null(old_items(home))
  one <- digest_read(home)
  digest_make(home, run_all = TRUE)
  expect_identical(bare_values(digest_read(home)), bare_values(one))
  expect_identical(old_items(home), drawings)
  digest_draw(home)
  expect_null(old_items(home))
})

test_that("draw_blocks() takes run_all from the stamp and has no such argument", {
  home <- digest_sources(sub("CFG$label", "LABEL", digest_blocks, fixed = TRUE))
  write_lines(home, "R/helpers.R", "LABEL <- toString(2)")
  digest_results(home)
  digest_make(home, run_all = TRUE)
  expect_true(attr(digest_read(home), "writeit_blocks")$run_all)
  expect_identical(stop_text(digest_draw(home)), "no error")
  digest_make(home)
  expect_match(stop_text(digest_draw(home)), "object 'LABEL' not found", fixed = TRUE)
  expect_false("run_all" %in% names(formals(draw_blocks)))
})

# Value code and drawing code -----------------------------------------------------

test_that("a definition is drawing code when its name starts with draw_, in any case, and else value code", {
  shape <- blocks_shape(withr::local_tempfile(lines = digest_blocks))
  expect_identical(shape$problem, character(0))
  expect_identical(value_definitions(shape), c("SCALE", "times", "scaled"))
  expect_identical(
    is_drawing_name(c("draw_a", "DRAW_A", "Draw_a", "draw", "drawing", "redraw_a", ".draw_a")),
    c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE)
  )
})

# blocks.R with the definitions `lines`, the value function `value` and the code
# `draw` as the fn of the figure.
value_and_figure <- function(lines, value, draw = "function(x) x") {
  return(c(
    lines,
    "blocks <- list(a = writeit::block(",
    paste0("  ", value, ","),
    paste0("  figure = writeit::figure(\"fig_1_a\", ", draw, ")"),
    "))"
  ))
}

# The line and the problem of blocks_shape() on such a file.
naming_fault <- function(...) {
  file <- withr::local_tempfile(lines = value_and_figure(...))
  return(blocks_shape(file)[c("line", "problem")])
}

test_that("value code that names a draw_ definition, as a symbol or a string, stops with the line", {
  own <- c(
    "draw_f <- function(x) return(x)",
    "DRAW_K <- 3",
    "`draw_g<-` <- function(x, value) return(x)"
  )
  named <- c(
    "draw_f(results)" = "draw_f",
    "lapply(results, draw_f)" = "draw_f",
    "do.call(\"draw_f\", results)" = "draw_f",
    "results$draw_f" = "draw_f",
    "results$a * DRAW_K" = "DRAW_K",
    "{ draw_g(results) <- 1; results }" = "draw_g<-",
    "eval(parse(text = \"draw_f(results$models)\"))" = "draw_f",
    "eval(parse(text = \"x <- 2*DRAW_K+1\"))" = "DRAW_K",
    "eval(parse(text = \"draw_g(results) <- 1\"))" = "draw_g<-",
    "\"\u00abDRAW_K\u00bb\"" = "DRAW_K",
    "\"redraw_f2\"" = "draw_f"
  )
  for (code in names(named)) {
    problem <- paste0(
      " makes values and names ",
      named[[code]],
      ", which is drawing code because its name starts with draw_. A change of ",
      "drawing code does not make the numbers old. Give ",
      named[[code]],
      " another name"
    )
    expect_identical(
      naming_fault(own, paste("function(results)", code)),
      list(line = 4L, problem = paste0("the block \"a\"", problem)),
      info = code
    )
    helper <- paste("h <- function(results)", code)
    expect_identical(
      naming_fault(c(own, helper), "function(results) results"),
      list(line = 4L, problem = paste0("h", problem)),
      info = code
    )
  }
  # A constant, and the fn of a block that is a name.
  expect_match(naming_fault(c(own, "k <- c(DRAW_K, 1)"), "function(r) r")$problem, "^k makes values and names DRAW_K,")
  expect_match(naming_fault(c(own, "k <- \"draw_f\""), "function(r) r")$problem, "^k makes values and names draw_f,")
  expect_match(naming_fault(own, "draw_f")$problem, "^the block \"a\" makes values and names draw_f,")
  # The name of an argument, and a draw_ name that blocks.R does not assign.
  other <- c(
    "list(draw_f = 1)", "draw_samples(results)", "results$draw_n",
    "\"DRAW_F draw_ draw_k\""
  )
  for (code in other) {
    expect_identical(naming_fault(own, paste("function(results)", code))$problem, character(0), info = code)
  }
})

test_that("the fault of a block that names a draw_ definition has the line of that block", {
  for (assign in c("<-", "=")) {
    lines <- c(
      "draw_f <- function(x) return(list(a = x))",
      paste("blocks", assign, "list("),
      "  one = writeit::block(function(r) list(a = r), \"ci\"),",
      "  # A comment.",
      "  \"two b\" = writeit::block(",
      "    function(r) r,",
      "    \"ci\"",
      "  ),",
      "  `three` =",
      "    writeit::block(function(r) draw_f(r), \"ci\")",
      ")"
    )
    shape <- blocks_shape(withr::local_tempfile(lines = lines))
    expect_identical(shape$block_lines, c(3L, 5L, 9L))
    expect_identical(shape$line, 9L)
    expect_match(shape$problem, "^the block \"three\" makes values and names draw_f,")
  }
})

test_that("make_blocks(), a reader and blocks_list stop or fail on value code that names a draw_ definition", {
  home <- digest_project()
  digest_change(home, "manuscript/blocks.R", "x * SCALE", "x * SCALE * DRAW_SIZES$point")
  fault <- "manuscript/blocks.R:4: times makes values and names DRAW_SIZES,"
  expect_match(stop_text(digest_make(home)), fault, fixed = TRUE)
  expect_match(stop_text(digest_read(home)), fault, fixed = TRUE)
  expect_match(
    rule_blocks_list_static(home, list(code = character(0)))$detail,
    fault,
    fixed = TRUE
  )
})

test_that("the fn of a figure that is a name MUST start with draw_", {
  own <- c("plot_f <- function(x) return(x)", "draw_f <- function(x) return(plot_f(x))")
  expect_identical(naming_fault(own, "function(r) r", "draw_f")$problem, character(0))
  expect_identical(naming_fault(own, "function(r) r", "function(x) plot_f(x)")$problem, character(0))
  got <- naming_fault(own, "function(r) r", "plot_f")
  expect_identical(got$line, 3L)
  expect_match(got$problem, "functions whose name starts with draw_, which the blocks file assigns before blocks", fixed = TRUE)
})

# The shape ----------------------------------------------------------------------

test_that("blocks.R and formatters.R take a constant of literals, c(), list(), stats::setNames(), arithmetic and earlier names, and no other", {
  good <- c(
    "k <- 3", "k = \"a\"", "k <- NULL", "k <- c(a = 1, b = -2)",
    "k <- list(1, c(TRUE, NA))", "k <- stats::setNames(c(1, 2), c(\"a\", \"b\"))",
    "k <- (1 + 2) * 3 / 4 - 5^2 %% 3 %/% 2", "k <- c(before, 1)"
  )
  bad <- c(
    "k <- seq(1, 3)", "k <- setNames(1, \"a\")", "k <- after", "k <- T",
    "k <- before[1]", "k <- base::c(1)", "k$a <- 1", "k <<- 1", "k <- c(1, )",
    "k <- paste(\"a\")", "k <- list(function(x) x)", "k <- if (TRUE) 1"
  )
  problems <- function(line) {
    lines <- c("before <- 1", line, "after <- 2")
    blocks <- "blocks <- list(a = writeit::block(function(r) r, \"ci\"))"
    return(list(
      blocks_shape(withr::local_tempfile(lines = c(lines, blocks)))[1:2],
      formatters_shape(withr::local_tempfile(lines = lines))[1:2]
    ))
  }
  for (line in good) {
    for (got in problems(line)) {
      expect_identical(got$problem, character(0), info = line)
    }
  }
  for (line in bad) {
    for (got in problems(line)) {
      expect_identical(got$line, 2L, info = line)
      expect_match(got$problem, constant_text, fixed = TRUE, info = line)
    }
  }
  twice <- formatters_shape(withr::local_tempfile(lines = c("k <- 1", "k <- 2")))
  expect_identical(twice$problem, "k is assigned more than once. Assign each name once")
})

test_that("a format that names a constant of formatters.R fails blocks_list", {
  home <- digest_project()
  digest_change(home, "manuscript/blocks.R", "\"wide\"", "\"MARK\"")
  found <- rule_blocks_list_static(home, list(code = character(0)))
  expect_match(found$detail, "has the format MARK, which is no house formatter", fixed = TRUE)
})

# The analysis files ---------------------------------------------------------------

test_that("writeit runs a file of functions and constants, and never a script", {
  runs <- function(lines) {
    return(is.na(analysis_definitions(withr::local_tempfile(lines = lines))$line))
  }
  good <- c(
    "f <- function(x) return(readRDS(x))",
    "CFG$a$b <- c(1, 2)",
    "CFG[[\"a\"]] <- CFG$b",
    "names(CFG$a) <- c(\"x\", \"y\")",
    "CFG$fml <- y ~ s(x) + offset(z)",
    "CFG$d <- data.table::data.table(a = as.Date(\"2021-01-01\"), b = CFG$x[1, ])",
    "CFG$fns <- list(a = function(x) lapply(x, readRDS))",
    "CFG$v <- if (CFG$a) seq(1, 2, by = 0.5) else exp(1):3"
  )
  bad <- c(
    "d <- readRDS(\"d.rds\")",
    "d <- lapply(files, readRDS)",
    "d <- lapply(1, function(x, extra) x, helper)",
    "d <- lapply(files, function(x) x)",
    "d <- sapply(files, function(x) x)",
    "d <- vapply(files, function(x) x, 1)",
    "d <- Map(function(x) x, files)",
    "d <- Filter(function(x) x, files)",
    "c <- readRDS",
    "list <- function(x) readRDS(x)",
    "`names<-` <- function(x, value) readRDS(x)",
    "CFG$d <- list(data.table::fread(\"d.csv\"))",
    "CFG[[read_name()]] <- 1",
    "library(stats)", "source_all()", "f(1)", "x <<- 1", "if (TRUE) x <- 1",
    "attr(CFG, unlink(\"d\")) <- 1",
    "x <- (function() unlink(\"d\"))()",
    "x <- list(]"
  )
  for (line in good) {
    expect_true(runs(line), info = line)
  }
  for (line in bad) {
    expect_false(runs(c("a <- 1", line)), info = line)
  }
})

test_that("make_blocks() runs no script, with run_all FALSE and TRUE", {
  home <- digest_sources()
  # run.R stops when it runs, and holds one assignment before that.
  expect_identical(stop_text(digest_make(home)), "no error")
  expect_identical(stop_text(digest_make(home, run_all = TRUE)), "no error")
  expect_identical(stop_text(digest_draw(home)), "no error")
})

test_that("a file whose top level calls an apply function runs only with run_all = TRUE, and the error names it", {
  home <- digest_sources(sub("CFG$data$factor)", "LEVEL[[1]])", digest_blocks, fixed = TRUE))
  for (call in c("lapply(1, function(x) x)", "sapply(1, function(x) x)", "vapply(1, function(x) x, 1)", "Map(function(x) x, 1)", "Filter(function(x) x > 0, 1)")) {
    write_lines(home, "R/helpers.R", paste("LEVEL <-", call))
    digest_results(home)
    expect_match(stop_text(digest_make(home)), "did not run R/helpers.R:1,", fixed = TRUE, info = call)
    expect_identical(stop_text(digest_make(home, run_all = TRUE)), "no error", info = call)
  }
})

test_that("run_all = TRUE also runs a file that assigns the value of another call, and FALSE does not", {
  home <- digest_sources(sub("CFG$data$factor)", "LEVEL)", digest_blocks, fixed = TRUE))
  write_lines(home, "R/helpers.R", c("level <- function() return(4)", "LEVEL <- level()"))
  digest_results(home)
  got <- stop_text(digest_make(home))
  expect_match(got, "object 'LEVEL' not found", fixed = TRUE)
  expect_match(
    got,
    paste(
      "writeit did not run R/helpers.R:2, run.R:2, because the top level holds",
      "more than functions and constants. When the file holds definitions only,",
      "give writeit::make_blocks() the argument run_all = TRUE"
    ),
    fixed = TRUE
  )
  expect_identical(stop_text(digest_make(home, run_all = TRUE)), "no error")
  expect_identical(digest_read(home)$est$est, c(40, 80))
  expect_identical(stop_text(digest_draw(home)), "no error")
  digest_change(home, "manuscript/blocks.R", "LEVEL)", "NO_LEVEL)")
  expect_match(
    stop_text(digest_make(home, run_all = TRUE)),
    "not run run.R:2, because the top level holds more than assignments$"
  )
  expect_identical(
    stop_text(digest_make(home, run_all = NA)),
    "`run_all` must be TRUE or FALSE."
  )
})

test_that("a changed constant of the session does not reach a value", {
  home <- digest_sources()
  list2env(list(CFG = list(data = list(factor = 5))), envir = globalenv())
  withr::defer(rm("CFG", envir = globalenv()))
  digest_make(home)
  expect_identical(digest_read(home)$est$est, c(20, 40))
  expect_false("envir" %in% names(c(formals(make_blocks), formals(draw_blocks))))
})

test_that("make_blocks() and draw_blocks() stop when attach() put a list on the search path, and name it", {
  home <- digest_sources()
  digest_make(home)
  attach(list(CFG = list(data = list(factor = 5))), name = "my_data", warn.conflicts = FALSE)
  withr::defer(if ("my_data" %in% search()) detach("my_data", character.only = TRUE))
  stopped <- paste(
    "attach() put \"my_data\" on the search path, so a value could take an object",
    "from it. Run detach(\"my_data\", character.only = TRUE)."
  )
  expect_identical(stop_text(digest_make(home)), stopped)
  expect_identical(stop_text(digest_draw(home)), stopped)
  detach("my_data", character.only = TRUE)
  expect_identical(stop_text(digest_make(home)), "no error")
  # The entries of R, of a package and of a development tool.
  expect_null(check_search_path(c(".GlobalEnv", "package:stats", "tools:rstudio", "devtools_shims", "CheckExEnv", "Autoloads", "package:base")))
  expect_match(stop_text(check_search_path(c(".GlobalEnv", "file:/a/b.RData"))), "file:/a/b.RData", fixed = TRUE)
})

test_that("a missing function names the block and the function, and the files that writeit did not run", {
  withr::local_language("en")
  home <- digest_project()
  digest_change(home, "manuscript/blocks.R", "return(results$models)", "return(helper_x(results$models))")
  expect_error(
    digest_make(home),
    "block 2 \"tab\" failed.*could not find function \"helper_x\".*did not run run.R:2, because"
  )
  # A function of the workspace of the session is not one of the analysis.
  withr::defer(rm("helper_x", envir = globalenv()))
  list2env(list(helper_x = identity), envir = globalenv())
  expect_error(digest_make(home), "could not find function \"helper_x\"", fixed = TRUE)
  # A value function does not find a function of formatters.R.
  digest_change(home, "manuscript/blocks.R", "helper_x(", "shout(")
  expect_error(digest_make(home), "could not find function \"shout\"", fixed = TRUE)
  # A function of the analysis is there, and a constant that is not gives the hint.
  digest_change(home, "manuscript/blocks.R", "shout(results$models)", "data.frame(n = helper(1))")
  digest_make(home)
  expect_identical(digest_read(home)$tab$n, 2)
  digest_change(home, "manuscript/blocks.R", "helper(1)", "helper(NO_CFG)")
  expect_error(digest_make(home), "'NO_CFG' not found. writeit did not run run.R:2", fixed = TRUE)
})

test_that("a figure that calls a missing function names the block and the function, also when only ggplot2 calls it", {
  withr::local_language("en")
  for (call in c("shout2(CFG$label)", "CFG$label, colour = no_such()")) {
    home <- digest_project()
    if (startsWith(call, "shout2")) {
      digest_change(home, "manuscript/blocks.R", "shout(CFG$label)", call)
    } else {
      digest_change(home, "manuscript/blocks.R", "aes(term, est)", "aes(term, no_such(est))")
    }
    expect_match(
      stop_text(digest_draw(home)),
      "The figure fig_1_est of the block \"est\" failed: .*could not find function \"(shout2|no_such)\""
    )
  }
})

test_that("a figure finds the functions and the constants of formatters.R", {
  home <- digest_sources()
  digest_make(home)
  expect_identical(stop_text(digest_draw(home)), "no error")
})

test_that("make_blocks() stops on an absent source file, on a home that is no folder and on an analysis file that gives an error", {
  home <- digest_project()
  results <- file.path(home, "results/v001/sim_1/results.qs2")
  path <- file.path(home, "results/v001/blocks.qs2")
  file <- file.path(home, "manuscript/blocks.R")
  expect_error_full(
    make_blocks(results, file, path, home = file.path(home, "none")),
    "`home` must be the path of one existing folder."
  )
  expect_error(
    make_blocks(results, file, path, home = file.path(home, "R")),
    "R/R/cfg.R is absent",
    fixed = TRUE
  )
  writeLines("CFG <- list(a = LATER)", file.path(home, "R/cfg.R"))
  digest_results(home)
  expect_error(digest_make(home), "The analysis file R/cfg.R gave an error: ", fixed = TRUE)
})

# The stamp ----------------------------------------------------------------------

test_that("the stamp holds source_md5, the elements of manifest_extra and the relative path of the results file", {
  home <- digest_sources()
  stamp <- blocks_stamp(
    file.path(home, "results/v001/sim_1/results.qs2"),
    file.path(home, "manuscript/blocks.R"),
    file.path(home, "results/v001/blocks.qs2")
  )
  md5 <- tools::md5sum(file.path(home, digest_files))
  expect_identical(stamp$results_file, "sim_1/results.qs2")
  expect_identical(stamp$source_md5, stats::setNames(unname(md5), digest_files))
  expect_identical(stamp$scenario, "real")
  expect_identical(stamp$sim, 1L)
  expect_identical(stamp$manifest_extra, list(n_rows_data = 40L))
  made <- blocks_stamp(
    file.path(home, "results/v001/results.qs2"),
    file.path(home, "manuscript/blocks.R"),
    file.path(home, "manuscript/blocks.qs2")
  )
  expect_identical(made$results_file, "../results/v001/results.qs2")
})

test_that("a reader finds the results file after the project moved to another folder", {
  home <- digest_project()
  moved <- file.path(withr::local_tempdir(), "moved")
  dir.create(moved)
  file.copy(list.files(home, full.names = TRUE), moved, recursive = TRUE)
  unlink(home, recursive = TRUE)
  expect_silent(digest_read(moved))
})

test_that("a stamp without results_md5 needs blocks_only: true, also when the results file is there", {
  home <- digest_project()
  path <- file.path(home, "results/v001/blocks.qs2")
  values <- qs2::qs_read(path)
  stamp <- attr(values, "writeit_blocks")
  stamp["results_md5"] <- list(NULL)
  write_blocks(values, path, stamp)
  expect_error(digest_read(home), "the stamp has no results_md5", fixed = TRUE)
  expect_silent(digest_read(home, blocks_only = TRUE))
  expect_match(rule_check_blocks(home, list())$detail, "the stamp has no results_md5", fixed = TRUE)
  expect_identical(nrow(rule_check_blocks(home, list(), blocks_only = TRUE)), 0L)
})

test_that("the relative path of the results file does not depend on the spelling of a folder, and stops on two drives of Windows", {
  dir <- normalizePath(withr::local_tempdir(), winslash = "/")
  dir.create(file.path(dir, "a/b"), recursive = TRUE)
  results <- file.path(dir, "a/b/results.qs2")
  expect_identical(relative_file(results, file.path(dir, "a/b/blocks.qs2")), "results.qs2")
  expect_identical(relative_file(results, file.path(dir, "blocks.qs2")), "a/b/results.qs2")
  withr::with_dir(file.path(dir, "a"), {
    expect_identical(relative_file("b/../b/results.qs2", "./blocks.qs2"), "b/results.qs2")
    expect_identical(relative_file("r.qs2", file.path(dir, "a/b/blocks.qs2")), "../r.qs2")
  })
  expect_error(relative_file(results, file.path(dir, "none/b.qs2")), "There is no folder", fixed = TRUE)
  parts <- function(x) return(strsplit(x, "/+")[[1]])
  # The error of two drives counts as a wrong result here.
  got <- tryCatch(
    relative_parts(parts("c:/P/a"), parts("C:/p/b"), windows = TRUE),
    error = conditionMessage
  )
  expect_identical(got, c("..", "a"))
  expect_identical(relative_parts(parts("/P"), parts("/p"), windows = FALSE), c("..", "P"))
  one_drive <- "MUST be on the same drive"
  expect_error(relative_parts(parts("C:/a"), parts("D:/a"), TRUE), one_drive)
  expect_error(relative_parts(parts("//s/x/a"), parts("//s/y/a"), TRUE), one_drive)
  expect_identical(relative_parts(parts("//s/x/a"), parts("//S/x"), TRUE), "a")
  for (bad in c("/a", "\\a", "C:/a", "c:a", "~/a", "", NA)) {
    expect_false(is_relative_file(bad))
  }
})

# A value of more than one table ---------------------------------------------------

# digest_blocks with the value `value` of the block est, and a figure that reads it.
list_blocks <- function(value, figure = "fig_1_est") {
  lines <- sub("scaled(results$models)", value, digest_blocks, fixed = TRUE)
  lines <- sub("ggplot(x,", "ggplot(x[[1]],", lines, fixed = TRUE)
  return(sub("fig_1_est", figure, lines, fixed = TRUE))
}

test_that("make_blocks() takes a named list of data.frames from a block with a figure", {
  home <- digest_sources(list_blocks("list(main = results$models, extra = results$models)"))
  expect_identical(stop_text(digest_make(home)), "no error")
  got <- digest_read(home)$est
  expect_identical(names(got), c("main", "extra"))
  expect_identical(got$extra, got$main)
})

test_that("the numbers of a named list of data.frames are rounded to digits", {
  value <- "list(main = data.frame(n = 5L, est = 0.98765), extra = data.frame(est = 1.23456))"
  lines <- sub("height = 3)", "height = 3), digits = 2", list_blocks(value), fixed = TRUE)
  home <- digest_sources(lines)
  digest_make(home)
  expect_identical(
    digest_read(home)$est,
    list(main = data.frame(n = 5L, est = 0.99), extra = data.frame(est = 1.2))
  )
})

test_that("each data.frame of a list is a sheet <figure>.<element>, rounded to digits", {
  value <- "list(main = results$models, extra = data.frame(term = \"c\", est = 1.23456))"
  lines <- sub("height = 3)", "height = 3), digits = 2", list_blocks(value), fixed = TRUE)
  home <- digest_project(lines)
  expect_identical(digest_read(home)$est$extra$est, 1.2)
  book <- file.path(home, "results/v001/output/data_behind_figures.xlsx")
  expect_identical(openxlsx::getSheetNames(book), c("fig_1_est.main", "fig_1_est.extra"))
  expect_equal(
    openxlsx::read.xlsx(book, "fig_1_est.extra"),
    data.frame(term = "c", est = 1.2)
  )
  expect_null(old_items(home))
  found <- rule_display_numbering(home, checkit::default_scope(home))
  expect_false(any(grepl("data_behind_figures", found$path)))
})

test_that("a list of tables stops on a sheet name that is too long, used twice or not allowed, on an element that is no valid table and without a figure", {
  home <- digest_project()
  long <- strrep("e", 22)
  d <- "results$models"
  bad <- list(
    c(paste0("list(", long, " = ", d, ")"), "has 32 characters, and Excel allows at most 31"),
    c(paste0("list(a = ", d, ", A = ", d, ")"), "\"fig_1_est.A\" of data_behind_figures.xlsx, whose name is used twice"),
    c(paste0("list(`a/b` = ", d, ")"), "has a character that Excel does not allow"),
    c(paste0("list(a = ", d, ", a = ", d, ")"), "returned an object of the class list"),
    c(paste0("list(", d, ")"), "returned an object of the class list"),
    c("list()", "returned an object of the class list"),
    c("list(a = 1)", "a list whose element \"a\" is not valid: it returned an object of the class numeric"),
    c("list(a = data.frame(x = \"1.5\"))", "element \"a\" is not valid: it holds a formatted number in the column x")
  )
  for (b in bad) {
    write_lines(home, "manuscript/blocks.R", list_blocks(b[1]))
    expect_error(digest_make(home), b[2], fixed = TRUE, info = b[1])
  }
  # 31 characters are allowed.
  value <- paste0("list(", strrep("e", 21), " = ", d, ")")
  write_lines(home, "manuscript/blocks.R", list_blocks(value))
  digest_make(home)
  digest_draw(home)
  # A longer name of the figure needs no make_blocks(), so draw_blocks() stops.
  write_lines(home, "manuscript/blocks.R", list_blocks(value, "fig_1_est2"))
  expect_match(stop_text(digest_draw(home)), "The block \"est\" gives the sheet", fixed = TRUE)
  lines <- sub("return(results$models)", "return(list(a = results$models))", digest_blocks, fixed = TRUE)
  write_lines(home, "manuscript/blocks.R", lines)
  expect_error(digest_make(home), "only a block with a figure MAY return a named list", fixed = TRUE)
})

test_that("a formatter of a list of tables returns a data.frame", {
  value <- list(a = data.frame(n = 1), b = data.frame(n = 2))
  own <- list(
    sum = function(x) return(data.frame(n = as.character(x$a$n + x$b$n))),
    text = function(x) return(c("1", "2"))
  )
  expect_identical(format_block("k", "sum", value, own), data.frame(n = "3"))
  expect_error_full(
    format_block("k", "text", value, own),
    paste(
      "The formatter text of the block \"k\" MUST return a data.frame, because",
      "the raw value is a list."
    )
  )
})
