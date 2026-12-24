# The rule blocks_list (D9): the static check of the blocks file, the
# formatters file and the other code. The cases of the tests of pbn run on
# a project of the layout of pbn with the parity values of the plan
# contract, with calls of writeit::block().

# Writes the lines `lines` to the file `rel` of `home`.
static_lines <- function(home, rel, lines) {
  dir.create(
    dirname(file.path(home, rel)),
    recursive = TRUE,
    showWarnings = FALSE
  )
  writeLines(lines, file.path(home, rel))
  return(invisible(file.path(home, rel)))
}

# The analysis code of the project of the tests of pbn: 13 lines, and CFG
# on line 2.
static_analysis_lines <- function() {
  return(c(
    "make_table1 <- function(data, argset) {",
    "  return(pbn::table1(data$d, by = \"g\", vars = CFG$vars))",
    "}",
    "",
    "fit_models <- function(data, argset) {",
    "  rhs <- if (identical(argset$adjust, \"none\")) \"g\" else \"g + x\"",
    "  fit <- stats::lm(stats::as.formula(paste(argset$outcome, \"~\", rhs)), data = data$d)",
    "  data.frame(",
    "    term = names(stats::coef(fit)),",
    "    estimate = unname(stats::coef(fit)),",
    "    draw = stats::runif(1)",
    "  )",
    "}"
  ))
}

# A project of the layout of the tests of pbn: v01_run.R, which uses CFG on
# lines 2, 7 and 8, and v01_functions/ with _cfg.R (CFG on line 1),
# analyses.R, get_data.R (CFG on lines 2, 3 and 10) and double_it.R.
static_project <- function(env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  static_lines(
    home,
    "v01_run.R",
    c(
      "source_all()",
      "scenarios <- make_scenarios(CFG)",
      "",
      "p <- new_plan()",
      "add_data(p, \"d\")",
      "add_analyses(p, scenarios, name = \"table1\", fn = make_table1)",
      "add_analyses(p, scenarios, fn = fit_models, outcome = CFG$outcomes)",
      "add_analyses(p, scenarios, fn = fit_models, outcome = CFG$outcomes)"
    )
  )
  static_lines(
    home,
    "v01_functions/_cfg.R",
    "CFG <- list(outcomes = c(\"y\", \"z\"))"
  )
  static_lines(home, "v01_functions/analyses.R", static_analysis_lines())
  static_lines(
    home,
    "v01_functions/get_data.R",
    c(
      "get_data <- function(scenario, sim) {",
      "  if (!is.null(CFG$counter)) {",
      "    cat(\"x\", file = CFG$counter, append = TRUE)",
      "  }",
      "  if (scenario == \"real\") {",
      "    return(utils::read.csv(\"d.csv\"))",
      "  }",
      "  return(data.frame(",
      "    g = rep(c(\"a\", \"b\"), each = 20),",
      "    y = stats::rnorm(40, sd = CFG$sd)",
      "  ))",
      "}"
    )
  )
  static_lines(
    home,
    "v01_functions/double_it.R",
    "double_it <- function(x) return(2 * x)"
  )
  return(home)
}

# The findings of blocks_list on the project in `home` with the parity
# values. files$code is the .R files of v01_functions/.
static_rows <- function(home) {
  code <- list.files(file.path(home, "v01_functions"), pattern = "\\.[rR]$")
  return(rule_blocks_list_static(
    home,
    list(code = file.path("v01_functions", code)),
    versions = "v*_functions",
    version_pattern = "^(v[0-9]{2})_functions$",
    blocks_file = "{version}_functions/blocks.R",
    formatters_file = "{version}_functions/formatters.R",
    script = "{version}_run.R",
    others = character(0)
  ))
}

# The rows of blocks_list with the paths `path` and the details `detail`.
static_expect <- function(path, detail) {
  return(data.frame(
    rule = rep("blocks_list", length(path)),
    status = rep("FAIL", length(path)),
    path = path,
    detail = detail
  ))
}

static_none <- static_expect(character(0), character(0))

# The detail of an element `name` that is no call of writeit::block().
not_a_call <- function(place, name) {
  return(paste0(
    place,
    ": the element \"",
    name,
    "\" of blocks is not a call writeit::block(fn, format, items)"
  ))
}

test_that("pbn: blocks_list gives a SKIP without a blocks file, fails a named list of plain functions (D3), and fails every other blocks", {
  home <- static_project()
  expect_identical(
    static_rows(home),
    data.frame(
      rule = "blocks_list",
      status = "SKIP",
      path = "v01_functions/blocks.R",
      detail = "there is no file v01_functions/blocks.R"
    )
  )
  static_lines(
    home,
    "v01_functions/blocks.R",
    c(
      "table_one <- function(results) return(results$table1)",
      "blocks <- list(",
      "  \"Table 1\" = table_one,",
      "  \"Results para 1: models\" = function(results) results$models",
      ")"
    )
  )
  expect_identical(
    static_rows(home),
    static_expect(
      "v01_functions/blocks.R",
      not_a_call("v01_functions/blocks.R:2", "Table 1")
    )
  )
  bad <- list(
    not_list = c(
      "blocks <- c(a = function(results) 1)",
      "v01_functions/blocks.R:1: the top level of blocks.R holds `blocks <- c(a = function(results) 1)`. It MUST hold only assignments of a name to function(...) or to a constant, and one blocks <- list(...). A constant holds literals, c(), list(), stats::setNames(), arithmetic and names that the file assigns before it"
    ),
    empty = c(
      "blocks <- list()",
      "v01_functions/blocks.R:1: blocks is an empty list"
    ),
    unnamed = c(
      "blocks <- list(a = function(results) 1, function(results) 2)",
      "v01_functions/blocks.R:1: element 2 of blocks has no name"
    ),
    twice = c(
      "blocks <- list(a = function(results) 1, a = function(results) 2)",
      "v01_functions/blocks.R:1: the name \"a\" comes more than once in blocks"
    ),
    not_function = c(
      "blocks <- list(a = function(results) 1, b = 2)",
      not_a_call("v01_functions/blocks.R:1", "a")
    ),
    unknown_name = c(
      "blocks <- list(a = some_function)",
      not_a_call("v01_functions/blocks.R:1", "a")
    )
  )
  for (case in names(bad)) {
    static_lines(home, "v01_functions/blocks.R", bad[[case]][1])
    details <- bad[[case]][-1]
    expect_identical(
      static_rows(home),
      static_expect(rep("v01_functions/blocks.R", length(details)), details),
      info = case
    )
  }
  static_lines(
    home,
    "v01_functions/blocks.R",
    "blocks <- list(a = writeit::block(function(results) 1, \"ci\"))"
  )
  static_lines(
    home,
    "v01_functions/more.R",
    c("", "blocks = list(b = function(results) 2)")
  )
  expect_identical(
    static_rows(home),
    static_expect(
      "v01_functions/more.R",
      paste0(
        "v01_functions/more.R:2: blocks is assigned here. Assign it in ",
        "v01_functions/blocks.R only, because manifest$source_md5 leaves ",
        "that file out"
      )
    )
  )
  unlink(file.path(home, "v01_functions", "more.R"))
  static_lines(
    home,
    "v01_functions/blocks.R",
    c(
      "blocks <- list(a = writeit::block(function(results) 1, \"ci\"))",
      "blocks = list(b = writeit::block(function(results) 2, \"ci\"))"
    )
  )
  expect_identical(
    static_rows(home),
    static_expect(
      "v01_functions/blocks.R",
      paste0(
        "v01_functions/blocks.R:2: blocks is assigned here and on line 1. ",
        "Assign each name once"
      )
    )
  )
})

test_that("pbn: blocks_list fails a name of blocks.R that another file of the folder or the run script uses, with its file and line, and passes a name after $ and an argument name", {
  home <- static_project()
  static_lines(
    home,
    "v01_functions/blocks.R",
    c(
      "fmt <- function(x) return(sprintf(\"%.2f\", x))",
      "blocks <- list(\"Table 1\" = writeit::block(function(results) fmt(results$table1$n), \"ci\"))"
    )
  )
  expect_identical(static_rows(home), static_none)
  static_lines(
    home,
    "v01_functions/report.R",
    c(
      "report <- function(results) {",
      "  a <- results$fmt",
      "  b <- list(fmt = 1)",
      "  return(fmt(1))",
      "}"
    )
  )
  expect_identical(
    static_rows(home),
    static_expect(
      "v01_functions/report.R",
      paste0(
        "v01_functions/report.R:4: uses fmt, which v01_functions/blocks.R ",
        "assigns. manifest$source_md5 leaves that file out, so the run ",
        "MUST NOT use it. Move fmt to another file"
      )
    )
  )
  unlink(file.path(home, "v01_functions", "report.R"))
  expect_identical(static_rows(home), static_none)
  # CFG, which blocks.R changes, is a name that the other files use.
  static_lines(
    home,
    "v01_functions/blocks.R",
    c(
      "CFG$labels <- c(x = \"X\")",
      "blocks <- list(\"Table 1\" = writeit::block(function(results) results$table1, \"ci\"))"
    )
  )
  uses <- function(place) {
    return(paste0(
      place,
      ": uses CFG, which v01_functions/blocks.R assigns. ",
      "manifest$source_md5 leaves that file out, so the run MUST NOT use ",
      "it. Move CFG to another file"
    ))
  }
  places <- c(
    "v01_functions/analyses.R:2",
    "v01_functions/get_data.R:2",
    "v01_functions/get_data.R:3",
    "v01_functions/get_data.R:10",
    "v01_run.R:2",
    "v01_run.R:7",
    "v01_run.R:8"
  )
  expect_identical(
    static_rows(home),
    static_expect(
      c(
        "v01_functions/blocks.R",
        "v01_functions/blocks.R",
        sub(":[0-9]+$", "", places)
      ),
      c(
        paste0(
          "v01_functions/blocks.R:1: the top level of blocks.R holds ",
          "`CFG$labels <- c(x = \"X\")`. It MUST hold only assignments of a ",
          "name to function(...) or to a constant, and one ",
          "blocks <- list(...). ",
          constant_text
        ),
        paste0(
          "v01_functions/blocks.R:1: CFG is assigned here and at ",
          "v01_functions/_cfg.R:1. A name of blocks.R MUST NOT be assigned ",
          "in another file, because manifest$source_md5 leaves blocks.R out"
        ),
        uses(places)
      )
    )
  )
})

test_that("pbn: blocks_list fails each top-level expression of blocks.R that is not an assignment of a name to function(...) or of blocks to list(...), and a name that another file assigns too, with both places", {
  home <- static_project()
  good <- "blocks <- list(\"Table 1\" = writeit::block(function(results) results$table1, \"ci\"))"
  bad <- list(
    library = c("library(stats4)", "`library(stats4)`"),
    options = c(
      "options(contrasts = c(\"contr.sum\", \"contr.poly\"))",
      "`options(contrasts = c(\"contr.sum\", \"cont...`"
    ),
    seed = c("set.seed(1)", "`set.seed(1)`"),
    branch = c("if (TRUE) x <- 1", "`if (TRUE) x <- 1`"),
    bare = c("1 + 1", "`1 + 1`"),
    not_function = c("fmt <- sprintf", "`fmt <- sprintf`"),
    superassign = c(
      "fmt <<- function(x) return(x)",
      "`fmt <<- function(x) return(x)`"
    )
  )
  for (case in names(bad)) {
    static_lines(home, "v01_functions/blocks.R", c(good, bad[[case]][1]))
    expect_identical(
      static_rows(home),
      static_expect(
        "v01_functions/blocks.R",
        paste0(
          "v01_functions/blocks.R:2: the top level of blocks.R holds ",
          bad[[case]][2],
          ". It MUST hold only assignments of a name to function(...) or to ",
          "a constant, and one blocks <- list(...). ",
          constant_text
        )
      ),
      info = case
    )
  }
  static_lines(
    home,
    "v01_functions/blocks.R",
    c(good, "", "double_it <- function(x) return(3 * x)")
  )
  expect_identical(
    static_rows(home),
    static_expect(
      "v01_functions/blocks.R",
      paste0(
        "v01_functions/blocks.R:3: double_it is assigned here and at ",
        "v01_functions/double_it.R:1. A name of blocks.R MUST NOT be ",
        "assigned in another file, because manifest$source_md5 leaves ",
        "blocks.R out"
      )
    )
  )
  static_lines(
    home,
    "v01_functions/blocks.R",
    c(good, "fmt = function(x) return(x)")
  )
  expect_identical(static_rows(home), static_none)
})

# The project `home` with the element `element` of blocks, and the lines
# `formatters` in formatters.R when given.
static_blocks <- function(home, element, formatters = NULL) {
  static_lines(
    home,
    "v01_functions/blocks.R",
    c("blocks <- list(", paste0("  \"Effect\" = ", element), ")")
  )
  if (!is.null(formatters)) {
    static_lines(home, "v01_functions/formatters.R", formatters)
  }
  return(invisible(home))
}

test_that("pbn: blocks_list passes writeit::block() with a string format and literal items, and fails a plain function, a bad format and items that are not literal", {
  home <- static_project()
  good <- c(
    "writeit::block(function(results) results$table1, \"ci\", items = c(\"strobe:17\", \"agrema:6.1\"))",
    "writeit::block(fn = function(results) results$table1, format = \"p\")",
    "writeit::block(function(results) results$table1, \"own\", items = \"strobe:17\")",
    paste0(
      "writeit::block(function(results) results$table1, ",
      "figure = writeit::figure(\"fig_1_a\", function(x) x, formats = c(\"png\")))"
    )
  )
  for (element in good) {
    static_blocks(home, element, "own <- function(x) return(\"own\")")
    expect_identical(static_rows(home), static_none, info = element)
  }
  head <- "v01_functions/blocks.R:1: the element \"Effect\" of blocks"
  not_call <- " is not a call writeit::block(fn, format, items)"
  bad_args <- " is a call writeit::block() with an argument that writeit::block() does not take"
  no_fn <- paste0(
    " has no fn, so it has no value. Only a block with a writeit::external(), ",
    "and with no format, no digits, no writeit::figure() and no ",
    "writeit::table_sheet(), MAY have no fn"
  )
  not_literal <- " has items that are not one literal string \"<id>:<item>\", or c() of one or more of them"
  not_declared <- paste0(
    " has a figure or a table that is not a call writeit::figure(), ",
    "writeit::table_sheet() or writeit::external() of constants, c() of ",
    "constants, function(...) ",
    "and functions whose name starts with draw_, which the blocks file ",
    "assigns before blocks"
  )
  bad <- list(
    plain = c("function(results) results$table1", not_call),
    unqualified = c("block(function(results) 1, \"ci\")", not_call),
    no_fn = c("writeit::block(format = \"ci\")", no_fn),
    extra_argument = c(
      "writeit::block(function(results) 1, \"ci\", scenario = \"null\")",
      bad_args
    ),
    fn_not_function = c(
      "writeit::block(1, \"ci\")",
      " has a fn that is not a function, or the name of a function that the blocks file assigns before blocks"
    ),
    format_variable = c(
      "writeit::block(function(results) 1, my_format)",
      " has a format that is not one string"
    ),
    format_null = c(
      "writeit::block(function(results) 1, NULL)",
      " has no format and no figure. Give it one of them"
    ),
    table_without_format = c(
      "writeit::block(function(results) 1, table = writeit::table_sheet(\"tab_1_x\"))",
      " has a table and no format. A formatter makes the table"
    ),
    figure_name_variable = c(
      "writeit::block(function(results) 1, figure = writeit::figure(nm, function(x) x))",
      not_declared
    ),
    figure_fn_elsewhere = c(
      "writeit::block(function(results) 1, figure = writeit::figure(\"fig_1_a\", double_it))",
      not_declared
    ),
    format_unknown = c(
      "writeit::block(function(results) 1, \"nope\")",
      " has the format nope, which is no house formatter and no function of formatters.R"
    ),
    format_elsewhere = c(
      "writeit::block(function(results) 1, \"double_it\")",
      " has the format double_it, which is no house formatter and no function of formatters.R"
    ),
    items_variable = c(
      "writeit::block(function(results) 1, \"ci\", items = my_tags)",
      not_literal
    ),
    items_null = c(
      "writeit::block(function(results) 1, \"ci\", items = NULL)",
      not_literal
    ),
    items_paste0 = c(
      "writeit::block(function(results) 1, \"ci\", items = paste0(\"strobe:\", 17))",
      not_literal
    ),
    items_call_inside = c(
      "writeit::block(function(results) 1, \"ci\", items = c(\"strobe:1a\", tolower(\"X:1\")))",
      not_literal
    ),
    items_empty = c(
      "writeit::block(function(results) 1, \"ci\", items = c())",
      not_literal
    ),
    items_named = c(
      "writeit::block(function(results) 1, \"ci\", items = c(a = \"strobe:17\"))",
      not_literal
    ),
    items_bad_tag = c(
      "writeit::block(function(results) 1, \"ci\", items = c(\"strobe 17\"))",
      ": items must be \"<id>:<item>\" strings, such as \"guide:1a\", and \"strobe 17\" is not"
    ),
    items_twice = c(
      "writeit::block(function(results) 1, \"ci\", items = c(\"strobe:17\", \"strobe:17\"))",
      ": items must name each item once, and \"strobe:17\" comes more than once"
    )
  )
  unlink(file.path(home, "v01_functions", "formatters.R"))
  for (case in names(bad)) {
    static_blocks(home, bad[[case]][1])
    expect_identical(
      static_rows(home),
      static_expect("v01_functions/blocks.R", paste0(head, bad[[case]][2])),
      info = case
    )
  }
})

test_that("pbn: blocks_list fails a plain function and checks formatters.R on each project, with no rule set (D3)", {
  home <- static_project()
  static_lines(
    home,
    "v01_functions/blocks.R",
    "blocks <- list(\"Effect\" = function(results) results$table1)"
  )
  static_lines(
    home,
    "v01_functions/formatters.R",
    c("options(digits = 3)", "own <- function(x) return(x)")
  )
  static_lines(home, "v01_functions/uses.R", "f <- function() return(own(1))")
  expect_identical(
    static_rows(home),
    static_expect(
      c(
        "v01_functions/blocks.R",
        "v01_functions/formatters.R",
        "v01_functions/uses.R"
      ),
      c(
        not_a_call("v01_functions/blocks.R:1", "Effect"),
        paste0(
          "v01_functions/formatters.R:1: the top level of formatters.R ",
          "holds `options(digits = 3)`. It MUST hold only assignments of a ",
          "name to function(...) or to a constant, because ",
          "manifest$source_md5 leaves it out. ",
          constant_text
        ),
        paste0(
          "v01_functions/uses.R:1: uses own, which ",
          "v01_functions/formatters.R assigns. manifest$source_md5 leaves ",
          "that file out, so the run MUST NOT use it. Move own to another file"
        )
      )
    )
  )
})

test_that("pbn: blocks_list fails a top-level expression of formatters.R that is not a function assignment, and a name of formatters.R that another file assigns", {
  home <- static_project()
  element <- "writeit::block(function(results) results$table1, \"own\")"
  static_blocks(
    home,
    element,
    c("own <- function(x) return(x)", "options(digits = 3)")
  )
  expect_identical(
    static_rows(home),
    static_expect(
      "v01_functions/formatters.R",
      paste0(
        "v01_functions/formatters.R:2: the top level of formatters.R holds ",
        "`options(digits = 3)`. It MUST hold only assignments of a name to ",
        "function(...) or to a constant, because manifest$source_md5 leaves ",
        "it out. ",
        constant_text
      )
    )
  )
  static_blocks(
    home,
    element,
    c("own <- function(x) return(x)", "double_it <- function(x) return(x)")
  )
  expect_identical(
    static_rows(home),
    static_expect(
      "v01_functions/formatters.R",
      paste0(
        "v01_functions/formatters.R:2: double_it is assigned here and at ",
        "v01_functions/double_it.R:1. A name of formatters.R MUST NOT be ",
        "assigned in another file, because manifest$source_md5 leaves ",
        "formatters.R out"
      )
    )
  )
})

test_that("blocks_list passes a variable of an analysis script with the name of a house formatter, and fails it when formatters.R has that name", {
  home <- static_project()
  static_blocks(home, "writeit::block(function(results) results$table1, \"ci\")")
  static_lines(home, "v01_functions/fit.R", "ci <- confint(model)")
  expect_identical(static_rows(home), static_none)
  static_lines(home, "v01_functions/formatters.R", "ci <- function(x) return(\"a\")")
  expect_identical(static_rows(home)$path, "v01_functions/formatters.R")
})

test_that("blocks_list fails a formatters.R that does not parse, and one that assigns a name twice", {
  home <- static_project()
  element <- "writeit::block(function(results) results$table1, \"ci\")"
  own <- "own <- function(x) return(x)"
  static_blocks(home, element, c(own, own))
  expect_identical(
    static_rows(home)$detail,
    paste0(
      "v01_functions/formatters.R:2: own is assigned more than once. ",
      "Assign each name once"
    )
  )
  static_blocks(home, element, c(own, "x <- list(]"))
  expect_identical(
    static_rows(home)$detail,
    paste0(
      "v01_functions/formatters.R:2: R cannot parse this file: 2:11: ",
      "unexpected ']'"
    )
  )
})

test_that("a file that does not parse gives its own line and no path, for a short path and for one of more than 100 characters", {
  short <- withr::local_tempdir()
  long <- file.path(short, strrep("a", 60), strrep("b", 60))
  dir.create(long, recursive = TRUE)
  for (folder in c(short, long)) {
    for (name in c("formatters.R", "blocks.R")) {
      file <- file.path(folder, name)
      writeLines(c("own <- function(x) return(x)", "x <- list(]"), file)
      want <- "R cannot parse this file: 2:11: unexpected ']'"
      shape <- if (name == "blocks.R") blocks_shape else formatters_shape
      expect_identical(shape(file), list(line = 2L, problem = want))
    }
    expect_identical(
      blocks_code(file)$fault,
      paste0(file, ":2: ", want)
    )
  }
  # The end of the file, where R gives the line after the last one.
  writeLines(c("own <- function(x) {", "  return(x)"), file)
  expect_identical(
    formatters_shape(file)$problem,
    "R cannot parse this file: 3:0: unexpected end of input"
  )
})

test_that("pbn: a function of formatters.R that analysis code calls fails blocks_list, and blocks.R may call it", {
  home <- static_project()
  static_blocks(
    home,
    "writeit::block(function(results) data.frame(x = own_round(1)), \"own\")",
    c(
      "own <- function(x) return(as.character(x$x))",
      "own_round <- function(x) return(round(x))"
    )
  )
  expect_identical(static_rows(home), static_none)
  static_lines(
    home,
    "v01_functions/analyses.R",
    c(
      static_analysis_lines(),
      "",
      "rounded <- function(x) return(own_round(x))"
    )
  )
  found <- static_rows(home)
  expect_identical(found$status, "FAIL")
  expect_identical(
    found,
    static_expect(
      "v01_functions/analyses.R",
      paste0(
        "v01_functions/analyses.R:15: uses own_round, which ",
        "v01_functions/formatters.R assigns. manifest$source_md5 leaves ",
        "that file out, so the run MUST NOT use it. Move own_round to ",
        "another file"
      )
    )
  )
})

# The writeit defaults ----------------------------------------------------------

# A project of the writeit layout with the label v001: manuscript/blocks.R
# with one block, and R/analysis.R.
writeit_blocks_project <- function(env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(home, "results", "v001"), recursive = TRUE)
  static_lines(
    home,
    "manuscript/blocks.R",
    c(
      "fmt <- function(x) return(round(x, 1))",
      "blocks <- list(",
      "  effect = writeit::block(function(results) results$estimates, \"ci\", items = c(\"guide:1a\"))",
      ")"
    )
  )
  static_lines(home, "R/analysis.R", "fit <- function(d) return(mean(d$y))")
  return(home)
}

# The findings of the checkit runner for blocks_list with the writeit
# defaults.
writeit_blocks_findings <- function(home) {
  sets <- withr::local_tempdir()
  writeLines(
    c("packages: {stats: 0.0.1}", "blocks_list: fail"),
    file.path(sets, "checkit_2026_01_01.yml")
  )
  writeLines("extends: checkit_2026_01_01", file.path(home, "checkit.yml"))
  rules <- list(
    blocks_list = checkit::rule(
      fn = rule_blocks_list_static,
      pass_detail = "passes",
      fix = "fix it"
    )
  )
  return(checkit::folder_findings(home, rules = rules, sets = sets))
}

test_that("with the writeit defaults, blocks_list passes a blocks file that no other code uses, and fails a use in R/", {
  home <- writeit_blocks_project()
  scope <- checkit::default_scope(home)
  expect_identical(rule_blocks_list_static(home, scope), static_none)
  checkit::expect_rule_green("blocks_list", writeit_blocks_findings(home))
  static_lines(
    home,
    "R/analysis.R",
    "fit <- function(d) return(fmt(mean(d$y)))"
  )
  expect_identical(
    rule_blocks_list_static(home, checkit::default_scope(home)),
    static_expect(
      "R/analysis.R",
      paste0(
        "R/analysis.R:1: uses fmt, which manuscript/blocks.R assigns. ",
        "manifest$source_md5 leaves that file out, so the run MUST NOT use ",
        "it. Move fmt to another file"
      )
    )
  )
  checkit::expect_rule_red("blocks_list", writeit_blocks_findings(home))
})

test_that("blocks_list gives a SKIP without a label, and stops when files is not a scope", {
  found <- rule_blocks_list_static(
    withr::local_tempdir(),
    list(code = character(0))
  )
  expect_identical(found$status, "SKIP")
  expect_identical(
    found,
    data.frame(
      rule = "blocks_list",
      status = "SKIP",
      path = "",
      detail = "no version matches results/*"
    )
  )
  expect_error_full(
    rule_blocks_list_static(withr::local_tempdir(), list()),
    "`files` must be the checkit scope, a list with the element `code`."
  )
})

test_that("a block name in the run script gives one finding, with others of pbn and with others empty", {
  home <- static_project()
  static_lines(
    home,
    "v01_functions/blocks.R",
    c(
      "fmt <- function(x) return(sprintf(\"%.2f\", x))",
      "blocks <- list(\"Table 1\" = writeit::block(function(results) fmt(results$table1$n), \"ci\"))"
    )
  )
  static_lines(home, "v01_run.R", c("source_all()", "x <- fmt(1)"))
  # The scope of pbn: the run script, the functions folder and adhoc/.
  static_lines(home, "adhoc/sketch.R", "y <- 1")
  code <- c(
    "adhoc/sketch.R",
    "v01_run.R",
    file.path(
      "v01_functions",
      list.files(file.path(home, "v01_functions"), pattern = "\\.[rR]$")
    )
  )
  rows <- function(others) {
    return(rule_blocks_list_static(
      home,
      list(code = code),
      versions = "v*_functions",
      version_pattern = "^(v[0-9]{2})_functions$",
      blocks_file = "{version}_functions/blocks.R",
      formatters_file = "{version}_functions/formatters.R",
      script = "{version}_run.R",
      others = others
    ))
  }
  one <- static_expect(
    "v01_run.R",
    paste0(
      "v01_run.R:2: uses fmt, which v01_functions/blocks.R assigns. ",
      "manifest$source_md5 leaves that file out, so the run MUST NOT use ",
      "it. Move fmt to another file"
    )
  )
  expect_identical(rows("{version}_functions/*.R"), one)
  expect_identical(rows(character(0)), one)
  expect_identical(rows(list()), one)
})

# An absent blocks.R ------------------------------------------------------------

test_that("blocks_list fails an absent blocks.R when the values file or a draft is there, and gives a SKIP when neither is", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, "results", "v013"), recursive = TRUE)
  rows <- function() {
    return(rule_blocks_list_static(home, checkit::default_scope(home)))
  }
  absent <- function(by) {
    return(static_expect(
      "manuscript/blocks.R",
      paste("manuscript/blocks.R is absent, and it is needed by", by)
    ))
  }
  expect_identical(
    rows(),
    data.frame(
      rule = "blocks_list",
      status = "SKIP",
      path = "manuscript/blocks.R",
      detail = "there is no file manuscript/blocks.R"
    )
  )
  write_blocks(
    list(effect = data.frame(est = 1)),
    file.path(home, "results/v013/blocks.qs2"),
    fake_stamp()
  )
  expect_identical(rows(), absent("results/v013/blocks.qs2"))
  dir.create(file.path(home, "manuscript/built/v013_m01"), recursive = TRUE)
  expect_identical(
    rows(),
    absent("results/v013/blocks.qs2 and manuscript/built/v013_m01")
  )
  # An assignment of blocks in another file still fails.
  static_lines(home, "R/more.R", "blocks <- list()")
  expect_identical(rows()$path, c("manuscript/blocks.R", "R/more.R"))
  # Without a results folder, the draft still needs the file.
  unlink(file.path(home, "results"), recursive = TRUE)
  expect_identical(rows(), absent("manuscript/built/v013_m01"))
  static_lines(
    home,
    "manuscript/blocks.R",
    "blocks <- list(a = writeit::block(function(r) r$a, \"ci\"))"
  )
  expect_identical(rows()$status, "SKIP")
  expect_identical(rows()$detail, "no version matches results/*")
})

test_that("blocks_list fails an absent blocks.R of the newest version with a values file, also when a newer results folder is empty", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, "results/v013"), recursive = TRUE)
  dir.create(file.path(home, "results/v014"))
  write_blocks(
    list(effect = data.frame(est = 1)),
    file.path(home, "results/v013/blocks.qs2"),
    fake_stamp()
  )
  expect_identical(
    rule_blocks_list_static(home, checkit::default_scope(home)),
    static_expect(
      "manuscript/blocks.R",
      paste(
        "manuscript/blocks.R is absent, and it is needed by",
        "results/v013/blocks.qs2"
      )
    )
  )
})

test_that("blocks_list checks the blocks.R of the newest label and that of the draft when blocks_file holds {version}", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, "results/v014"), recursive = TRUE)
  dir.create(file.path(home, "manuscript/built/v013_m01"), recursive = TRUE)
  static_lines(home, "code/v013/blocks.R", "blocks <- list()")
  static_lines(
    home,
    "code/v014/blocks.R",
    "blocks <- list(a = writeit::block(function(r) r$a, \"ci\"))"
  )
  expect_identical(
    rule_blocks_list_static(
      home,
      checkit::default_scope(home),
      blocks_file = "code/{version}/blocks.R",
      others = "code/{version}/*.R"
    ),
    static_expect(
      "code/v013/blocks.R",
      "code/v013/blocks.R:1: blocks is an empty list"
    )
  )
})

test_that("blocks_list passes a block whose function blocks.R assigns, and fails one whose function another file assigns", {
  home <- writeit_blocks_project()
  own <- "get_effect <- function(results) return(results$estimates)"
  blocks <- "blocks <- list(effect = writeit::block(get_effect, \"ci\"))"
  static_lines(home, "manuscript/blocks.R", c(own, blocks))
  scope <- checkit::default_scope(home)
  expect_identical(rule_blocks_list_static(home, scope), static_none)
  static_lines(home, "manuscript/blocks.R", blocks)
  static_lines(home, "R/analysis.R", own)
  expect_identical(
    rule_blocks_list_static(home, scope),
    static_expect(
      "manuscript/blocks.R",
      paste0(
        "manuscript/blocks.R:1: the element \"effect\" of blocks has a fn ",
        "that is not a function, or the name of a function that the blocks ",
        "file assigns before blocks"
      )
    )
  )
  # A definition that comes only after blocks fails too.
  static_lines(home, "R/analysis.R", "fit <- function(d) return(d)")
  static_lines(home, "manuscript/blocks.R", c(blocks, own))
  found <- rule_blocks_list_static(home, scope)
  expect_identical(found$status, "FAIL")
  expect_match(found$detail, "file assigns before blocks", fixed = TRUE)
})
