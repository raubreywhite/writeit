# The rules built_layout, built_outputs_current, built_reads_own_version and
# draft_names. The cases of the tests of pbn 2026.12.20 keep their inputs
# and call the rules with the parity values of pbn: the label is vNN of
# vNN_run.R, the draft folder is manuscript/built/vNN, and the output folder
# is vNN_results/real/output. The details are the raw details of the rule
# function, without the fix that the runner adds. The other cases use the
# defaults of writeit.

# A project folder with the run script v01_run.R and the draft folder
# manuscript/built/v01/ of the layout of pbn.
local_pbn_project <- function(env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  write_lines(home, "v01_run.R", "x <- 1")
  dir.create(file.path(home, "manuscript", "built", "v01"), recursive = TRUE)
  return(home)
}

# Writes the lines `lines` to the file `rel` of `home`, with its folders.
write_lines <- function(home, rel, lines) {
  file <- file.path(home, rel)
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  writeLines(lines, file)
  return(invisible(file))
}

# The parity values of pbn, as the parameters of the three rules.
pbn_selection <- list(
  versions = "v*_run.R",
  version_pattern = "^(v[0-9]{2})_run\\.R$",
  analysis_pattern = "^(v[0-9]{2})$"
)
pbn_outputs <- "{analysis}_results/real/output"
pbn_reads <- c(
  "pbn::read_results" = "version",
  "pbn::txt" = "version",
  "pbn::read_blocks" = "version"
)

# The findings of the rule function `fn` in `home` with the arguments `...`,
# with the scope of checkit and the row names 1, 2, ...
rule_rows <- function(fn, home, ...) {
  out <- fn(home, checkit::default_scope(home), ...)
  rownames(out) <- NULL
  return(out)
}

# The findings of the rule `rule` with the status FAIL, on the paths `path`,
# with the details `detail`.
fail_rows <- function(rule, path, detail) {
  return(data.frame(
    rule = rep(rule, length(path)),
    status = rep("FAIL", length(path)),
    path = path,
    detail = detail
  ))
}

# No finding of the rule `rule`: the rule passes.
no_rows <- function(rule) {
  return(fail_rows(rule, character(0), character(0)))
}

# The one PASS row of the rule `rule` with the detail `detail`: a draft
# rule with a draft and no finding gives its own PASS row (F9 of plan 2d).
pass_rows <- function(rule, detail) {
  return(data.frame(rule = rule, status = "PASS", path = "", detail = detail))
}

# The PASS details of the three draft rules on the projects below, each in
# full.
pass_reads_v01 <- paste0(
  "each call of pbn::read_results and pbn::txt and pbn::read_blocks in the ",
  "newest draft folder manuscript/built/v01 reads the analysis version of ",
  "the draft"
)
pass_outputs_v01 <- paste0(
  "each file of v01_results/real/output has a copy with the same md5 in the ",
  "newest draft folder manuscript/built/v01, and no other file there has an ",
  "output name"
)
pass_layout_v01 <- paste0(
  "the top of the newest draft folder manuscript/built/v01 holds only the ",
  ".docx files, the output copies of writeit::render_built() and the folder resources"
)

# The one SKIP row of the rule `rule` with the defaults of writeit, when no
# entry manuscript/built/* matches the default version_pattern.
skip_rows <- function(rule) {
  return(data.frame(
    rule = rule,
    status = "SKIP",
    path = "",
    detail = paste0(
      "there is no draft, because no entry manuscript/built/* matches ",
      "^(v[0-9]{3}_m[0-9]{2})$"
    )
  ))
}

# The one SKIP row of the rule `rule` when the label has no draft folder
# `draft`.
no_folder_rows <- function(rule, draft) {
  return(data.frame(
    rule = rule,
    status = "SKIP",
    path = "",
    detail = paste0("there is no draft, because there is no folder ", draft)
  ))
}

# The findings of checkit::folder_findings() in `home` for one rule `name`
# whose function `fn` is fn(path, files). The set of the test is in a
# temporary folder outside `home`.
checkit_findings <- function(home, name, fn) {
  sets <- withr::local_tempdir()
  writeLines(
    c("packages: {stats: 0.0.1}", paste0(name, ": fail")),
    file.path(sets, "checkit_2026_01_01.yml")
  )
  writeLines("extends: checkit_2026_01_01", file.path(home, "checkit.yml"))
  rules <- list(checkit::rule(fn = fn, pass_detail = "passes", fix = "fix it"))
  names(rules) <- name
  return(checkit::folder_findings(home, rules = rules, sets = sets))
}

# The rule `fn` as a function fn(path, files) with the arguments `...`.
with_args <- function(fn, ...) {
  args <- list(...)
  return(function(path, files) {
    return(do.call(fn, c(list(path, files), args)))
  })
}

# Functions with the arguments of the read functions of pbn, so that
# built_reads_own_version matches pbn calls by position whether or not pbn
# is installed.
pbn_like <- function(pkg, fn) {
  if (!identical(pkg, "pbn")) {
    return(NULL)
  }
  fake <- list(
    read_results = function(
      version,
      scenario = "real",
      sim = NULL,
      home = "."
    ) {
      return(NULL)
    },
    txt = function(name, row = 1, col = NULL, version = NULL, home = NULL) {
      return(NULL)
    },
    read_blocks = function(version, home = ".") return(NULL)
  )
  return(fake[[fn]])
}

reads_detail <- function(f, own, calls) {
  return(paste0(
    f,
    ": a manuscript in manuscript/built/",
    own,
    "/ reads only the version \"",
    own,
    "\", and these calls do not: ",
    calls
  ))
}

# built_reads_own_version: the cases of pbn ------------------------------

test_that("built_reads_own_version fails each read_results() call in manuscript/built/vNN/ that does not name vNN", {
  local_mocked_bindings(call_target = pbn_like)
  home <- local_pbn_project()
  write_lines(
    home,
    "manuscript/built/v01/numbers.R",
    c(
      "a <- read_results(\"v01\")",
      "b <- pbn::read_results(\"v02\")",
      "v <- \"v01\"",
      "c <- pbn::read_results(version = v)",
      "d <- read_results(scenario = \"real\")"
    )
  )
  write_lines(
    home,
    "manuscript/built/v01/text.qmd",
    c(
      "```{r}",
      "r <- pbn::read_results(\"v01\")",
      "```",
      "",
      "The count is `r nrow(pbn::read_results(\"v03\")$table1)`."
    )
  )
  args <- c(pbn_selection, list(calls = pbn_reads))
  expect_identical(
    do.call(rule_rows, c(list(rule_built_reads_own_version, home), args)),
    fail_rows(
      "built_reads_own_version",
      c("manuscript/built/v01/numbers.R", "manuscript/built/v01/text.qmd"),
      c(
        reads_detail(
          "manuscript/built/v01/numbers.R",
          "v01",
          paste0(
            "pbn::read_results(\"v02\"); pbn::read_results(version = v); ",
            "read_results(scenario = \"real\")"
          )
        ),
        reads_detail(
          "manuscript/built/v01/text.qmd",
          "v01",
          "pbn::read_results(\"v03\")"
        )
      )
    )
  )
  checkit::expect_rule_red(
    "built_reads_own_version",
    checkit_findings(
      home,
      "built_reads_own_version",
      do.call(with_args, c(list(rule_built_reads_own_version), args))
    )
  )
})

test_that("built_reads_own_version passes the calls of the own version, a file without a call, and a file outside a folder vNN/", {
  local_mocked_bindings(call_target = pbn_like)
  home <- local_pbn_project()
  write_lines(
    home,
    "manuscript/built/v01/numbers.R",
    c(
      "a <- read_results(\"v01\")",
      "b <- pbn::read_results(\"v01\", scenario = \"real\")",
      "c <- pbn::read_results(version = \"v01\")"
    )
  )
  write_lines(
    home,
    "manuscript/built/v01/text.Rmd",
    c("```{r}", "x <- 1", "```", "", "`r pbn::read_results(\"v01\")$n`")
  )
  write_lines(home, "manuscript/built/notes.R", "r <- read_results(\"v02\")")
  write_lines(home, "manuscript/built/draft/a.R", "r <- read_results(\"v02\")")
  args <- c(pbn_selection, list(calls = pbn_reads))
  expect_identical(
    do.call(rule_rows, c(list(rule_built_reads_own_version, home), args)),
    pass_rows("built_reads_own_version", pass_reads_v01)
  )
  checkit::expect_rule_green(
    "built_reads_own_version",
    checkit_findings(
      home,
      "built_reads_own_version",
      do.call(with_args, c(list(rule_built_reads_own_version), args))
    )
  )
})

test_that("a pbn::txt() call in manuscript/built/v02/ with another version fails built_reads_own_version only with pbn::txt in calls, and only when v02 is the newest label", {
  local_mocked_bindings(call_target = pbn_like)
  home <- local_pbn_project()
  write_lines(
    home,
    "manuscript/built/v02/text.qmd",
    c(
      "```{r}",
      "a <- pbn::txt(\"Effect\", version = \"v02\")",
      "```",
      "",
      "The effect is `r pbn::txt(\"x\", version = \"v01\")`, `r txt(\"y\", 2, NULL, \"v02\")`."
    )
  )
  # The input of pbn: the newest label is v01 of v01_run.R, so the rule
  # does not read manuscript/built/v02/ (D4).
  expect_identical(
    do.call(
      rule_rows,
      c(
        list(rule_built_reads_own_version, home),
        pbn_selection,
        list(calls = pbn_reads[1])
      )
    ),
    pass_rows(
      "built_reads_own_version",
      paste0(
        "each call of pbn::read_results in the newest draft folder ",
        "manuscript/built/v01 reads the analysis version of the draft"
      )
    )
  )
  expect_identical(
    do.call(
      rule_rows,
      c(
        list(rule_built_reads_own_version, home),
        pbn_selection,
        list(calls = pbn_reads)
      )
    ),
    pass_rows("built_reads_own_version", pass_reads_v01)
  )
  write_lines(home, "v02_run.R", "x <- 1")
  expect_identical(
    do.call(
      rule_rows,
      c(
        list(rule_built_reads_own_version, home),
        pbn_selection,
        list(calls = pbn_reads[1])
      )
    ),
    pass_rows(
      "built_reads_own_version",
      paste0(
        "each call of pbn::read_results in the newest draft folder ",
        "manuscript/built/v02 reads the analysis version of the draft"
      )
    )
  )
  expect_identical(
    do.call(
      rule_rows,
      c(
        list(rule_built_reads_own_version, home),
        pbn_selection,
        list(calls = pbn_reads)
      )
    ),
    fail_rows(
      "built_reads_own_version",
      "manuscript/built/v02/text.qmd",
      reads_detail(
        "manuscript/built/v02/text.qmd",
        "v02",
        "pbn::txt(\"x\", version = \"v01\")"
      )
    )
  )
})

test_that("built_reads_own_version reads the draft folder of the newest label only: manuscript/built/v09/ of a project with v03_run.R gives a SKIP", {
  local_mocked_bindings(call_target = pbn_like)
  home <- local_pbn_project()
  write_lines(home, "v03_run.R", "x <- 1")
  write_lines(home, "manuscript/manual/v02_AB.docx", "")
  write_lines(home, "manuscript/manual/v07_AB.docx", "")
  write_lines(
    home,
    "manuscript/built/v09/numbers.R",
    "r <- read_results(\"v01\")"
  )
  expect_identical(
    do.call(
      rule_rows,
      c(
        list(rule_built_reads_own_version, home),
        pbn_selection,
        list(calls = pbn_reads)
      )
    ),
    no_folder_rows("built_reads_own_version", "manuscript/built/v03")
  )
})

# The project of resources_project() of pbn, for the rules that read it:
# the real output and its copies, manuscript.docx at the top, and the
# sources in resources/.
local_resources_project <- function(env = parent.frame()) {
  home <- local_pbn_project(env)
  out <- "v01_results/real/output"
  built <- "manuscript/built/v01"
  res <- file.path(built, "resources")
  write_lines(home, file.path(out, "fig_1_flow_external.txt"), "flow")
  write_lines(home, file.path(out, "tab_1_cohort_external.txt"), "cohort")
  copy_outputs(out, built, home = home)
  write_lines(home, file.path(built, "manuscript.docx"), "")
  write_lines(
    home,
    file.path(res, "_setup.R"),
    "res <- pbn::read_results(\"v01\")"
  )
  write_lines(
    home,
    file.path(res, "manuscript.qmd"),
    c(
      "---",
      "title: A paper",
      "---",
      "",
      "```{r}",
      "source(\"_setup.R\")",
      "```",
      "",
      "Figure 1 shows the flow, and Table 1 the cohort."
    )
  )
  write_lines(
    home,
    file.path(res, "manuscript.md"),
    c("# A paper", "", "Figure 1 shows the flow, and Table 1 the cohort.")
  )
  write_lines(home, file.path(res, "references.bib"), "")
  write_lines(home, file.path(res, "reference.docx"), "")
  return(home)
}

test_that("a project with its sources in resources/ passes built_reads_own_version, built_outputs_current and built_layout", {
  local_mocked_bindings(call_target = pbn_like)
  home <- local_resources_project()
  expect_identical(
    do.call(
      rule_rows,
      c(
        list(rule_built_reads_own_version, home),
        pbn_selection,
        list(calls = pbn_reads)
      )
    ),
    pass_rows("built_reads_own_version", pass_reads_v01)
  )
  expect_identical(
    do.call(
      rule_rows,
      c(
        list(rule_built_outputs_current, home),
        pbn_selection,
        list(outputs = pbn_outputs)
      )
    ),
    pass_rows("built_outputs_current", pass_outputs_v01)
  )
  expect_identical(
    do.call(
      rule_rows,
      c(
        list(rule_built_layout, home),
        pbn_selection[1:2]
      )
    ),
    pass_rows("built_layout", pass_layout_v01)
  )
})

test_that("in resources/, a read_results() of another version fails built_reads_own_version", {
  local_mocked_bindings(call_target = pbn_like)
  home <- local_resources_project()
  setup <- "manuscript/built/v01/resources/_setup.R"
  write_lines(
    home,
    setup,
    c("res <- pbn::read_results(\"v00\")", "x <- \"/home/a/x.csv\"")
  )
  write_lines(
    home,
    "manuscript/built/v01/resources/manuscript.md",
    c("# A paper", "", "Figure 1, Figure 2 and Table 1.")
  )
  expect_identical(
    do.call(
      rule_rows,
      c(
        list(rule_built_reads_own_version, home),
        pbn_selection,
        list(calls = pbn_reads)
      )
    ),
    fail_rows(
      "built_reads_own_version",
      setup,
      reads_detail(setup, "v01", "pbn::read_results(\"v00\")")
    )
  )
})

# built_reads_own_version: the defaults of writeit -------------------------

# A project of the layout of writeit: results/v001/ and the draft folder
# manuscript/built/v001_m01/.
local_writeit_project <- function(env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(home, "results", "v001", "output"), recursive = TRUE)
  dir.create(
    file.path(home, "manuscript", "built", "v001_m01"),
    recursive = TRUE
  )
  return(home)
}

reads_rows <- function(home) {
  return(rule_rows(rule_built_reads_own_version, home))
}

test_that("built_reads_own_version passes writeit::txt() and writeit::read_blocks() calls whose path holds v001 as a path part, and fails the others", {
  home <- local_writeit_project()
  f <- "manuscript/built/v001_m01/manuscript.qmd"
  write_lines(
    home,
    f,
    c(
      "```{r}",
      "b <- writeit::read_blocks(\"results/v001/blocks.qs2\")",
      "n <- writeit::txt(\"n\", 1, NULL, \"results/v001/blocks.qs2\", \"blocks.R\")",
      "v <- read_blocks(path = \"v001\")",
      "```"
    )
  )
  expect_identical(
    reads_rows(home),
    pass_rows(
      "built_reads_own_version",
      paste0(
        "each call of writeit::txt and writeit::read_blocks in the newest ",
        "draft folder manuscript/built/v001_m01 reads the analysis version of ",
        "the draft"
      )
    )
  )
  checkit::expect_rule_green(
    "built_reads_own_version",
    checkit_findings(
      home,
      "built_reads_own_version",
      rule_built_reads_own_version
    )
  )
  write_lines(
    home,
    f,
    c(
      "```{r}",
      "b <- writeit::read_blocks(\"results/v000/blocks.qs2\")",
      "p <- \"results/v001/blocks.qs2\"",
      "n <- writeit::txt(\"n\", path = p, blocks_file = \"blocks.R\")",
      "```",
      "",
      "The count is `r writeit::txt(\"n\", blocks_file = \"blocks.R\")`."
    )
  )
  expect_identical(
    reads_rows(home),
    fail_rows(
      "built_reads_own_version",
      f,
      paste0(
        f,
        ": a manuscript in manuscript/built/v001_m01/ reads only the version ",
        "\"v001\", and these calls do not: ",
        "writeit::txt(\"n\", path = p, blocks_file = \"blocks.R\"); ",
        "writeit::txt(\"n\", blocks_file = \"blocks.R\"); ",
        "writeit::read_blocks(\"results/v000/blocks.qs2\")"
      )
    )
  )
  checkit::expect_rule_red(
    "built_reads_own_version",
    checkit_findings(
      home,
      "built_reads_own_version",
      rule_built_reads_own_version
    )
  )
})

test_that("built_reads_own_version needs v001 as a whole path part: a path with v0012 fails", {
  home <- local_writeit_project()
  f <- "manuscript/built/v001_m01/numbers.R"
  write_lines(
    home,
    f,
    "b <- writeit::read_blocks(\"results/v0012/blocks.qs2\")"
  )
  expect_identical(
    reads_rows(home),
    fail_rows(
      "built_reads_own_version",
      f,
      paste0(
        f,
        ": a manuscript in manuscript/built/v001_m01/ reads only the version ",
        "\"v001\", and these calls do not: ",
        "writeit::read_blocks(\"results/v0012/blocks.qs2\")"
      )
    )
  )
})

test_that("built_reads_own_version fails a file that R cannot parse, skips an output copy, and gives SKIP without a label", {
  home <- local_writeit_project()
  f <- "manuscript/built/v001_m01/numbers.R"
  write_lines(home, f, "x <- (")
  write_lines(
    home,
    "manuscript/built/v001_m01/nonum_code.R",
    "writeit::read_blocks(\"results/v000/blocks.qs2\")"
  )
  expect_identical(
    reads_rows(home),
    fail_rows("built_reads_own_version", f, paste0(f, ": R cannot parse it"))
  )
  unlink(file.path(home, "manuscript", "built"), recursive = TRUE)
  expect_identical(reads_rows(home), skip_rows("built_reads_own_version"))
})

test_that("built_layout, built_outputs_current and built_reads_own_version give one SKIP row without manuscript/built/ and when manuscript/built/ holds only a folder that version_pattern does not match", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, "results", "v001", "output"), recursive = TRUE)
  expect_identical(
    rule_rows(rule_built_layout, home),
    skip_rows("built_layout")
  )
  expect_identical(
    rule_rows(rule_built_outputs_current, home),
    skip_rows("built_outputs_current")
  )
  expect_identical(
    rule_rows(rule_built_reads_own_version, home),
    skip_rows("built_reads_own_version")
  )
  write_lines(home, "manuscript/built/draft/manuscript.qmd", "# Draft")
  expect_identical(
    rule_rows(rule_built_layout, home),
    skip_rows("built_layout")
  )
  expect_identical(
    rule_rows(rule_built_outputs_current, home),
    skip_rows("built_outputs_current")
  )
  expect_identical(
    rule_rows(rule_built_reads_own_version, home),
    skip_rows("built_reads_own_version")
  )
})

test_that("built_reads_own_version matches a call by name only when its package is not installed, and stops on a bad calls or a label that analysis_pattern does not match", {
  home <- local_writeit_project()
  f <- "manuscript/built/v001_m01/numbers.R"
  write_lines(
    home,
    f,
    c("a <- nopkgxyz::get(\"v001\")", "b <- nopkgxyz::get(where = \"v001\")")
  )
  expect_identical(
    rule_rows(
      rule_built_reads_own_version,
      home,
      calls = c("nopkgxyz::get" = "where")
    ),
    fail_rows(
      "built_reads_own_version",
      f,
      paste0(
        f,
        ": a manuscript in manuscript/built/v001_m01/ reads only the version ",
        "\"v001\", and these calls do not: nopkgxyz::get(\"v001\")"
      )
    )
  )
  expect_error_full(
    rule_rows(rule_built_reads_own_version, home, calls = "path"),
    paste0(
      "`calls` must be a named character vector, such as ",
      "c(\"writeit::txt\" = \"path\"): each name a function, as pkg::fn, ",
      "and each value the name of its argument that holds the version."
    )
  )
  expect_error_full(
    rule_rows(rule_built_reads_own_version, home, analysis_pattern = "^(x)$"),
    "The label \"v001_m01\" does not match `analysis_pattern` ^(x)$."
  )
  expect_error_full(
    rule_built_reads_own_version(home, list()),
    "`files` must be the checkit scope, a list with the element `entries`."
  )
})

# built_outputs_current: the cases of pbn --------------------------------

out_1201 <- "v01_results/real/output"
built_1201 <- "manuscript/built/v01"

# The real output of v01: two external items and one nonum_ file.
write_outputs_1201 <- function(home) {
  write_lines(home, file.path(out_1201, "fig_1_flow_external.txt"), "flow")
  write_lines(home, file.path(out_1201, "tab_1_cohort_external.txt"), "cohort")
  write_lines(home, file.path(out_1201, "nonum_n.png"), "png")
  return(invisible(home))
}

outputs_rows_1201 <- function(home) {
  return(do.call(
    rule_rows,
    c(
      list(rule_built_outputs_current, home),
      pbn_selection,
      list(outputs = pbn_outputs)
    )
  ))
}

outputs_findings_1201 <- function(home) {
  fn <- do.call(
    with_args,
    c(
      list(rule_built_outputs_current),
      pbn_selection,
      list(outputs = pbn_outputs)
    )
  )
  return(checkit_findings(home, "built_outputs_current", fn))
}

fail_1201 <- function(f, detail) {
  return(fail_rows("built_outputs_current", f, paste0(f, detail)))
}

# The FAIL row of the draft manuscript/built/v01 without an output folder.
absent_1201 <- fail_1201(
  out_1201,
  ": the output folder is absent, and the draft manuscript/built/v01 needs it"
)

test_that("built_outputs_current passes a current copy, and fails a draft without the output folder", {
  home <- local_pbn_project()
  expect_identical(outputs_rows_1201(home), absent_1201)
  write_outputs_1201(home)
  copy_outputs(out_1201, built_1201, home = home)
  expect_identical(
    outputs_rows_1201(home),
    pass_rows("built_outputs_current", pass_outputs_v01)
  )
  checkit::expect_rule_green(
    "built_outputs_current",
    outputs_findings_1201(home)
  )
})

test_that("built_outputs_current fails a missing copy, also without the built folder", {
  home <- local_pbn_project()
  write_outputs_1201(home)
  copy_outputs(out_1201, built_1201, home = home)
  unlink(file.path(home, built_1201, "nonum_n.png"))
  f <- file.path(built_1201, "nonum_n.png")
  expect_identical(
    outputs_rows_1201(home),
    fail_1201(f, paste0(": there is no copy of ", out_1201, "/nonum_n.png"))
  )
  checkit::expect_rule_red("built_outputs_current", outputs_findings_1201(home))
  unlink(file.path(home, built_1201), recursive = TRUE)
  expect_identical(
    outputs_rows_1201(home),
    data.frame(
      rule = c(
        "built_outputs_current",
        "built_outputs_current",
        "built_outputs_current"
      ),
      status = c("FAIL", "FAIL", "FAIL"),
      path = c(
        "manuscript/built/v01/fig_1_flow_external.txt",
        "manuscript/built/v01/nonum_n.png",
        "manuscript/built/v01/tab_1_cohort_external.txt"
      ),
      detail = c(
        paste0(
          "manuscript/built/v01/fig_1_flow_external.txt: there is no copy of ",
          "v01_results/real/output/fig_1_flow_external.txt"
        ),
        paste0(
          "manuscript/built/v01/nonum_n.png: there is no copy of ",
          "v01_results/real/output/nonum_n.png"
        ),
        paste0(
          "manuscript/built/v01/tab_1_cohort_external.txt: there is no copy ",
          "of v01_results/real/output/tab_1_cohort_external.txt"
        )
      )
    )
  )
})

test_that("built_outputs_current fails a copy that differs by one byte", {
  home <- local_pbn_project()
  write_outputs_1201(home)
  copy_outputs(out_1201, built_1201, home = home)
  f <- file.path(built_1201, "fig_1_flow_external.txt")
  bytes <- readBin(file.path(home, f), "raw", 100)
  bytes[1] <- as.raw(bitwXor(as.integer(bytes[1]), 1L))
  writeBin(bytes, file.path(home, f))
  expect_identical(
    outputs_rows_1201(home),
    fail_1201(
      f,
      paste0(": the copy differs from ", out_1201, "/fig_1_flow_external.txt")
    )
  )
})

test_that("built_outputs_current fails a stale figure in the built folder, and passes a file without an output name", {
  home <- local_pbn_project()
  write_outputs_1201(home)
  copy_outputs(out_1201, built_1201, home = home)
  write_lines(home, file.path(built_1201, "notes.txt"), "notes")
  expect_identical(
    outputs_rows_1201(home),
    pass_rows("built_outputs_current", pass_outputs_v01)
  )
  write_lines(home, file.path(built_1201, "fig_2_gone.png"), "old")
  f <- file.path(built_1201, "fig_2_gone.png")
  expect_identical(
    outputs_rows_1201(home),
    fail_1201(f, paste0(": an output name that is not in ", out_1201, "/"))
  )
})

test_that("built_outputs_current fails a stale figure when there is no real output folder", {
  home <- local_pbn_project()
  write_lines(home, file.path(built_1201, "fig_1_old.png"), "old")
  f <- file.path(built_1201, "fig_1_old.png")
  expect_identical(
    outputs_rows_1201(home),
    rbind(
      absent_1201,
      fail_1201(f, paste0(": an output name that is not in ", out_1201, "/"))
    )
  )
})

# The three cases of pbn on the run script v01_run.R: the run-script part
# of the rule stays in pbn (D9, resolution 10), so writeit gives no finding
# on these inputs.
test_that("built_outputs_current reads no run script: a run script without copy_outputs(), with it before make_outputs(), or without make_outputs() gives no finding", {
  home <- local_pbn_project()
  dir.create(file.path(home, out_1201), recursive = TRUE)
  run <- file.path(home, "v01_run.R")
  scripts <- list(
    "pbn::make_outputs()",
    c("pbn::make_outputs()", "pbn::copy_outputs(\"v02\")"),
    c("pbn::copy_outputs(\"v01\")", "pbn::make_outputs()"),
    "pbn::copy_outputs(\"v01\")"
  )
  for (lines in scripts) {
    writeLines(lines, run)
    expect_identical(
      outputs_rows_1201(home),
      pass_rows("built_outputs_current", pass_outputs_v01)
    )
  }
})

test_that("the copies of copy_outputs() make built_outputs_current pass, and built_reads_own_version skips an output name", {
  local_mocked_bindings(call_target = pbn_like)
  home <- local_pbn_project()
  write_outputs_1201(home)
  write_lines(home, file.path(out_1201, "nonum_notes.md"), "Figure 3 shows it.")
  write_lines(
    home,
    file.path(out_1201, "nonum_code.R"),
    c(
      "r <- pbn::read_results(\"v02\", scenario = \"known\")",
      "pbn::read_blocks(\"v01\")"
    )
  )
  write_lines(
    home,
    file.path(built_1201, "manuscript.qmd"),
    c("```{r}", "r <- pbn::read_results(\"v01\")", "```")
  )
  write_lines(
    home,
    file.path(built_1201, "manuscript.md"),
    "Figure 1 shows the flow. Table 1 shows the cohort."
  )
  missing <- c(
    "fig_1_flow_external.txt",
    "nonum_code.R",
    "nonum_n.png",
    "nonum_notes.md",
    "tab_1_cohort_external.txt"
  )
  expect_identical(
    outputs_rows_1201(home),
    fail_1201(
      file.path(built_1201, missing),
      paste0(": there is no copy of ", out_1201, "/", missing)
    )
  )
  copy_outputs(out_1201, built_1201, home = home)
  expect_identical(
    outputs_rows_1201(home),
    pass_rows("built_outputs_current", pass_outputs_v01)
  )
  expect_identical(
    do.call(
      rule_rows,
      c(
        list(rule_built_reads_own_version, home),
        pbn_selection,
        list(calls = pbn_reads)
      )
    ),
    pass_rows("built_reads_own_version", pass_reads_v01)
  )
})

test_that("an output name nonum_long.R in manuscript/built/vNN/ without an output folder fails built_outputs_current", {
  home <- local_pbn_project()
  long <- paste0("x", 1:1001, " <- 1")
  write_lines(home, file.path(built_1201, "nonum_long.R"), long)
  f <- file.path(built_1201, "nonum_long.R")
  expect_identical(
    outputs_rows_1201(home),
    rbind(
      absent_1201,
      fail_1201(f, paste0(": an output name that is not in ", out_1201, "/"))
    )
  )
})

# built_outputs_current: the defaults of writeit ---------------------------

test_that("built_outputs_current checks the copies of results/v001/output in manuscript/built/v001_m01", {
  home <- local_writeit_project()
  write_lines(home, "results/v001/output/fig_1_flow.png", "flow")
  copy_outputs("results/v001/output", "manuscript/built/v001_m01", home = home)
  expect_identical(
    rule_rows(rule_built_outputs_current, home),
    pass_rows(
      "built_outputs_current",
      paste0(
        "each file of results/v001/output has a copy with the same md5 in ",
        "the newest draft folder manuscript/built/v001_m01, and no other ",
        "file there has an output name"
      )
    )
  )
  checkit::expect_rule_green(
    "built_outputs_current",
    checkit_findings(home, "built_outputs_current", rule_built_outputs_current)
  )
  write_lines(home, "results/v001/output/fig_1_flow.png", "flow 2")
  f <- "manuscript/built/v001_m01/fig_1_flow.png"
  expect_identical(
    rule_rows(rule_built_outputs_current, home),
    fail_rows(
      "built_outputs_current",
      f,
      paste0(f, ": the copy differs from results/v001/output/fig_1_flow.png")
    )
  )
  checkit::expect_rule_red(
    "built_outputs_current",
    checkit_findings(home, "built_outputs_current", rule_built_outputs_current)
  )
})

# built_layout: the cases of pbn ------------------------------------------

layout_rows_1202 <- function(home) {
  return(do.call(
    rule_rows,
    c(
      list(rule_built_layout, home),
      pbn_selection[1:2]
    )
  ))
}

test_that("built_layout fails each file at the top of the newest built folder that is not a .docx, an output copy or resources/", {
  home <- local_resources_project()
  built <- "manuscript/built/v01"
  write_lines(home, file.path(built, "manuscript.qmd"), "# Paper")
  write_lines(home, file.path(built, "reference.docx"), "")
  write_lines(home, file.path(built, "notes/a.txt"), "x")
  bad <- file.path(built, c("manuscript.qmd", "notes", "reference.docx"))
  expect_identical(
    layout_rows_1202(home),
    fail_rows(
      "built_layout",
      bad,
      paste0(
        bad,
        ": the top of manuscript/built/v01/ holds only the .docx files, the ",
        "output copies of writeit::render_built() and the folder resources/"
      )
    )
  )
  fn <- function(path, files) {
    return(do.call(
      rule_built_layout,
      c(list(path, files), pbn_selection[1:2])
    ))
  }
  checkit::expect_rule_red(
    "built_layout",
    checkit_findings(home, "built_layout", fn)
  )
})

test_that("built_layout passes the .docx files, the output copies, resources/ and a Word lock file, and reads the newest run version only", {
  home <- local_resources_project()
  built <- "manuscript/built/v01"
  write_lines(home, file.path(built, "supplement.docx"), "")
  write_lines(home, file.path(built, "~$nuscript.docx"), "")
  # v00 is not a run version, so built_layout does not read its folder.
  write_lines(home, "manuscript/built/v00/x.qmd", "# Old")
  expect_identical(
    layout_rows_1202(home),
    pass_rows("built_layout", pass_layout_v01)
  )
  unlink(file.path(home, "manuscript", "built"), recursive = TRUE)
  expect_identical(
    layout_rows_1202(home),
    no_folder_rows("built_layout", "manuscript/built/v01")
  )
})

# built_layout: the defaults of writeit ------------------------------------

test_that("built_layout passes the frozen manifest of freeze_built() in manuscript/built/v001_m01, and fails a .qmd there with the text of writeit", {
  home <- local_writeit_project()
  built <- "manuscript/built/v001_m01"
  write_lines(home, file.path(built, "v001_m01.docx"), "")
  write_lines(home, file.path(built, "fig_1_flow.png"), "")
  write_lines(home, file.path(built, "resources/manuscript.qmd"), "# Paper")
  write_lines(home, file.path(built, "built.frozen.md5"), "")
  expect_identical(
    rule_rows(rule_built_layout, home),
    pass_rows(
      "built_layout",
      paste0(
        "the top of the newest draft folder manuscript/built/v001_m01 holds ",
        "only the .docx files, the output copies of writeit::render_built() and the ",
        "folder resources"
      )
    )
  )
  checkit::expect_rule_green(
    "built_layout",
    checkit_findings(home, "built_layout", rule_built_layout)
  )
  write_lines(home, file.path(built, "manuscript.qmd"), "# Paper")
  f <- file.path(built, "manuscript.qmd")
  expect_identical(
    rule_rows(rule_built_layout, home),
    fail_rows(
      "built_layout",
      f,
      paste0(
        f,
        ": the top of manuscript/built/v001_m01/ holds only the .docx files, ",
        "the output copies of writeit::render_built() and the folder resources/"
      )
    )
  )
  checkit::expect_rule_red(
    "built_layout",
    checkit_findings(home, "built_layout", rule_built_layout)
  )
})

# draft_names --------------------------------------------------------------

draft_words <- "v, three digits, _m and two digits, such as v001_m01"
manual_words <- paste(
  "v, three digits, _m, two digits, _, two to four capital letters, an",
  "optional digit, an optional _si and .docx, such as v001_m01_AB.docx or",
  "v001_m01_AB_si.docx"
)

test_that("draft_names passes draft folders vNNN_mNN and Word files vNNN_mNN_<INITIALS>[_si].docx, a lock file and a file that is not .docx", {
  home <- local_writeit_project()
  dir.create(file.path(home, "manuscript", "built", "v001_m02"))
  write_lines(home, "manuscript/built/notes.txt", "x")
  for (f in c(
    "v001_m01_AB.docx",
    "v001_m01_ABCD2_si.docx",
    "~$01_m01_AB.docx",
    "notes.txt"
  )) {
    write_lines(home, file.path("manuscript/manual", f), "")
  }
  expect_identical(rule_rows(rule_draft_names, home), no_rows("draft_names"))
  checkit::expect_rule_green(
    "draft_names",
    checkit_findings(home, "draft_names", rule_draft_names)
  )
})

test_that("draft_names fails each draft folder and each Word file of manuscript/manual whose name does not match, with the pattern in words", {
  home <- local_writeit_project()
  for (d in c("v01", "v001_m1", "v001_m01_old")) {
    dir.create(file.path(home, "manuscript", "built", d))
  }
  for (f in c("v001_m01_ab.docx", "v001_m01_AB_final.docx", "v01_AB.DOCX")) {
    write_lines(home, file.path("manuscript/manual", f), "")
  }
  folders <- file.path("manuscript/built", c("v001_m01_old", "v001_m1", "v01"))
  docx <- file.path(
    "manuscript/manual",
    c("v001_m01_AB_final.docx", "v001_m01_ab.docx", "v01_AB.DOCX")
  )
  expect_identical(
    rule_rows(rule_draft_names, home),
    fail_rows(
      "draft_names",
      c(folders, docx),
      c(
        paste0(
          folders,
          ": the name of a draft folder in manuscript/built/ is ",
          draft_words
        ),
        paste0(
          docx,
          ": the name of a Word file in manuscript/manual/ is ",
          manual_words
        )
      )
    )
  )
  checkit::expect_rule_red(
    "draft_names",
    checkit_findings(home, "draft_names", rule_draft_names)
  )
})

test_that("draft_names names a pattern that is not a default as the regular expression", {
  home <- local_writeit_project()
  expect_identical(
    rule_rows(rule_draft_names, home, draft_pattern = "^d[0-9]$"),
    fail_rows(
      "draft_names",
      "manuscript/built/v001_m01",
      paste0(
        "manuscript/built/v001_m01: the name of a draft folder in ",
        "manuscript/built/ is a match of the regular expression ^d[0-9]$"
      )
    )
  )
})

# The PASS rows of the three draft rules (F9 of plan 2d) ------------------

test_that("with a draft and no finding, built_layout, built_outputs_current and built_reads_own_version each give one PASS row that names manuscript/built/v001_m01, also through checkit", {
  home <- local_writeit_project()
  write_lines(home, "results/v001/output/fig_1_flow.png", "flow")
  copy_outputs("results/v001/output", "manuscript/built/v001_m01", home = home)
  want <- list(
    built_layout = pass_rows(
      "built_layout",
      paste0(
        "the top of the newest draft folder manuscript/built/v001_m01 holds ",
        "only the .docx files, the output copies of writeit::render_built() and the ",
        "folder resources"
      )
    ),
    built_outputs_current = pass_rows(
      "built_outputs_current",
      paste0(
        "each file of results/v001/output has a copy with the same md5 in ",
        "the newest draft folder manuscript/built/v001_m01, and no other ",
        "file there has an output name"
      )
    ),
    built_reads_own_version = pass_rows(
      "built_reads_own_version",
      paste0(
        "each call of writeit::txt and writeit::read_blocks in the newest ",
        "draft folder manuscript/built/v001_m01 reads the analysis version of ",
        "the draft"
      )
    )
  )
  fns <- list(
    built_layout = rule_built_layout,
    built_outputs_current = rule_built_outputs_current,
    built_reads_own_version = rule_built_reads_own_version
  )
  for (rule in names(fns)) {
    expect_identical(rule_rows(fns[[rule]], home), want[[rule]])
    # The runner keeps the PASS row of the rule, with no fix and in place
    # of its own pass_detail "passes".
    expect_identical(checkit_findings(home, rule, fns[[rule]]), want[[rule]])
  }
})

# An absent folder ---------------------------------------------------------------

test_that("built_outputs_current fails a draft whose folder results/v013/output is absent", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, "manuscript/built/v013_m01"), recursive = TRUE)
  want <- fail_rows(
    "built_outputs_current",
    "results/v013/output",
    paste(
      "results/v013/output: the output folder is absent, and the draft",
      "manuscript/built/v013_m01 needs it"
    )
  )
  expect_identical(rule_rows(rule_built_outputs_current, home), want)
  dir.create(file.path(home, "results/v013/output"), recursive = TRUE)
  expect_identical(
    rule_rows(rule_built_outputs_current, home)$status,
    "PASS"
  )
})

test_that("built_layout, built_outputs_current and built_reads_own_version give a SKIP when the label has no draft folder", {
  home <- local_writeit_project()
  fns <- list(
    built_layout = rule_built_layout,
    built_outputs_current = rule_built_outputs_current,
    built_reads_own_version = rule_built_reads_own_version
  )
  for (rule in names(fns)) {
    expect_identical(
      rule_rows(fns[[rule]], home, draft = "manuscript/draft/{version}"),
      no_folder_rows(rule, "manuscript/draft/v001_m01")
    )
  }
})

test_that("draft_names gives a SKIP without a draft folder and a Word file, and checks a Word file alone", {
  home <- withr::local_tempdir()
  skip <- data.frame(
    rule = "draft_names",
    status = "SKIP",
    path = "",
    detail = paste(
      "there is no draft, because there is no folder in manuscript/built/",
      "and no .docx file in manuscript/manual/"
    )
  )
  expect_identical(rule_rows(rule_draft_names, home), skip)
  dir.create(file.path(home, "manuscript/built"), recursive = TRUE)
  write_lines(home, "manuscript/manual/notes.txt", "x")
  expect_identical(rule_rows(rule_draft_names, home), skip)
  write_lines(home, "manuscript/manual/v001_m01_AB.docx", "")
  expect_identical(rule_rows(rule_draft_names, home), no_rows("draft_names"))
})

test_that("built_outputs_current passes a lock file of Excel in the output folder", {
  home <- withr::local_tempdir()
  write_lines(home, "results/v001/output/tables.xlsx", "t")
  write_lines(home, "results/v001/output/~$tables.xlsx", "lock")
  write_lines(home, "manuscript/built/v001_m01/tables.xlsx", "t")
  found <- rule_built_outputs_current(home, list())
  expect_identical(found$status, "PASS")
})
