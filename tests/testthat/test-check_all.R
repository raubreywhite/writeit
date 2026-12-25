# check_all() and check_manuscript() on a small project with the rule set
# writeit_2026_12_22, and the rule set files themselves.

# A project with writeit.yml on the writeit defaults, the draft
# manuscript/built/v001_m01 and a file notes.txt at its top, which fails
# built_layout. manuscript/draft/v001_m01 holds a file stray.txt.
local_check_project <- function(env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  writeLines("extends: writeit_2026_12_22", file.path(home, "writeit.yml"))
  for (d in c("built", "draft")) {
    dir.create(file.path(home, "manuscript", d, "v001_m01"), recursive = TRUE)
  }
  writeLines(
    "x",
    file.path(home, "manuscript", "built", "v001_m01", "notes.txt")
  )
  writeLines(
    "x",
    file.path(home, "manuscript", "draft", "v001_m01", "stray.txt")
  )
  return(home)
}

# The findings and the printed lines of `fn` on `home`. checkit quits R
# after a FAIL in a session that is not interactive; here it does not.
run_check <- function(fn, home, env = parent.frame()) {
  testthat::local_mocked_bindings(
    quit_r = function(status) return(invisible(NULL)),
    .package = "checkit",
    .env = env
  )
  found <- NULL
  out <- utils::capture.output(found <- fn(home))
  return(list(found = found, out = out))
}

general_names <- c(
  "rule_set_pinned",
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

test_that("check_all runs the H rules, then the M rules, then the general rules, each once", {
  home <- local_check_project()
  run <- run_check(check_all, home)
  found <- run$found
  expect_identical(names(checkit::general_rules()), general_names)
  expect_identical(
    unique(found$rule),
    c(
      names(writeit_rules("H")),
      names(writeit_rules("M")),
      general_names
    )
  )
  values <- rle(found$rule)$values
  expect_identical(anyDuplicated(values), 0L)
  # The draft has no results file, no blocks.R, no output folder and no
  # manuscript file.
  expect_identical(
    found$rule[found$status == "FAIL"],
    c(
      "results_contract",
      "results_current",
      "blocks_list",
      "built_layout",
      "built_outputs_current",
      "draft_current",
      "display_numbering",
      "display_numbering",
      "methods_no_results",
      "limitations_heading"
    )
  )
  expect_identical(
    found$detail[found$rule == "built_layout"],
    paste0(
      "manuscript/built/v001_m01/notes.txt: the top of ",
      "manuscript/built/v001_m01/ holds only the .docx files, the output ",
      "copies of writeit::render_built() and the folder resources/. Fix: move it to ",
      "the folder resources of the draft, where writeit::render_built() ",
      "renders the .qmd files."
    )
  )
  # The details of the two other draft rules name the draft.
  expect_identical(
    found$detail[found$rule == "built_outputs_current"],
    paste0(
      "results/v001/output: the output folder is absent, and the draft ",
      "manuscript/built/v001_m01 needs it. Fix: render the draft again ",
      "with writeit::render_built(), which copies the output files, in a new ",
      "folder when the draft is frozen."
    )
  )
  expect_identical(
    found$detail[found$rule == "built_reads_own_version"],
    paste0(
      "manuscript/built/v001_m01 has no record of writeit::render_built() that ",
      "names its values"
    )
  )
  expect_identical(
    grep("\\{version\\}|\\{analysis\\}", c(found$detail, run$out)),
    integer(0)
  )
  expect_identical(
    run$out[1],
    "Rules: writeit_2026_12_22, 0 overrides, 0 allowed paths (writeit.yml)"
  )
  expect_identical(
    run$out[length(run$out)],
    "18 PASS, 0 WARN, 10 FAIL, 16 SKIP, 0 OFF"
  )
})

test_that("check_manuscript runs no H rule", {
  home <- local_check_project()
  found <- run_check(check_manuscript, home)$found
  expect_identical(
    unique(found$rule),
    c(names(writeit_rules("M")), general_names)
  )
  expect_identical(
    intersect(found$rule, names(writeit_rules("H"))),
    character(0)
  )
})

test_that("check_all calls checkit::check_folder once, with the rules, the sets and the messages of writeit", {
  home <- local_check_project()
  calls <- list()
  testthat::local_mocked_bindings(
    check_folder = function(...) {
      calls[[length(calls) + 1]] <<- list(...)
      return(invisible(data.frame()))
    },
    .package = "checkit"
  )
  check_all(home)
  expect_identical(length(calls), 1L)
  args <- calls[[1]]
  expect_identical(args[[1]], home)
  expect_identical(args[[2]], "writeit.yml")
  expect_identical(
    names(args$rules),
    c(names(writeit_rules()), general_names)
  )
  expect_identical(args$sets, system.file("rules", package = "writeit"))
  expect_identical(
    args$set_pattern,
    "^writeit_([0-9]{4})_([0-9]{2})_([0-9]{2})$"
  )
  expect_identical(
    args$messages,
    list(
      program = "writeit",
      version = as.character(utils::packageVersion("writeit")),
      check_function = "writeit::check_all()",
      help = "?writeit::check_all",
      starter_line = "extends: writeit_2026_12_22"
    )
  )
  check_manuscript(home)
  expect_identical(length(calls), 2L)
  expect_identical(
    names(calls[[2]]$rules),
    c(names(writeit_rules("M")), general_names)
  )
})

test_that("writeit.yml that overrides draft changes the folder that built_layout reads", {
  home <- local_check_project()
  writeLines(
    c(
      "extends: writeit_2026_12_22",
      "rules:",
      "  built_layout:",
      "    draft: manuscript/draft/{version}"
    ),
    file.path(home, "writeit.yml")
  )
  found <- run_check(check_all, home)$found
  expect_identical(
    found$detail[found$rule == "built_layout"],
    paste0(
      "manuscript/draft/v001_m01/stray.txt: the top of ",
      "manuscript/draft/v001_m01/ holds only the .docx files, the output ",
      "copies of writeit::render_built() and the folder resources/. Fix: move it to ",
      "the folder resources of the draft, where writeit::render_built() ",
      "renders the .qmd files."
    )
  )
})

test_that("the rule set writeit_2026_12_22 names each rule of writeit and each rule of checkit, with the levels of D11", {
  set <- yaml::read_yaml(
    system.file("rules", "writeit_2026_12_22.yml", package = "writeit")
  )
  expect_identical(
    names(set),
    c("packages", general_names, names(writeit_rules()))
  )
  expect_identical(names(set$packages), c("checkit", "writeit"))
  # The set needs no version that is not released yet.
  for (p in names(set$packages)) {
    expect_true(
      package_version(set$packages[[p]]) <= utils::packageVersion(p),
      info = p
    )
  }
  level <- vapply(
    set[-1],
    function(e) return(if (is.list(e)) e$level else e),
    character(1)
  )
  expect_identical(
    level,
    c(
      rule_set_pinned = "fail",
      lower_case_names = "fail",
      frozen_versions_unchanged = "fail",
      changelog_with_code = "warn",
      gitexclude_not_tracked = "fail",
      loc_per_file = "fail",
      cyclomatic_complexity = "fail",
      comment_share = "warn",
      no_environment_variables = "fail",
      no_local_assign = "fail",
      no_escape_hatches = "warn",
      no_absolute_paths = "fail",
      results_contract = "fail",
      results_current = "fail",
      blocks_list = "fail",
      check_blocks = "fail",
      built_layout = "fail",
      built_outputs_current = "fail",
      draft_current = "fail",
      drawings_current = "fail",
      image_paths = "fail",
      word_pages = "fail",
      word_pages_font = "warn",
      real_values_used = "fail",
      draft_is_real = "warn",
      built_reads_own_version = "fail",
      draft_names = "fail",
      display_numbering = "fail",
      display_names = "fail",
      guidelines_valid = "fail",
      guidelines_covered = "warn",
      methods_no_results = "fail",
      limitations_heading = "fail",
      document_sections = "fail",
      no_plot_title = "fail",
      no_plot_subtitle = "fail",
      no_plot_caption = "fail",
      no_em_dash = "fail",
      no_list_lines = "fail",
      no_internal_names = "fail",
      cross_references_found = "fail",
      pointers_kept = "fail",
      display_text_length = "warn"
    )
  )
  locked <- names(set)[vapply(
    set,
    function(e) return(is.list(e) && isTRUE(e$locked)),
    logical(1)
  )]
  expect_identical(locked, c("gitexclude_not_tracked", "results_contract"))
})

test_that("the rule set holds the 12 checkit rules as checkit_2026_12_22 has them, with an except and the Word files of draft_names", {
  ours <- yaml::read_yaml(
    system.file("rules", "writeit_2026_12_22.yml", package = "writeit")
  )
  theirs <- yaml::read_yaml(
    system.file("rules", "checkit_2026_12_22.yml", package = "checkit")
  )
  theirs$loc_per_file$except <- "manuscript/blocks.R"
  theirs$lower_case_names <- c(
    list(level = "fail"),
    ours$draft_names[c("manual", "manual_pattern")]
  )
  expect_identical(ours[general_names], theirs[general_names])
})

test_that("the rule set holds each parameter of each rule of writeit, with the default of the rule function, so that writeit.yml can set it", {
  set <- yaml::read_yaml(
    system.file("rules", "writeit_2026_12_22.yml", package = "writeit")
  )
  rules <- writeit_rules()
  for (name in names(rules)) {
    fn <- rules[[name]]$fn
    if (identical(names(formals(fn)), c("path", "files", "..."))) {
      fn <- environment(fn)$fn
    }
    want <- as.list(formals(fn))[-(1:2)]
    have <- if (is.list(set[[name]])) {
      set[[name]][setdiff(names(set[[name]]), c("level", "locked"))]
    } else {
      list()
    }
    expect_setequal(as.character(names(have)), as.character(names(want)))
    for (p in names(want)) {
      expect_identical(
        yaml_value(have[[p]]),
        eval(want[[p]], environment(rule_check_blocks)),
        info = paste(name, p)
      )
    }
  }
  # The parameters of a project that has its blocks and no results file.
  has <- names(rules)[vapply(
    names(rules),
    function(n) return(is.list(set[[n]]) && "blocks_only" %in% names(set[[n]])),
    logical(1)
  )]
  expect_identical(
    has,
    c(
      "results_contract",
      "results_current",
      "check_blocks",
      "methods_no_results"
    )
  )
})

test_that("the rule set needs the version of writeit that last changed it, and the version of checkit that DESCRIPTION needs", {
  set <- "writeit_2026_12_22"
  pin <- yaml::read_yaml(
    system.file("rules", paste0(set, ".yml"), package = "writeit")
  )$packages
  needs <- utils::packageDescription("writeit")$Imports
  expect_match(needs, paste0("checkit (>= ", pin$checkit, ")"), fixed = TRUE)
  # Each section of NEWS.md that names the set changes it. The newest is first.
  news <- readLines(system.file("NEWS.md", package = "writeit"))
  heading <- grep("^# writeit ", news)
  first <- min(grep(set, news, fixed = TRUE))
  release <- sub("^# writeit ", "", news[max(heading[heading < first])])
  expect_identical(pin$writeit, release)
  # DESCRIPTION has the version of the newest section.
  expect_identical(
    as.character(utils::packageVersion("writeit")),
    sub("^# writeit ", "", news[heading[1]])
  )
})

test_that("there is one rule set", {
  expect_identical(
    list.files(system.file("rules", package = "writeit")),
    "writeit_2026_12_22.yml"
  )
})

test_that("each of the four text rules gives one SKIP row on a draft with no .md file", {
  found <- run_check(check_all, local_check_project())$found
  text <- c(
    "no_em_dash",
    "no_list_lines",
    "no_internal_names",
    "cross_references_found"
  )
  rows <- found[found$rule %in% text, ]
  rownames(rows) <- NULL
  expect_identical(
    rows,
    data.frame(
      rule = text,
      status = "SKIP",
      path = "",
      detail = paste(
        "there is no .md file of the newest draft, so there is no",
        c(rep("text to check", 3), "cross-reference to check")
      )
    )
  )
})

test_that("an empty project gives a SKIP for each rule of writeit that checks a file", {
  # The three rules that look for forbidden code keep PASS, and so do the two rules without a
  # list in writeit.yml.
  forbidden <- c(
    "display_names",
    "document_sections",
    "no_plot_title",
    "no_plot_subtitle",
    "no_plot_caption"
  )
  home <- withr::local_tempdir()
  writeLines("extends: writeit_2026_12_22", file.path(home, "writeit.yml"))
  found <- run_check(check_all, home)$found
  found <- found[found$rule %in% names(writeit_rules()), ]
  want <- names(writeit_rules())
  expect_identical(found$rule, want)
  expect_identical(found$status, ifelse(want %in% forbidden, "PASS", "SKIP"))
})

test_that("blocks_only: true in writeit.yml exempts an absent results file through check_all(), and the code of the blocks still counts", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, "manuscript"))
  blocks_file <- file.path(home, "manuscript", "blocks.R")
  lines <- "blocks <- list(a = writeit::block(function(results) results$d, \"ci\"))"
  writeLines(lines, blocks_file)
  results <- file.path(home, "results", "v001", "results.qs2")
  write_test_results(results, list(d = data.frame(est = 1, lo = 0, hi = 2)))
  write_lines(home, "run.R", "run_all()")
  make_blocks(
    results,
    blocks_file,
    file.path(dirname(results), "blocks.qs2"),
    home = home
  )
  unlink(results)
  write_lines(
    home,
    "manuscript/built/v001_m01/resources/paper.md",
    c("# Methods", "", "We counted.")
  )
  write_lines(home, "manuscript/built/v001_m01/resources/paper.qmd", "x")
  rules <- c(
    "results_contract",
    "results_current",
    "check_blocks",
    "methods_no_results"
  )
  status <- function(value) {
    writeLines(
      c(
        "extends: writeit_2026_12_22",
        "rules:",
        paste0("  ", rules, ": {blocks_only: ", value, "}")
      ),
      file.path(home, "writeit.yml")
    )
    found <- run_check(check_all, home)$found
    found <- found[found$rule %in% rules, ]
    expect_identical(found$rule, rules)
    return(stats::setNames(found$status, found$rule))
  }
  expect_identical(
    status("false"),
    stats::setNames(rep("FAIL", 4), rules)
  )
  expect_identical(
    status("true"),
    stats::setNames(c("SKIP", "SKIP", "PASS", "PASS"), rules)
  )
  writeLines(
    sub("results$d", "100 * results$d", lines, fixed = TRUE),
    blocks_file
  )
  expect_identical(
    status("true"),
    stats::setNames(c("SKIP", "SKIP", "FAIL", "FAIL"), rules)
  )
})
