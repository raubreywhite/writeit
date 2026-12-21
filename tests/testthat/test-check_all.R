# check_all() and check_manuscript() on a small project with the rule set
# writeit_2026_12_03, and the rule set files themselves.

# A project with writeit.yml on the writeit defaults, the draft
# manuscript/built/v001_m01 and a file notes.txt at its top, which fails
# built_layout. manuscript/draft/v001_m01 holds a file stray.txt.
local_check_project <- function(env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  writeLines("extends: writeit_2026_12_03", file.path(home, "writeit.yml"))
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

# The rules of writeit_rules() that the set writeit_2026_12_04 adds. The
# set writeit_2026_12_03 does not hold them, so they do not run under it.
new_rules <- c(
  "no_em_dash",
  "no_list_lines",
  "no_internal_names",
  "cross_references_found"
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
      setdiff(names(writeit_rules("M")), new_rules),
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
      "manuscript/built/v001_m01/ holds only the .docx files, the copies of ",
      "writeit::copy_outputs() and the folder resources/. Fix: move it to ",
      "the folder resources of the draft, where writeit::render_built() ",
      "renders the .qmd files."
    )
  )
  # The details of the two other draft rules name the draft.
  expect_identical(
    found$detail[found$rule == "built_outputs_current"],
    paste0(
      "results/v001/output: the output folder is absent, and the draft ",
      "manuscript/built/v001_m01 needs it. Fix: copy the output files into ",
      "the draft again with writeit::copy_outputs()."
    )
  )
  expect_identical(
    found$detail[found$rule == "built_reads_own_version"],
    paste0(
      "each call of writeit::txt and writeit::read_blocks in the newest ",
      "draft folder manuscript/built/v001_m01 reads the analysis version of ",
      "the draft"
    )
  )
  expect_identical(
    grep("\\{version\\}|\\{analysis\\}", c(found$detail, run$out)),
    integer(0)
  )
  expect_identical(
    run$out[1],
    "Rules: writeit_2026_12_03, 0 overrides, 0 allowed paths (writeit.yml)"
  )
  expect_identical(
    run$out[length(run$out)],
    "17 PASS, 0 WARN, 9 FAIL, 3 SKIP, 0 OFF"
  )
})

test_that("check_manuscript runs no H rule", {
  home <- local_check_project()
  found <- run_check(check_manuscript, home)$found
  expect_identical(
    unique(found$rule),
    c(setdiff(names(writeit_rules("M")), new_rules), general_names)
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
      starter_line = "extends: writeit_2026_12_04"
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
      "extends: writeit_2026_12_03",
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
      "manuscript/draft/v001_m01/ holds only the .docx files, the copies of ",
      "writeit::copy_outputs() and the folder resources/. Fix: move it to ",
      "the folder resources of the draft, where writeit::render_built() ",
      "renders the .qmd files."
    )
  )
})

test_that("the rule set writeit_2026_12_03 names each rule of writeit but the text rules, and each rule of checkit, with the levels of D11", {
  set <- yaml::read_yaml(
    system.file("rules", "writeit_2026_12_03.yml", package = "writeit")
  )
  expect_identical(
    names(set),
    c("packages", general_names, setdiff(names(writeit_rules()), new_rules))
  )
  expect_identical(
    set$packages,
    list(checkit = "2026.12.4", writeit = "2026.12.4")
  )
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
      built_reads_own_version = "fail",
      draft_names = "fail",
      display_numbering = "fail",
      guidelines_valid = "fail",
      guidelines_covered = "warn",
      methods_no_results = "fail",
      limitations_heading = "fail",
      no_plot_title = "fail",
      no_plot_subtitle = "fail",
      no_plot_caption = "fail"
    )
  )
  locked <- names(set)[vapply(
    set,
    function(e) return(is.list(e) && isTRUE(e$locked)),
    logical(1)
  )]
  expect_identical(locked, c("gitexclude_not_tracked", "results_contract"))
})

test_that("the rule set holds the 12 checkit rules as checkit_2026_12_03 has them", {
  ours <- yaml::read_yaml(
    system.file("rules", "writeit_2026_12_03.yml", package = "writeit")
  )
  theirs <- yaml::read_yaml(
    system.file("rules", "checkit_2026_12_03.yml", package = "checkit")
  )
  expect_identical(ours[general_names], theirs[general_names])
})

test_that("the rule set writeit_2026_12_04 is writeit_2026_12_03 with the four new rules at level fail", {
  old <- yaml::read_yaml(
    system.file("rules", "writeit_2026_12_03.yml", package = "writeit")
  )
  set <- yaml::read_yaml(
    system.file("rules", "writeit_2026_12_04.yml", package = "writeit")
  )
  expect_identical(
    names(set),
    c("packages", general_names, names(writeit_rules()))
  )
  expect_identical(
    set$packages,
    list(checkit = "2026.12.5", writeit = "2026.12.7")
  )
  expect_identical(set[names(old)[-1]], old[-1])
  expect_identical(
    vapply(set[new_rules], function(e) return(e$level), character(1)),
    c(
      no_em_dash = "fail",
      no_list_lines = "fail",
      no_internal_names = "fail",
      cross_references_found = "fail"
    )
  )
})

test_that("under writeit_2026_12_04, each of the four new rules gives one SKIP row on a draft with no .md file", {
  home <- local_check_project()
  writeLines("extends: writeit_2026_12_04", file.path(home, "writeit.yml"))
  run <- run_check(check_all, home)
  found <- run$found
  expect_identical(
    unique(found$rule),
    c(names(writeit_rules("H")), names(writeit_rules("M")), general_names)
  )
  rows <- found[found$rule %in% new_rules, ]
  rownames(rows) <- NULL
  expect_identical(
    rows,
    data.frame(
      rule = new_rules,
      status = "SKIP",
      path = "",
      detail = paste(
        "there is no .md file of the newest draft, so there is no",
        c(rep("text to check", 3), "cross-reference to check")
      )
    )
  )
  expect_identical(
    run$out[1],
    "Rules: writeit_2026_12_04, 0 overrides, 0 allowed paths (writeit.yml)"
  )
  expect_identical(
    run$out[length(run$out)],
    "17 PASS, 0 WARN, 9 FAIL, 7 SKIP, 0 OFF"
  )
})

test_that("under each rule set, an empty project gives a SKIP for each rule of writeit that checks a file", {
  # The three rules that look for forbidden code keep PASS.
  forbidden <- c("no_plot_title", "no_plot_subtitle", "no_plot_caption")
  for (set in c("writeit_2026_12_03", "writeit_2026_12_04")) {
    home <- withr::local_tempdir()
    writeLines(paste0("extends: ", set), file.path(home, "writeit.yml"))
    found <- run_check(check_all, home)$found
    found <- found[found$rule %in% names(writeit_rules()), ]
    want <- names(writeit_rules())
    if (set == "writeit_2026_12_03") {
      want <- setdiff(want, new_rules)
    }
    expect_identical(found$rule, want, info = set)
    expect_identical(
      found$status,
      ifelse(want %in% forbidden, "PASS", "SKIP"),
      info = set
    )
  }
})
