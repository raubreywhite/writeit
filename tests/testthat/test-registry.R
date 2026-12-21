# writeit_rules(): the registry of the rules of writeit, by stage.

h_rules <- c(
  "results_contract",
  "results_current",
  "blocks_list",
  "check_blocks"
)
m_rules <- c(
  "built_layout",
  "built_outputs_current",
  "built_reads_own_version",
  "draft_names",
  "display_numbering",
  "guidelines_valid",
  "guidelines_covered",
  "methods_no_results",
  "limitations_heading",
  "no_plot_title",
  "no_plot_subtitle",
  "no_plot_caption",
  "no_em_dash",
  "no_list_lines",
  "no_internal_names",
  "cross_references_found"
)

# The entries of the rule set writeit_2026_12_04, as YAML reads them.
checkit_set_entries <- function() {
  return(yaml::read_yaml(
    system.file("rules", "writeit_2026_12_04.yml", package = "writeit")
  ))
}

test_that("writeit_rules gives the 4 H rules, then the 16 M rules", {
  expect_identical(names(writeit_rules()), c(h_rules, m_rules))
  expect_identical(names(writeit_rules("H")), h_rules)
  expect_identical(names(writeit_rules("M")), m_rules)
  expect_identical(names(writeit_rules(c("M", "H"))), c(h_rules, m_rules))
})

test_that("writeit_rules stops on an unknown stage, with the full message", {
  expect_error_full(
    writeit_rules("G"),
    "stage MUST be one or more of \"H\" and \"M\". Got: \"G\"."
  )
  expect_error_full(
    writeit_rules(c("H", NA)),
    "stage MUST be one or more of \"H\" and \"M\". Got: c(\"H\", NA)."
  )
  expect_error_full(
    writeit_rules(character(0)),
    "stage MUST be one or more of \"H\" and \"M\". Got: character(0)."
  )
})

test_that("each entry is a checkit rule whose function is the rule function", {
  rules <- writeit_rules()
  for (name in names(rules)) {
    expect_s3_class(rules[[name]], "checkit_rule")
  }
  fns <- list(
    results_contract = rule_results_contract,
    results_current = rule_results_current_files,
    blocks_list = rule_blocks_list_static,
    check_blocks = rule_check_blocks,
    built_layout = rule_built_layout,
    built_outputs_current = rule_built_outputs_current,
    built_reads_own_version = rule_built_reads_own_version,
    draft_names = rule_draft_names,
    display_numbering = rule_display_numbering,
    guidelines_valid = rule_guidelines_valid,
    guidelines_covered = rule_guidelines_covered,
    methods_no_results = rule_methods_no_results,
    limitations_heading = rule_limitations_heading,
    no_plot_title = rule_no_plot_title,
    no_plot_subtitle = rule_no_plot_subtitle,
    no_plot_caption = rule_no_plot_caption,
    no_em_dash = rule_no_em_dash,
    no_list_lines = rule_no_list_lines,
    no_internal_names = rule_no_internal_names,
    cross_references_found = rule_cross_references_found
  )
  expect_identical(names(fns), names(rules))
  # Twelve rules take a YAML map, an empty sequence or a boolean word, and
  # their function holds the rule function.
  from_yaml <- c(
    "results_contract",
    "results_current",
    "built_reads_own_version",
    "display_numbering",
    "guidelines_valid",
    "guidelines_covered",
    "methods_no_results",
    "limitations_heading",
    "no_em_dash",
    "no_list_lines",
    "no_internal_names",
    "cross_references_found"
  )
  for (name in names(rules)) {
    fn <- rules[[name]]$fn
    if (name %in% from_yaml) {
      fn <- environment(fn)$fn
    }
    expect_identical(body(fn), body(fns[[name]]))
    expect_identical(names(formals(fn)), names(formals(fns[[name]])))
  }
  expect_identical(
    vapply(rules, function(r) return(is.null(r$locked_reason)), logical(1)),
    stats::setNames(names(rules) != "results_contract", names(rules))
  )
  expect_identical(
    rules$results_contract$locked_reason,
    "A results file that fails its checks MUST NOT give numbers to the paper."
  )
})

test_that("a rule with the argument messages gets the messages of writeit_rules", {
  own <- writeit_messages()
  own$writer <- "other::save()"
  rules <- writeit_rules("H", messages = own)
  expect_identical(
    formals(environment(rules$results_contract$fn)$fn)$messages,
    own
  )
  expect_identical(
    rules$results_contract$fix,
    "delete the file if it is there, and write it with other::save()"
  )
  expect_identical(
    rules$results_current$fix,
    "run the analysis again, and write the results with other::save()"
  )
})

test_that("each fix and each pass detail of the default rule set is in full", {
  rules <- writeit_rules()
  set <- checkit_set_entries()
  pass <- vapply(
    names(rules),
    function(n) {
      p <- rules[[n]]$pass_detail
      return(if (is.function(p)) p(set[[n]]) else p)
    },
    character(1)
  )
  fixes <- vapply(rules, function(r) return(r$fix), character(1))
  expect_identical(
    pass,
    c(
      results_contract = "each results file results/{version}/results.qs2 of the newest label, the newest blocks file and the newest draft passes the checks of the results file",
      results_current = "each md5 value of the manifest of results/{version}/results.qs2 of the newest label, the newest blocks file and the newest draft matches its file",
      blocks_list = "manuscript/blocks.R assigns blocks, a list of blocks, and no other code uses a name of that file",
      check_blocks = "the names of results/{version}/blocks.qs2 of the newest label that has it are the names of the blocks of manuscript/blocks.R, in order",
      built_layout = "the top of the newest draft folder manuscript/built/{version} holds only the .docx files, the copies of writeit::copy_outputs() and the folder resources",
      built_outputs_current = "each file of results/{analysis}/output has a copy with the same md5 in the newest draft folder manuscript/built/{version}, and no other file there has an output name",
      built_reads_own_version = "each call of writeit::txt and writeit::read_blocks in the newest draft folder manuscript/built/{version} reads the analysis version of the draft",
      draft_names = "each folder of manuscript/built and each .docx file of manuscript/manual has a name that matches its pattern",
      display_numbering = "every output name and sheet name has a number or nonum_, and the manuscript cites each series in the order 1, 2, 3",
      guidelines_valid = "each guidelines/*.yml follows the checklist schema",
      guidelines_covered = "each result item of guidelines/*.yml has a block, and each item of a block is in guidelines/*.yml",
      methods_no_results = "the Methods section of the manuscript holds no formatted value of a block",
      limitations_heading = "the Discussion section of each manuscript file has a heading that holds the word \"limitation\"",
      no_plot_title = "no .R file gives a figure a title",
      no_plot_subtitle = "no .R file gives a figure a subtitle",
      no_plot_caption = "no .R file gives a figure a caption",
      no_em_dash = "no line of the .md files of the newest draft holds an em dash",
      no_list_lines = "no line of the main text of the .md files of the newest draft is a list line, outside the sections of lists_under",
      no_internal_names = "no line of the .md files of the newest draft, outside the reference section, holds an internal name",
      cross_references_found = "each pointer of the .md files of the newest draft names an item with a caption or a heading"
    )
  )
  expect_identical(
    fixes,
    c(
      results_contract = "delete the file if it is there, and write it with writeit::write_results()",
      results_current = "run the analysis again, and write the results with writeit::write_results()",
      blocks_list = "keep the list blocks and the functions of the blocks in the blocks file only, and use none of its names in another file",
      check_blocks = "make the values of the blocks again with writeit::make_blocks()",
      built_layout = "move it to the folder resources of the draft, where writeit::render_built() renders the .qmd files",
      built_outputs_current = "copy the output files into the draft again with writeit::copy_outputs()",
      built_reads_own_version = "read the version of the draft folder, or move the file to the draft folder of the version that it reads",
      draft_names = "rename it to that pattern",
      display_numbering = "rename the output file or the sheet by the scheme of ?writeit::writeit_rules, or renumber the figures and the tables of the outputs and of the manuscript in the order of their first citation",
      guidelines_valid = "correct the file to the checklist schema of ?writeit::read_guidelines",
      guidelines_covered = "name the item in items of a writeit::block() in the blocks file, or correct the item of the block to one of the checklist files",
      methods_no_results = "move the value to the Results section, or write the sentence without it",
      limitations_heading = "add a heading that holds that word to that section",
      no_plot_title = "remove the title, because the legend of a figure belongs in the manuscript, or allow the path in the config file",
      no_plot_subtitle = "remove the subtitle, because the legend of a figure belongs in the manuscript, or allow the path in the config file",
      no_plot_caption = "remove the caption, because the legend of a figure belongs in the manuscript, or allow the path in the config file",
      no_em_dash = "write a colon, a comma or a full stop in place of the em dash",
      no_list_lines = "write the list as sentences, or name its section in lists_under in the config file",
      no_internal_names = "write the name in words that a reader of the paper knows",
      cross_references_found = "correct the pointer, or add the caption or the heading of the item"
    )
  )
})

test_that("a rule from YAML takes a map as a named vector and an empty sequence as character(0)", {
  home <- withr::local_tempdir()
  dir.create(
    file.path(home, "manuscript", "built", "v001_m01"),
    recursive = TRUE
  )
  writeLines(
    "x <- writeit::txt(\"a\", path = \"results/v002/blocks.qs2\")",
    file.path(home, "manuscript", "built", "v001_m01", "numbers.R")
  )
  scope <- checkit::default_scope(home)
  rules <- writeit_rules("M")
  expect_identical(
    rules$built_reads_own_version$fn(
      home,
      scope,
      calls = list("writeit::txt" = "path")
    ),
    rule_built_reads_own_version(
      home,
      scope,
      calls = c("writeit::txt" = "path")
    )
  )
  expect_identical(
    rules$guidelines_valid$fn(home, scope, keys = list()),
    rule_guidelines_valid(home, scope, keys = character(0))
  )
  expect_identical(yaml_value(list()), character(0))
  expect_identical(
    yaml_value(list(a = "x", b = "y")),
    c(a = "x", b = "y")
  )
  expect_identical(yaml_value(list(1, "y")), list(1, "y"))
  expect_identical(yaml_value("x"), "x")
  bool <- function(x) return(structure(x, class = "checkit_yaml_bool"))
  expect_identical(yaml_value(bool("true")), TRUE)
  expect_identical(yaml_value(bool("yes")), TRUE)
  expect_identical(yaml_value(bool("false")), FALSE)
  expect_identical(yaml_value(bool("no")), FALSE)
})

test_that("with a draft and no finding, the PASS row of each draft rule is its pass detail of the rule set with {version} and {analysis} filled in", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, "results", "v001", "output"), recursive = TRUE)
  dir.create(
    file.path(home, "manuscript", "built", "v001_m01"),
    recursive = TRUE
  )
  scope <- checkit::default_scope(home)
  rules <- writeit_rules("M")
  set <- checkit_set_entries()
  for (n in c(
    "built_layout",
    "built_outputs_current",
    "built_reads_own_version"
  )) {
    params <- set[[n]][setdiff(names(set[[n]]), "level")]
    template <- rules[[n]]$pass_detail(set[[n]])
    expect_identical(
      do.call(rules[[n]]$fn, c(list(home, scope), params)),
      data.frame(
        rule = n,
        status = "PASS",
        path = "",
        detail = fill_template(template, "v001_m01", "v001")
      )
    )
  }
})
