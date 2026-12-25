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
  "draft_current",
  "drawings_current",
  "image_paths",
  "word_pages",
  "word_pages_font",
  "real_values_used",
  "draft_is_real",
  "built_reads_own_version",
  "draft_names",
  "display_numbering",
  "display_names",
  "guidelines_valid",
  "guidelines_covered",
  "methods_no_results",
  "limitations_heading",
  "document_sections",
  "no_plot_title",
  "no_plot_subtitle",
  "no_plot_caption",
  "no_em_dash",
  "no_list_lines",
  "no_internal_names",
  "cross_references_found",
  "pointers_kept",
  "display_text_length"
)

# The entries of the rule set writeit_2026_12_22, as YAML reads them.
checkit_set_entries <- function() {
  return(yaml::read_yaml(
    system.file("rules", "writeit_2026_12_22.yml", package = "writeit")
  ))
}

test_that("writeit_rules gives the 4 H rules, then the 27 M rules", {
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
    draft_current = rule_draft_current,
    drawings_current = rule_drawings_current,
    image_paths = rule_image_paths,
    word_pages = rule_word_pages,
    word_pages_font = rule_word_pages_font,
    real_values_used = rule_real_values_used,
    draft_is_real = rule_draft_is_real,
    built_reads_own_version = rule_built_reads_own_version,
    draft_names = rule_draft_names,
    display_numbering = rule_display_numbering,
    display_names = rule_display_names,
    guidelines_valid = rule_guidelines_valid,
    guidelines_covered = rule_guidelines_covered,
    methods_no_results = rule_methods_no_results,
    limitations_heading = rule_limitations_heading,
    document_sections = rule_document_sections,
    no_plot_title = rule_no_plot_title,
    no_plot_subtitle = rule_no_plot_subtitle,
    no_plot_caption = rule_no_plot_caption,
    no_em_dash = rule_no_em_dash,
    no_list_lines = rule_no_list_lines,
    no_internal_names = rule_no_internal_names,
    cross_references_found = rule_cross_references_found,
    pointers_kept = rule_pointers_kept,
    display_text_length = rule_display_text_length
  )
  expect_identical(names(fns), names(rules))
  # Seventeen rules take a YAML map, an empty sequence or a boolean word, and
  # their function holds the rule function.
  from_yaml <- c(
    "results_contract",
    "results_current",
    "check_blocks",
    "real_values_used",
    "display_numbering",
    "display_names",
    "guidelines_valid",
    "guidelines_covered",
    "methods_no_results",
    "limitations_heading",
    "document_sections",
    "no_em_dash",
    "no_list_lines",
    "no_internal_names",
    "cross_references_found",
    "pointers_kept",
    "display_text_length"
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
      results_current = "each md5 value of source_md5 in the manifest of results/{version}/results.qs2 of the newest label, the newest blocks file and the newest draft matches its file",
      blocks_list = "manuscript/blocks.R assigns blocks, a list of blocks, and no other code uses a name of that file",
      check_blocks = "each results/{version}/blocks.qs2 of the newest label that has it and of the newest draft comes from the results file and the blocks of manuscript/blocks.R as they are now",
      built_layout = "the top of the newest draft folder manuscript/built/{version} holds only the .docx files, the output copies of writeit::render_built() and the folder resources",
      built_outputs_current = "each file of results/{analysis}/output has a copy with the same md5 in the newest draft folder manuscript/built/{version}, and no other file there has an output name",
      draft_current = "the newest draft is not older than the values and the code of the blocks",
      drawings_current = "each figure and table of results/{version}/output is one of a block, and is not older than its values and its code",
      image_paths = "each image of the newest draft is a file at the top of the draft",
      word_pages = "the pages of the newest draft have no fault",
      word_pages_font = "no finding of word_pages depends on a font that this computer does not have",
      real_values_used = "the newest draft has no fake values while real values of its version exist",
      draft_is_real = "the newest draft has no fake values",
      built_reads_own_version = "each .qs2 file that the sources of the newest draft folder manuscript/built/{version} name is the blocks file of its record",
      draft_names = "each folder of manuscript/built and each .docx file of manuscript/manual has a name that matches its pattern",
      display_numbering = "every output name has a number or is a nonum_ file that is no workbook, every sheet name has a number, and the manuscript cites each series in the order 1, 2, 3",
      display_names = "the names of each set have one order in each table",
      guidelines_valid = "each guidelines/*.yml follows the checklist schema",
      guidelines_covered = "each result item of guidelines/*.yml has a block, and each item of a block is in guidelines/*.yml",
      methods_no_results = "the Methods section of the manuscript holds no interval, no p-value, no number with three or more significant digits and no number with a number in brackets of a block",
      limitations_heading = "the Discussion section of each manuscript file has a heading that holds the word \"limitation\"",
      document_sections = "each listed document has its sections within their limits",
      no_plot_title = "no .R file gives a figure a title",
      no_plot_subtitle = "no .R file gives a figure a subtitle",
      no_plot_caption = "no .R file gives a figure a caption",
      no_em_dash = "no line of the .md files of the newest draft holds an em dash",
      no_list_lines = "no line of the main text of the .md files of the newest draft is a list line, outside the sections of lists_under",
      no_internal_names = "no line of the .md files of the newest draft, outside the reference section, holds an internal name",
      cross_references_found = "each pointer of the .md files of the newest draft names an item with a caption or a heading",
      pointers_kept = "each pointer names the same display as in the draft before",
      display_text_length = "no caption, note or legend of the newest draft has more words than its limit"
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
      built_outputs_current = "render the draft again with writeit::render_built(), which copies the output files, in a new folder when the draft is frozen",
      draft_current = "render the draft again with writeit::render_built(), in a new folder when the draft is frozen",
      drawings_current = "draw the figures and the tables again with writeit::draw_blocks(), or move a file that no block has out of the output folder",
      image_paths = "declare the image as a writeit::figure() or a writeit::external() of a block, give it the path ../<name> in the .qmd file, and render the draft again with writeit::render_built()",
      word_pages = "give the table more room, such as landscape = TRUE of writeit::word_table(), and render the draft again with writeit::render_built(), which starts a new page between two displays",
      word_pages_font = "look at the page in Word, or install the font of the document",
      real_values_used = "read the real values in the .qmd files, draw with writeit::draw_blocks(), and render the draft again with writeit::render_built()",
      draft_is_real = "make the real values, and render the draft again with them",
      built_reads_own_version = "write the whole path of that blocks file, relative to resources/, in a file at the top of resources/, or render the draft again with the blocks file that it reads as blocks_values of writeit::render_built()",
      draft_names = "rename it to that pattern",
      display_numbering = "rename the output file or the sheet by the scheme of ?writeit::writeit_rules, or renumber the figures and the tables of the outputs and of the manuscript in the order of their first citation, and put the displays in that order",
      display_names = "give the formatter of the table the order of the set, or correct the set in the config file",
      guidelines_valid = "correct the file to the checklist schema of ?writeit::read_guidelines",
      guidelines_covered = "name the item in items of a writeit::block() in the blocks file, or correct the item of the block to one of the checklist files",
      methods_no_results = "move the value to the Results section, or write the sentence without it",
      limitations_heading = "add a heading that holds that word to that section",
      document_sections = "write, move or shorten the section, or change the list of the document in the config file",
      no_plot_title = "remove the title, because the legend of a figure belongs in the manuscript, or allow the path in the config file",
      no_plot_subtitle = "remove the subtitle, because the legend of a figure belongs in the manuscript, or allow the path in the config file",
      no_plot_caption = "remove the caption, because the legend of a figure belongs in the manuscript, or allow the path in the config file",
      no_em_dash = "write a colon, a comma or a full stop in place of the em dash",
      no_list_lines = "write the list as sentences, or name its section in lists_under in the config file",
      no_internal_names = "write the name in words that a reader of the paper knows",
      cross_references_found = "correct the pointer, or add the caption or the heading of the item",
      pointers_kept = "give the pointer the number that its display has now",
      display_text_length = "cut what a reader does not need to read the display"
    )
  )
})

test_that("a rule from YAML takes a map as a named vector and an empty sequence as character(0)", {
  home <- withr::local_tempdir()
  scope <- checkit::default_scope(home)
  rules <- writeit_rules("M")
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
  write_lines(
    home,
    "manuscript/built/v001_m01/resources/rendered.tsv",
    c(
      "name\tmd5",
      "numbers\tx",
      "code\tx",
      "values\tresults/v001/blocks.qs2",
      "fake\tFALSE"
    )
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
