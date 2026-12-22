#' The rules of writeit
#'
#' `writeit_rules()` gives the rules of writeit as a registry of checkit: a
#' named list of [checkit::rule()] entries. [check_all()] and
#' [check_manuscript()] run it with the rule set that `writeit.yml` names.
#' The set `writeit_2026_12_22` holds all 21 rules.
#'
#' The rules of stage `"H"` check the handover from the analysis to the
#' paper:
#' - `results_contract`: each results file passes the checks of
#'   [check_results()]. A results file without a manifest fails. So does a
#'   version of the manifest that is not the label of the folder, also `NA`. The
#'   rule set locks it.
#' - `results_current`: the md5 values of the manifest of each results file
#'   match the files on the disk. `inert` names the files that the
#'   comparison leaves out. With `blocks_only: true`, the rule also compares
#'   `source_md5` of the stamp of each blocks file.
#' - `blocks_list`: the file `blocks_file` has the shape of [blocks_stamp()]:
#'   functions, constants and one assignment of `blocks`, a list of
#'   blocks. The format of each block is a function of `formatters_file` or a
#'   house formatter, and [txt()] gives the shape of that file. No other code file and no `script` uses a name of that file.
#'   `others` holds the globs of the other code files, and an empty
#'   `others` means each code file.
#' - `check_blocks`: the newest block values and those of the version of the
#'   newest draft pass the check of [read_blocks()]. So a change of the
#'   results file or of the value code after [make_blocks()] fails.
#'   `results_file` names the results file, and `""` means the file that the
#'   stamp names. The rule gives SKIP when the version of the newest draft
#'   has no block values.
#'
#' A blocks file `blocks_values` or a draft folder needs the results file and
#' `blocks_file` of its version. The blocks file is that of the newest
#' version that has one, also when a newer results folder is empty.
#' `results_contract` and `results_current` check the results files of the
#' newest label, of that blocks file and of the newest draft folder. No rule
#' of stage `"H"` gives PASS when its file is absent:
#' - `results_contract` and `results_current` fail when the results file is
#'   absent and needed. With the parameter `blocks_only: true`, they give
#'   a SKIP that names the file. `results_current` still fails when a source file
#'   is not that of the stamp. The default is `false`.
#' - `check_blocks` and `methods_no_results` fail block values whose results
#'   file is absent. With `blocks_only: true`, they do not compare the absent
#'   file, and they still compare the value code.
#' - `blocks_list` fails when `blocks_file` is absent and needed.
#' - Each of the three gives SKIP when nothing needs the absent file.
#'
#' The rules of stage `"M"` check the manuscript:
#' - `built_layout`: the top of the newest draft folder holds only the
#'   `.docx` files, the output copies and the folder `resources`.
#' - `built_outputs_current`: each output file of the analysis version of
#'   the newest draft has a copy with the same md5 in the draft folder. A
#'   draft whose output folder is absent fails.
#' - `draft_current`: the newest draft, and the figures and the tables of
#'   [draw_blocks()], are not older than the values and the code of the blocks.
#'   It compares the records of [render_built()] and [draw_blocks()] with the
#'   files as they are now. A draft without its record fails. So does a file of
#'   the draft that changed after the render, and a `.docx` that the last build
#'   did not write. The rule gives SKIP
#'   when there is no draft and no block values.
#' - `built_reads_own_version`: each call of `calls` in the draft folder
#'   reads the analysis version of the draft.
#' - `draft_names`: each folder of `built` matches `draft_pattern`, and each
#'   `.docx` file of `manual` matches `manual_pattern`. It gives SKIP when
#'   there is no such folder and no such file.
#' - `display_numbering`: each output name and sheet name has a number, such
#'   as `fig_1`, `fig_s1`, `fig_ed1`, `tab_1`, `tab_s1` or `tab_ed1`, or
#'   starts with `nonum_`. The manuscript cites each series in the order 1,
#'   2, 3, and matches the outputs of its own version. An absent output folder fails when a blocks file, a draft or a
#'   manuscript file needs it. The rule gives SKIP when there is no output
#'   file and no manuscript file.
#' - `guidelines_valid`: each checklist file follows the schema of
#'   [read_guidelines()]. It gives SKIP when there is no checklist file.
#' - `guidelines_covered`: each result item of a checklist file has a block,
#'   and each item of a block is in a checklist file. It gives SKIP when
#'   there is no checklist file, or when `blocks_file` is absent and no
#'   result item needs a block. The rule set gives it the level `warn`.
#' - `methods_no_results`: the Methods section of the manuscript holds no
#'   formatted value of a block. An absent `blocks_file` fails when a blocks
#'   file or a draft needs it.
#' - `limitations_heading`: the Discussion section of each manuscript file
#'   has a heading that holds the word "limitation".
#'
#'   `display_numbering`, `methods_no_results` and `limitations_heading` fail
#'   a newest draft folder without a manuscript file. The two last fail a
#'   manuscript in which no file has the section `heading`, and give SKIP
#'   when there is no draft and no manuscript file.
#' - `no_plot_title`, `no_plot_subtitle` and `no_plot_caption`: no `.R`
#'   file gives a figure a title, a subtitle or a caption. The legend of a
#'   figure belongs in the manuscript.
#' - `no_em_dash`: no line of the `.md` files of the newest draft holds an
#'   em dash.
#' - `no_list_lines`: no line of the `.md` files of the newest draft is a
#'   list line, such as `- item` or `1. item`. A file whose name matches
#'   `supplement` MAY hold list lines. So MAY a section whose level-1 or
#'   level-2 heading is one of `lists_under`, in any case.
#' - `no_internal_names`: no line of the `.md` files of the newest draft
#'   matches one of `patterns` or `extra`, outside the reference section.
#'   `patterns` find a version such as `v001`, a file name such as
#'   `data.qs2`, the path `results/` and a name with an underscore.
#'   `extra` holds the patterns of the project.
#' - `cross_references_found`: each pointer of the `.md` files of the
#'   newest draft names an item with a caption or a heading. A pointer
#'   names a table, a figure, an Extended Data item, a Supplementary Note
#'   or a Supplementary Methods section. A main-text "Table N", "Figure N" or
#'   "Fig. N" needs no caption. [cross_references()] lists each pointer
#'   beside its item.
#'
#' The four rules `no_em_dash`, `no_list_lines`, `no_internal_names` and
#' `cross_references_found` read the `.md` files that the selection of
#' `methods_no_results` gives. Each gives one SKIP row when there is none.
#' The three text rules do not read the text of an image line, an HTML
#' comment, an HTML tag or a math span. A line number is the line of the file. [text_notes()]
#' gives the notes for the read of the same files.
#'
#' With a draft and no finding, `built_layout`, `built_outputs_current` and
#' `built_reads_own_version` each give one PASS row. Its detail names the
#' newest draft folder, such as `manuscript/built/v001_m01`. The detail of
#' `built_outputs_current` also names the output folder, such as
#' `results/v001/output`.
#'
#' The rule set gives each rule its paths and patterns as parameters, and
#' `writeit.yml` MAY change them. A project that has its blocks and no results
#' file sets `blocks_only: true` for the four rules `results_contract`,
#' `results_current`, `check_blocks` and `methods_no_results`.
#'
#' @param stage The stages of the rules: one or more of `"H"` and `"M"`.
#'   The rules of `"H"` come first, whatever the order of `stage`.
#' @return A named list of [checkit::rule()] entries: 4 rules of stage
#'   `"H"`, then 17 rules of stage `"M"`, each of the selected stages.
#' @examples
#' names(writeit_rules())
#' names(writeit_rules("H"))
#' @family rules
#' @export
writeit_rules <- function(stage = c("H", "M")) {
  check_stage(stage)
  rules <- list()
  if ("H" %in% stage) {
    rules <- c(rules, handover_registry())
  }
  if ("M" %in% stage) {
    rules <- c(rules, manuscript_registry())
  }
  return(rules)
}

# The stages of writeit_rules().
rule_stages <- c("H", "M")

# Stops unless `stage` is one or more of rule_stages.
check_stage <- function(stage) {
  ok <- is.character(stage) &&
    length(stage) > 0 &&
    !anyNA(stage) &&
    all(stage %in% rule_stages)
  if (!ok) {
    stop(
      "stage MUST be one or more of \"H\" and \"M\". Got: ",
      paste(deparse(stage), collapse = " "),
      ".",
      call. = FALSE
    )
  }
  return(invisible(stage))
}

# The paths `x` as one text, joined by " and ".
join_paths <- function(x) {
  return(paste(unlist(x), collapse = " and "))
}

# The rules of stage H.
handover_registry <- function() {
  writer <- "writeit::write_results()"
  return(list(
    results_contract = checkit::rule(
      rule_from_yaml(rule_results_contract),
      function(entry) {
        return(paste0(
          "each results file ",
          join_paths(entry$results),
          " of the newest label, the newest blocks file and the newest draft ",
          "passes the checks of the results file"
        ))
      },
      paste0("delete the file if it is there, and write it with ", writer),
      locked_reason = paste(
        "A results file that fails its checks MUST NOT give numbers to the",
        "paper."
      )
    ),
    results_current = checkit::rule(
      rule_from_yaml(rule_results_current_files),
      function(entry) {
        return(paste0(
          "each md5 value of the manifest of ",
          join_paths(entry$results),
          " of the newest label, the newest blocks file and the newest draft ",
          "matches its file"
        ))
      },
      paste0("run the analysis again, and write the results with ", writer)
    ),
    blocks_list = checkit::rule(
      rule_blocks_list_static,
      function(entry) {
        return(paste0(
          entry$blocks_file,
          " assigns blocks, a list of blocks, and no other code uses a name ",
          "of that file"
        ))
      },
      paste(
        "keep the list blocks and the functions of the blocks in the blocks",
        "file only, and use none of its names in another file"
      )
    ),
    check_blocks = checkit::rule(
      rule_from_yaml(rule_check_blocks),
      function(entry) {
        return(paste0(
          "each ",
          entry$blocks_values,
          " of the newest label that has it and of the newest draft comes from ",
          "the results file and the blocks of ",
          entry$blocks_file,
          " as they are now"
        ))
      },
      paste0(
        "make the values of the blocks again with ",
        "writeit::make_blocks()"
      )
    )
  ))
}

# The rules of stage M.
manuscript_registry <- function() {
  return(c(
    draft_registry(),
    text_registry(),
    plot_registry(),
    text_check_registry()
  ))
}

# The PASS texts of built_layout, built_outputs_current and
# built_reads_own_version, from the parameters `entry` of the rule. The
# registry gives each the parameters of the rule set, with the templates
# {version} and {analysis}. The rule gives each the parameters with the
# paths of the newest draft filled in, and returns the text as its own PASS
# row (F9 of plan 2d), because the runner cannot fill a template.
pass_built_layout <- function(entry) {
  return(paste0(
    "the top of the newest draft folder ",
    entry$draft,
    " holds only the .docx files, the output copies of ",
    "writeit::render_built()",
    " and the folder ",
    entry$resources
  ))
}

pass_built_outputs_current <- function(entry) {
  return(paste0(
    "each file of ",
    entry$outputs,
    " has a copy with the same md5 in the newest draft folder ",
    entry$draft,
    ", and no other file there has an output name"
  ))
}

pass_built_reads_own_version <- function(entry) {
  return(paste0(
    "each call of ",
    join_paths(names(entry$calls)),
    " in the newest draft folder ",
    entry$draft,
    " reads the analysis version of the draft"
  ))
}

# The rules of stage M that read the draft folders and the outputs.
draft_registry <- function() {
  return(list(
    built_layout = checkit::rule(
      rule_built_layout,
      function(entry) {
        return(pass_built_layout(entry))
      },
      paste0(
        "move it to the folder resources of the draft, where ",
        "writeit::render_built()",
        " renders the .qmd files"
      )
    ),
    built_outputs_current = checkit::rule(
      rule_built_outputs_current,
      pass_built_outputs_current,
      paste0(
        "render the draft again with writeit::render_built(), which copies ",
        "the output files, in a new folder when the draft is frozen"
      )
    ),
    draft_current = checkit::rule(
      rule_draft_current,
      function(entry) {
        return(paste0(
          "the newest draft and the figures and tables of ",
          entry$output,
          " are not older than the values and the code of the blocks"
        ))
      },
      paste0(
        "draw the figures and the tables again with writeit::draw_blocks(), ",
        "and render the draft again with writeit::render_built(), in a new ",
        "folder when the draft is frozen"
      )
    ),
    built_reads_own_version = checkit::rule(
      rule_from_yaml(rule_built_reads_own_version),
      pass_built_reads_own_version,
      paste(
        "read the version of the draft folder, or move the file to the draft",
        "folder of the version that it reads"
      )
    ),
    draft_names = checkit::rule(
      rule_draft_names,
      function(entry) {
        return(paste0(
          "each folder of ",
          entry$built,
          " and each .docx file of ",
          entry$manual,
          " has a name that matches its pattern"
        ))
      },
      "rename it to that pattern"
    ),
    display_numbering = checkit::rule(
      rule_from_yaml(rule_display_numbering),
      paste(
        "every output name and sheet name has a number or nonum_, and the",
        "manuscript cites each series in the order 1, 2, 3"
      ),
      paste0(
        "rename the output file or the sheet by the scheme of ",
        "?writeit::writeit_rules",
        ", or renumber the figures and the tables of the outputs and of the ",
        "manuscript in the order of their first citation"
      )
    )
  ))
}

# The rules of stage M that read the checklists and the manuscript text.
text_registry <- function() {
  return(list(
    guidelines_valid = checkit::rule(
      rule_from_yaml(rule_guidelines_valid),
      function(entry) {
        return(paste0(
          "each ",
          entry$guidelines,
          "/*.yml follows the checklist schema"
        ))
      },
      paste0(
        "correct the file to the checklist schema of ",
        "?writeit::read_guidelines"
      )
    ),
    guidelines_covered = checkit::rule(
      rule_from_yaml(rule_guidelines_covered),
      function(entry) {
        return(paste0(
          "each result item of ",
          entry$guidelines,
          "/*.yml has a block, and each item of a block is in ",
          entry$guidelines,
          "/*.yml"
        ))
      },
      paste0(
        "name the item in items of a ",
        "writeit::block()",
        " in the blocks file, or correct the item of the block to one of ",
        "the checklist files"
      )
    ),
    methods_no_results = checkit::rule(
      rule_from_yaml(rule_methods_no_results),
      function(entry) {
        return(paste0(
          "the ",
          entry$heading,
          " section of the manuscript holds no formatted value of a block"
        ))
      },
      "move the value to the Results section, or write the sentence without it"
    ),
    limitations_heading = checkit::rule(
      rule_from_yaml(rule_limitations_heading),
      function(entry) {
        return(paste0(
          "the ",
          entry$heading,
          " section of each manuscript file has a heading that holds the ",
          "word \"",
          entry$word,
          "\""
        ))
      },
      "add a heading that holds that word to that section"
    )
  ))
}

# The rules of stage M that read the code of the figures.
plot_registry <- function() {
  fix <- function(element) {
    return(paste0(
      "remove the ",
      element,
      ", because the legend of a figure belongs in the manuscript, or allow ",
      "the path in the config file"
    ))
  }
  return(list(
    no_plot_title = checkit::rule(
      rule_no_plot_title,
      "no .R file gives a figure a title",
      fix("title")
    ),
    no_plot_subtitle = checkit::rule(
      rule_no_plot_subtitle,
      "no .R file gives a figure a subtitle",
      fix("subtitle")
    ),
    no_plot_caption = checkit::rule(
      rule_no_plot_caption,
      "no .R file gives a figure a caption",
      fix("caption")
    )
  ))
}

# The rules of stage M that read the lines of the .md files of the newest
# draft (R/text_checks.R and R/cross_references.R).
text_check_registry <- function() {
  return(list(
    no_em_dash = checkit::rule(
      rule_from_yaml(rule_no_em_dash),
      "no line of the .md files of the newest draft holds an em dash",
      "write a colon, a comma or a full stop in place of the em dash"
    ),
    no_list_lines = checkit::rule(
      rule_from_yaml(rule_no_list_lines),
      paste(
        "no line of the main text of the .md files of the newest draft is a",
        "list line, outside the sections of lists_under"
      ),
      paste(
        "write the list as sentences, or name its section in lists_under in",
        "the config file"
      )
    ),
    no_internal_names = checkit::rule(
      rule_from_yaml(rule_no_internal_names),
      paste(
        "no line of the .md files of the newest draft, outside the reference",
        "section, holds an internal name"
      ),
      "write the name in words that a reader of the paper knows"
    ),
    cross_references_found = checkit::rule(
      rule_from_yaml(rule_cross_references_found),
      paste(
        "each pointer of the .md files of the newest draft names an item with",
        "a caption or a heading"
      ),
      "correct the pointer, or add the caption or the heading of the item"
    )
  ))
}

# The rule function `fn` for the runner, with each argument as the rule
# function needs it. The runner reads a YAML map, such as the `calls` of
# built_reads_own_version, as a named list, an empty sequence, such as
# `keys: []`, as an empty list, and `rendered: true` as the text "true".
# yaml_value() gives each as a vector.
rule_from_yaml <- function(fn) {
  force(fn)
  return(function(path, files, ...) {
    args <- lapply(list(...), yaml_value)
    return(do.call(fn, c(list(path, files), args)))
  })
}

# The value `x` of a rule set as a vector: a YAML boolean word, such as
# true or yes, is TRUE or FALSE, an empty list is character(0), and a list
# of single strings is a character vector with its names.
yaml_value <- function(x) {
  if (inherits(x, "checkit_yaml_bool")) {
    return(tolower(as.vector(x)) %in% c("true", "yes", "on", "y"))
  }
  if (!is.list(x)) {
    return(x)
  }
  if (length(x) == 0) {
    return(character(0))
  }
  single <- vapply(
    x,
    function(v) return(is.character(v) && length(v) == 1),
    logical(1)
  )
  if (all(single)) {
    return(unlist(x))
  }
  return(x)
}
