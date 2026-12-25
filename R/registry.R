#' The rules of writeit
#'
#' `writeit_rules()` gives the rules of writeit as a registry of checkit: a
#' named list of [checkit::rule()] entries. [check_all()] and
#' [check_manuscript()] run it with the rule set that `writeit.yml` names.
#' The set `writeit_2026_12_22` holds all 30 rules.
#'
#' The rules of stage `"H"` check the handover from the analysis to the
#' paper:
#' - `results_contract`: each results file passes the checks of
#'   [check_results()]. A results file without a manifest fails. So does a
#'   version of the manifest that is not the label of the folder, also `NA`. The
#'   rule set locks it.
#' - `results_current`: the md5 values of `source_md5` in the manifest of each
#'   results file match the files on the disk. The rule compares no data file,
#'   as [check_results()] tells. `inert` names the files that the
#'   comparison leaves out. With `blocks_only: true`, the rule also compares
#'   `source_md5` of the stamp of each blocks file.
#' - `blocks_list`: the file `blocks_file` has the shape of [blocks_stamp()]:
#'   functions, constants and one assignment of `blocks`, a list of
#'   blocks. The format of each block is a function of `formatters_file` or a
#'   house formatter, and [txt()] gives the shape of that file. No other code file and no `script` uses a name of that file.
#'   `others` holds the globs of the other code files, and an empty
#'   `others` means each code file outside the folder `manuscript`.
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
#'   a SKIP that names the file. When the version has its blocks file, the SKIP
#'   says that the results file is on another computer. It also says that the stamp
#'   of the blocks file is what was checked. `results_current` still fails when a source file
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
#' - `draft_current`: the newest draft is not older than the values and the code of
#'   the blocks. It compares the record of [render_built()] with the files as they
#'   are now. A draft without its record fails, and so does a draft whose record has a
#'   field that is `NA` in [read_rendered()]. So does a file of the draft that
#'   changed after the render, and a `.docx` that the last build did not write. A `.qmd`, `.Rmd`
#'   or `.R` file of `resources/` that reads code from outside that folder fails too, because
#'   the record does not cover such code. The rule finds `source()`, `sys.source()`,
#'   `knitr::read_chunk()`, `knitr::knit_child()`, the chunk options `child` and `file`, and
#'   `{{< include >}}`. Each MUST name its file as one string. The path starts at `resources/`,
#'   also in a file of a folder below it, because the render runs there. A script that
#'   `source()` runs with `chdir = TRUE` starts at its own folder.
#' - `drawings_current`: each figure and each table of [draw_blocks()] is not older
#'   than the values, the code and the external image of its block. A file of the
#'   output folder whose name starts with `fig_` or `tab_` fails when no block has it.
#'   So does `tables.xlsx` or `data_behind_figures.xlsx`, and each of these names after
#'   the prefix `fake_data_`. The rule needs no draft. It gives SKIP when
#'   there are no block values and no such file.
#' - `image_paths`: each image of the newest draft has the path `../<name>` of a file
#'   at the top of the draft. The `.docx` holds the bytes of that file. The rule
#'   reads the rendered `.docx` and `.md` of each `.qmd` file.
#' - `word_pages`: the pages of each Word file of the newest draft, as LibreOffice shows them,
#'   have no fault that Word would show too. The section "The pages of a Word file" below tells
#'   more.
#' - `word_pages_font`: the findings of `word_pages` that can come from the font that LibreOffice
#'   took for a missing one. The rule set gives it the level `warn`.
#' - `real_values_used`: the newest draft has no fake values when a file of
#'   `real_values` has real values of its version. The record of [render_built()]
#'   tells whether the values of the draft are fake. A draft whose record has a field
#'   that is `NA` in [read_rendered()] fails, also without real values.
#' - `draft_is_real`: the newest draft has no fake values. The rule set gives it the
#'   level `warn`, for a project that waits for its real values.
#' - `built_reads_own_version`: the sources of the newest draft name one values
#'   file, the `blocks_values` that [render_built()] recorded. The rule reads the text of
#'   the `.qmd` and `.R` files of `resources/` and no code, so a comment counts too. A
#'   piece of text is a run of characters without a space or a quote. Each piece that
#'   holds `.qs2` MUST be the whole path from `resources/` to that file, such as
#'   `../../../../results/v001/blocks.qs2`. Another spelling of the path fails, and so
#'   does `"blocks.qs2"` in a `file.path()`. In a file of a folder below `resources/`,
#'   each such piece fails.
#' - `draft_names`: each folder of `built` matches `draft_pattern`, and each
#'   `.docx` file of `manual` matches `manual_pattern`. It gives SKIP when
#'   there is no such folder and no such file.
#' - `display_numbering`: each output name and sheet name has a number, such
#'   as `fig_1`, `fig_s1`, `fig_ed1`, `tab_1`, `tab_s1` or `tab_ed1`, and then a name, such as
#'   `fig_1_curve` and `tab_1_weekly`. The name of a text file
#'   or an image MAY start with `nonum_`. A workbook or a sheet with such a name fails, because it
#'   belongs to no display. The manuscript cites each series in the order 1,
#'   2, 3, and matches the outputs of its own version. In each file, such as the supplement, the
#'   captions of each series have the order 1, 2, 3 too. A caption that comes again, such as that
#'   of a continued table, is no fault. A citation is `Figure`, `Fig.` or
#'   `Table` and its number. Small letters count after a capital qualifier, such as
#'   `Supplementary table 2`, or inside a bracket. A number before `(limit`, and a plural
#'   in small letters with one number, such as `tables 4`, are counts. An absent output folder fails when a blocks file, a draft or a
#'   manuscript file needs it. The rule gives SKIP when there is no output
#'   file and no manuscript file.
#' - `display_names`: the names of each set of `names`, such as the groups of a comparison,
#'   have one order in each table. The section "The order of names" below tells more.
#' - `guidelines_valid`: each checklist file follows the schema of
#'   [read_guidelines()]. It gives SKIP when there is no checklist file.
#' - `guidelines_covered`: each result item of a checklist file has a block,
#'   and each item of a block is in a checklist file. It gives SKIP when
#'   there is no checklist file, or when `blocks_file` is absent and no
#'   result item needs a block. The rule set gives it the level `warn`.
#' - `methods_no_results`: the Methods section of the manuscript holds no
#'   interval with a decimal, no p-value, no number with three or more significant
#'   digits, and no number with another in brackets (`1,037 (68.7%)`) from a block. A
#'   whole number below 1,000 and a whole number from 1900 to 2100 without a
#'   separator do not count. An interval MAY have the label `CI` or `CrI` in front, with
#'   or without a percentage, such as `90% CrI`. With a dash, both numbers need a
#'   decimal. A hyphen without spaces, such as that of the version `1.1-35.5`, makes an
#'   interval only with a sign, a percent sign, a bracket or a label: `(1.1-3.5)`. So the rule misses `5%`, `0.04`, `12`,
#'   and an interval of whole numbers, such as `12 (95% CI 8 to 16)`. A footnote
#'   mark such as `^a^` does not hide a result.
#'
#'   A string of a block that begins with a number and ends with the interval in brackets MAY
#'   have one to four words between them, whatever they are: `12.3 years were lost (95% CI
#'   10.1 to 14.5)`. With a whole number, the interval needs a label such as `95% CI`. A
#'   string that begins with a word or has more than four words there is no result.
#'
#'   An absent `blocks_file` fails when a blocks file or a draft needs it.
#' - `limitations_heading`: the Discussion section of each manuscript file
#'   has a heading that holds the word "limitation".
#'
#'   `display_numbering`, `methods_no_results` and `limitations_heading` fail
#'   a newest draft folder without a manuscript file. The two last fail a
#'   manuscript in which no file has the section `heading`. The number of a heading,
#'   such as that of `2. Methods`, does not count. They give SKIP
#'   when there is no draft and no manuscript file.
#' - `document_sections`: each document of `documents` has the sections of its list. The
#'   section "The sections of a document" below gives the list and the count of words.
#' - `no_plot_title`, `no_plot_subtitle` and `no_plot_caption`: no `.R`
#'   file gives a figure a title, a subtitle or a caption. The legend of a
#'   figure belongs in the manuscript.
#' - `no_em_dash`: no line of the `.md` files of the newest draft holds an
#'   em dash.
#' - `no_list_lines`: no line of the `.md` files of the newest draft is a
#'   list line, such as `- item` or `1. item`. A file whose name matches
#'   `supplement` MAY hold list lines. By default, that is `sap.md` and a file
#'   that ends in `_si.md`. So MAY a section whose level-1 or level-2 heading is one of `lists_under`, in any case.
#' - `no_internal_names`: no line of the `.md` files of the newest draft
#'   matches one of `patterns` or `extra`, outside the reference section.
#'   `patterns` find a version such as `v001`, a file name such as
#'   `data.qs2`, the path `results/` and a name with an underscore.
#'   `extra` holds the patterns of the project.
#' - `cross_references_found`: each pointer of the `.md` files of the
#'   newest draft names an item with a caption or a heading. A pointer
#'   names a table, a figure, an Extended Data item, a Supplementary Note
#'   or a Supplementary Methods section. A main-text "Table N", "Figure N" or
#'   "Fig. N" needs no caption. A list such as "Supplementary Figures 1 and S2" fails,
#'   because each supplementary number needs its S. [cross_references()] lists each pointer
#'   beside its item.
#' - `pointers_kept`: a pointer names the same display as in the draft before. The section
#'   "Pointers after a new numbering" below tells more.
#' - `display_text_length`: the caption and the note of a table have at most `table` words
#'   together, 80 by default. The legend of a figure has at most `figure` words, 100 by default.
#'   The count is that of `document_sections`, with the label and without an open note. The rule
#'   set gives it the level `warn`.
#'
#' Each rule that reads the text of a manuscript leaves out a Word comment and a tracked
#' deletion. Pandoc writes them as spans of the classes `comment-start` and `deletion`.
#' The text that a comment is attached to counts, and so does a tracked insertion.
#'
#' The six rules `no_em_dash`, `no_list_lines`, `no_internal_names`,
#' `cross_references_found`, `pointers_kept` and `display_text_length` read the `.md` files that the selection of
#' `methods_no_results` gives. Each gives one SKIP row when there is none.
#' The three text rules do not read an image, also one whose caption goes over lines, an HTML
#' comment, an HTML tag or a math span. A line number is the line of the file. [text_notes()]
#' gives the notes for the read of the same files.
#'
#' A project with Word files in `manuscript/manual/` and no draft folder gets SKIP
#' from the rules on the draft folder: `built_layout`, `built_outputs_current`,
#' `built_reads_own_version`, `draft_current`, `image_paths`, `word_pages`, `word_pages_font`,
#' `real_values_used` and `draft_is_real`. The rules that read a manuscript, such as `display_numbering`,
#' read the Word files.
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
#' @section The sections of a document:
#' `documents` of the rule `document_sections` is a map in `writeit.yml`. Its keys are the names
#' of the `.qmd` files of a draft without the extension:
#'
#' ```yaml
#' rules:
#'   document_sections:
#'     documents:
#'       manuscript:
#'         total: 5000
#'         sections:
#'           Abstract: {max: 250}
#'           Methods:
#'             max: 1000
#'             sections:
#'               Study population:
#'               Statistical analysis: {max: 400}
#'       sap:
#'         sections:
#'           Study design:
#' ```
#'
#' `max`, `total` and the `sections` of a section are optional. The rule reads `resources/<name>.md` of the newest
#' draft, and gives one FAIL for each of these faults:
#' - A named section is missing, or is there twice at its level.
#' - It has no text. The text of its subsections and of a footnote counts. A heading, a table,
#'   a figure or the reference list alone does not.
#' - It stands before a section that the list has before it.
#' - It has more words than `max`, or the first sections of the list have more than `total` together. With
#'   `max: 1000`, 1,000 words pass and 1,001 fail.
#'
#' The first sections of the list are the highest headings of the document, without its title.
#' The title is that of the header of the `.qmd`, at its top or in `format: gfm:`.
#' `sections` of a section names the highest headings in it. A heading matches in any case,
#' with or without a number in front ("2.1 Data") and emphasis. A section that the list does not
#' name is allowed, and its words count for the section above it.
#'
#' A word is a run of characters without white space that holds a letter or a digit. So
#' "95% CI 0.98 to 1.54" is 5 words. The count of a section holds its
#' subsections. So with `max: 250`, 250 words below the heading "Abstract" pass. The text of a footnote counts where its mark is, and a formula in the text is
#' one word. These do not count:
#' - headings: that of the section, and those of its subsections.
#' - tables, images, code blocks, display formulas and footnote marks.
#' - captions, and the notes of [word_table()].
#' - the reference list: a section with a heading such as "References", to the next heading.
#' - comments, tracked deletions and open notes: text in the style `Note`, `[NOTE: ...]` and
#'   `[VERIFY]`.
#'
#' `total` is the limit of the sum of the first sections of the list, without those that are
#' missing. So the keywords and the declarations count only when the list names them. A `total`
#' without `sections` is an error.
#'
#' The PASS line holds each named section with its count and its limit, such as
#' `manuscript: Abstract 234 of 250, Methods 862 of 1000, total 1096 of 5000`. When a document fails, its first FAIL
#' line holds them. A listed document that is not in the draft is no fault, and the line says
#' "no sap in the draft". Without a list the rule gives PASS, and without a draft SKIP.
#' `check_all()` stops on a wrong list, with a message that names the place.
#'
#' @section The order of names:
#' `names` of the rule `display_names` is a map in `writeit.yml`. Each set has two or more names
#' in the order that each table has:
#'
#' ```yaml
#' rules:
#'   display_names:
#'     names:
#'       groups: [Unexposed, Exposed before, Exposed during]
#' ```
#'
#' The rule reads each sheet of `tables.xlsx`. It gives one FAIL for each of these places where
#' the names of a set are out of order:
#' - the headers.
#' - the first column. When rows next to each other have the same text there, that column names a
#'   group. The rule then also reads the next column inside each group. It reads two levels of groups
#'   at most, as [word_table()] has them. Write the group in each of its rows.
#'
#' The names can start again in each group, such as Unexposed, Exposed, Unexposed, Exposed. A name
#' MAY be absent, and a text that is in no set does not count. When one name has more columns, such
#' as `Exposed: n` and `Exposed: %`, they MUST stand next to each other. So `Unexposed: n`,
#' `Exposed: n`, `Unexposed: %`, `Exposed: %` fails.
#'
#' A cell has a name when its text is the name in the same capitals. A bracket, a colon, a comma, a
#' semicolon or `n =` MAY follow it, as in `Exposed (n = 120)`. Bold, italic and a footnote mark do not
#' count.
#'
#' Without a list the rule gives PASS, and the PASS line says so. The line also names each set that
#' no table has. Without a workbook it gives SKIP. The rule does not find two columns whose values
#' changed places below correct headers, and it does not read the image of an [external()].
#'
#' @section Pointers after a new numbering:
#' The rule `pointers_kept` compares the newest draft with the draft before it. It reads each
#' sentence with a pointer that is in both, in a file of the same name. The numbers of the pointers
#' MAY differ, and another number, such as a year, MUST be the same. "Fig. 1" and "Figure 1" are one
#' figure. A pointer to another title fails in two cases:
#' - Its old title has another number now.
#' - Its new title had another number before.
#'
#' So a pointer that kept its number while the displays got new ones fails. A new numbering
#' that changes the pointers and the displays together passes.
#'
#' The rule does not compare these:
#' - A sentence with other words or other results. A sentence that starts with a number is read
#'   together with the one before it.
#' - A sentence that a draft has more than once with different targets, such as "See Table S1." and
#'   "See Table S2.".
#' - A list or a range with another number of items.
#' - A pointer or a list with a display that has no title in one of the drafts.
#' - A pointer or a list with a display whose title one of the drafts has twice in the figures, or
#'   twice in the tables.
#' - The order in a list, such as "Tables S1 and S2", also with the word "respectively".
#'
#' When the old title is gone and the new title is new, the display can be the same one with other
#' words in its title. When both displays kept their numbers, the author gave the pointer another
#' display. Both are no fault, and the PASS line names the pointer for a reader. The rule
#' does not find a pointer that was wrong in the draft before. With one draft it gives SKIP.
#'
#' @section The pages of a Word file:
#' The rule `word_pages` reads each Word file of [render_built()] and [make_checklists()] in the
#' newest draft. It does not read the Word file of a coauthor. LibreOffice converts a copy to a
#' PDF, so the file does not change. The rule gives one FAIL for each of these faults, with the
#' file and the page:
#' - A number of a table is split over lines. The line names the table and the column.
#' - A word is outside the margins of its page. In a table, the line names the column too.
#' - A page is blank.
#' - A table or a figure is on the page of the one that it directly follows. [render_built()]
#'   starts a new page between them, so render an older draft again.
#'
#' The rule needs the program `soffice` of LibreOffice. It also needs `pdftotext`, `pdffonts` and
#' `pdftoppm` of poppler-utils. Each MUST be on the `PATH`. Without one of them, the rule gives
#' SKIP and names it. It also gives SKIP, with the reason, for a file whose pages were not all
#' read:
#' - A program ends with an error, or needs more than `seconds` seconds. The default is 120.
#' - A page has no image, or the programs do not agree on the number of pages.
#' - More than half of the cells of a table, or of the other text, are on no page. When fewer
#'   cells are missing, each line on the file names the table.
#'
#' The first line of each of the two rules also names each other file with such a reason or such a
#' table.
#'
#' A computer without the font of a text gives LibreOffice another font. The lines can then
#' break at other places than in Word. The rule `word_pages_font` has the findings that can come
#' from this, at the level `warn`:
#' - A split number or a word outside the margins, when the font of its table or its paragraph is
#'   missing.
#' - A blank page, when the font of the body text is missing.
#'
#' Look at that page in Word. A font with the same widths, such as Liberation Sans for Arial, does not change the lines,
#' so the fault stays a FAIL. The line names both fonts. When a font of the PDF
#' can be there for more than one reason, the line says "probably with" and names all fonts of the
#' PDF.
#'
#' A number with a no-break space or a thin space between groups of three digits is one number.
#' The rule finds a figure by its caption, so it does not check a figure without one for a shared
#' page. [render_built()] gives such a figure a page of its own. The rule does not find an interval
#' that breaks between its two numbers. LibreOffice is not Word, so a page can still differ there.
#'
#' @param stage The stages of the rules: one or more of `"H"` and `"M"`.
#'   The rules of `"H"` come first, whatever the order of `stage`.
#' @return A named list of [checkit::rule()] entries: 4 rules of stage
#'   `"H"`, then 26 rules of stage `"M"`, each of the selected stages.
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
          "each md5 value of source_md5 in the manifest of ",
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
    "each .qs2 file that the sources of the newest draft folder ",
    entry$draft,
    " name is the blocks file of its record"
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
      paste(
        "the newest draft is not older than the values and the code of the",
        "blocks"
      ),
      paste0(
        "render the draft again with writeit::render_built(), in a new folder ",
        "when the draft is frozen"
      )
    ),
    drawings_current = checkit::rule(
      rule_drawings_current,
      function(entry) {
        return(paste0(
          "each figure and table of ",
          entry$output,
          " is one of a block, and is not older than its values and its code"
        ))
      },
      paste0(
        "draw the figures and the tables again with writeit::draw_blocks(), ",
        "or move a file that no block has out of the output folder"
      )
    ),
    image_paths = checkit::rule(
      rule_image_paths,
      paste(
        "each image of the newest draft is a file at the top of the draft"
      ),
      paste0(
        "declare the image as a writeit::figure() or a writeit::external() of ",
        "a block, give it the path ../<name> in the .qmd file, and render the ",
        "draft again with writeit::render_built()"
      )
    ),
    word_pages = checkit::rule(
      rule_word_pages,
      "the pages of the newest draft have no fault",
      paste0(
        "give the table more room, such as landscape = TRUE of ",
        "writeit::word_table(), and render the draft again with ",
        "writeit::render_built(), which starts a new page between two displays"
      )
    ),
    word_pages_font = checkit::rule(
      rule_word_pages_font,
      pass_word_pages_font,
      "look at the page in Word, or install the font of the document"
    ),
    real_values_used = checkit::rule(
      rule_from_yaml(rule_real_values_used),
      paste(
        "the newest draft has no fake values while real values of its version",
        "exist"
      ),
      paste0(
        "read the real values in the .qmd files, draw with ",
        "writeit::draw_blocks(), and render the draft again with ",
        "writeit::render_built()"
      )
    ),
    draft_is_real = checkit::rule(
      rule_draft_is_real,
      "the newest draft has no fake values",
      "make the real values, and render the draft again with them"
    ),
    built_reads_own_version = checkit::rule(
      rule_built_reads_own_version,
      pass_built_reads_own_version,
      paste(
        "write the whole path of that blocks file, relative to resources/, in a",
        "file at the top of resources/, or",
        "render the draft again with the blocks file that it reads as",
        "blocks_values of writeit::render_built()"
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
        "every output name has a number or is a nonum_ file that is no",
        "workbook, every sheet name has a number, and the manuscript cites",
        "each series in the order 1, 2, 3"
      ),
      paste0(
        "rename the output file or the sheet by the scheme of ",
        "?writeit::writeit_rules",
        ", or renumber the figures and the tables of the outputs and of the ",
        "manuscript in the order of their first citation, and put the ",
        "displays in that order"
      )
    ),
    display_names = checkit::rule(
      rule_from_yaml(rule_display_names),
      "the names of each set have one order in each table",
      paste(
        "give the formatter of the table the order of the set, or correct the",
        "set in the config file"
      ),
      check_params = check_names_param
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
          " section of the manuscript holds no interval, no p-value, no ",
          "number with three or more significant digits and no number with a ",
          "number in brackets of a block"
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
    ),
    document_sections = checkit::rule(
      rule_from_yaml(rule_document_sections),
      "each listed document has its sections within their limits",
      paste(
        "write, move or shorten the section, or change the list of the document",
        "in the config file"
      ),
      check_params = check_documents_param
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
# draft (R/text_checks.R, R/cross_references.R and R/pointers_kept.R).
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
    ),
    pointers_kept = checkit::rule(
      rule_from_yaml(rule_pointers_kept),
      "each pointer names the same display as in the draft before",
      "give the pointer the number that its display has now"
    ),
    display_text_length = checkit::rule(
      rule_from_yaml(rule_display_text_length),
      "no caption, note or legend of the newest draft has more words than its limit",
      "cut what a reader does not need to read the display",
      check_params = check_text_limits
    )
  ))
}

# The rule function `fn` for the runner, with each argument as the rule
# function needs it. The runner reads a YAML map as a named list, an empty
# sequence, such as `keys: []`, as an empty list, and `rendered: true` as the text "true".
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
