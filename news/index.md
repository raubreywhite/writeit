# Changelog

## writeit 2026.12.7

- The article “Writing a manuscript” and the README name the rule set
  `writeit_2026_12_04`. The article names the four new rules of that set
  where it describes the checks. It names
  [`text_notes()`](https://www.rwhite.no/writeit/reference/text_notes.md),
  [`cross_references()`](https://www.rwhite.no/writeit/reference/cross_references.md)
  and
  [`make_styles_docx()`](https://www.rwhite.no/writeit/reference/make_styles_docx.md)
  where it describes the checks, the pointer sweep and `reference.docx`.
- New
  [`make_styles_docx()`](https://www.rwhite.no/writeit/reference/make_styles_docx.md)
  writes a Pandoc `reference.docx` with the styles, theme and fonts of a
  coauthor’s `.docx` file. It adds the Pandoc styles that the file
  lacks, 9 pt tables with full cell borders and the red character style
  `Note`.
- The rule set `writeit_2026_12_04` adds the rule
  `cross_references_found`, which fails a pointer such as “Table S3” or
  “Fig. 4” to an item with no caption or heading. New
  [`cross_references()`](https://www.rwhite.no/writeit/reference/cross_references.md)
  lists each pointer of `.md` files beside the title of its item.
- New rule set `writeit_2026_12_04` adds the rules `no_em_dash`,
  `no_list_lines` and `no_internal_names`, which check the `.md` files
  of the newest draft. New
  [`text_notes()`](https://www.rwhite.no/writeit/reference/text_notes.md)
  lists the unfinished markers, the mannered words and the corrective
  contrasts of `.md` files for a human read.
- With a draft and no finding, the PASS lines of `built_layout`,
  `built_outputs_current` and `built_reads_own_version` now name the
  newest draft folder, such as `manuscript/built/v001_m01`. Before, they
  printed the template `manuscript/built/{version}`. No status changes.

## writeit 2026.12.6

- New article “Writing a manuscript” on the site, on how to write a
  manuscript from an analysis with writeit.
- The rules `built_layout`, `built_outputs_current` and
  `built_reads_own_version` now give SKIP with “there is no draft” when
  no draft folder matches, in place of PASS. The status of a project
  with a draft does not change.

## writeit 2026.12.5

- The error of
  [`read_guidelines()`](https://www.rwhite.no/writeit/reference/read_guidelines.md)
  for a bad checklist file now names the help page
  [`?read_guidelines`](https://www.rwhite.no/writeit/reference/read_guidelines.md).

## writeit 2026.12.4

- New
  [`plot_dag()`](https://www.rwhite.no/writeit/reference/plot_dag.md),
  [`plot_path_model()`](https://www.rwhite.no/writeit/reference/plot_path_model.md)
  and
  [`panel_numbers()`](https://www.rwhite.no/writeit/reference/panel_numbers.md)
  draw a causal diagram, a fitted path diagram and a table of numbers
  under a figure. On the inputs of the tests of pbn 2026.12.20, they
  give the layer data and the errors that pbn gives.
- New
  [`read_guidelines()`](https://www.rwhite.no/writeit/reference/read_guidelines.md)
  reads the checklist files `guidelines/*.yml` of a project. The
  argument `keys` names the item keys that an entry MAY have beyond the
  base schema.
- The error of
  [`block()`](https://www.rwhite.no/writeit/reference/block.md) for a
  bad item now gives the example `"guide:1a"` in place of
  `"strobe:13a"`.
- New
  [`copy_outputs()`](https://www.rwhite.no/writeit/reference/copy_outputs.md),
  [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  and
  [`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
  build a draft folder. On the inputs of the tests of pbn 2026.12.20,
  they write the files that pbn writes.
- New
  [`freeze_built()`](https://www.rwhite.no/writeit/reference/freeze_built.md)
  writes a manifest of each file of a complete draft with
  [`checkit::freeze()`](https://www.rwhite.no/checkit/reference/freeze.html).
  After it,
  [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md),
  [`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
  and
  [`freeze_built()`](https://www.rwhite.no/writeit/reference/freeze_built.md)
  stop on that draft.
- [`writeit_messages()`](https://www.rwhite.no/writeit/reference/writeit_messages.md)
  gives 2 more texts: `make_checklists` and `render_built`.
- checkit moves from Suggests to Imports, at version 2026.12.4 or later.
- New internal rules `built_layout`, `built_outputs_current`,
  `built_reads_own_version` and `draft_names` check the newest draft
  folder and the names of the drafts.
  [`writeit_messages()`](https://www.rwhite.no/writeit/reference/writeit_messages.md)
  gives 1 more text: `copy_outputs`.
- New internal rules `display_numbering`, `no_plot_title`,
  `no_plot_subtitle` and `no_plot_caption` check the numbers of the
  figures and tables and the figure code. On the inputs of the tests of
  pbn 2026.12.20, they give the findings that pbn gives.
- New internal rules `methods_no_results` and `limitations_heading`
  check the text of the newest draft. The Methods section holds no
  formatted block value, and the Discussion section has a heading on the
  limitations.
- New internal rules `results_contract`, `results_current`,
  `blocks_list` and `check_blocks` check the results files, the blocks
  file and the values of the blocks of the newest label. A missing
  results file or values file gives SKIP.
  [`writeit_messages()`](https://www.rwhite.no/writeit/reference/writeit_messages.md)
  gives 2 more texts: `source_md5_out` and `block_needed`.
- New
  [`writeit_rules()`](https://www.rwhite.no/writeit/reference/writeit_rules.md)
  gives the 16 rules of writeit as a checkit registry. New
  [`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
  and
  [`check_manuscript()`](https://www.rwhite.no/writeit/reference/check_manuscript.md)
  run them with the 12 general rules of checkit, in one call of
  [`checkit::check_folder()`](https://www.rwhite.no/checkit/reference/check_folder.html).
  The rule set `writeit_2026_12_03` gives each rule its level and
  parameters.
  [`writeit_messages()`](https://www.rwhite.no/writeit/reference/writeit_messages.md)
  gives 4 more texts: `check_all`, `check_help`, `guidelines_help` and
  `rules_help`.
- The rule `blocks_list` takes the parameter `others`, the globs of the
  other code files. It never counts the run script `script` among them,
  so each use there gives one finding.

## writeit 2026.12.3

- First version: the package frame.
- New
  [`check_results()`](https://www.rwhite.no/writeit/reference/check_results.md)
  checks a results object on 6 rules and gives PASS, FAIL or SKIP for
  each. New
  [`writeit_messages()`](https://www.rwhite.no/writeit/reference/writeit_messages.md)
  gives the texts that name a function in a finding.
- New
  [`write_results()`](https://www.rwhite.no/writeit/reference/write_results.md)
  adds a manifest to a results object and writes it with qs2. It writes
  no file when
  [`check_results()`](https://www.rwhite.no/writeit/reference/check_results.md)
  gives a FAIL.
- New [`block()`](https://www.rwhite.no/writeit/reference/block.md),
  [`check_blocks()`](https://www.rwhite.no/writeit/reference/check_blocks.md),
  [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md),
  [`write_blocks()`](https://www.rwhite.no/writeit/reference/write_blocks.md)
  and
  [`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md)
  declare and check the blocks, write their raw values to a blocks file,
  and read that file.
  [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
  writes no file when a block fails.
- New [`txt()`](https://www.rwhite.no/writeit/reference/txt.md) formats
  the raw value of a block with a project formatter or a house
  formatter, and returns one cell as a string. New
  [`house_formatters()`](https://www.rwhite.no/writeit/reference/house_formatters.md)
  gives the 5 house formatters `ci`, `p`, `effect`, `n_pct` and
  `mean_sd`.
