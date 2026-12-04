# Changelog

## writeit (development version)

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
