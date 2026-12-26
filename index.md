# writeit

# writeit

writeit defines the files that pass from an analysis to its paper. The
analysis writes a results file with a manifest, and a check reads them.
Blocks turn the results into a file of numbers, and the paper reads its
numbers there.

## What it holds

Results:

- [`write_results()`](https://www.rwhite.no/writeit/reference/write_results.md):
  write a results file with its manifest.
- [`check_results()`](https://www.rwhite.no/writeit/reference/check_results.md):
  check a results object against the contract.

Blocks:

- [`block()`](https://www.rwhite.no/writeit/reference/block.md): declare
  a block of numbers for the paper.
- [`check_blocks()`](https://www.rwhite.no/writeit/reference/check_blocks.md):
  check a list of blocks.
- [`figure()`](https://www.rwhite.no/writeit/reference/figure.md) and
  [`table_sheet()`](https://www.rwhite.no/writeit/reference/table_sheet.md):
  declare the figure or the table of a block.
- [`external()`](https://www.rwhite.no/writeit/reference/external.md):
  declare a figure or a table that a person made.
- [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md):
  make the values of the blocks and write the blocks file.
- [`blocks_stamp()`](https://www.rwhite.no/writeit/reference/blocks_stamp.md):
  make the stamp that binds the values to the results and the code.
- [`write_blocks()`](https://www.rwhite.no/writeit/reference/write_blocks.md):
  write the blocks file with its stamp.
- [`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md):
  read the blocks file, and stop when the results or the code changed.
- [`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md):
  draw the figures and write the tables of the blocks.
- [`bin_counts()`](https://www.rwhite.no/writeit/reference/bin_counts.md):
  count the values of each bin.
- [`txt()`](https://www.rwhite.no/writeit/reference/txt.md): give one
  formatted number of a block.
- [`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md):
  write a finished Word table from a block or a data.frame.
- [`house_formatters()`](https://www.rwhite.no/writeit/reference/house_formatters.md):
  give the house formatters. A project adds its own in `formatters.R`
  beside `blocks.R`.

Figures:

- [`plot_dag()`](https://www.rwhite.no/writeit/reference/plot_dag.md):
  draw a causal diagram as boxes and arrows.
- [`plot_path_model()`](https://www.rwhite.no/writeit/reference/plot_path_model.md):
  draw a fitted path diagram with an estimate on each arrow.
- [`panel_numbers()`](https://www.rwhite.no/writeit/reference/panel_numbers.md):
  draw a table of numbers under a figure with the same x scale.

Guidelines:

- [`get_guideline()`](https://www.rwhite.no/writeit/reference/get_guideline.md):
  list the reporting checklists of
  <https://www.rwhite.no/guidelines.html>, or download one into
  `guidelines/` of a project.
- [`read_guidelines()`](https://www.rwhite.no/writeit/reference/read_guidelines.md):
  read the checklist files of a project, and stop when a file breaks the
  checklist schema.

Drafts:

- [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md):
  copy the output files into a draft folder, and render its `.qmd` files
  to `.docx` files with Quarto.
- [`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md):
  write the filled-in checklist of each reporting guideline for a draft.
- [`freeze_built()`](https://www.rwhite.no/writeit/reference/freeze_built.md):
  write a manifest of the md5 of each file of a complete draft.

Rules:

- [`writeit_rules()`](https://www.rwhite.no/writeit/reference/writeit_rules.md):
  give the rules of writeit as a checkit registry.
- [`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md):
  check a project against the rules of writeit and the general rules of
  checkit.
- [`check_manuscript()`](https://www.rwhite.no/writeit/reference/check_manuscript.md):
  check a project without the rules of the handover from the analysis.

Text:

- [`text_notes()`](https://www.rwhite.no/writeit/reference/text_notes.md):
  list each line of `.md` files with an unfinished marker, a word that
  often marks mannered prose, a corrective contrast or a reader
  instruction.
- [`cross_references()`](https://www.rwhite.no/writeit/reference/cross_references.md):
  list each pointer of `.md` files to a table, a figure or a
  supplementary item, beside the title of the item.
- [`make_styles_docx()`](https://www.rwhite.no/writeit/reference/make_styles_docx.md):
  write a Pandoc `reference.docx` with the styles, theme and fonts of a
  coauthor’s `.docx` file.

Coauthor files:

- [`track_edits()`](https://www.rwhite.no/writeit/reference/track_edits.md):
  make tracked edits and replies to comments in a coauthor’s `.docx`
  file, from a YAML file of edits.
- [`check_tracked_edits()`](https://www.rwhite.no/writeit/reference/check_tracked_edits.md):
  check that the new file holds these edits and no other change.

A build runs
[`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md),
then
[`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md),
then
[`freeze_built()`](https://www.rwhite.no/writeit/reference/freeze_built.md).
After the freeze, each of the three stops on that draft.

writeit assumes no folder layout. A project passes its own paths as
arguments.

## Check a project

Put the file `writeit.yml` with this one line in the top folder of the
project:

``` yaml
extends: writeit_2026_12_22
```

Then run the check from that folder:

``` r
writeit::check_all()
```

It prints one line for each rule. Outside an interactive session, a FAIL
quits R with status 1.

## How to write a manuscript

The article [Writing a
manuscript](https://www.rwhite.no/writeit/articles/writing-a-manuscript.html)
gives the rules, and names the article and the section for each task.
For an AI agent, change `.html` to `.md` in the address of an article.

## Installation

``` r
pak::pak("raubreywhite/writeit")
```
