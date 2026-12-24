# Draw the figures and write the tables of the blocks

`draw_blocks()` draws each
[`figure()`](https://www.rwhite.no/writeit/reference/figure.md) and
writes each
[`table_sheet()`](https://www.rwhite.no/writeit/reference/table_sheet.md)
of `blocks_file` from the values of the blocks file. It reads the values
with
[`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md),
so it stops when the results file or the value code changed after
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
wrote them. It also stops when an analysis file changed.

## Usage

``` r
draw_blocks(
  path,
  blocks_file,
  output,
  formatters_file = NULL,
  results_file = NULL,
  blocks_only = FALSE,
  home = "."
)
```

## Arguments

- path:

  The path of the blocks file that
  [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
  wrote.

- blocks_file:

  The path of the R file that assigns `blocks`. `draw_blocks()` runs
  this file, because it needs the figure functions.

- output:

  The output folder, such as `"results/v001/output"`. `draw_blocks()`
  creates it when it is missing.

- formatters_file:

  The file of the project formatters, as in
  [`txt()`](https://www.rwhite.no/writeit/reference/txt.md). They format
  the tables, and a figure can call them.

- results_file, blocks_only:

  As in
  [`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md).

- home:

  As in
  [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md).
  The stamp gives `source_md5`, so `draw_blocks()` needs no results file
  for them. The path `file` of an
  [`external()`](https://www.rwhite.no/writeit/reference/external.md) is
  relative to it too.

## Value

The paths of the files of the figures and the tables, also of those that
it did not write again, in radix order, invisibly. `character(0)` when
no block has a figure or a table.

## Details

A definition of `blocks.R` is drawing code when its name starts with
`draw_`, in any case, such as `draw_theme()` or `DRAW_COLOURS`. Each
other definition is value code.

`draw_blocks()` writes these files into `output`:

- `<name>.pdf` or `<name>.png` for each figure, such as
  `fig_2_timing.pdf`.

- `data_behind_figures.xlsx`, with the raw value of each block with a
  figure, as the sheet `<name>`. A list gives one sheet
  `<name>.<element>` for each data.frame.

- `tables.xlsx`, with the formatted value of each block with a table, as
  the sheet `tab_N_<name>`.

- `<name>_external.txt` for each
  [`external()`](https://www.rwhite.no/writeit/reference/external.md),
  and its image when it has one.

Each PNG and PDF has a white background, also with
[`ggplot2::theme_void()`](https://ggplot2.tidyverse.org/reference/ggtheme.html).

In both workbooks, the header is bold and stays in view. Each column is
as wide as its longest text, from 8 to 60 characters, and a longer text
wraps.

In both workbooks, `NA` and `NaN` give an empty cell, and `Inf` and
`-Inf` give the text `Inf` and `-Inf`. The blocks file keeps the raw
value.

It writes a workbook only when a block needs a sheet of it. It draws
each new file first, so a stop on a figure or a table changes no file in
`output`.

When the element `fake` of the stamp is `TRUE`, each figure has the
label "FAKE DATA". The name of each figure and workbook then starts with
`fake_data_`, such as `fake_data_fig_2_timing.pdf` and
`fake_data_tables.xlsx`. When real values replace the fake ones, the
next call removes the files with that prefix. A sheet has no label and
no prefix.

**How it knows its own files.** `draw_blocks()` writes a record beside
the output folder, `<output>.drawn.tsv`, such as
`results/v001/output.drawn.tsv`. The record has one line for each figure
file, and for each figure or table of a workbook. A line gives the file,
its md5, the figure or the sheet, and a digest. The next call writes
over or removes a file only when the file still has the md5 of the
record. It removes each file that no block names any more, so a new
number of a figure leaves no file with the old number.

**When it writes a file again.** The digest of a figure or a table
covers:

- the raw value of the block.

- the code of `figure`, or the code of `table` and the name of the
  formatter.

- each function and constant of `blocks_file` and of the project
  formatters.

- `source_md5`, `run_all` and `fake` of the stamp.

- for a PDF, the name of its device.

- for a PNG and a PDF, the background, and for a workbook, the rule on
  undefined values.

The digest of an
[`external()`](https://www.rwhite.no/writeit/reference/external.md)
covers its name, its note, its path and the bytes of its image, and
nothing else.

`draw_blocks()` writes a file only when a digest changed or the file is
absent. So a second call without a change leaves each file as it is.
That also holds after a new run of the analysis with the same values:
the date and the md5 of the results file are not in a digest. The rule
`drawings_current` of
[`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
fails a file with an old digest.

The digest does not cover a house formatter or a package. After a change
of one, delete the files and call `draw_blocks()` again.

`draw_blocks()` stops before it changes a file, and names the file, in
these cases:

- A file of the record has another md5, because something else changed
  or replaced it.

- A file with a name that it needs is there, and the record does not
  name it.

Then move or delete that file. The analysis MUST NOT write a
`tables.xlsx` or a `data_behind_figures.xlsx` into `output`. The rule
`drawings_current` fails such a workbook when no block needs it. A file
that is open in Excel and saved there has another md5 too.

Run
[`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
after `draw_blocks()` to give a draft the new files.

## See also

Other blocks:
[`bin_counts()`](https://www.rwhite.no/writeit/reference/bin_counts.md),
[`block()`](https://www.rwhite.no/writeit/reference/block.md),
[`blocks_stamp()`](https://www.rwhite.no/writeit/reference/blocks_stamp.md),
[`check_blocks()`](https://www.rwhite.no/writeit/reference/check_blocks.md),
[`external()`](https://www.rwhite.no/writeit/reference/external.md),
[`figure()`](https://www.rwhite.no/writeit/reference/figure.md),
[`house_formatters()`](https://www.rwhite.no/writeit/reference/house_formatters.md),
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md),
[`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md),
[`table_sheet()`](https://www.rwhite.no/writeit/reference/table_sheet.md),
[`txt()`](https://www.rwhite.no/writeit/reference/txt.md),
[`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md),
[`write_blocks()`](https://www.rwhite.no/writeit/reference/write_blocks.md)

## Examples

``` r
folder <- tempfile()
dir.create(folder)
blocks_file <- file.path(folder, "blocks.R")
writeLines(
  c(
    "blocks <- list(",
    "  timing = writeit::block(",
    "    function(results) return(results$timing),",
    "    figure = writeit::figure(\"fig_2_timing\", function(x) {",
    "      return(ggplot2::ggplot(x, ggplot2::aes(week, est)) +",
    "        ggplot2::geom_point())",
    "    }, formats = \"png\")",
    "  )",
    ")"
  ),
  blocks_file
)
results_file <- file.path(folder, "results.qs2")
run <- file.path(folder, "run.R")
writeLines("# The run script.", run)
write_results(
  list(timing = data.frame(week = 1:3, est = c(0.2, 0.5, 0.4))),
  results_file,
  version = "v001",
  source_md5 = c(run.R = unname(tools::md5sum(run)))
)
path <- file.path(folder, "blocks.qs2")
make_blocks(results_file, blocks_file, path, home = folder)
output <- file.path(folder, "output")
basename(draw_blocks(path, blocks_file, output, home = folder))
#> [1] "data_behind_figures.xlsx" "fig_2_timing.png"        
unlink(folder, recursive = TRUE)
```
