# Draw the figures and write the tables of the blocks

`draw_blocks()` draws each
[`figure()`](https://www.rwhite.no/writeit/reference/figure.md) and
writes each
[`table_sheet()`](https://www.rwhite.no/writeit/reference/table_sheet.md)
of `blocks_file` from the values of the blocks file. It reads the values
with
[`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md),
so it stops when the results file or the code of the blocks changed
after
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
wrote them.

## Usage

``` r
draw_blocks(
  path,
  blocks_file,
  output,
  formatters_file = NULL,
  envir = globalenv(),
  results_file = file.path(dirname(path), "results.qs2"),
  blocks_only = FALSE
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
  the tables.

- envir:

  The environment that is the parent of the environment in which
  `blocks_file` runs. A figure can call each function that `envir` holds
  or finds.

- results_file, blocks_only:

  As in
  [`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md).

## Value

The paths of the files of the figures and the tables, also of those that
it did not write again, in radix order, invisibly. `character(0)` when
no block has a figure or a table.

## Details

`draw_blocks()` writes these files into `output`:

- `<name>.pdf` or `<name>.png` for each figure, such as
  `fig_2_timing.pdf`.

- `data_behind_figures.xlsx`, with the raw value of each block with a
  figure, as the sheet `<name>`.

- `tables.xlsx`, with the formatted value of each block with a table, as
  the sheet `tab_N`.

It writes a workbook only when a block needs a sheet of it. It draws
each new file first, so a stop on a figure or a table changes no file in
`output`.

When the element `fake` of the stamp is `TRUE`, each figure has the
label "FAKE DATA". A sheet has no label.

**How it knows its own files.** `draw_blocks()` writes a record beside
the output folder, `<output>.drawn.tsv`, such as
`results/v001/output.drawn.tsv`. The record has one line for each figure
file and for each sheet of a workbook. A line gives the file, its md5,
the figure or the sheet, and a digest. The next call writes over or
removes a file only when the file still has the md5 of the record. It
removes each file that no block names any more, so a new number of a
figure leaves no file with the old number.

**When it writes a file again.** Each digest covers the value of the
block. The digest of a figure also covers the code of `figure` and the
functions of `blocks_file`. The digest of a table also covers the code
of `table`, the name of the formatter and the functions of the project
formatters. `draw_blocks()` writes a file only when a digest changed or
the file is absent. So a second call without a change leaves each file
as it is. The rule `draft_current` of
[`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
fails a file with an old digest.

The digest does not cover a function of another file, a house formatter
or a package. After a change of one, delete the files and call
`draw_blocks()` again.

`draw_blocks()` stops before it changes a file, and names the file, in
these cases:

- A file of the record has another md5, because something else changed
  or replaced it.

- A file with a name that it needs is there, and the record does not
  name it.

Then move or delete that file. So the analysis MUST NOT write a
`tables.xlsx` or a `data_behind_figures.xlsx` into `output` when a block
needs the same workbook. A file that is open in Excel and saved there
has another md5 too.

Run
[`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
after `draw_blocks()` to give a draft the new files.

## See also

Other blocks:
[`bin_counts()`](https://www.rwhite.no/writeit/reference/bin_counts.md),
[`block()`](https://www.rwhite.no/writeit/reference/block.md),
[`blocks_stamp()`](https://www.rwhite.no/writeit/reference/blocks_stamp.md),
[`check_blocks()`](https://www.rwhite.no/writeit/reference/check_blocks.md),
[`figure()`](https://www.rwhite.no/writeit/reference/figure.md),
[`house_formatters()`](https://www.rwhite.no/writeit/reference/house_formatters.md),
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md),
[`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md),
[`table_sheet()`](https://www.rwhite.no/writeit/reference/table_sheet.md),
[`txt()`](https://www.rwhite.no/writeit/reference/txt.md),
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
    "    })",
    "  )",
    ")"
  ),
  blocks_file
)
results_file <- file.path(folder, "results.qs2")
write_results(
  list(timing = data.frame(week = 1:3, est = c(0.2, 0.5, 0.4))),
  results_file,
  version = "v001",
  source_md5 = c(run.R = "fedcba9876543210fedcba9876543210")
)
path <- file.path(folder, "blocks.qs2")
make_blocks(results_file, blocks_file, path)
basename(draw_blocks(path, blocks_file, file.path(folder, "output")))
#> [1] "data_behind_figures.xlsx" "fig_2_timing.pdf"        
unlink(folder, recursive = TRUE)
```
