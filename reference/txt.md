# Give one formatted number of a block

`txt()` formats the raw value of a block from the blocks file and
returns one cell as a string. The text of a paper calls it for each
number.

## Usage

``` r
txt(
  name,
  row = 1,
  col = NULL,
  path,
  blocks_file,
  formatters_file = NULL,
  results_file = NULL,
  blocks_only = FALSE
)
```

## Arguments

- name:

  One string: the name of the block.

- row:

  One whole number of 1 or more: the row of the formatted value.

- col:

  `NULL`, or the name or the number of a column. Give it only when the
  formatter returns a data.frame. `NULL` takes the one column of a
  data.frame with one column.

- path:

  The path of the blocks file that
  [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
  wrote.

- blocks_file:

  The path of the R file that assigns `blocks`. `txt()` parses this file
  and does not run it.

- formatters_file:

  The path of the R file of the project formatters. `NULL` takes
  `formatters.R` beside `blocks_file` when it is there.

- results_file, blocks_only:

  As in
  [`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md).

## Value

One string.

## Details

`txt()` does these steps, in this order:

1.  It parses `blocks_file`, which MUST have the shape of
    [`blocks_stamp()`](https://www.rwhite.no/writeit/reference/blocks_stamp.md)
    and hold a block `name`. The message on another shape gives the
    line.

2.  It reads the values with
    [`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md)
    from `path`. So it stops when the results file or the value code
    changed after
    [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
    wrote `path`.

3.  It takes the formatter `format` from the file of project formatters,
    and else from
    [`house_formatters()`](https://www.rwhite.no/writeit/reference/house_formatters.md).

4.  It calls the formatter on the raw value of `name`. The formatter
    MUST return a data.frame, or a character vector with one string for
    each row of the raw value.

5.  It returns the cell of `row` and `col`.

`txt()` stops when one of these steps fails. It also stops in these
cases:

- The block has no `format` or no `fn`, so it has no text form.

- The raw value holds a formatted number, as in
  [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md).

- The cell is not a string.

`txt()` formats at each call, so a change of a formatter needs no new
blocks file. The R session keeps `blocks_file`, `formatters_file` and
the values in memory, each with the md5 of its bytes. Each call compares
the md5, so a changed file is read again.

## The file of project formatters

The top level of the file holds only assignments of a function or a
constant, each name once. A constant has the form of
[`blocks_stamp()`](https://www.rwhite.no/writeit/reference/blocks_stamp.md).
A block names a function that takes its raw value. The other functions
are helpers, and a figure MAY call each one. A project formatter wins
over the house formatter of the same name. `txt()`,
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md),
[`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
and the rules of
[`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
read this file, and stop or fail on another shape with the line.

## See also

Other blocks:
[`bin_counts()`](https://www.rwhite.no/writeit/reference/bin_counts.md),
[`block()`](https://www.rwhite.no/writeit/reference/block.md),
[`blocks_stamp()`](https://www.rwhite.no/writeit/reference/blocks_stamp.md),
[`check_blocks()`](https://www.rwhite.no/writeit/reference/check_blocks.md),
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md),
[`external()`](https://www.rwhite.no/writeit/reference/external.md),
[`figure()`](https://www.rwhite.no/writeit/reference/figure.md),
[`house_formatters()`](https://www.rwhite.no/writeit/reference/house_formatters.md),
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md),
[`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md),
[`table_sheet()`](https://www.rwhite.no/writeit/reference/table_sheet.md),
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
    "  effect = writeit::block(",
    "    function(results) return(results$effect),",
    "    format = \"ci\"",
    "  )",
    ")"
  ),
  blocks_file
)
results_file <- file.path(folder, "results.qs2")
run <- file.path(folder, "run.R")
writeLines("# The run script.", run)
write_results(
  list(effect = data.frame(est = 0.8, lo = 0.46, hi = 1.16)),
  results_file,
  version = "v001",
  source_md5 = c(run.R = unname(tools::md5sum(run)))
)
path <- file.path(folder, "blocks.qs2")
make_blocks(results_file, blocks_file, path, home = folder)
txt("effect", path = path, blocks_file = blocks_file)
#> [1] "0.80 (95% CI 0.46 to 1.16)"
unlink(folder, recursive = TRUE)
```
