# Read the blocks file

`read_blocks()` reads the values that
[`write_blocks()`](https://www.rwhite.no/writeit/reference/write_blocks.md)
wrote. It stops when the results file or the code of the blocks changed
after the write.

## Usage

``` r
read_blocks(path, blocks_file, results_file = NULL, blocks_only = FALSE)
```

## Arguments

- path:

  The path of the blocks file.

- blocks_file:

  The path of the R file that assigns `blocks`. `read_blocks()` parses
  this file and does not run it.

- results_file:

  `NULL`, or the path of the results file that the values come from.
  `NULL` takes the file that the stamp names.

- blocks_only:

  `TRUE` for a project that has the blocks file and no results file,
  because the results stay on a server. An absent `results_file` then
  does not stop. A `results_file` that is there is compared also with
  `TRUE`. A stamp without `results_md5` needs `TRUE`.

## Value

The values: the list that
[`write_blocks()`](https://www.rwhite.no/writeit/reference/write_blocks.md)
wrote, with the stamp as its attribute `writeit_blocks`.

## Details

`read_blocks()` compares the stamp of the values, see
[`blocks_stamp()`](https://www.rwhite.no/writeit/reference/blocks_stamp.md),
with the files on the disk. It stops in each of these cases:

- `path` is absent, or its values have no stamp or a stamp that is not
  valid.

- The names of the values are not the names of the blocks with a `fn` in
  `blocks_file`. A block with only an
  [`external()`](https://www.rwhite.no/writeit/reference/external.md)
  has no value. The order does not count, so a block MAY move in the
  list `blocks`.

- The digest of the value code in `blocks_file` is not `code_md5`.

- The md5 of `results_file` is not `results_md5`.

- `results_file` is absent, and `blocks_only` is `FALSE`.

- The stamp has no `results_md5`, and `blocks_only` is `FALSE`.

`read_blocks()` does not compare the analysis files with `source_md5`.
The rule `results_current` of
[`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
and
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
do.

Then run
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
again. The same check serves
[`write_blocks()`](https://www.rwhite.no/writeit/reference/write_blocks.md),
[`txt()`](https://www.rwhite.no/writeit/reference/txt.md),
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md),
[`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
and the rule `check_blocks`.

When the element `fake` of the stamp is `TRUE`, `read_blocks()` marks a
knitr document. It puts `**FAKE DATA**` at the top of the output, after
a YAML header. A document gets the mark once. Outside knitr,
`read_blocks()` adds no mark.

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
    "  estimates = writeit::block(",
    "    function(results) return(results$estimates),",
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
  list(estimates = data.frame(est = 0.8, lo = 0.46, hi = 1.16)),
  results_file,
  version = "v001",
  source_md5 = c(run.R = unname(tools::md5sum(run)))
)
path <- file.path(folder, "blocks.qs2")
make_blocks(results_file, blocks_file, path, home = folder)
read_blocks(path, blocks_file)$estimates
#>   est   lo   hi
#> 1 0.8 0.46 1.16
unlink(folder, recursive = TRUE)
```
