# Make the values of the blocks and write the blocks file

`make_blocks()` evaluates each block of a blocks file on the results
file. It writes the raw values with
[`write_blocks()`](https://www.rwhite.no/writeit/reference/write_blocks.md),
with a stamp that binds them to the results file and to the code of the
blocks.

## Usage

``` r
make_blocks(results_file, blocks_file, path, envir = globalenv())
```

## Arguments

- results_file:

  The path of the results file, from
  [`write_results()`](https://www.rwhite.no/writeit/reference/write_results.md).
  Its object is the argument of each block function.

- blocks_file:

  The path of an R file that assigns the object `blocks`, a named list
  of blocks.

- path:

  The path of the blocks file to write. The readers look for
  `results.qs2` beside it, unless their argument `results_file` names
  another file.

- envir:

  The environment that is the parent of the environment in which
  `blocks_file` runs. A block can call each function that `envir` holds
  or finds.

## Value

`path`, invisibly.

## Details

`make_blocks()` does these steps, in this order:

1.  It checks the shape of `blocks_file`, see
    [`blocks_stamp()`](https://www.rwhite.no/writeit/reference/blocks_stamp.md),
    and stops before it runs a file of another shape.

2.  It makes the stamp, and reads `results_file`.

3.  It runs `blocks_file` with
    [`sys.source()`](https://rdrr.io/r/base/sys.source.html) in a new
    environment whose parent is `envir`.

4.  It calls the function of each block on the results object, in the
    order of `blocks`. After each call, it sets the options of R back to
    the options before the call. It rounds the value to the `digits` of
    the block.

5.  It stops at the first block that gives an error or an invalid value.
    A block MUST return a data.frame. No character or factor cell of it
    holds a formatted number, such as `"1.2"`, `"5%"` or `"p < 0.05"`.
    The message gives the number and the name of the block.

6.  It calls
    [`write_blocks()`](https://www.rwhite.no/writeit/reference/write_blocks.md)
    with a list of the raw values, named as `blocks` and in its order.

A stop in steps 1 to 5 comes before the write, so `make_blocks()` then
writes no file. No formatter runs: the blocks file holds raw values.

Run `make_blocks()` again after a change of the results file or of a
block function. The readers stop until then. They do not see a change of
a function or a constant in another file. So put a constant that a block
needs inside its function.

## See also

Other blocks:
[`bin_counts()`](https://www.rwhite.no/writeit/reference/bin_counts.md),
[`block()`](https://www.rwhite.no/writeit/reference/block.md),
[`blocks_stamp()`](https://www.rwhite.no/writeit/reference/blocks_stamp.md),
[`check_blocks()`](https://www.rwhite.no/writeit/reference/check_blocks.md),
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md),
[`figure()`](https://www.rwhite.no/writeit/reference/figure.md),
[`house_formatters()`](https://www.rwhite.no/writeit/reference/house_formatters.md),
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
    "  estimates = writeit::block(",
    "    function(results) return(results$estimates),",
    "    format = \"ci\"",
    "  )",
    ")"
  ),
  blocks_file
)
results_file <- file.path(folder, "results.qs2")
write_results(
  list(estimates = data.frame(est = 0.8, lo = 0.46, hi = 1.16)),
  results_file,
  version = "v001",
  source_md5 = c(run.R = "fedcba9876543210fedcba9876543210")
)
path <- file.path(folder, "blocks.qs2")
make_blocks(results_file, blocks_file, path)
read_blocks(path, blocks_file)$estimates
#>   est   lo   hi
#> 1 0.8 0.46 1.16
unlink(folder, recursive = TRUE)
```
