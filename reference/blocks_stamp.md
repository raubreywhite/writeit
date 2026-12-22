# Make the stamp of a blocks file

`blocks_stamp()` gives the stamp that binds block values to the results
file and to the code of the blocks.
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
makes the stamp itself. Call `blocks_stamp()` only to carry the values
through another file, such as a text export from a server, and then give
the stamp to
[`write_blocks()`](https://www.rwhite.no/writeit/reference/write_blocks.md).

## Usage

``` r
blocks_stamp(results_file, blocks_file)
```

## Arguments

- results_file:

  The path of the results file. It MUST have a manifest, as
  [`write_results()`](https://www.rwhite.no/writeit/reference/write_results.md)
  writes.

- blocks_file:

  The path of the R file that assigns `blocks`. `blocks_stamp()` parses
  this file and does not run it.

## Value

A list with these 7 elements:

- `schema`: `1L`, the version of this list.

- `results_md5` and `code_md5`: 32 lower-case hex digits each.

- `version`, `scenario` and `sim`: the elements of the manifest of the
  results file with these names, or `NULL`. A version `NA` gives `NULL`.
  `version` and `scenario` are one string, and `sim` is one whole number
  of 1 or more. The argument `manifest_extra` of
  [`write_results()`](https://www.rwhite.no/writeit/reference/write_results.md)
  adds `scenario` and `sim`.

- `fake`: the element `fake` of the manifest, `TRUE` for fake data, or
  `FALSE` when the manifest has none.

## Details

`results_md5` is the md5 of the bytes of the results file. A results
file written again with the same bytes has the same md5.

`code_md5` is a digest of the code of the blocks, from the parsed
`blocks_file`. It covers each function that the file assigns, and the
arguments `fn` and `digits` of each block, in the order of the file. It
does not cover the names of the blocks, `format`, `items`, `figure`,
`table`, the comments and the line breaks. So a new figure number needs
no new values.
[`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md)
compares the names of the blocks apart from the digest.

## The shape of the blocks file

The digest shows each change of a block only when the file has this
shape:

- The top level holds only assignments `<name> <- function(...)` and one
  assignment `blocks <- list(...)`. It assigns each name once. Comments
  are free.

- Each element of `blocks` has a name of its own and is a call
  [`writeit::block()`](https://www.rwhite.no/writeit/reference/block.md).

- `fn` is `function(...)`, or the name of a function that the file
  assigns before `blocks`.

- `format` is one string. A block with a `figure` and no `table` MAY
  leave it out.

- `items` is one string, or [`c()`](https://rdrr.io/r/base/c.html) of
  one or more strings. `digits` is a number.

- `figure` is a call
  [`writeit::figure()`](https://www.rwhite.no/writeit/reference/figure.md)
  and `table` is a call
  [`writeit::table_sheet()`](https://www.rwhite.no/writeit/reference/table_sheet.md).
  Their arguments are constants or
  [`c()`](https://rdrr.io/r/base/c.html) of constants. The `fn` of a
  figure follows the rule of the `fn` of a block.

- No function has the name `list`, `c`, `function`, `::`, `<-` or `=`.

So a call such as [`library()`](https://rdrr.io/r/base/library.html),
[`source()`](https://rdrr.io/r/base/source.html) or
[`rm()`](https://rdrr.io/r/base/rm.html) and a constant such as `k <- 3`
are not allowed at the top level. Put a constant that a block needs
inside its function.
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md),
`blocks_stamp()`, each reader and the rule `blocks_list` stop or fail on
a file of another shape, and name the line.

**`code_md5` does not cover a function or a constant of another file.**
After a change of one that a block uses, run
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
again.

## The digest in each session

The digest comes from the parsed code and never from a function in
memory. So it is the same in RStudio, Rscript and knitr, on each
platform, and with the line ends LF and CR LF. A number of a function
counts as the text of the file, so a change from `16` to `0x10` gives
another digest.

## See also

Other blocks:
[`bin_counts()`](https://www.rwhite.no/writeit/reference/bin_counts.md),
[`block()`](https://www.rwhite.no/writeit/reference/block.md),
[`check_blocks()`](https://www.rwhite.no/writeit/reference/check_blocks.md),
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md),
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
  source_md5 = c(run.R = "fedcba9876543210fedcba9876543210"),
  manifest_extra = list(scenario = "null", sim = 1L, fake = TRUE)
)
str(blocks_stamp(results_file, blocks_file))
#> List of 7
#>  $ schema     : int 1
#>  $ results_md5: chr "5e6dd787292175e3054fc8f92382b575"
#>  $ code_md5   : chr "7e8a14d7d15843b2fd24174f9ffe5822"
#>  $ version    : chr "v001"
#>  $ scenario   : chr "null"
#>  $ sim        : int 1
#>  $ fake       : logi TRUE
unlink(folder, recursive = TRUE)
```
