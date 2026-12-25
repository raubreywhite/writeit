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
blocks_stamp(
  results_file,
  blocks_file,
  path = file.path(dirname(results_file), "blocks.qs2"),
  run_all = FALSE
)
```

## Arguments

- results_file:

  The path of the results file. It MUST have a manifest, as
  [`write_results()`](https://www.rwhite.no/writeit/reference/write_results.md)
  writes.

- blocks_file:

  The path of the R file that assigns `blocks`. `blocks_stamp()` parses
  this file and does not run it.

- path:

  The path of the blocks file that gets the stamp. Its folder MUST
  exist. The stamp gives the results file relative to this folder.

- run_all:

  As in
  [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md).
  Give the value with which the values were made.

## Value

A list with these 11 elements:

- `schema`: `2L`, the version of this list.

- `results_md5`: 32 lower-case hex digits. It MAY be `NULL` in a stamp
  that you make, for values whose results file has no known md5. Each
  reader then needs `blocks_only = TRUE`.

- `results_file`: the path of the results file relative to the folder of
  the blocks file, with slashes. Each reader finds the results file with
  it.

- `code_md5`: 32 lower-case hex digits.

- `source_md5`: the element of the manifest, the md5 of each analysis
  file.

- `run_all`: `TRUE` or `FALSE`, the argument of
  [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md).
  [`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
  runs the same analysis files with it.

- `version`, `scenario` and `sim`: the elements of the manifest of the
  results file with these names, or `NULL`. A version `NA` gives `NULL`.
  `version` and `scenario` are one string, and `sim` is one whole number
  of 1 or more. The argument `manifest_extra` of
  [`write_results()`](https://www.rwhite.no/writeit/reference/write_results.md)
  adds `scenario` and `sim`.

- `fake`: the element `fake` of the manifest, `TRUE` for fake data, or
  `FALSE` when the manifest has none.

- `manifest_extra`: a named list of the other elements that
  `manifest_extra` of
  [`write_results()`](https://www.rwhite.no/writeit/reference/write_results.md)
  added.

## Details

A definition of `blocks.R` is drawing code when its name starts with
`draw_`, in any case, such as `draw_theme()` or `DRAW_COLOURS`. Each
other definition is value code.

`results_md5` is the md5 of the bytes of the results file. A results
file written again with the same bytes has the same md5.

`code_md5` is one digest for all values, from the parsed `blocks_file`.
It covers the value code, and the arguments `fn`, `digits` and `parts`
of each block, in the order of the file. A reader takes the blocks in
the order of the values, so a block that moved needs no new values. It
does not cover the drawing code, the names of the blocks, `format`,
`items`, `figure`, `table`, the comments and the line breaks. So a new
figure number or a new theme needs no new values.
[`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md)
compares the names of the blocks apart from the digest.

## Value code and drawing code

A definition is a function or a constant that `blocks_file` assigns. Its
name tells what it is:

- The `fn` of a block is value code, and it MUST NOT name a `draw_`
  definition, as a symbol or anywhere in a string, such as
  `"draw_f(x)"`. Nor may another definition of value code. A longer name
  in a string, such as `"draw_f2"`, counts as `draw_f` too.
  [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md),
  each reader and the rule `blocks_list` stop or fail with the line. A
  name that the code puts together, such as `paste0("draw_", k)`, is not
  found.

- The `fn` of a
  [`figure()`](https://www.rwhite.no/writeit/reference/figure.md) that
  is `function(...)` is drawing code. When it is a name, it MUST be that
  of a `draw_` definition.

- Drawing code MAY call value code. A change of value code makes the
  numbers and the drawings old.

## The shape of the blocks file

The digest shows each change of a block only when the file has this
shape:

- The top level holds only assignments `<name> <- function(...)`,
  assignments of a constant and one assignment `blocks <- list(...)`. It
  assigns each name once. Comments are free.

- The expression of a constant holds only literals,
  [`c()`](https://rdrr.io/r/base/c.html),
  [`list()`](https://rdrr.io/r/base/list.html),
  [`stats::setNames()`](https://rdrr.io/r/stats/setNames.html),
  arithmetic and names that the file assigns before it. An example is
  `sizes <- c(small = 2, large = 2 * 3)`.

- Each element of `blocks` has a name of its own and is a call
  [`writeit::block()`](https://www.rwhite.no/writeit/reference/block.md).

- `fn` is `function(...)`, or the name of a function that the file
  assigns before `blocks`. A block with only an
  [`external()`](https://www.rwhite.no/writeit/reference/external.md)
  has no `fn`.

- `format` is one string. A block with a `figure` or an
  [`external()`](https://www.rwhite.no/writeit/reference/external.md),
  and no
  [`table_sheet()`](https://www.rwhite.no/writeit/reference/table_sheet.md),
  MAY leave it out.

- `items` is one string, or [`c()`](https://rdrr.io/r/base/c.html) of
  one or more strings. `digits` is a number. `parts` is a call
  [`list()`](https://rdrr.io/r/base/list.html) of constants, of
  [`c()`](https://rdrr.io/r/base/c.html) of constants and of such lists.

- `figure` is a call
  [`writeit::figure()`](https://www.rwhite.no/writeit/reference/figure.md)
  and `table` is a call
  [`writeit::table_sheet()`](https://www.rwhite.no/writeit/reference/table_sheet.md).
  Each MAY be a call
  [`writeit::external()`](https://www.rwhite.no/writeit/reference/external.md).
  Their arguments are constants or
  [`c()`](https://rdrr.io/r/base/c.html) of constants. The `fn` of a
  figure is `function(...)`, or the name of a function that starts with
  `draw_` and that the file assigns before `blocks`.

- No definition has the name `list`, `c`, `function`, `::`, `<-`, `=`,
  `(` or that of an arithmetic operator.

So a call such as [`library()`](https://rdrr.io/r/base/library.html),
[`source()`](https://rdrr.io/r/base/source.html) or
[`rm()`](https://rdrr.io/r/base/rm.html) is not allowed at the top
level.
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md),
`blocks_stamp()`, each reader and the rule `blocks_list` stop or fail on
a file of another shape, and name the line.

**`code_md5` does not cover a function or a constant of another file.**
The element `source_md5` covers the analysis files, see
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md).

## The digest in each session

The digest comes from the parsed code and never from a function in
memory. So it is the same in RStudio, Rscript and knitr, on each
platform, and with the line ends LF and CR LF. A number of a definition
counts as the text of the file, so a change from `16` to `0x10` gives
another digest.

## See also

Other blocks:
[`bin_counts()`](https://www.rwhite.no/writeit/reference/bin_counts.md),
[`block()`](https://www.rwhite.no/writeit/reference/block.md),
[`check_blocks()`](https://www.rwhite.no/writeit/reference/check_blocks.md),
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md),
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
#> List of 11
#>  $ schema        : int 2
#>  $ results_md5   : chr "1cbbf466c945cda0be4e1f2512efc808"
#>  $ results_file  : chr "results.qs2"
#>  $ code_md5      : chr "7e8a14d7d15843b2fd24174f9ffe5822"
#>  $ source_md5    : Named chr "fedcba9876543210fedcba9876543210"
#>   ..- attr(*, "names")= chr "run.R"
#>  $ run_all       : logi FALSE
#>  $ version       : chr "v001"
#>  $ scenario      : chr "null"
#>  $ sim           : int 1
#>  $ fake          : logi TRUE
#>  $ manifest_extra: list()
unlink(folder, recursive = TRUE)
```
