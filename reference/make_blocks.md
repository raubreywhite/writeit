# Make the values of the blocks and write the blocks file

`make_blocks()` evaluates each block of a blocks file on the results
file. It writes the raw values with
[`write_blocks()`](https://www.rwhite.no/writeit/reference/write_blocks.md).
Their stamp binds them to the results file, to the value code and to the
analysis files.

## Usage

``` r
make_blocks(results_file, blocks_file, path, home = ".", run_all = FALSE)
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

  The path of the blocks file to write. Its folder MUST exist. The stamp
  names `results_file` relative to this folder, and the readers find it
  there.

- home:

  The folder of the project. The names of `source_md5` in the manifest
  are paths relative to it.

- run_all:

  `FALSE` runs an analysis file only when its top level holds functions
  and constants. `TRUE` also runs a file that assigns another value, see
  the section "The analysis files". Give `TRUE` only when you know that
  such a file holds definitions.

## Value

`path`, invisibly.

## Details

A definition of `blocks.R` is drawing code when its name starts with
`draw_`, in any case, such as `draw_theme()` or `DRAW_COLOURS`. Each
other definition is value code.

`make_blocks()` does these steps, in this order:

1.  It checks the shape of `blocks_file`, see
    [`blocks_stamp()`](https://www.rwhite.no/writeit/reference/blocks_stamp.md),
    and stops before it runs a file of another shape.

2.  It makes the stamp, and reads `results_file`.

3.  It compares the analysis files with the manifest and runs them, as
    the next section tells. Then it runs `blocks_file` in a new
    environment that finds their functions and constants.

4.  It calls the function of each block on the results object, in the
    order of `blocks`. After each call, it sets each option of R that
    existed before the call back to its earlier value. It removes the
    options that the call added, unless the call loaded a package. Then
    all added options stay, because the package can need them. It rounds
    the value to the `digits` of the block.

5.  It stops at the first block that gives an error or an invalid value.
    A block MUST return a data.frame. A block with a
    [`figure()`](https://www.rwhite.no/writeit/reference/figure.md) MAY
    return a named list of data.frames. No character or factor cell
    holds a formatted number, such as `"1.2"`, `"5%"` or `"p < 0.05"`.
    The counts of a block with `parts` add up to their total, see
    [`block()`](https://www.rwhite.no/writeit/reference/block.md). The
    message gives the number and the name of the block.

6.  It calls
    [`write_blocks()`](https://www.rwhite.no/writeit/reference/write_blocks.md)
    with a list of the raw values, named as `blocks` and in its order. A
    block with only an
    [`external()`](https://www.rwhite.no/writeit/reference/external.md)
    has no value.

A stop in steps 1 to 5 comes before the write, so `make_blocks()` then
writes no file. No formatter runs: the blocks file holds raw values.

Run `make_blocks()` again after a change of the results file or of the
value code, see
[`blocks_stamp()`](https://www.rwhite.no/writeit/reference/blocks_stamp.md).
The readers stop until then.

## The analysis files

The analysis files are those that `source_md5` of the manifest names.
`make_blocks()` and
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
stop when one of them is absent or has another md5. So the code that
runs is the code of the stamp.

They then run each `.R` file whose top level holds only functions and
constants, in the order of `source_md5`. When two files assign one name,
the last one wins. The files run in a new environment that does not find
the objects of your workspace. So a constant that you changed in your
session cannot reach a value. Both functions stop when
[`attach()`](https://rdrr.io/r/base/attach.html) put a list, a
data.frame or a file on the search path. The message gives the call of
[`detach()`](https://rdrr.io/r/base/detach.html).

A file with another expression at the top level is a script, such as the
run script, and they do not run it.

An analysis file MAY build a constant in steps, such as `CFG <- list()`
and then `CFG$a$b <- 3`. The expression of a constant holds literals,
names, formulas, operators and calls of these functions only:

- [`c()`](https://rdrr.io/r/base/c.html),
  [`list()`](https://rdrr.io/r/base/list.html),
  [`data.frame()`](https://rdrr.io/r/base/data.frame.html),
  [`data.table::data.table()`](https://rdrr.io/pkg/data.table/man/data.table.html),
  [`matrix()`](https://rdrr.io/r/base/matrix.html),
  [`factor()`](https://rdrr.io/r/base/factor.html),
  [`character()`](https://rdrr.io/r/base/character.html),
  [`numeric()`](https://rdrr.io/r/base/numeric.html),
  [`integer()`](https://rdrr.io/r/base/integer.html) and
  [`logical()`](https://rdrr.io/r/base/logical.html).

- [`as.character()`](https://rdrr.io/r/base/character.html),
  [`as.numeric()`](https://rdrr.io/r/base/numeric.html),
  [`as.integer()`](https://rdrr.io/r/base/integer.html),
  [`as.logical()`](https://rdrr.io/r/base/logical.html) and
  [`as.Date()`](https://rdrr.io/r/base/as.Date.html).

- [`rep()`](https://rdrr.io/r/base/rep.html),
  [`rep_len()`](https://rdrr.io/r/base/rep.html),
  [`seq()`](https://rdrr.io/r/base/seq.html),
  [`seq_len()`](https://rdrr.io/r/base/seq.html),
  [`seq_along()`](https://rdrr.io/r/base/seq.html),
  [`rev()`](https://rdrr.io/r/base/rev.html),
  [`sort()`](https://rdrr.io/r/base/sort.html),
  [`unique()`](https://rdrr.io/r/base/unique.html),
  [`length()`](https://rdrr.io/r/base/length.html),
  [`names()`](https://rdrr.io/r/base/names.html),
  [`unname()`](https://rdrr.io/r/base/unname.html),
  [`unlist()`](https://rdrr.io/r/base/unlist.html),
  [`setNames()`](https://rdrr.io/r/stats/setNames.html) and
  [`utils::modifyList()`](https://rdrr.io/r/utils/modifyList.html).

- [`isTRUE()`](https://rdrr.io/r/base/Logic.html),
  [`isFALSE()`](https://rdrr.io/r/base/Logic.html),
  [`is.null()`](https://rdrr.io/r/base/NULL.html),
  [`is.na()`](https://rdrr.io/r/base/NA.html),
  [`nchar()`](https://rdrr.io/r/base/nchar.html),
  [`sum()`](https://rdrr.io/r/base/sum.html),
  [`min()`](https://rdrr.io/r/base/Extremes.html),
  [`max()`](https://rdrr.io/r/base/Extremes.html),
  [`exp()`](https://rdrr.io/r/base/Log.html),
  [`log()`](https://rdrr.io/r/base/Log.html),
  [`log10()`](https://rdrr.io/r/base/Log.html),
  [`sqrt()`](https://rdrr.io/r/base/MathFun.html) and
  [`round()`](https://rdrr.io/r/base/Round.html).

- [`paste()`](https://rdrr.io/r/base/paste.html),
  [`paste0()`](https://rdrr.io/r/base/paste.html),
  [`sprintf()`](https://rdrr.io/r/base/sprintf.html),
  [`sub()`](https://rdrr.io/r/base/grep.html),
  [`gsub()`](https://rdrr.io/r/base/grep.html),
  [`toupper()`](https://rdrr.io/r/base/chartr.html),
  [`tolower()`](https://rdrr.io/r/base/chartr.html) and
  [`file.path()`](https://rdrr.io/r/base/file.path.html).

With another call, such as
[`lapply()`](https://rdrr.io/r/base/lapply.html) or one of your own
functions, the whole file does not run. A call inside a `function(...)`
does not count. A file that assigns the name of one of these functions,
such as `c`, does not run either.

With `run_all = TRUE`, an assignment MAY call any function, such as
`LEVELS <- make_levels()`. A file with a top-level call that is no
assignment, such as [`library()`](https://rdrr.io/r/base/library.html)
or `run_plan()`, is still a script. It does not run, so the manifest MAY
name the run script. The stamp holds `run_all`, and
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
takes it from there. So the values and the drawings run the same files.

The error of a block that does not find a function or a constant names
each file that did not run.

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
