# Declare a block of numbers for the paper

`block()` joins a function of the results object to the formatter, the
figure or the table that shows its value.
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
evaluates the function and writes its raw value to the blocks file.

## Usage

``` r
block(
  fn = NULL,
  format = NULL,
  items = character(0),
  figure = NULL,
  digits = NULL,
  table = NULL
)
```

## Arguments

- fn:

  A function of one argument, the results object. It MUST return a
  data.frame of numbers, or a named list of them for a `figure` of more
  than one table. A character or a factor column MAY hold labels, but no
  cell of it holds a formatted number, such as `"1.2"` or `"5%"`. A
  digit that follows a letter without a space starts no number, so
  `"IL6 (interleukin 6)"` is a label. `NULL` is for a block with only an
  [`external()`](https://www.rwhite.no/writeit/reference/external.md),
  which has no value.

- format:

  One string that is not `NA` and not empty: the name of a formatter, as
  in [`txt()`](https://www.rwhite.no/writeit/reference/txt.md). `NULL`
  is for a block with a `figure` or an
  [`external()`](https://www.rwhite.no/writeit/reference/external.md),
  and no
  [`table_sheet()`](https://www.rwhite.no/writeit/reference/table_sheet.md).
  Such a block has no text form, and
  [`txt()`](https://www.rwhite.no/writeit/reference/txt.md) stops on it.

- items:

  A character vector of `"<id>:<item>"` strings, without names. In
  `blocks.R`, it is one string or [`c()`](https://rdrr.io/r/base/c.html)
  of one or more strings. An `<id>` holds lower-case letters, digits and
  `-`. An `<item>` holds no space and no `:`. Each string comes once.

- figure:

  A [`figure()`](https://www.rwhite.no/writeit/reference/figure.md), an
  [`external()`](https://www.rwhite.no/writeit/reference/external.md),
  or `NULL` for a block without a figure.

- digits:

  The significant digits of each double column of the raw value, a whole
  number of 1 or more, or `NULL` for no rounding. In `blocks.R`, it MUST
  be a number in the call.

- table:

  A
  [`table_sheet()`](https://www.rwhite.no/writeit/reference/table_sheet.md),
  an
  [`external()`](https://www.rwhite.no/writeit/reference/external.md),
  or `NULL` for a block without a table.

## Value

A list with the elements `fn`, `format` and `items`, of the class
`writeit_block`. `items` has no names. The list also holds `figure`,
`digits` and `table` when they are given. `format` MAY be `NULL`.

## Details

[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
draws `figure` from the raw value of the block, and writes the formatted
value of the block as the sheet `table`.

With `digits`,
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
rounds each double column with
[`signif()`](https://rdrr.io/r/base/Round.html) before it writes the raw
value. An integer column keeps its value.

Give a block a name without a figure or a table number, such as
`timing`. A new number then changes only `figure` or `table`, and the
values stay current.

## See also

Other blocks:
[`bin_counts()`](https://www.rwhite.no/writeit/reference/bin_counts.md),
[`blocks_stamp()`](https://www.rwhite.no/writeit/reference/blocks_stamp.md),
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
b <- block(
  function(results) return(results$estimates),
  format = "ci",
  items = "guide:4a"
)
class(b)
#> [1] "writeit_block"
```
