# Declare the table of a block

`table_sheet()` declares that the formatted value of one
[`block()`](https://www.rwhite.no/writeit/reference/block.md) is a table
of the manuscript. Give it as the argument `table` of
[`block()`](https://www.rwhite.no/writeit/reference/block.md).

## Usage

``` r
table_sheet(name)
```

## Arguments

- name:

  The name of the sheet of `tables.xlsx`: `tab_N_<name>`,
  `tab_sN_<name>` or `tab_edN_<name>`, such as `tab_1_weekly`. It holds
  lower-case letters, digits and `_` only, and at most 31 characters.

## Value

An object of the class `writeit_table`: a list with `name`.

## Details

[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
writes the sheet. The formatter of the block MUST return a data.frame,
and each house formatter returns a character vector. So the block needs
a project formatter, a function in `formatters.R` beside `blocks.R`:

    weekly <- function(x) {
      return(data.frame(
        Week = as.character(x$week),
        Mean = writeit::house_formatters()$ci(x)
      ))
    }

The block then has `format = "weekly"`.
[`txt()`](https://www.rwhite.no/writeit/reference/txt.md) gives the
shape of the file. `word_table("tab_1_weekly")` puts the same table into
the draft, see
[`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md).

The name after the number belongs to the table. When `tab_1_weekly`
becomes `tab_2_weekly`, an old call `word_table("tab_1_weekly")` stops,
and does not take the new Table 1.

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
[`txt()`](https://www.rwhite.no/writeit/reference/txt.md),
[`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md),
[`write_blocks()`](https://www.rwhite.no/writeit/reference/write_blocks.md)

## Examples

``` r
table_sheet("tab_1_weekly")$name
#> [1] "tab_1_weekly"
```
