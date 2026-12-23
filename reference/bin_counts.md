# Count the values of each bin, for a block figure of the data of each person

`bin_counts()` turns a numeric vector, such as the values of each
person, into counts by bin. A block returns the counts, and its
[`figure()`](https://www.rwhite.no/writeit/reference/figure.md) draws
them as a histogram or a density. So the blocks file holds aggregate
numbers only.

## Usage

``` r
bin_counts(x, breaks)
```

## Arguments

- x:

  A numeric vector. `NA` values are dropped.

- breaks:

  The limits of the bins, a sorted numeric vector of 2 or more distinct
  numbers.

## Value

A data.frame with one row for each bin, and the columns `lo`, `hi`, `n`
(integer) and `density`.

## Details

Each bin holds the values from its lower limit, and below its upper
limit. The last bin holds its upper limit too. `density` is the count
over the count of all values times the width of the bin, so the area of
the bins is 1. It stops when a value is outside the breaks.

`bin_counts()` does not hide or merge a small count. The person who
shares the counts decides whether a small count can be shared.

## See also

Other blocks:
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
[`txt()`](https://www.rwhite.no/writeit/reference/txt.md),
[`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md),
[`write_blocks()`](https://www.rwhite.no/writeit/reference/write_blocks.md)

## Examples

``` r
bin_counts(c(1.2, 2.5, 2.7, 3.9), breaks = 1:4)
#>   lo hi n density
#> 1  1  2 1    0.25
#> 2  2  3 2    0.50
#> 3  3  4 1    0.25
```
