# Check a list of blocks

`check_blocks()` checks the object `blocks` of a blocks file on 2 rules.
It reports each rule as PASS, FAIL or SKIP, and it does not print or
stop.

## Usage

``` r
check_blocks(blocks)
```

## Arguments

- blocks:

  The object `blocks` of a blocks file.

## Value

A data.frame with 2 rows, one for each rule, and the columns `rule`,
`status` and `detail`. `status` is `"PASS"`, `"FAIL"` or `"SKIP"`.

## Details

The 2 rules, in the order of the rows:

- `blocks_list`: `blocks` is a list with 1 or more elements. Each
  element has a name that is not `NA` and not empty, and no name is
  there twice. `NULL` gives FAIL. The detail names each fault.

- `block_class`: each element is of the class `writeit_block`, which
  [`block()`](https://www.rwhite.no/writeit/reference/block.md) gives.
  The detail names each element that is not. The rule gives SKIP when
  `blocks` is not a list with 1 or more elements.

A detail names an element by its name, or as `element <i>` when its name
is `NA` or empty.

## See also

Other blocks:
[`bin_counts()`](https://www.rwhite.no/writeit/reference/bin_counts.md),
[`block()`](https://www.rwhite.no/writeit/reference/block.md),
[`blocks_stamp()`](https://www.rwhite.no/writeit/reference/blocks_stamp.md),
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
blocks <- list(
  estimates = block(function(results) return(results$estimates), "ci"),
  counts = function(results) return(results$counts)
)
check_blocks(blocks)
#>          rule status
#> 1 blocks_list   PASS
#> 2 block_class   FAIL
#>                                                                                                          detail
#> 1                                                     blocks is a list of 2 blocks, each with a name of its own
#> 2 these elements of blocks are not of the class writeit_block: counts. Declare each block with writeit::block()
```
