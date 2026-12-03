# Write the blocks file

`write_blocks()` writes a named list of block values to `path` with
[`qs2::qs_save()`](https://rdrr.io/pkg/qs2/man/qs_save.html). It is the
only function of writeit that writes a blocks file.

## Usage

``` r
write_blocks(values, path)
```

## Arguments

- values:

  A list that is not a data.frame. Each element has a name that is not
  `NA` and not empty, and no name is there twice. An empty list is
  allowed.

- path:

  The path of the blocks file.

## Value

`path`, invisibly.

## Details

`write_blocks()` calls `qs2::qs_save(values, path)` with the defaults of
qs2. The file keeps the attributes of `values`, so
[`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md)
reads back an object identical to `values`.

## See also

Other blocks:
[`block()`](https://www.rwhite.no/writeit/reference/block.md),
[`check_blocks()`](https://www.rwhite.no/writeit/reference/check_blocks.md),
[`house_formatters()`](https://www.rwhite.no/writeit/reference/house_formatters.md),
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md),
[`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md),
[`txt()`](https://www.rwhite.no/writeit/reference/txt.md)

## Examples

``` r
path <- tempfile(fileext = ".qs2")
write_blocks(list(estimates = data.frame(term = "x", estimate = 1.2)), path)
read_blocks(path)
#> $estimates
#>   term estimate
#> 1    x      1.2
#> 
unlink(path)
```
