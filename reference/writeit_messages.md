# The texts that name a function in a message

`writeit_messages()` gives the texts that writeit puts in a message or a
finding when it names a program, a function or a file. A package that
calls writeit passes its own list, so that each message names that
package.

## Usage

``` r
writeit_messages()
```

## Value

A named list of 15 strings:

- `program`: the program that writes the results file.

- `writer`: the function that writes the results file.

- `block`: the function that declares a block.

- `make_blocks`: the function that makes the values of the blocks.

- `read_blocks`: the function that reads the values of the blocks.

- `formatters_file`: the file that holds the project formatters.

- `make_checklists`: the function that writes the checklists of a draft.

- `render_built`: the function that renders a draft.

- `copy_outputs`: the function that copies the output files into a
  draft.

- `source_md5_out`: why a file of the blocks or the formatters MUST NOT
  change the results. Its `{file}` is the file.

- `block_needed`: why each block MUST be a call of the block function.

- `check_all`: the function that checks a project, in the errors about
  the config file.

- `check_help`: the help topic of that function, in the error about a
  missing config file.

- `guidelines_help`: the help topic of the checklist schema, in the fix
  of the rule guidelines_valid.

- `rules_help`: the help topic of the rules, in the fix of the rule
  display_numbering.

## See also

Other results:
[`check_results()`](https://www.rwhite.no/writeit/reference/check_results.md),
[`write_results()`](https://www.rwhite.no/writeit/reference/write_results.md)

## Examples

``` r
writeit_messages()$writer
#> [1] "writeit::write_results()"
```
