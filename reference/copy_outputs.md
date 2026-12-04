# Copy the output files into a draft folder

`copy_outputs()` copies each file of the folder `from` into the folder
`to`, so a draft is next to its figures and tables. It also deletes each
file of `to` with an output name that `from` no longer holds, so a
removed figure does not stay.

## Usage

``` r
copy_outputs(from, to, home = ".")
```

## Arguments

- from:

  The folder of the output files, relative to `home`.

- to:

  The draft folder, relative to `home`. `copy_outputs()` creates it when
  it is missing.

- home:

  The top folder of the project. The default `"."` is the working
  directory.

## Value

The paths of the copies in `to`, as `file.path(home, to, <name>)`, in
radix order of the names, invisibly.

## Details

`copy_outputs()` copies the files at the top of `from` only, hidden
files too. A copy writes over a file of the same name in `to`.

An output name is one of these names:

- `fig_N_<name>`, `fig_sN_<name>` and `fig_edN_<name>`: a figure.

- `tables.xlsx` and `data_behind_figures.xlsx`.

- `<key>_<name>_external.txt`, where `<key>` is `fig_N`, `tab_N`, or the
  same with `s` or `ed` before `N`: an external item.

- `nonum_<name>`: an item with no number.

`N` is a whole number of 1 or more. `copy_outputs()` deletes no file of
`to` with another name, such as `manuscript.qmd`. So do not put a file
with an output name in `to` by hand.

`copy_outputs()` stops when `from` is missing or holds no file.

## See also

Other drafts:
[`freeze_built()`](https://www.rwhite.no/writeit/reference/freeze_built.md),
[`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md),
[`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)

## Examples

``` r
home <- tempfile()
dir.create(file.path(home, "output"), recursive = TRUE)
writeLines("x", file.path(home, "output", "nonum_n.txt"))
copy_outputs("output", "draft", home = home)
list.files(file.path(home, "draft"))
#> [1] "nonum_n.txt"
unlink(home, recursive = TRUE)
```
