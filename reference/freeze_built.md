# Freeze a complete draft

`freeze_built()` writes a manifest with the md5 of each file of a draft
folder. It is the last step of a build. After it,
[`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md),
[`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
and `freeze_built()` stop on that folder.

## Usage

``` r
freeze_built(
  folder,
  home = ".",
  manifest = file.path(folder, "built.frozen.md5")
)
```

## Arguments

- folder:

  The draft folder, relative to `home`.

- home:

  The top folder of the project. The default `"."` is the working
  directory.

- manifest:

  The manifest to write, relative to `home`. Its name MUST end with
  `.frozen.md5`.

## Value

The path `manifest`, invisibly.

## Details

`freeze_built()` calls
[`checkit::freeze()`](https://www.rwhite.no/checkit/reference/freeze.html)
on each file of `folder`, at any depth, hidden files included, as paths
relative to `home`. The manifest has no line for itself or for a lock
file `~$*` of Word, Excel or PowerPoint.

A manifest whose name ends with `.frozen.md5` is a frozen manifest of
[`checkit::default_scope()`](https://www.rwhite.no/checkit/reference/default_scope.html).
With the default `manifest`, it is in `folder`, so the files that it
covers are the files of `folder`. A rule of checkit then finds each file
that changed after the freeze.

The order of a build is
[`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md),
then
[`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md),
then `freeze_built()`. `freeze_built()` stops when `folder` is missing
or holds no file, when the name of `manifest` does not end with
`.frozen.md5`, and when `manifest` exists.

## See also

Other drafts:
[`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md),
[`read_rendered()`](https://www.rwhite.no/writeit/reference/read_rendered.md),
[`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)

## Examples

``` r
home <- tempfile()
dir.create(file.path(home, "draft"), recursive = TRUE)
writeLines("A paper.", file.path(home, "draft", "paper.md"))
freeze_built("draft", home = home)
readLines(file.path(home, "draft", "built.frozen.md5"))
#> [1] "992c08ba2d9c721b11e6e661e0ba24fb  draft/paper.md"
unlink(home, recursive = TRUE)
```
