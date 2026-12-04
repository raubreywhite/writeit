# Render a draft

`render_built()` renders each `.qmd` file of `<folder>/resources/` with
Quarto. It then moves each `.docx` file that the render wrote to the top
of `folder`. So the top of the draft holds only what a reader opens.

## Usage

``` r
render_built(
  folder,
  home = ".",
  manifest = file.path(folder, "built.frozen.md5"),
  messages = writeit_messages()
)
```

## Arguments

- folder:

  The draft folder, relative to `home`, such as
  `"manuscript/built/v001_m01"`.

- home:

  The top folder of the project. The default `"."` is the working
  directory.

- manifest:

  The manifest of
  [`freeze_built()`](https://www.rwhite.no/writeit/reference/freeze_built.md),
  relative to `home`, or `NULL`. `render_built()` stops when this file
  exists, because the draft is then frozen. `NULL` skips this check.

- messages:

  As in
  [`check_results()`](https://www.rwhite.no/writeit/reference/check_results.md).
  The element `render_built` names this function in the error when
  Quarto is absent.

## Value

The paths of the moved `.docx` files, as
`file.path(home, folder, <name>)`, invisibly.

## Details

`render_built()` runs `quarto render <file>` for each `.qmd` file, in
radix order of the names, with `resources/` as the working directory. A
new R process runs Quarto, so the working directory of this R session
does not change. Quarto names the output after the input. So after the
render of `<stem>.qmd`, `render_built()` moves `resources/<stem>.docx`
to the top when it exists, over a file of the same name. A `.docx` file
without a `.qmd` file of the same stem never moves, such as the Word
lock files `~$*`. `reference.docx` never moves. The rendered `.md` files
and the other outputs stay in `resources/`.

The order of a build is `render_built()`, then
[`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md),
then
[`freeze_built()`](https://www.rwhite.no/writeit/reference/freeze_built.md).

`render_built()` stops in each of these cases:

- `manifest` exists.

- `resources/` is missing or holds no `.qmd` file.

- `quarto` is not on the `PATH`.

- A render ends with a status other than 0. The `.docx` file of that
  render does not move, and the files after it do not render.

## See also

Other drafts:
[`copy_outputs()`](https://www.rwhite.no/writeit/reference/copy_outputs.md),
[`freeze_built()`](https://www.rwhite.no/writeit/reference/freeze_built.md),
[`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)

## Examples

``` r
if (FALSE) { # nzchar(Sys.which("quarto"))
home <- tempfile()
res <- file.path(home, "draft", "resources")
dir.create(res, recursive = TRUE)
writeLines(
  c("---", "format: docx", "---", "", "A paper."),
  file.path(res, "paper.qmd")
)
render_built("draft", home = home)
list.files(file.path(home, "draft"))
unlink(home, recursive = TRUE)
}
```
