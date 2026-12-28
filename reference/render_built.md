# Render a draft

`render_built()` copies the output files into the draft, and renders
each `.qmd` file of `<folder>/resources/` with Quarto. It then moves
each `.docx` file that the render wrote to the top of `folder`.

## Usage

``` r
render_built(
  folder,
  blocks_file,
  blocks_values,
  output,
  formatters_file = NULL,
  home = ".",
  manifest = file.path(folder, "built.frozen.md5")
)
```

## Arguments

- folder:

  The draft folder, relative to `home`, such as
  `"manuscript/built/v001_m01"`.

- blocks_file, blocks_values, formatters_file:

  The R file that assigns `blocks`, the blocks file that
  [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
  wrote and the file of the project formatters, as in
  [`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md).
  `render_built()` records what the draft shows of them.

- output:

  The output folder, relative to `home`, such as
  `"results/v001/output"`, where
  [`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
  writes.

- home:

  The top folder of the project. The default `"."` is the working
  directory.

- manifest:

  The manifest of
  [`freeze_built()`](https://www.rwhite.no/writeit/reference/freeze_built.md),
  relative to `home`, or `NULL`. `render_built()` stops when this file
  exists, because the draft is then frozen. `NULL` skips this check.

## Value

The paths of the moved `.docx` files, as
`file.path(home, folder, <name>)`, invisibly.

## Details

`render_built()` copies each file at the top of `output` into `folder`,
over a file of the same name. It leaves out the lock files `~$*` of
Word, Excel and PowerPoint. So the Word file holds the figures as they
are in `output` now. After a new draw without a new render, the copies
differ, and the rule `built_outputs_current` of
[`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
fails.

It also deletes each file at the top of `folder` with an output name
that `output` does not hold. So do not put a file with such a name there
by hand. An output name is one of these names:

- `fig_N_<name>`, `fig_sN_<name>` and `fig_edN_<name>`: a figure.

- `tables.xlsx` and `data_behind_figures.xlsx`.

- `<key>_<name>_external.txt`, where `<key>` is `fig_N`, `tab_N`, or the
  same with `s` or `ed` before `N`: an external item, see
  [`external()`](https://www.rwhite.no/writeit/reference/external.md).

- `tab_N_<name>.<extension>` with the extension of an image: the image
  of an external table.

- `nonum_<name>`: a text file or an image with no number. The rule
  `display_numbering` fails a workbook with such a name.

- Each of these names after `fake_data_`: a file of fake values.

`N` is a whole number of 1 or more.

Then `render_built()` runs
`quarto render <file> --no-cache --log-level info --verbose` for each
`.qmd` file, in radix order of the names. The working directory is
`resources/`. A new R process runs Quarto, so the working directory of
this R session does not change. Quarto names the output after the input.
So after the render of `<stem>.qmd`, `render_built()` moves
`resources/<stem>.docx` to the top. No other `.docx` file moves, such as
the Word lock files `~$*`. The rendered `.md` files and the other
outputs stay in `resources/`. The option `--no-cache` turns the cache of
knitr off, which can give old numbers.

After each render, `render_built()` reads the tables of the `.docx`.
Each one MUST come from
[`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md),
because the widths and the rules of another table do not hold in Word. A
callout and a layout of figures of Quarto are tables in the file too,
and they pass. `render_built()` does not read a table in a footnote. It
then completes the file:

- Each section without a page size or without margins gets those of
  `resources/reference.docx`, and else A4 with 2.54 cm. A landscape page
  of Quarto gets the same paper.

- An empty page of Quarto beside a landscape part goes.

- The caption of a table or a figure stays on its page, and so does the
  note. Images without a caption between them are one figure with the
  caption below them.

- A table or a figure that directly follows another one starts on a new
  page. Only the caption, the note and paragraphs with only white space
  stand between the two. These paragraphs go. A page break or a section
  break that is there already is enough.

- A caption can be a text such as "Figure 1. The curve." The caption of
  a figure is never that of a table, and the other way round. An image
  counts as a table when its file is one of a table, such as
  `tab_1_flow.png`. A table or a figure takes the caption directly above
  it, unless the one before took it, and else the caption directly below
  it. So a text between two tables without a caption is the caption of
  the first one. The argument `caption` of
  [`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md)
  and the text of an image, `![Figure 1. ...](...)`, leave no doubt. A
  text below the note of a table is not joined to the table as its
  caption, so use `caption =` there.

- The style `Table Note` is there.

- Each section without a header and a footer gets those of
  `resources/reference.docx`.

- Each page gets its number in the middle of the footer, unless
  `reference.docx` has a page number in a header or a footer.

A Word file also has texts that a reader does not see. `render_built()`
leaves no word of a comment or of a tracked deletion there, and no path
that Quarto or Word wrote:

- A text that you write with `fig-alt` is in the file that a journal
  gets, which has no comment and no tracked change. It needs Quarto
  1.11.7 or newer, because an older one leaves this text out of the Word
  file. A figure without such a text, and each figure of a draft with a
  comment or a tracked change, has its visible caption there. Without a
  caption, it is then empty.

- Beside each picture is the name of its file, without the folder.

- The title of a table for a screen reader is its caption.

- The properties of the file have the visible title and the author. The
  other keys of the header are gone.

- The bookmark of a heading with a comment or a tracked change has a
  neutral name, and each link to it follows.

The file `manuscript.docx`, from `manuscript.qmd`, gets double line
spacing and line numbers through the whole document. Each other file,
such as `supplement.docx`, gets single spacing and no line numbers,
whatever `reference.docx` has.

`render_built()` gives `resources/reference.docx` to Quarto when that
file is there, so the header does not name it.

Each render MUST give both `<stem>.docx` and `<stem>.md`. So the YAML
header of the `.qmd` file has the line
`format: {docx: default, gfm: {wrap: none}}`. `gfm: default` works too,
and then Pandoc breaks each paragraph over lines, so
[`cross_references()`](https://www.rwhite.no/writeit/reference/cross_references.md)
can miss a pointer at a line break. Put a `.qmd` file that another one
includes in a folder of `resources/`.

On a draft that is not frozen, `render_built()` first deletes the old
render. That is the record, the `.docx` and `.md` of each `.qmd` file,
and the files of
[`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md).
So a stop, for any reason, leaves no old Word file with a record.

After the last render, it writes the record `resources/rendered.tsv`.
The record has the digest of each rendered `.md` and `.docx` file and of
each output copy. It also has that of each file that was in `resources/`
before the render, at any depth. It leaves out only the folders
`.quarto/`, `_freeze/`, `*_files/` and `*_cache/`, and the lock files
`~$*` of Word, Excel and PowerPoint.

The record does not cover a file outside `resources/` that a `.qmd`
reads. So put each such file in `resources/`. `draft_current` fails a
file that reads code from outside that folder. It does not find data
that the code reads there.
[`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
adds its files. The rule `draft_current` of
[`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
fails when one of them changes later. It also fails when the top of the
draft has another `.docx`.

The record also has the path and the md5 of `blocks_values`, whether
these values are fake, and a digest of the code that the draft shows.
The digest covers each function and constant of `blocks_file` and of the
project formatters. It also covers the `format` of each block, the name
of its
[`table_sheet()`](https://www.rwhite.no/writeit/reference/table_sheet.md),
and each figure without its name and its `formats`. `draft_current`
fails the draft when that md5 or that digest differs later. So a new
number of a figure alone does not fail it.
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
tells what no digest covers.

The order of a build is `render_built()`, then
[`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md),
then
[`freeze_built()`](https://www.rwhite.no/writeit/reference/freeze_built.md).

`render_built()` stops in each of these cases:

- `manifest` exists.

- `blocks_values` is missing, or `blocks_file` or `formatters_file` has
  another shape than
  [`blocks_stamp()`](https://www.rwhite.no/writeit/reference/blocks_stamp.md)
  and [`txt()`](https://www.rwhite.no/writeit/reference/txt.md) tell.

- `output` is missing. An empty folder is a draft without figures and
  tables.

- `resources/` is missing or holds no `.qmd` file.

- `quarto` is not on the `PATH`.

- `resources/` holds a `reference.qmd`, which would write over
  `reference.docx`.

- The header of a `.qmd` file names a reference document other than
  `resources/reference.docx`, or names that file and it is absent.

- A header, a footer or another part of `reference.docx` has another XML
  prefix than `w` for the elements of Word. Word and LibreOffice write
  `w`.

- Pandoc does not find an image. It would leave the image out of the
  Word file, also in a part of the text that only one format shows. The
  message names the image.

- A table of the `.docx` does not come from
  [`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md).
  That is a Markdown table, also one without a header, or a table of
  [`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html) or of
  another package.

- A table of
  [`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md)
  is in a list, a callout, a layout or a float.

- A table of
  [`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md)
  is not as wide as the text of its page.

- A render ends with a status other than 0, or gives no `.docx` or no
  `.md`. The files after it do not render.

- A file that the record names changed or went away during the renders.
  An extra format in the header, such as `html`, does this in the second
  build.

## See also

Other drafts:
[`freeze_built()`](https://www.rwhite.no/writeit/reference/freeze_built.md),
[`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md),
[`read_rendered()`](https://www.rwhite.no/writeit/reference/read_rendered.md)

## Examples

``` r
home <- tempfile()
res <- file.path(home, "draft", "resources")
dir.create(res, recursive = TRUE)
writeLines(
  c("---", "format: {docx: default, gfm: {wrap: none}}", "---", "", "A paper."),
  file.path(res, "manuscript.qmd")
)
writeLines(
  "blocks <- list(n = writeit::block(function(r) return(r$n), \"n_pct\"))",
  file.path(home, "blocks.R")
)
run <- file.path(home, "run.R")
writeLines("# The run script.", run)
write_results(
  list(n = data.frame(n = 12, total = 48)),
  file.path(home, "results.qs2"),
  version = "v001",
  source_md5 = c(run.R = unname(tools::md5sum(run)))
)
make_blocks(
  file.path(home, "results.qs2"),
  file.path(home, "blocks.R"),
  file.path(home, "blocks.qs2"),
  home = home
)
dir.create(file.path(home, "output"))
writeLines("A note.", file.path(home, "output", "nonum_note.txt"))
render_built("draft", "blocks.R", "blocks.qs2", "output", home = home)
#> pandoc --verbose
#>   to: docx
#>   output-file: manuscript.docx
#>   default-image-extension: png
#>   
#> [INFO] Running filter /opt/quarto/share/filters/main.lua
#> [INFO] Completed filter /opt/quarto/share/filters/main.lua in 49 ms
#> pandoc --verbose
#>   to: >-
#>     commonmark+autolink_bare_uris+emoji+footnotes+gfm_auto_identifiers+pipe_tables+strikeout+task_lists+tex_math_dollars
#>   output-file: manuscript.md
#>   standalone: true
#>   default-image-extension: png
#>   wrap: none
#>   
#> [INFO] Loaded /opt/quarto/share/pandoc/templates/default.markdown from /opt/quarto/share/pandoc/templates/default.markdown
#> [INFO] Running filter /opt/quarto/share/filters/main.lua
#> [INFO] Completed filter /opt/quarto/share/filters/main.lua in 103 ms
#> Output created: manuscript.docx
#> 
list.files(file.path(home, "draft"), recursive = TRUE)
#> [1] "manuscript.docx"          "nonum_note.txt"          
#> [3] "resources/manuscript.md"  "resources/manuscript.qmd"
#> [5] "resources/rendered.tsv"  
unlink(home, recursive = TRUE)
```
