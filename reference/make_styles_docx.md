# Write a Word reference file with a coauthor's styles

`make_styles_docx()` writes a Pandoc `reference.docx` that carries the
styles, theme and fonts of the coauthor's `.docx` file `coauthor`. It
starts from Pandoc's own `reference.docx`, so it carries no tracked
change of the coauthor file.

## Usage

``` r
make_styles_docx(coauthor, out)
```

## Arguments

- coauthor:

  The path of the coauthor's `.docx` file. It MUST hold
  `word/styles.xml`.

- out:

  The path of the `.docx` file to write. Its folder is created.

## Value

`out`, invisibly.

## Details

The steps, in order:

1.  Pandoc's own `reference.docx` is the base. Each part keeps its place
    in the member order of the base.

2.  `word/styles.xml` comes from `coauthor`. `word/theme/theme1.xml` and
    `word/fontTable.xml` come from `coauthor` when it has them.

3.  Each Pandoc style that `coauthor` lacks is added, such as `Table`,
    `Compact` and the caption styles.

4.  The text of the style `Table` is 9 pt. Each cell of the style
    `Table` gets six thin black borders: top, left, bottom, right,
    inside horizontal and inside vertical.

5.  The character style `Note`, with red text, is added when `coauthor`
    has no style `Note`. Write an open note to a coauthor as
    `[NOTE: ...]{custom-style="Note"}`.

6.  A font table that embeds fonts is replaced by the font table of
    Pandoc, because the relationships of the embedded fonts are not
    copied.

7.  Each `.xml` and `.rels` part MUST parse as XML with no warning. Else
    the function stops with an error that names the part, and writes no
    file.

Pandoc comes from
[`rmarkdown::pandoc_exec()`](https://pkgs.rstudio.com/rmarkdown/reference/pandoc_exec.html)
when rmarkdown finds it, as in RStudio, and else from `quarto pandoc`.

## Examples

``` r
if (FALSE) { # \dontrun{
make_styles_docx("coauthor.docx", "manuscript/reference.docx")
} # }
```
