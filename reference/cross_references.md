# List the cross-references of a manuscript beside their items

`cross_references()` gives each pointer of the `.md` files `files`
beside the title of its item. An item is a table, a figure, an Extended
Data item, a Supplementary Note or a Supplementary Methods section.

## Usage

``` r
cross_references(files)
```

## Arguments

- files:

  The paths of the `.md` files, such as the main text and the
  supplement. A pointer MAY point to an item of another file.

## Value

A data.frame with one row for each target of each pointer, in file and
line order. Its columns are `file`, the path as `files` gives it,
`line`, `target`, the full label, `title`, `sentence` and `found`.
`title` is `NA` when the target has no caption or heading. `sentence` is
the text around the pointer, up to a full stop or a pipe, with at most
160 characters. `found` is `FALSE` when the target has no caption or
heading and is not a main-text "Table N", "Figure N" or "Fig. N". A row
that repeats an earlier row is removed.

## Details

A reader checks that each item holds what its sentence says.

`cross_references()` reads two label styles. The old style has the
captions `Table S3. Title.` and `Figure 2. Title.` and the headings
`# Supplementary Methods 2: Title`. An old-style caption MAY be bold or
have "Supplementary" or "Supplemental" in front, such as
`**Supplementary Table S1.** Title.`. The Nature style has the captions
`**Fig. 4 | Title.**` and `**Extended Data Table 3 | Title.**` and the
headings `## Supplementary Table 6. Title`,
`## Supplementary Fig. 2. Title` and `## Supplementary Note 2: Title`.
The rules for a pointer are:

- The target of a pointer is the full label, so "Supplementary Table 6"
  does not point to "Table 6".

- "ED" is "Extended Data".

- A Nature-style range such as "Figs. 4-7" or "Figs. 4 to 7" expands. An
  old-style range expands only with " to ", such as "Figures S1 to S6".

- A list with "and" or commas expands.

- A list after "Supplementary" in which one number has an S and another
  has none, such as "Supplementary Figures 1 and S2", has no target. Nor
  has a range such as "Figures 1-S2". It gives one row with `found`
  `FALSE`. Write each supplementary number with its S.

- "Fig. 1" and "Figure 1" are the same figure of the main text.

- A panel letter, such as "Fig. 3c", points to its figure.

- A no-break space is a space.

- A plain old-style caption line, such as `Table S3. Title.`, is not
  searched for pointers. Each other caption or heading line is searched
  after its own label.

- A caption starts its paragraph and has a title after its label. It MAY
  be the text of an image. The rule `display_numbering` and
  [`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
  read captions in the same way.

- "Supplementary Figure 2" in full points to "Supplementary Fig. 2".

- A Word comment and a tracked deletion are no text.

Where a label has two captions, such as a list of contents and the
caption itself, the title is the one that comes last. The files come in
the order of `files`. In each file, the captions of tables and figures
come first, then the Supplementary Methods headings, then the
Supplementary Note headings.

## See also

[`writeit_rules()`](https://www.rwhite.no/writeit/reference/writeit_rules.md)
for the rule `cross_references_found`.

## Examples

``` r
f <- tempfile(fileext = ".md")
writeLines(
  c(
    "Fig. 1 and Supplementary Table 2 give the counts.",
    "**Fig. 1 | Counts by week.**",
    "## Supplementary Table 2. Counts by region"
  ),
  f
)
cross_references(f)
#>                                  file line                target
#> 1 /tmp/RtmpeGxiDY/file19be5acf2a58.md    1                Fig. 1
#> 2 /tmp/RtmpeGxiDY/file19be5acf2a58.md    1 Supplementary Table 2
#>              title                                         sentence found
#> 1   Counts by week Fig. 1 and Supplementary Table 2 give the counts  TRUE
#> 2 Counts by region      1 and Supplementary Table 2 give the counts  TRUE
unlink(f)
```
