# Read the checklist files of a project

`read_guidelines()` reads each checklist file `<guidelines>/<x>.yml` of
the project in `home` and gives its items. It stops when a file breaks
the checklist schema.

## Usage

``` r
read_guidelines(
  home = ".",
  guidelines = "guidelines",
  keys = c("not_applicable", "reported_in")
)
```

## Arguments

- home:

  The top folder of the project.

- guidelines:

  The folder of the checklist files, relative to `home`.

- keys:

  The keys that an entry MAY have beyond the base schema.
  `"not_applicable"` holds the reason why the item does not apply.
  `"reported_in"` holds the location in the manuscript of a prose or an
  author item. An entry with a key that `keys` does not name breaks the
  schema. `character(0)` allows no extra key.

## Value

A data.frame with one row for each entry that the key `design` keeps, in
the order of the files and of their entries. Each column is character:

- `id`: the key `id` of the file.

- `item`, `section`, `topic`, `kind` and `text`: the keys of the entry.

- `designs`: the designs of the entry, joined by `", "`. These are its
  key `designs`, or the key `designs` of the file for an entry without
  it. A file with the key `design` gives that design. A file without
  `designs` gives `""`.

- `file`: the path of the file relative to `home`, such as
  `"guidelines/strobe.yml"`.

- `file_md5`: the md5 of the bytes of the file.

- one column for each element of `keys`, in that order: the value of
  that key of the entry, or `NA`.

With no checklist file, the data.frame has these columns and no row.

## Details

A checklist file is a YAML map with the keys `id`, `title` and `items`.
It MAY have the keys `version`, `source`, `citation`, `designs` and
`design`. `items` is a sequence of entries. Each entry has the keys
`item`, `section`, `topic`, `kind` (`result`, `prose` or `author`) and
`text`, and MAY have `designs`. The key `design` of the file keeps the
entries of that design.

The files are the `.yml` files on the disk directly in the folder
`guidelines`, hidden files too, in radix order of their names. git does
not change the list.

The error names each file that breaks the schema, with its first
problem. `read_guidelines()` also stops when `keys` holds a key twice,
`NA` or a key other than the two below.

## See also

Other guidelines:
[`get_guideline()`](https://www.rwhite.no/writeit/reference/get_guideline.md)

## Examples

``` r
home <- tempfile()
dir.create(file.path(home, "guidelines"), recursive = TRUE)
writeLines(
  c(
    "id: guide",
    "title: A guide",
    "items:",
    "  - item: \"1a\"",
    "    section: Methods",
    "    topic: Setting",
    "    kind: prose",
    "    text: Describe the setting"
  ),
  file.path(home, "guidelines", "guide.yml")
)
read_guidelines(home)[, c("id", "item", "kind")]
#>      id item  kind
#> 1 guide   1a prose
```
