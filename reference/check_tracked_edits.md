# Check the tracked edits of a Word file against its file of edits

`check_tracked_edits()` compares the file that
[`track_edits()`](https://www.rwhite.no/writeit/reference/track_edits.md)
wrote with the coauthor's file and with the file of edits. It stops when
`out` holds another change than those of `edits`, or lacks one.

## Usage

``` r
check_tracked_edits(docx, edits, out, author, date)
```

## Arguments

- docx:

  The path of the coauthor's `.docx` file.

- edits:

  The path of the YAML file with the edits and the replies.

- out:

  The path of the `.docx` file of
  [`track_edits()`](https://www.rwhite.no/writeit/reference/track_edits.md).
  Word gives new ids when it saves a file, so check the file before you
  save it in Word.

- author:

  The name on each new change and reply, as one string.

- date:

  Their date: a `Date`, a `POSIXct`, or a string such as `"2027-01-15"`
  or `"2027-01-15T09:30:00Z"`.

## Value

`out`, invisibly. On a fault, it stops with a line for each one.

## Details

The check makes the file again from `docx`, `edits`, `author` and
`date`. Each part of `out` MUST be the same as in that file. Only the
order of the attributes, the place of the declarations of prefixes and
the compression can differ.

Beside that, it asks these questions, which do not need the code that
writes the edits:

- Is the file without the new changes and replies that of `docx`, in its
  XML?

- Is the text with the new changes that of `docx` with only the edits?

- Is each id of a tracked change and of a comment there once in the
  whole file?

Word can split a run of text into two runs with the same format. The
comparison with `docx` joins such runs again. An edit in an earlier
insertion of `author` is not tracked, so that comparison leaves out the
insertions of `author` in the same paragraph.

## See also

Other coauthor files:
[`track_edits()`](https://www.rwhite.no/writeit/reference/track_edits.md)

## Examples

``` r
if (FALSE) { # \dontrun{
check_tracked_edits(
  "manuscript/manual/v001_m01_AB.docx",
  "manuscript/manual/v001_m01_edits.yml",
  "manuscript/manual/v001_m01_AB2.docx",
  author = "A. Author",
  date = "2027-01-15"
)
} # }
```
