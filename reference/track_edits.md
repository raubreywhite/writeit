# Make tracked edits and replies in a coauthor's Word file

`track_edits()` writes a copy of a `.docx` file with the edits of a YAML
file as tracked changes, and with its replies to comments. The file of
the coauthor does not change, and its earlier tracked changes and
comments stay.

## Usage

``` r
track_edits(docx, edits, out, author, date)
```

## Arguments

- docx:

  The path of the coauthor's `.docx` file.

- edits:

  The path of the YAML file with the edits and the replies.

- out:

  The path of the `.docx` file to write. It MUST NOT exist. Its folder
  is created.

- author:

  The name on each new change and reply, as one string.

- date:

  Their date: a `Date`, a `POSIXct`, or a string such as `"2027-01-15"`
  or `"2027-01-15T09:30:00Z"`.

## Value

`out`, invisibly.

## Details

A tracked change is as small as whole words allow: the words that `find`
and `replace` share at the start and at the end stay untouched. A change
of the format ends a word too.

The format of the new text follows these rules:

- A character that stays the same at the start or at the end of a
  changed word keeps its format.

- The other new text takes the format of the text that it replaces. When
  that text has more than one format, such as plain and superscript, the
  function stops. Give an item for each format.

- Text that replaces nothing takes the format of the text before it.
  After superscript or subscript, a space or a sign of punctuation takes
  the nearest other format. A letter or a number directly before or
  after such text stops, because its format is not clear. Superscript or
  subscript from a character style counts too.

The place of an edit decides its form:

- In an earlier insertion of `author`, the inserted text itself changes.
  This change is not tracked: a person who rejects the insertion rejects
  it too.

- In an insertion of another person, the edit is a tracked change inside
  it.

- At the border of an earlier insertion of `author`, new text is a
  tracked change of its own. A replacement that goes over the border
  stops. Give an item for each side.

- Two earlier insertions of `author` side by side stay two, and they
  have a border between them. New words at that border are a tracked
  change of their own. A changed word belongs to the insertion that it
  stands in, also at the border: `result` to `results`.

- In text that a person deleted, the function stops.

The function stops, names each item at fault, and writes nothing in
these cases:

- A `find` or a `comment` is not there, or it is there more than once.

- The change goes over a field such as a citation, a hyperlink, a
  footnote mark or a content control. The same holds for moved text,
  hidden text, a picture, an equation and a symbol. Each of them MAY
  stand in the part of `find` that stays the same.

- The text is in a text box.

- Word can show or hide a part of the text, and the function does not
  know which: more than one of the run, its styles and the styles below
  them sets hidden text. It stops when `find` goes over such text, when
  `find` could be there a second time, and when the change stands
  directly beside such text.

- Two items share text, or make changes at the same place.

- The change fits two places that differ in the format or in the tracked
  changes. An example is one of two equal words, where only one is bold.

A reply goes into the thread of its comment. Word has threads of one
level, so a reply to a reply goes to the end of the same thread.

When two tracked changes of the coauthor's file have the same id, the
second one gets a new id in `out`. Word gives new ids too, each time it
saves a file.

The function runs
[`check_tracked_edits()`](https://www.rwhite.no/writeit/reference/check_tracked_edits.md)
before it writes `out`.

## The file of edits

The file is a list, and each item has two keys:

- An edit has `find` and `replace`. `find` is text that is in the
  document once, in one paragraph. An empty `replace` deletes it. To
  insert text, repeat `find` in `replace` with the new text.

- A reply has `comment` and `reply`. `comment` is the text of a comment,
  or its start, that is there once. Each line of `reply` is a paragraph,
  also an empty one. Empty lines at its end are left out.

    - find: a cohort of 100 adults
      replace: a cohort of 120 adults
    - find: "very "
      replace: ""
    - comment: Is this the final number
      reply: Yes, it is.

Each value is text, also a number such as `5.10`. Put a value in quotes
when it holds `: ` or ` #`, or when a space at its start or end counts.
`find` MUST have the signs of the Word file, such as a non-breaking
space or a curly quote. The body, the headers, the footers, the
footnotes and the endnotes count as the document. Hidden text does not.

## See also

The article "Working with coauthors" on the website of writeit, for the
place of this step in the work with a coauthor.

Other coauthor files:
[`check_tracked_edits()`](https://www.rwhite.no/writeit/reference/check_tracked_edits.md)

## Examples

``` r
folder <- tempfile("track_edits")
dir.create(folder)
coauthor <- file.path(folder, "coauthor.docx")
text <- file.path(folder, "text.md")
writeLines("We followed a cohort of 100 adults.", text)
rmarkdown::pandoc_convert(text, to = "docx", output = coauthor)

edits <- file.path(folder, "edits.yml")
writeLines(c("- find: 100 adults", "  replace: 120 adults"), edits)
out <- file.path(folder, "edited.docx")
track_edits(coauthor, edits, out, author = "A. Author", date = "2027-01-15")
check_tracked_edits(coauthor, edits, out, author = "A. Author", date = "2027-01-15")
unlink(folder, recursive = TRUE)
```
