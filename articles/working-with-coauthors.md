# Working with coauthors

This article is for the person or the AI agent that sends a draft and
handles the edits and the comments of coauthors. [Build and check a
draft](https://www.rwhite.no/writeit/articles/build-and-check-a-draft.md)
comes before it.

## Deliver the draft

- **Commit the draft folder.** Then `git diff --no-index` between the
  rendered `.md` of two drafts shows which numbers changed.
- **Check the `.docx` before you send it.** Unzip it and check that each
  `.xml` and `.rels` part parses.
- **Look at the pages in Word.** The rule `word_pages` reads them in
  LibreOffice. Word can break a line or a page at another place. A table
  with more than 7 columns gets `landscape = TRUE`.

## Working with coauthors

### Questions and notes

- **Send only the open decisions that a coauthor must make,** each in
  plain words with its options. Write settled points as statements, in
  the terms of the reader. Write no “please check”, and no note on data
  that the reader cannot act on.
- **With each draft, send a short note:** which sections changed and
  why, what is theirs to write, and which decisions are open.

### Which file holds the text

- **The `.qmd` is the source until the first submission,** or until the
  coauthors agree on the text in Word. Then their `.docx` holds the
  wording, and nobody copies its tracked changes back into the `.qmd`.
  Record the date.
- **The blocks and the `.qmd` still build the numbers, the figures and
  the checks** after that date.
- **While the `.qmd` is the source, make a redline** against the
  coauthor’s original with the Compare function of Word.
- **Never accept the tracked changes of a coauthor.**
- **Keep agreed text word for word.** Change it only where it is false,
  or where a coauthor asks for new text. Ask the lead author first, and
  make the smallest true correction.
- **An edit that the coauthors did not see** goes into agreed text only
  when it is clearly better.
- **Count the words before and after an edit,** and report the counts
  against the limits.

### Tracked changes

When the `.docx` is the source, make each edit as a tracked change with
[`track_edits()`](https://www.rwhite.no/writeit/reference/track_edits.md),
never with a script of your own. One YAML file lists the edits, with
`find` and `replace`, and the replies, with `comment` and `reply`. The
help page shows the file.

``` r
writeit::track_edits(
  "manuscript/manual/v001_m01_AB.docx",
  edits = "manuscript/manual/v001_m01_edits.yml",
  out = "manuscript/manual/v001_m01_AB2.docx",
  author = "A. Author",
  date = "2027-01-15"
)
```

- **When one item does not fit the document,
  [`track_edits()`](https://www.rwhite.no/writeit/reference/track_edits.md)
  writes nothing** and names the item. Make an edit that it cannot make,
  such as one in a citation field, in Word.
- **An edit in your own earlier insertion is not tracked.** The inserted
  text itself changes. `author` MUST be the name that the earlier
  insertion has.
- **Run
  [`check_tracked_edits()`](https://www.rwhite.no/writeit/reference/check_tracked_edits.md)
  with the same arguments before you send the file.** It stops on a
  change that the YAML file does not list. Run it before you save the
  file in Word, because Word gives new ids.

### Replies to comments

- **Make the edit, then say that it is done.** Do not offer it with “we
  could add” or “in the next round”.
- **Start with the plain verdict:** “The analysis was right, and one
  label was wrong.”
- **State facts.** Write no hedge, no “I suggest”, no correction of an
  earlier reply and no “(tracked)”, because the coauthor sees the
  change.
- **Give the real reason when something cannot be done:** “It needs a
  new data extraction.” Do not write “it is not worth changing”.
- **Do not refer to an earlier version** of the manuscript, the method
  or the analysis.
- **Read the documentation or the code of a package** before you say
  what it does.
- **When a coauthor asks for one numbering or one wording, apply it
  everywhere:** in each table, each figure and the text. Use the order
  and the words of the coauthor’s own table.
- **An AI agent suggests a reply, and the lead author sends it.**
