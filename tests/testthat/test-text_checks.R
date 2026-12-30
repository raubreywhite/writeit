# The text rules no_em_dash, no_list_lines and no_internal_names under the
# rule set writeit_2026_12_22, and text_notes(). The drafts are invented.

text_res <- "manuscript/built/v001_m01/resources"
text_paper <- file.path(text_res, "paper.md")
text_si <- file.path(text_res, "paper_si.md")
text_rules <- c("no_em_dash", "no_list_lines", "no_internal_names")

# The main text of the draft. Line 3 holds an em dash; lines 4, 5 and 6
# hide a path, an em dash and a snake_case name in an image, a comment and
# a math span; line 7 is a list line; line 11 is a list line under Key
# points; lines 15, 16 and 23 hold internal names; line 20, in the
# reference section, holds an em dash, a version and a snake_case name.
paper_lines <- c(
  "# A made-up study of naps",
  "",
  "The nap length rose \u2014 a little.",
  "![Figure 1](figures/fig_1_naps.png)",
  "<!-- a note on results/v009 \u2014 and nap_len -->",
  "The model $\\alpha_1 + z_j$ has one term.",
  "- a bullet in the main text",
  "",
  "## Key points",
  "",
  "- a bullet under Key points",
  "",
  "## Methods",
  "",
  "We read naps.rds and the column nap_len.",
  "The item NP34 is a label.",
  "",
  "# References",
  "",
  "1. Doe J. A title. doi:10.1000/abc.v001.x with snake_ref \u2014 here.",
  "",
  "## Figure legends",
  "Legend of a figure in the results/ folder."
)
si_lines <- c(
  "# Supplementary Methods 1",
  "- a list line in the supplement",
  "The variable nap_cat."
)
text_good <- c(
  "# A made-up study of naps",
  "",
  "The nap length rose, a little, in the main text.",
  "",
  "# References",
  "",
  "1. Doe J. A title with snake_ref and v001."
)

# A project with the draft v001_m01 whose rendered files are `md` (a named
# list: file name, lines), each with its .qmd, and writeit.yml with
# `extends: writeit_2026_12_22` and the lines `yml`.
text_project <- function(md, yml = character(0), env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  for (n in names(md)) {
    write_lines(home, file.path(text_res, n), md[[n]])
    write_lines(home, file.path(text_res, sub("\\.md$", ".qmd", n)), "---")
  }
  writeLines(
    c("extends: writeit_2026_12_22", yml),
    file.path(home, "writeit.yml")
  )
  return(home)
}

# The findings of the three text rules in `home`, with the rules of writeit
# and the rule sets of writeit.
text_findings <- function(home) {
  found <- checkit::folder_findings(
    home,
    "writeit.yml",
    rules = writeit_rules(),
    sets = system.file("rules", package = "writeit"),
    set_pattern = writeit_set_pattern
  )
  found <- found[found$rule %in% text_rules, ]
  rownames(found) <- NULL
  return(found)
}

# The expected FAIL rows of the rule `rule` for the file `file`, the lines
# `line` and the texts `what`.
fail_rows <- function(rule, file, line, what, fix) {
  return(data.frame(
    rule = rule,
    status = "FAIL",
    path = file,
    detail = paste0(file, ":", line, ": ", what, ". Fix: ", fix, ".")
  ))
}
fix_dash <- "write a colon, a comma or a full stop in place of the em dash"
fix_list <- paste(
  "write the list as sentences, or name its section in lists_under in the",
  "config file"
)
fix_name <- "write the name in words that a reader of the paper knows"

# The rows of the three rules on a draft with no finding.
text_pass <- data.frame(
  rule = text_rules,
  status = "PASS",
  path = "",
  detail = c(
    "no line of the .md files of the newest draft holds an em dash",
    paste(
      "no line of the main text of the .md files of the newest draft is a",
      "list line, outside the sections of lists_under"
    ),
    paste(
      "no line of the .md files of the newest draft, outside the reference",
      "section, holds an internal name"
    )
  )
)

test_that("no_em_dash fails each line with an em dash, outside an image, a comment and a math span", {
  home <- text_project(list("paper.md" = paper_lines, "paper_si.md" = si_lines))
  found <- text_findings(home)
  checkit::expect_rule_red("no_em_dash", found)
  expect_identical(
    found[found$rule == "no_em_dash", ],
    fail_rows("no_em_dash", text_paper, c(3, 20), "an em dash", fix_dash)
  )
})

test_that("no_internal_names reads an image whose caption goes over lines as one image", {
  paper <- c(
    "# A paper",
    "",
    "![Figure 1. The \\[made-up\\] nap",
    "- length](../fig_1_naps.png) of nap_len",
    "",
    "<img src=\"../fig_2_naps.png\" style=\"width:50.0%\"",
    "alt=\"Figure 2. The naps\" />",
    "",
    "![an open bracket of nap_a",
    "",
    "The column nap_b](x.png) is here."
  )
  home <- text_project(list("paper.md" = paper))
  found <- text_findings(home)
  expect_identical(
    found$detail[found$rule == "no_internal_names"],
    paste0(
      text_paper,
      c(
        ":4: the internal name \"nap_len\"",
        ":9: the internal name \"nap_a\"",
        ":11: the internal name \"nap_b\""
      ),
      ". Fix: ",
      fix_name,
      "."
    )
  )
  # The second line of the caption is no list line.
  checkit::expect_rule_green("no_list_lines", found)
})

test_that("an image that does not close hides no text", {
  paper <- c(
    "![Figure 1. Curve](../fig_1_curve.png",
    "The variable nap_len was recorded (weekly).",
    "",
    "<img src=\"a.png\"",
    "The variable nap_cat was > 5."
  )
  found <- text_findings(text_project(list("paper.md" = paper)))
  names <- found$detail[found$rule == "no_internal_names"]
  expect_match(names, "\"fig_1_curve\"|\"nap_len\"|\"nap_cat\"")
  expect_identical(sub("^.*md:([0-9]+): .*$", "\\1", names), c("1", "2", "5"))
})

test_that("an image does not go over a heading", {
  x <- c("![Curve", "# Results", "The variable nap_len](plot.png)")
  expect_identical(without_images(x), x)
  for (heading in c("   ###### Results", "#", "##\tResults")) {
    x[2] <- heading
    expect_identical(without_images(x), x, info = heading)
  }
  # A backslash before the end of the line changes nothing.
  x <- c("![Curve\\", "# Results", "nap_len](plot.png)")
  expect_identical(without_images(x), x)
  x <- c("<img alt=\"Curve", "# Results", "nap_len\" />")
  expect_identical(without_images(x), x)
  # These lines start no heading.
  for (line in c("#1 of nap_len", "    # nap_len", "####### nap_len")) {
    x <- c("![Curve", line, "b](plot.png)")
    expect_identical(without_images(x), rep("", 3), info = line)
  }
})

test_that("an image ends at the bracket that closes its path, as in Markdown", {
  images <- c(
    "![a](x_1.png)",
    "![a](x_(1).png)",
    "![a](<x 1_a.png>)",
    "![a](x_1.png \"a (b) c_d\")",
    "![a](x_1.png 'a_b')",
    "![a [b_c] \\] d](x_1.png)",
    "<img src=\"x_1.png\" alt=\"a > b_c\" />"
  )
  expect_identical(
    without_images(paste0(images, " and (nap_len).")),
    rep(" and (nap_len).", length(images))
  )
  # A path with a space, and a bracket after a backslash, start no image.
  other <- c("![a](x_1.png and y)", "\\![a](x_1.png)")
  expect_identical(without_images(other), other)
  # Two images on one line, and one image over lines.
  expect_identical(
    without_images(c("![a](x.png) ![b](y.png)", "![a", "b](x.png", "\"c\") d")),
    c(" ", "", "", " d")
  )
})

test_that("no_list_lines fails each list line of the main text, and not of the supplement", {
  home <- text_project(list("paper.md" = paper_lines, "paper_si.md" = si_lines))
  found <- text_findings(home)
  checkit::expect_rule_red("no_list_lines", found)
  rows <- found[found$rule == "no_list_lines", ]
  rownames(rows) <- NULL
  expect_identical(
    rows,
    fail_rows(
      "no_list_lines",
      text_paper,
      c(7, 11),
      "a list line in the main text",
      fix_list
    )
  )
})

test_that("no_internal_names fails each line with an internal name, outside the reference section", {
  home <- text_project(list("paper.md" = paper_lines, "paper_si.md" = si_lines))
  found <- text_findings(home)
  checkit::expect_rule_red("no_internal_names", found)
  rows <- found[found$rule == "no_internal_names", ]
  rownames(rows) <- NULL
  expect_identical(
    rows,
    rbind(
      fail_rows(
        "no_internal_names",
        text_paper,
        c(15, 23),
        c("the internal name \".rds\"", "the internal name \"results/\""),
        fix_name
      ),
      fail_rows(
        "no_internal_names",
        text_si,
        3,
        "the internal name \"nap_cat\"",
        fix_name
      )
    )
  )
})

test_that("the three text rules pass a draft with no finding", {
  home <- text_project(list("paper.md" = text_good))
  found <- text_findings(home)
  for (rule in text_rules) {
    checkit::expect_rule_green(rule, found)
  }
  expect_identical(found, text_pass)
})

test_that("a writeit.yml override of lists_under and of extra changes the findings", {
  home <- text_project(
    list("paper.md" = paper_lines),
    c(
      "rules:",
      "  no_list_lines:",
      "    lists_under: [Key points]",
      "  no_internal_names:",
      "    extra: ['\\bNP[0-9]{2}\\b']"
    )
  )
  found <- text_findings(home)
  expect_identical(
    found,
    rbind(
      fail_rows("no_em_dash", text_paper, c(3, 20), "an em dash", fix_dash),
      fail_rows(
        "no_list_lines",
        text_paper,
        7,
        "a list line in the main text",
        fix_list
      ),
      fail_rows(
        "no_internal_names",
        text_paper,
        c(15, 16, 23),
        c(
          "the internal name \".rds\"",
          "the internal name \"NP34\"",
          "the internal name \"results/\""
        ),
        fix_name
      )
    )
  )
})

test_that("no_list_lines passes a list in sap.md without a parameter, and fails one in another file", {
  list_lines <- c("# Models", "", "- one model", "- two models")
  home <- text_project(list("main.md" = "A text.", "sap.md" = list_lines))
  checkit::expect_rule_green("no_list_lines", text_findings(home))
  home <- text_project(list("main.md" = "A text.", "recap_sap.md" = list_lines))
  found <- text_findings(home)
  checkit::expect_rule_red("no_list_lines", found)
  expect_identical(sum(found$rule == "no_list_lines"), 2L)
})

test_that("a writeit.yml override of supplement names the file that MAY hold list lines", {
  home <- text_project(
    list("paper.md" = text_good, "paper_supp.md" = si_lines[1:2]),
    c(
      "rules:",
      "  no_list_lines:",
      "    supplement: '_supp\\.md$'"
    )
  )
  expect_identical(text_findings(home), text_pass)
})

test_that("each text rule gives one SKIP row when the newest draft has no .md file", {
  home <- text_project(list("paper.md" = paper_lines))
  write_lines(home, "manuscript/manual/v001_m02_AB.docx", "not read")
  expect_identical(
    text_findings(home),
    data.frame(
      rule = text_rules,
      status = "SKIP",
      path = "",
      detail = paste(
        "there is no .md file of the newest draft, so there is no text to",
        "check"
      )
    )
  )
})

test_that("text_notes gives the unfinished markers, the mannered words and the corrective contrasts", {
  dir <- withr::local_tempdir()
  a <- file.path(dir, "a.md")
  b <- file.path(dir, "b.md")
  writeLines(
    c(
      "Notably, the nap was long. TODO",
      "<!-- TODO in a comment -->",
      "We used counts rather than rates, not only once.",
      "[VERIFY the count] and a robust estimate.",
      "Nothing to note here."
    ),
    a
  )
  writeLines(c("We sleep instead of nap.", "NOTE: ask"), b)
  expect_identical(
    text_notes(c(a, b)),
    data.frame(
      file = c(a, a, a, a, a, b, b),
      line = c(1L, 4L, 1L, 4L, 3L, 2L, 1L),
      kind = c(
        "unfinished marker",
        "unfinished marker",
        "mannered prose",
        "mannered prose",
        "corrective contrast",
        "unfinished marker",
        "corrective contrast"
      ),
      match = c(NA, NA, "Notably", "robust", "rather than", NA, "instead of")
    )
  )
  expect_identical(
    text_notes(character(0)),
    data.frame(
      file = character(0),
      line = integer(0),
      kind = character(0),
      match = character(0)
    )
  )
})

# The match of the note "reader instruction" for each line of `x`, and NA without one.
instruction_of <- function(x) {
  file <- withr::local_tempfile(fileext = ".md")
  writeLines(x, file)
  notes <- text_notes(file)
  notes <- notes[notes$kind == "reader instruction", ]
  return(notes$match[match(seq_along(x), notes$line)])
}

test_that("text_notes gives each reader instruction, and no_internal_names the lines with only a name of a file", {
  lines <- c(
    "What does Table 2 show?",
    "How should this supplement be read?",
    "# Reading the results",
    "Read the table from left to right.",
    "This section describes the supplementary tables.",
    "See the file data_behind_figures.xlsx for the numbers.",
    "The workbook holds one sheet for each table."
  )
  expect_identical(
    instruction_of(lines),
    c(
      "What does Table 2 show?",
      "How should this supplement be read?",
      "Reading the results",
      "Read the table",
      "This section describes",
      "See the file",
      "workbook"
    )
  )
  expect_identical(
    instruction_of(c("Here is how to read it.", "Open the second sheet.")),
    c("how to read", "Open the second sheet")
  )
  names_only <- c(
    "The rows are in the sheet tab_s2 of tables.xlsx.",
    "The figure was drawn by draw_blocks()."
  )
  expect_identical(instruction_of(names_only), c(NA_character_, NA_character_))
  found <- text_findings(text_project(list("main.md" = names_only)))
  expect_identical(
    found$status[found$rule == "no_internal_names"],
    c("FAIL", "FAIL")
  )
})

test_that("a quoted item, an abbreviation note, a web address, a reference and a file label are no reader instruction", {
  lines <- c(
    "We asked: \"How often did you feel sad?\"",
    "We asked: \u201cHow often did you feel sad?\u201d and \u2018Do you nap?\u2019",
    "CI, confidence interval. Percentages use all women as the denominator.",
    "The code is at https://www.example.org/workbook?item=1 for each reader.",
    "The open-label trial kept one file for each person.",
    "The codes are listed (see Supplementary File 1).",
    "# References",
    "1. Doe J. Does a nap help? Made-up Journal. 2020."
  )
  expect_identical(instruction_of(lines), rep(NA_character_, length(lines)))
})

test_that("a scientific question gives a reader instruction, which the reader drops", {
  expect_identical(
    instruction_of(c(
      "Sleep is short. Does exposure raise the risk of the outcome?",
      "Does the item \"Do you nap?\" measure sleep?"
    )),
    c(
      "Does exposure raise the risk of the outcome?",
      "Does the item \"Do you nap?\" measure sleep?"
    )
  )
})

test_that("each set entry of a text rule holds each parameter of the rule function with its default", {
  set <- yaml::read_yaml(
    system.file("rules", "writeit_2026_12_22.yml", package = "writeit")
  )
  fns <- list(
    no_em_dash = rule_no_em_dash,
    no_list_lines = rule_no_list_lines,
    no_internal_names = rule_no_internal_names
  )
  for (rule in names(fns)) {
    defaults <- lapply(
      formals(fns[[rule]])[-(1:2)],
      eval,
      envir = environment(fns[[rule]])
    )
    entry <- lapply(set[[rule]][-1], yaml_value)
    expect_identical(entry, defaults)
  }
})

# Word comments and tracked changes ---------------------------------------------------

span <- function(class, text) {
  return(paste0("<span class=\"", class, "\" data-author=\"A\">", text, "</span>"))
}

test_that("without_comments() removes comments and deletions, and keeps the text beside them, insertions and code", {
  one <- function(x) return(without_comments(x))
  expect_identical(
    one(paste0("a ", span("comment-start", "note *b* <b>"), "rate", span("comment-end", ""), " c")),
    "a rate c"
  )
  expect_identical(one(paste0("a ", span("deletion", "old"), span("insertion", "new"))), "a new")
  # A span inside a span: the deletion of an insertion, and a comment with a span.
  expect_identical(one(span("insertion", paste0("a", span("deletion", "b"), "c"))), "ac")
  expect_identical(one(paste0(span("comment-start", paste0("a", span("mark", "b"), "c")), "d")), "d")
  expect_identical(one(span("mark", "a")), span("mark", "a"))
  expect_identical(one(paste0(span("mark", "a"), span("deletion", "b"))), span("mark", "a"))
  # Lines keep their number, and a line that was only comment is not blank.
  expect_identical(
    one(c("a <span class=\"comment-start\">b", "c", "", "d</span>e", "", "f")),
    c("a ", emptied_line, emptied_line, "e", "", "f")
  )
  code <- c("```", span("deletion", "a"), "```")
  expect_identical(one(code), code)
  # A span without its end stays.
  expect_identical(one("a <span class=\"deletion\">b"), "a <span class=\"deletion\">b")
})

test_that("each text rule and text_notes() leave a Word comment and a tracked deletion out, and read an insertion", {
  hidden <- "TODO: notably, plan_x \u2014 here"
  md <- c(
    "# A study",
    "",
    paste0("The rate ", span("comment-start", hidden), "rose", span("comment-end", ""), "."),
    paste0("It ", span("deletion", hidden), "fell."),
    "",
    "<span class=\"comment-start\">A list:",
    "- one</span>",
    "The end."
  )
  home <- text_project(list("main.md" = md))
  expect_identical(unique(text_findings(home)$status), "PASS")
  file <- file.path(home, text_res, "main.md")
  expect_identical(nrow(text_notes(file)), 0L)
  writeLines(c(md, "", span("insertion", hidden)), file)
  found <- text_findings(home)
  expect_identical(found$rule[found$status == "FAIL"], c("no_em_dash", "no_internal_names"))
  expect_identical(text_notes(file)$line, c(10L, 10L))
})

test_that("the text of make_checklists() and of the Methods holds no Word comment, from an .md and from a .docx of Pandoc", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  folder <- withr::local_tempdir()
  from <- file.path(folder, "a.txt")
  writeLines(c(
    "# Methods",
    "",
    "The [It was 1.234.]{.comment-start id=\"1\" author=\"A\"}rate[]{.comment-end id=\"1\"} was [5.678]{.deletion author=\"A\"}[9.123]{.insertion author=\"A\"}."
  ), from)
  for (to in c("a.md", "a.docx")) {
    rmarkdown::pandoc_convert(
      from,
      to = if (to == "a.md") "gfm" else "docx",
      from = "markdown",
      output = to,
      wd = folder
    )
    text <- manuscript_text(file.path(folder, to))$full
    expect_identical(sub("^(# )?Methods ", "", text), "The rate was 9.123.", info = to)
  }
  # The .md holds the comment as a span.
  expect_match(paste(readLines(file.path(folder, "a.md")), collapse = " "), "comment-start")
})

test_that("text_notes gives a label with a colon that stands for a sentence", {
  f <- withr::local_tempfile(fileext = ".md")
  writeLines(
    c(
      "A woman leaves the arm when she stops. Censoring: first excess week.",
      "Truncation: 1st and 99th percentiles [11].",
      "Lifetime washout: one initiation per comparison.",
      "## Methods: weights",
      "- Horizon: 1 year.",
      "| Horizon: 1 year | 2 |",
      "Abbreviations: aOR, adjusted odds ratio.",
      "We used two horizons: one year and three years.",
      "Women were followed until one of these events: death or loss.",
      "The risk rose.  Fallback: linear.",
      "## Methods. Censoring: first excess week.",
      "- Follow-up. Censoring: first excess week.",
      "1. Censoring: first excess week.",
      "| One year. Censoring: first excess week. |",
      "List of abbreviations: aOR, adjusted odds ratio.",
      "Done. List of abbreviations: aOR, adjusted odds ratio.",
      "Study abbreviations: aOR, adjusted odds ratio.",
      "We used these abbreviations: aOR and CI. Censoring: first excess week."
    ),
    f
  )
  notes <- text_notes(f)
  notes <- notes[notes$kind == "clipped sentence", ]
  expect_identical(notes$line, c(1:3, 10L, 18L))
  expect_identical(
    notes$match,
    c("Censoring:", "Truncation:", "Lifetime washout:", "Fallback:", "Censoring:")
  )
})
