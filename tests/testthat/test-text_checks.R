# The text rules no_em_dash, no_list_lines and no_internal_names under the
# rule set writeit_2026_12_04, and text_notes(). The drafts are invented.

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
# `extends: writeit_2026_12_04` and the lines `yml`.
text_project <- function(md, yml = character(0), env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  for (n in names(md)) {
    write_lines(home, file.path(text_res, n), md[[n]])
    write_lines(home, file.path(text_res, sub("\\.md$", ".qmd", n)), "---")
  }
  writeLines(
    c("extends: writeit_2026_12_04", yml),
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

test_that("each set entry of a text rule holds each parameter of the rule function with its default", {
  set <- yaml::read_yaml(
    system.file("rules", "writeit_2026_12_04.yml", package = "writeit")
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
