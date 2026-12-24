# cross_references() and the rule cross_references_found under the rule
# set writeit_2026_12_22. The drafts are invented.

xref_res <- "manuscript/built/v001_m01/resources"

# The main text. Line 1 holds "ED Fig. 2"; line 2 a Nature-style range and
# a supplement pointer; line 3 a missing note, twice; line 4 an old-style
# range with " to " and one with an en dash. Lines 6 to 8 are captions.
xref_main <- c(
  "Extended Data Fig. 1 and ED Fig. 2 show the naps.",
  "Figs. 2\u20134 and Supplementary Table 1 give the counts.",
  "Supplementary Note 3 and Supplementary Note 3 are not there.",
  "Tables S1 to S2 and Figures S1\u2013S3 hold more.",
  "",
  "**Fig. 2 | Nap length by week.**",
  "**Extended Data Fig. 1 | Naps by age.**",
  "**Extended Data Fig. 2 | Naps by region.**"
)
xref_si <- c(
  "## Supplementary Table 1. Naps by day",
  "",
  "Table S1. Naps by night.",
  "",
  "Table S2. Naps by month.",
  "",
  "Figure S1. A nap chart."
)

# The files main.md and main_si.md in a temporary folder.
xref_files <- function(main = xref_main, si = xref_si, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  files <- file.path(dir, c("main.md", "main_si.md"))
  writeLines(main, files[1])
  writeLines(si, files[2])
  return(files)
}

# A project with the draft v001_m01 whose rendered files are `md` (a named
# list: file name, lines), each with its .qmd, and writeit.yml with
# `extends: writeit_2026_12_22`.
xref_project <- function(md, env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  for (n in names(md)) {
    write_lines(home, file.path(xref_res, n), md[[n]])
    write_lines(home, file.path(xref_res, sub("\\.md$", ".qmd", n)), "---")
  }
  writeLines("extends: writeit_2026_12_22", file.path(home, "writeit.yml"))
  return(home)
}

# The rows of cross_references_found in `home`.
xref_findings <- function(home) {
  found <- checkit::folder_findings(
    home,
    "writeit.yml",
    rules = writeit_rules(),
    sets = system.file("rules", package = "writeit"),
    set_pattern = writeit_set_pattern
  )
  found <- found[found$rule == "cross_references_found", ]
  rownames(found) <- NULL
  return(found)
}

test_that("cross_references gives each column of each pointer, in file and line order", {
  files <- xref_files()
  s2 <- "Figs. 2\u20134 and Supplementary Table 1 give the counts"
  s3 <- "Supplementary Note 3 and Supplementary Note 3 are not there"
  s4 <- "Tables S1 to S2 and Figures S1\u2013S3 hold more"
  expect_identical(
    cross_references(files),
    data.frame(
      file = files[1],
      line = c(1L, 1L, 2L, 2L, 2L, 2L, 3L, 4L, 4L, 4L),
      target = c(
        "Extended Data Fig. 1",
        "Extended Data Fig. 2",
        "Fig. 2",
        "Fig. 3",
        "Fig. 4",
        "Supplementary Table 1",
        "Supplementary Note 3",
        "Table S1",
        "Table S2",
        "Figure S1"
      ),
      title = c(
        "Naps by age",
        "Naps by region",
        "Nap length by week",
        NA,
        NA,
        "Naps by day",
        NA,
        "Naps by night",
        "Naps by month",
        "A nap chart"
      ),
      sentence = c(
        "Extended Data Fig. 1 and ED Fig",
        "1 and ED Fig. 2 show the naps",
        s2,
        s2,
        s2,
        "2\u20134 and Supplementary Table 1 give the counts",
        s3,
        s4,
        s4,
        s4
      ),
      found = c(rep(TRUE, 6), FALSE, TRUE, TRUE, TRUE)
    )
  )
})

test_that("cross_references reads ED as Extended Data", {
  x <- cross_references(xref_files())
  expect_identical(
    x[x$line == 1L, c("target", "title", "found")],
    data.frame(
      target = c("Extended Data Fig. 1", "Extended Data Fig. 2"),
      title = c("Naps by age", "Naps by region"),
      found = c(TRUE, TRUE)
    )
  )
})

test_that("cross_references expands a Nature-style range and an old-style range with to", {
  x <- cross_references(xref_files())
  expect_identical(
    x$target[x$line %in% c(2L, 4L)],
    c(
      "Fig. 2",
      "Fig. 3",
      "Fig. 4",
      "Supplementary Table 1",
      "Table S1",
      "Table S2",
      "Figure S1"
    )
  )
})

test_that("cross_references gives no row for a file with no pointer", {
  files <- xref_files(main = "No pointer here.", si = "Nor here.")
  expect_identical(
    cross_references(files),
    data.frame(
      file = character(0),
      line = integer(0),
      target = character(0),
      title = character(0),
      sentence = character(0),
      found = logical(0)
    )
  )
})

test_that("cross_references_found fails each missing pointer, with repeats kept", {
  home <- xref_project(list("main.md" = xref_main, "main_si.md" = xref_si))
  found <- xref_findings(home)
  checkit::expect_rule_red("cross_references_found", found)
  file <- file.path(xref_res, "main.md")
  expect_identical(
    found,
    data.frame(
      rule = "cross_references_found",
      status = "FAIL",
      path = c(file, file),
      detail = paste0(
        file,
        ":3: Supplementary Note 3 has no caption. Fix: correct the pointer,",
        " or add the caption or the heading of the item."
      )
    )
  )
})

test_that("cross_references_found passes when each pointer has its item", {
  home <- xref_project(list(
    "main.md" = xref_main[-3],
    "main_si.md" = xref_si
  ))
  found <- xref_findings(home)
  checkit::expect_rule_green("cross_references_found", found)
  expect_identical(
    found,
    data.frame(
      rule = "cross_references_found",
      status = "PASS",
      path = "",
      detail = paste(
        "each pointer of the .md files of the newest draft names an item",
        "with a caption or a heading"
      )
    )
  )
})

test_that("cross_references_found gives one SKIP row when the newest draft has no .md file", {
  home <- xref_project(list("main.md" = xref_main))
  write_lines(home, "manuscript/manual/v001_m02_AB.docx", "not read")
  expect_identical(
    xref_findings(home),
    data.frame(
      rule = "cross_references_found",
      status = "SKIP",
      path = "",
      detail = paste(
        "there is no .md file of the newest draft, so there is no",
        "cross-reference to check"
      )
    )
  )
})

test_that("the set entry of cross_references_found holds each parameter of the rule function with its default", {
  set <- yaml::read_yaml(
    system.file("rules", "writeit_2026_12_22.yml", package = "writeit")
  )
  defaults <- lapply(
    formals(rule_cross_references_found)[-(1:2)],
    eval,
    envir = environment(rule_cross_references_found)
  )
  entry <- set$cross_references_found
  expect_identical(entry$level, "fail")
  expect_identical(lapply(entry[-1], yaml_value), defaults)
})

test_that("cross_references finds a caption in bold or with Supplementary or Supplemental in front", {
  found <- function(pointer, caption) {
    x <- cross_references(xref_files(pointer, caption))
    return(stats::setNames(x$found, x$title))
  }
  see_s1 <- "See Supplementary Table S1."
  for (caption in c(
    "**Supplementary Table S1.** Illustrative risk.",
    "**Supplementary Table S1. Illustrative risk.** By week.",
    "Supplementary Table S1. Illustrative risk.",
    "**Supplemental Table S1**: Illustrative risk.",
    "**Table S1.** Illustrative risk.",
    "## Supplementary Table S1. Illustrative risk",
    "Table S1. Illustrative risk."
  )) {
    expect_identical(found(see_s1, caption), c("Illustrative risk" = TRUE), info = caption)
  }
  expect_identical(
    found("See Supplementary Table 1.", "**Supplementary Table 1.** Risk."),
    c(Risk = TRUE)
  )
  expect_identical(
    found("See Supplemental Table 1.", "**Supplementary Table 1.** Risk."),
    c(Risk = TRUE)
  )
  expect_identical(
    found("See Supplementary Fig. 1.", "**Supplementary Figure 1.** Risk."),
    c(Risk = TRUE)
  )
  expect_identical(
    found("Figure S1 shows it.", "![Supplementary Figure S1. Risk](a.png)"),
    c(Risk = TRUE)
  )
  # Another number has no caption.
  expect_false(cross_references(xref_files(
    "See Supplementary Table 2.",
    "**Supplementary Table 1.** Risk."
  ))$found)
  expect_false(cross_references(xref_files(
    "See Supplemental Table 2.",
    "**Supplementary Table 1.** Risk."
  ))$found)
})

test_that("cross_references searches a caption in bold after its own label", {
  x <- cross_references(xref_files("Text.", "**Supplementary Table 1.** Risk, as in Supplementary Table 9."))
  expect_identical(x$target, "Supplementary Table 9")
  expect_identical(x$found, FALSE)
})

test_that("cross_references_found reads no Word comment and no tracked deletion, and a line keeps its number", {
  home <- xref_project(list("paper.md" = c(
    "The <span class=\"comment-start\" id=\"1\" data-author=\"A B\"",
    "data-date=\"2026-01-01\">See Supplementary Table 7.",
    "",
    "And Supplementary Table 8.</span>rate<span id=\"1\" class=\"comment-end\"></span> rose.",
    "<span class=\"deletion\">Supplementary Table 6</span> See",
    "<span class=\"insertion\">Supplementary Table 5</span>."
  )))
  expect_identical(
    sub("[.] Fix:.*", "", xref_findings(home)$detail),
    paste0(xref_res, "/paper.md:6: Supplementary Table 5 has no caption")
  )
})

test_that("a line of the text that starts with a pointer and a full stop is no caption", {
  x <- cross_references(xref_files(c("The rates are in", "Supplementary Table 5. They rose."), "Text."))
  expect_identical(x$target, "Supplementary Table 5")
  expect_identical(x$found, FALSE)
  # A comment before a caption leaves it the first of its paragraph.
  caption <- c("<span class=\"comment-start\">A", "note.</span>**Supplementary Table 5.** Rates.")
  x <- cross_references(xref_files("See Supplementary Table 5.", caption))
  expect_identical(x$title, "Rates")
})

test_that("an old-style caption starts a paragraph, also when a comment stands before it", {
  text <- c("The rates are in", "<span class=\"comment-start\">Check</span>Table S5. They rose.")
  x <- cross_references(xref_files(text, "Text."))
  expect_identical(x$target, "Table S5")
  expect_identical(x$found, FALSE)
  # The first line after a blank line or a heading does.
  x <- cross_references(xref_files("See Tables S1 and S2.", c("# Tables", "Table S1. One.", "", "Table S2. Two.")))
  expect_identical(x$title, c("One", "Two"))
})

test_that("a caption without a title is none, and its line is searched", {
  for (line in c("Supplementary Table 5.", "**Supplementary Table 5.**", "**Supplementary Table 5**: _._")) {
    x <- cross_references(xref_files("See Supplementary Table 5.", line))
    expect_identical(x$found, c(FALSE, FALSE), info = line)
  }
  x <- cross_references(xref_files("See Table S5.", "Table S5.  ."))
  expect_identical(x$found, c(FALSE, FALSE))
})

test_that("Supplementary Figure in full points to the supplementary figure", {
  si <- "**Supplementary Figure 1.** Risk."
  x <- cross_references(xref_files("See Supplementary Figure 2.", si))
  expect_identical(x$target, "Supplementary Fig. 2")
  expect_identical(x$found, FALSE)
  x <- cross_references(xref_files("See Supplemental Figures 1 and 2.", c(si, "", "## Supplementary Fig. 2. Rate")))
  expect_identical(x$title, c("Risk", "Rate"))
  # The main figure needs no caption, and one with an S keeps its label.
  x <- cross_references(xref_files("See Figure 2 and Supplementary Figure S3.", "Text."))
  expect_identical(x$target, c("Figure 2", "Figure S3"))
  expect_identical(x$found, c(TRUE, FALSE))
})

# Lists with two forms of number -----------------------------------------------------

test_that("a list after a supplementary word with and without an S is a finding, for figures and tables, singular and plural", {
  for (kind in c("Figure", "Figures", "Fig.", "Figs.", "Table", "Tables")) {
    for (word in c("Supplementary", "Supplemental")) {
      x <- paste(word, kind, "1 and S2")
      expect_identical(xref_mixed(paste("See", x, "here.")), x, info = x)
    }
  }
  for (x in c(
    "Supplementary Tables S1 and 2",
    "Supplementary Tables S1, 2, and 3",
    "Supplementary Tables S1, S2 & 3"
  )) {
    expect_identical(xref_mixed(x), x, info = x)
  }
})

test_that("a range with and without an S is a finding, with and without a supplementary word", {
  for (kind in c("Figure", "Figures", "Fig.", "Figs.", "Table", "Tables")) {
    for (range in c("1-S2", "1\u2013S2", "1 to S2", "S1-2")) {
      x <- paste(kind, range)
      expect_identical(xref_mixed(x), x, info = x)
      x <- paste("Supplementary", x)
      expect_identical(xref_mixed(x), x, info = x)
    }
  }
  expect_identical(xref_mixed("Figures 1 and 2-S3"), "Figures 1 and 2-S3")
})

test_that("a list with one form, and a list without a supplementary word, is no such finding", {
  for (x in c(
    "Supplementary Figures S1 and S2",
    "Supplementary Tables 1, 2, and 3",
    "Supplementary Figures S1-S3",
    "Figures 1 and S2",
    "Tables 1, 2, and S3-S4",
    "Supplementary Table S1 and 12 persons",
    "Supplementary Tables S1 and 25% of them",
    "Supplementary Tables S1 and 2.5 kg",
    "Supplementary Table S1, 12 persons"
  )) {
    expect_identical(xref_mixed(x), character(0), info = x)
  }
  # These lists have their targets, as before.
  target <- function(x) return(cross_references(xref_files(x, "Text."))$target)
  expect_identical(target("Figures 1 and S2."), c("Figure 1", "Figure S2"))
  expect_identical(target("Supplementary Figures S1 and S2."), c("Figure S1", "Figure S2"))
  expect_identical(
    target("Supplementary Tables 1 and 2."),
    c("Supplementary Table 1", "Supplementary Table 2")
  )
})

test_that("cross_references_found fails a list with two forms once, with its fix, and gives it no target", {
  home <- xref_project(list(
    "main.md" = "See Supplementary Figures 1 and S2, and Table S9.",
    "main_si.md" = "**Supplementary Figure 1.** Risk."
  ))
  detail <- sub("[.] Fix:.*", "", xref_findings(home)$detail)
  expect_identical(
    sub("^[^ ]*main.md:1: ", "", detail),
    c(
      paste0(
        "\"Supplementary Figures 1 and S2\" has a number with an S and one without, so write ",
        "each supplementary number with its S, such as S1 and S2"
      ),
      "Table S9 has no caption"
    )
  )
  x <- cross_references(file.path(home, xref_res, c("main.md", "main_si.md")))
  expect_identical(x$target, c("Supplementary Figures 1 and S2", "Table S9"))
  expect_identical(x$found, c(FALSE, FALSE))
})

test_that("after a supplementary word, each joiner makes one run of numbers, in both orders", {
  joiners <- c(
    comma = ", ", semicolon = "; ", and = " and ", ampersand = " & ", to = " to ",
    hyphen = "-", "en dash" = "\u2013", "em dash" = "\u2014"
  )
  for (name in names(joiners)) {
    for (ends in list(c("1", "S2"), c("S1", "2"))) {
      x <- paste0("Supplementary Figures ", ends[1], joiners[[name]], ends[2])
      expect_identical(xref_mixed(paste0("See ", x, ".")), x, info = paste(name, x))
    }
    # No pair of these runs is a range or a list of two forms by itself.
    for (numbers in list(c("1", "2", "S3"), c("S1", "S2", "3"))) {
      long <- paste("Supplementary Figure", paste(numbers, collapse = joiners[[name]]))
      expect_identical(xref_mixed(paste0("See ", long, ".")), long, info = name)
    }
  }
  # A run of more than two, with two joiners at once.
  for (x in c(
    "Supplementary Tables S1, S2, 3",
    "Supplementary Figure 1; and S2",
    "Supplementary Fig. S1-S2, S4; 5"
  )) {
    expect_identical(xref_mixed(paste0("(", x, ")")), x, info = x)
  }
  # A word after a number with an S changes nothing.
  expect_identical(
    xref_mixed("Supplementary Figures 1, S2 show it."),
    "Supplementary Figures 1, S2"
  )
  expect_identical(
    xref_mixed("Supplementary Tables S1 and 2 show it."),
    "Supplementary Tables S1 and 2"
  )
})

test_that("a number that counts something is not in the run of a supplementary word", {
  for (x in c(
    "Supplementary Figure S1, 2 weeks after birth",
    "Supplementary Figure S1, 2-week follow-up",
    "Supplementary Figure S1; 12 persons",
    "Supplementary Figures S1, S2, 3 weeks after birth",
    "Supplementary Figure S1, 2.5 kg",
    "Supplementary Figure S1, 2%",
    "Supplementary Figures S1, S2; S3 & S4",
    "Figures 1, S2"
  )) {
    expect_identical(xref_mixed(x), character(0), info = x)
  }
})

test_that("the last item of a list with a comma before and is a target, and Fig. 1 has the title of Figure 1", {
  x <- cross_references(xref_files(
    c("Tables S1, S2, and S3 and Fig. 1 show it.", "", "**Figure 1.** Counts."),
    "A text."
  ))
  expect_identical(
    x$target,
    c("Table S1", "Table S2", "Table S3", "Fig. 1")
  )
  expect_identical(x$title, c(NA, NA, NA, "Counts"))
  x <- cross_references(xref_files(c("See Figure 1.", "", "**Fig. 1 | Counts.**")))
  expect_identical(x$title, "Counts")
})
