# cross_references() and the rule cross_references_found under the rule
# set writeit_2026_12_04. The drafts are invented.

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
  "Table S1. Naps by night.",
  "Table S2. Naps by month.",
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
# `extends: writeit_2026_12_04`.
xref_project <- function(md, env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  for (n in names(md)) {
    write_lines(home, file.path(xref_res, n), md[[n]])
    write_lines(home, file.path(xref_res, sub("\\.md$", ".qmd", n)), "---")
  }
  writeLines("extends: writeit_2026_12_04", file.path(home, "writeit.yml"))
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
    system.file("rules", "writeit_2026_12_04.yml", package = "writeit")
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
