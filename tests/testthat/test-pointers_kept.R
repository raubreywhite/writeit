# The rule pointers_kept under the rule set writeit_2026_12_22. The drafts are invented.

# Writes the draft `key` of `home` with the main text `main` and the captions `titles`, the
# titles of Table S1, Table S2 and so on.
pointer_draft <- function(home, key, main, titles) {
  folder <- file.path("manuscript/built", key, "resources")
  captions <- paste0("**Table S", seq_along(titles), ".** ", titles, ".")
  files <- list(
    manuscript = c("# Results", "", main),
    supplement = as.vector(rbind(captions, ""))
  )
  for (n in names(files)) {
    write_lines(home, file.path(folder, paste0(n, ".md")), files[[n]])
    write_lines(home, file.path(folder, paste0(n, ".qmd")), "x")
  }
  return(invisible(home))
}

# The status and the detail of pointers_kept, without the fix, for a project with the drafts
# v001_m01 and v001_m02. Each is list(main, titles).
pointer_rows <- function(old, new) {
  home <- withr::local_tempdir()
  writeLines("extends: writeit_2026_12_22", file.path(home, "writeit.yml"))
  if (!is.null(old)) {
    pointer_draft(home, "v001_m01", old[[1]], old[[2]])
  }
  pointer_draft(home, "v001_m02", new[[1]], new[[2]])
  found <- pointer_findings(home)
  return(paste(found$status, sub(". Fix: .*$", "", found$detail)))
}

pointer_findings <- function(home) {
  found <- checkit::folder_findings(
    home,
    "writeit.yml",
    rules = writeit_rules(),
    sets = system.file("rules", package = "writeit"),
    scope = writeit_scope,
    set_pattern = writeit_set_pattern
  )
  return(found[found$rule == "pointers_kept", ])
}

pointer_pass <- function(n, of = 2) {
  return(paste0(
    "PASS pointers compared with v001_m01: ",
    n,
    " of ",
    of,
    if (n > 0) ", and none of them stayed behind"
  ))
}

pointer_text <- "The counts are in Table S1. The rates (Table S2) rose from 1.2 to 3.4."
pointer_titles <- c("Counts by week", "Rates by week")
pointer_old <- list(pointer_text, pointer_titles)

# The FAIL line of `text` on line 3, which points to `now` and pointed to `was`.
pointer_fail <- function(text, now, was) {
  return(paste0(
    "FAIL manuscript/built/v001_m02/resources/manuscript.md:3: \"",
    text,
    "\" points to ",
    now,
    ". The same sentence of v001_m01 points to ",
    was
  ))
}

test_that("pointers_kept gives a SKIP with one draft and without a draft", {
  expect_identical(
    pointer_rows(NULL, pointer_old),
    "SKIP there is no draft before v001_m02 to compare its pointers with"
  )
  home <- withr::local_tempdir()
  writeLines("extends: writeit_2026_12_22", file.path(home, "writeit.yml"))
  expect_identical(
    pointer_findings(home)$detail,
    "there is no .md file of the newest draft, so there is no pointer to check"
  )
})

test_that("pointers_kept fails two targets that swapped their titles, and passes the same draft again", {
  expect_identical(pointer_rows(pointer_old, pointer_old), pointer_pass(2))
  expect_identical(
    pointer_rows(pointer_old, list(pointer_text, rev(pointer_titles))),
    c(
      pointer_fail(
        "Table S1",
        "Table S1 \"Rates by week\"",
        "Table S1 \"Counts by week\""
      ),
      pointer_fail(
        "Table S2",
        "Table S2 \"Counts by week\"",
        "Table S2 \"Rates by week\""
      )
    )
  )
  home <- withr::local_tempdir()
  writeLines("extends: writeit_2026_12_22", file.path(home, "writeit.yml"))
  pointer_draft(home, "v001_m01", pointer_text, pointer_titles)
  pointer_draft(home, "v002_m01", pointer_text, pointer_titles)
  checkit::expect_rule_green("pointers_kept", pointer_findings(home))
  pointer_draft(home, "v002_m01", pointer_text, rev(pointer_titles))
  checkit::expect_rule_red("pointers_kept", pointer_findings(home))
})

test_that("a renumbering that moves the pointer and the display together passes, and a pointer that stayed behind fails", {
  titles <- c("Counts by week", "Flow of the persons", "Rates by week")
  moved <- "The counts are in Table S1. The rates (Table S3) rose from 1.2 to 3.4."
  expect_identical(
    pointer_rows(pointer_old, list(moved, titles)),
    pointer_pass(2)
  )
  # A sentence with another number, such as a year or a result, is another sentence.
  other <- sub("1.2 to 3.4", "1,250 to 7", moved, fixed = TRUE)
  expect_identical(
    pointer_rows(pointer_old, list(other, titles)),
    pointer_pass(1)
  )
  expect_identical(
    pointer_rows(pointer_old, list(pointer_text, titles)),
    pointer_fail(
      "Table S2",
      "Table S2 \"Flow of the persons\"",
      "Table S2 \"Rates by week\""
    )
  )
})

test_that("a sentence with changed words is not compared, and the next sentence still is", {
  text <- "The counts stand in Table S1. The rates (Table S2) rose from 1.2 to 3.4."
  expect_identical(
    pointer_rows(pointer_old, list(text, rev(pointer_titles))),
    pointer_fail(
      "Table S2",
      "Table S2 \"Counts by week\"",
      "Table S2 \"Rates by week\""
    )
  )
})

test_that("a new title of the same display is no fault, and the PASS line names the pointer", {
  expect_identical(
    pointer_rows(
      pointer_old,
      list(pointer_text, c("Counts by week", "Rates for each week"))
    ),
    paste0(
      pointer_pass(2),
      ". These have a display with another title, so read them: Table S2"
    )
  )
})

test_that("the order in a list does not count, also with respectively, and a longer list is not compared", {
  list_text <- "Tables S1 and S2 hold the counts and the rates."
  both <- function(text, titles) {
    return(pointer_rows(list(text, pointer_titles), list(text, titles)))
  }
  expect_identical(both(list_text, rev(pointer_titles)), pointer_pass(1, 1))
  in_order <- sub("rates.", "rates, respectively.", list_text, fixed = TRUE)
  expect_identical(both(in_order, rev(pointer_titles)), pointer_pass(1, 1))
  # One of the two is another display now.
  expect_identical(
    both(list_text, c("Flow of the persons", pointer_titles)),
    pointer_fail(
      "Tables S1 and S2",
      "Table S1 \"Flow of the persons\"",
      "Table S2 \"Rates by week\""
    )
  )
  expect_identical(
    pointer_rows(
      list("Tables S1 to S2 hold it.", pointer_titles),
      list("Tables S1 to S3 hold it.", c("Flow of the persons", pointer_titles))
    ),
    pointer_pass(0, 1)
  )
})

test_that("a sentence that is there twice is not compared, and two sentences with other years are told apart", {
  twice <- c("See Table S1.", "", "See Table S2.")
  for (titles in list(pointer_titles, rev(pointer_titles))) {
    expect_identical(
      pointer_rows(list(twice, pointer_titles), list(twice, titles)),
      pointer_pass(0)
    )
  }
  years <- c("In 2020, see Table S1.", "", "In 2021, see Table S2.")
  expect_identical(
    pointer_rows(list(years, pointer_titles), list(rev(years), pointer_titles)),
    pointer_pass(2)
  )
  expect_length(
    pointer_rows(list(years, pointer_titles), list(years, rev(pointer_titles))),
    2
  )
})

test_that("the sentences of a paragraph end at a full stop, and not at Fig. or at a decimal", {
  expect_identical(
    pointer_sentences(paste(
      "It rose by 1.2 (Fig. S1). Supplementary Fig. 2 shows it. See (Figs. S3",
      "and S4.) A last one, i.e. Table 5."
    )),
    c(
      "It rose by 1.2 (Fig. S1).",
      "Supplementary Fig. 2 shows it.",
      "See (Figs. S3 and S4.)",
      "A last one, i.e. Table 5."
    )
  )
  # Nothing tells a number that starts a sentence from one after an abbreviation.
  number <- "We saw 200. 30-day mortality rose. It was max. 5 mg."
  expect_identical(
    pointer_sentences(number),
    c("We saw 200. 30-day mortality rose.", "It was max. 5 mg.")
  )
  # The label of a caption is no pointer, and its text is searched.
  expect_identical(pointer_sentences("Table S1. As in Table S2."), character(0))
  expect_identical(
    pointer_sentences("**Table S1.** As in Table S2."),
    "** As in Table S2."
  )
})

test_that("the newest draft is compared with the newest one before it, and a Word file as the newest draft gives a SKIP", {
  home <- withr::local_tempdir()
  writeLines("extends: writeit_2026_12_22", file.path(home, "writeit.yml"))
  pointer_draft(home, "v001_m01", pointer_text, rev(pointer_titles))
  pointer_draft(home, "v001_m02", pointer_text, pointer_titles)
  pointer_draft(home, "v002_m01", pointer_text, pointer_titles)
  found <- pointer_findings(home)
  expect_identical(
    found$detail,
    "pointers compared with v001_m02: 2 of 2, and none of them stayed behind"
  )
  # An older Word file is no draft with a pointer.
  write_docx_body(home, "manuscript/manual/v001_m03_AB.docx", w_par("A text."))
  expect_identical(pointer_findings(home)$detail, found$detail)
  write_docx_body(home, "manuscript/manual/v002_m02_AB.docx", w_par("A text."))
  expect_identical(pointer_findings(home)$status, "SKIP")
})

test_that("a sentence is compared with that of the file with the same name", {
  home <- withr::local_tempdir()
  writeLines("extends: writeit_2026_12_22", file.path(home, "writeit.yml"))
  for (key in c("v001_m01", "v001_m02")) {
    titles <- if (key == "v001_m01") pointer_titles else rev(pointer_titles)
    pointer_draft(home, key, "See Table S1.", titles)
    file <- file.path("manuscript/built", key, "resources/supplement.md")
    lines <- readLines(file.path(home, file))
    write_lines(home, file, c("See Table S2.", "", lines))
  }
  expect_identical(
    basename(pointer_findings(home)$path),
    c("manuscript.md", "supplement.md")
  )
})

test_that("a figure and a table with the same title are compared, and two tables with one title are not", {
  draft <- function(home, key, figures) {
    lines <- c(
      "The rates are in Figure 1. The counts are in Table 1.",
      paste0("**Figure ", 1:2, ".** ", figures, "."),
      "**Table 1.** Rates by week."
    )
    file <- file.path("manuscript/built", key, "resources/manuscript.md")
    write_lines(home, file, as.vector(rbind(lines, "")))
    write_lines(home, sub("md$", "qmd", file), "x")
  }
  rows <- function(new) {
    home <- withr::local_tempdir()
    writeLines("extends: writeit_2026_12_22", file.path(home, "writeit.yml"))
    draft(home, "v001_m01", c("Rates by week", "Flow of the persons"))
    draft(home, "v001_m02", new)
    found <- pointer_findings(home)
    return(paste(found$status, sub(". Fix: .*$", "", found$detail)))
  }
  expect_identical(
    rows(c("Rates by week", "Flow of the persons")),
    pointer_pass(2)
  )
  expect_identical(
    rows(c("Flow of the persons", "Rates by week")),
    sub(
      "md:3",
      "md:1",
      fixed = TRUE,
      pointer_fail(
        "Figure 1",
        "Figure 1 \"Flow of the persons\"",
        "Figure 1 \"Rates by week\""
      )
    )
  )
  # Two tables of one draft with the same title are still such a pair.
  expect_identical(
    pointer_rows(pointer_old, list(pointer_text, rep("Rates by week", 2))),
    pointer_pass(0)
  )
})
