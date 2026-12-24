# The rule display_names under the rule set writeit_2026_12_22. The tables are invented.

names_book <- "results/v001/output/tables.xlsx"
names_groups <- "      groups: [Unexposed, Exposed before, Exposed during]"

# A project whose tables.xlsx has the sheets `sheets`, a named list of data.frames. `yml`
# holds the lines below `names:`, and NULL gives no rule.
names_project <- function(sheets, yml = names_groups, env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  names_tables(home, sheets)
  names_config(home, yml)
  return(home)
}

names_tables <- function(home, sheets, book = names_book) {
  dir <- file.path(home, dirname(book))
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  unlink(file.path(home, book))
  return(write_book(sheets, basename(book), dir))
}

names_config <- function(home, yml) {
  rule <- if (!is.null(yml)) {
    c("rules:", "  display_names:", "    names:", yml)
  }
  writeLines(
    c("extends: writeit_2026_12_22", rule),
    file.path(home, "writeit.yml")
  )
  return(invisible(home))
}

# The rows of the rule `rule` in `home`, as check_all() gives them.
set_findings <- function(home, rule) {
  found <- checkit::folder_findings(
    home,
    "writeit.yml",
    rules = writeit_rules(),
    sets = system.file("rules", package = "writeit"),
    scope = writeit_scope,
    set_pattern = writeit_set_pattern
  )
  return(found[found$rule == rule, ])
}

# The status and the detail of each row of display_names, without the fix.
names_rows <- function(home) {
  found <- set_findings(home, "display_names")
  return(paste(found$status, sub(". Fix: .*$", "", found$detail)))
}

# The fault in the sheet tab_1 of `x`, or character(0) for a PASS.
names_fault <- function(x, yml = names_groups) {
  rows <- names_rows(names_project(list(tab_1 = x), yml))
  start <- paste0("FAIL ", names_book, ": the sheet tab_1 has ")
  fails <- rows[!startsWith(rows, "PASS")]
  expect_true(all(startsWith(fails, start)), info = fails)
  return(substring(fails, nchar(start) + 1))
}

# A comparison of three groups for two outcomes, with the outcome as the group of each row.
names_table <- function() {
  return(data.frame(
    Outcome = rep(c("Low mood", "Poor sleep"), each = 3),
    Group = rep(c("Unexposed", "Exposed before", "Exposed during"), 2),
    Risk = c("1.0", "1.2", "1.4", "2.0", "2.2", "2.4")
  ))
}
names_wide <- function() {
  return(data.frame(
    Outcome = c("Low mood", "Poor sleep"),
    Unexposed = c("1.0", "2.0"),
    `Exposed before` = c("1.2", "2.2"),
    `Exposed during` = c("1.4", "2.4"),
    check.names = FALSE
  ))
}
names_pass <- paste(
  "PASS the headers and the first column of each table have the names of each",
  "set in order"
)

test_that("without a list display_names passes, and its line says so", {
  swapped <- names_wide()
  names(swapped)[2:3] <- names(swapped)[3:2]
  home <- names_project(list(tab_1 = swapped), yml = NULL)
  expect_identical(
    names_rows(home),
    "PASS names has no set, so no order is checked"
  )
})

test_that("display_names fails a swap of two headers alone, and passes the table in order", {
  home <- names_project(list(tab_1 = names_wide(), tab_s1 = names_table()))
  expect_identical(names_rows(home), names_pass)
  checkit::expect_rule_green(
    "display_names",
    set_findings(home, "display_names")
  )

  swapped <- names_wide()
  names(swapped)[3:4] <- names(swapped)[4:3]
  names_tables(home, list(tab_1 = swapped, tab_s1 = names_table()))
  expect_identical(
    names_rows(home),
    paste0(
      "FAIL ",
      names_book,
      ": the sheet tab_1 has the headers \"Unexposed\", \"Exposed during\", ",
      "\"Exposed before\" of the set groups. They MUST come in the order ",
      "\"Unexposed\", \"Exposed before\", \"Exposed during\""
    )
  )
  checkit::expect_rule_red("display_names", set_findings(home, "display_names"))
})

test_that("display_names fails a swap of two rows alone, of the names and of whole rows, in each group", {
  place <- function(rows) {
    return(paste0(
      "in column 2, rows ",
      rows,
      ", the names \"Unexposed\", \"Exposed during\", \"Exposed before\" of the ",
      "set groups"
    ))
  }
  x <- names_table()
  x$Group[2:3] <- x$Group[3:2]
  expect_match(names_fault(x), place("2 to 4"), fixed = TRUE)
  expect_match(
    names_fault(names_table()[c(1:4, 6, 5), ]),
    place("5 to 7"),
    fixed = TRUE
  )
  # Without the column of the outcome, the names start again in each group.
  one <- names_table()[-1]
  expect_identical(names_fault(one), character(0))
  for (i in list(
    c(1, 3, 2, 4:6),
    c(1:3, 5, 4, 6),
    c(2, 1, 3:6),
    c(1:4, 6, 5)
  )) {
    expect_length(names_fault(one[i, ]), 1)
  }
  # Two groups of two names: the last name of one is the first name of the next.
  two <- names_table()[c(1, 2, 4, 5), -1]
  expect_identical(names_fault(two), character(0))
  expect_length(names_fault(two[c(1, 2, 4, 3), ]), 1)
})

test_that("a column of groups is in order too, and two levels of groups are read", {
  x <- names_table()[c(1, 4, 2, 5, 3, 6), c(2, 1, 3)]
  expect_identical(names_fault(x), character(0))
  expect_length(names_fault(x[c(1, 2, 5, 6, 3, 4), ]), 1)

  deep <- rbind(
    cbind(Set = "Women", names_table()),
    cbind(Set = "Men", names_table())
  )
  expect_identical(names_fault(deep), character(0))
  expect_match(
    names_fault(deep[c(1:9, 11, 10, 12), ]),
    "in column 3, rows 11 to 13, the names",
    fixed = TRUE
  )
})

test_that("a name can be absent, have more text after it or a mark, and a text that only starts with it is another one", {
  yml <- "      a: [Any, Any use, None & <5]"
  heads <- function(...) {
    x <- as.data.frame(as.list(rep("1", ...length())))
    names(x) <- c(...)
    return(length(names_fault(x, yml)))
  }
  expect_identical(heads("Any", "None & <5"), 0L)
  expect_identical(heads("None & <5", "Any"), 1L)
  expect_identical(heads("**Any use** (n = 12)", "Any^a^"), 1L)
  expect_identical(heads("Any use: n", "Any use: %", "Any, n"), 1L)
  expect_identical(heads("None & <5<br>n = 9", "Any n = 3"), 1L)
  # The longest name counts.
  longest <- data.frame(
    `Exposed, early` = "1",
    Exposed = "2",
    check.names = FALSE
  )
  expect_length(names_fault(longest, "      a: [Exposed, 'Exposed, early']"), 1)
  # Another text, and another case.
  expect_identical(heads("None & <5", "Anything", "Any other", "any"), 0L)
})

test_that("a word that YAML reads as a boolean is a name", {
  x <- data.frame(No = "1", Yes = "2")
  expect_identical(names_fault(x, "      answer: [No, Yes]"), character(0))
  expect_length(names_fault(x[2:1], "      answer: [No, Yes]"), 1)
})

test_that("the PASS line names a set that no table has, and a project without a workbook gets a SKIP", {
  yml <- c(names_groups, "      sexes: [Men, Women]")
  home <- names_project(list(tab_1 = names_wide()), yml)
  expect_identical(
    names_rows(home),
    paste0(names_pass, ". No table has a name of sexes")
  )
  unlink(file.path(home, names_book))
  expect_identical(
    names_rows(home),
    paste(
      "SKIP there is no tables.xlsx in an output folder, so there is no name to",
      "check"
    )
  )
})

test_that("display_names reads the workbook of fake values and an empty sheet, and fails one that R cannot read", {
  home <- names_project(list(tab_1 = names_wide(), tab_2 = data.frame()))
  expect_identical(names_rows(home), names_pass)
  unlink(file.path(home, names_book))
  fake <- "results/v001/output/fake_data_tables.xlsx"
  names_tables(home, list(tab_1 = names_wide()[c(1, 3, 2, 4)]), fake)
  expect_match(
    names_rows(home),
    paste0("^FAIL ", fake, ": the sheet tab_1 has")
  )
  writeLines("x", file.path(home, fake))
  expect_identical(
    names_rows(home),
    paste0("FAIL ", fake, ": R cannot read its sheets")
  )
})

test_that("a wrong list stops with the place in writeit.yml", {
  text <- function(yml) {
    home <- names_project(list(tab_1 = names_wide()), yml)
    return(conditionMessage(expect_error(names_rows(home))))
  }
  start <- "writeit.yml: rules: display_names: names"
  wrong <- paste0(
    start,
    ": a MUST be a list of two or more names in their order, each once. Put a ",
    "number in quotes."
  )
  for (yml in c("[A]", "[A, A]", "[1, 2]", "A", "{x: A, y: B}", "[A, ~]", "")) {
    expect_identical(text(paste0("      a: ", yml)), wrong, info = yml)
  }
  expect_identical(
    text("      - [A, B]"),
    paste0(start, " MUST be a map. Its keys are the names of the sets.")
  )
})
