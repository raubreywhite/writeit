# The rules methods_no_results and limitations_heading, the heading levels
# of md_lines() and docx_lines(), and the selection of the manuscript files
# (group M). The cases use the defaults of writeit: the label vNNN of
# results/vNNN/, the drafts vNNN_mNN, the blocks in manuscript/blocks.R and
# their values in results/vNNN/blocks.qs2. Each rule case runs on an .md
# draft and on a .docx manual file.

draft_md <- "manuscript/built/v001_m01/paper.md"
manual_docx <- "manuscript/manual/v001_m01_AB.docx"

# The two blocks of the project: effect with the house formatter ci, and
# share with the project formatter pct of manuscript/formatters.R.
text_blocks <- c(
  "blocks <- list(",
  "  effect = writeit::block(",
  "    function(results) return(results$effect),",
  "    format = \"ci\"",
  "  ),",
  "  share = writeit::block(",
  "    function(results) return(results$share),",
  "    format = \"pct\"",
  "  )",
  ")"
)
text_formatters <- c(
  "pct <- function(x) return(paste0(round(100 * x$p, 1), \"%\"))"
)
effect_text <- "0.80 (95% CI 0.46 to 1.16)"

# A project with the label v001, the blocks, their values and the project
# formatters. `values = FALSE` leaves out results/v001/blocks.qs2.
text_project <- function(values = TRUE, env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(home, "results", "v001"), recursive = TRUE)
  write_lines(home, "manuscript/blocks.R", text_blocks)
  write_lines(home, "manuscript/formatters.R", text_formatters)
  if (values) {
    write_stamped(
      list(
        effect = data.frame(est = 0.8, lo = 0.46, hi = 1.16),
        share = data.frame(p = 0.253)
      ),
      file.path(home, "results", "v001", "blocks.qs2"),
      file.path(home, "manuscript/blocks.R")
    )
  }
  return(home)
}

# The manuscript `parts` in the format `format` ("md" or "docx") in `home`:
# the .md draft or the .docx manual file. Each part is a heading, as
# list(level, text), or a paragraph, as a string. Returns the path of the
# file relative to `home`.
write_manuscript <- function(home, format, parts) {
  if (format == "md") {
    lines <- unlist(lapply(parts, function(p) {
      if (is.list(p)) {
        return(c(paste(strrep("#", p[[1]]), p[[2]]), ""))
      }
      return(c(p, ""))
    }))
    write_lines(home, draft_md, lines)
    return(draft_md)
  }
  body <- paste(
    vapply(
      parts,
      function(p) {
        if (is.list(p)) {
          return(w_heading(p[[2]], p[[1]]))
        }
        return(w_par(p))
      },
      character(1)
    ),
    collapse = ""
  )
  write_docx_body(home, manual_docx, body)
  return(manual_docx)
}

# One heading paragraph of WordprocessingML with the text `x` and the style
# HeadingN of the level `level`.
w_heading <- function(x, level) {
  return(paste0(
    "<w:p><w:pPr><w:pStyle w:val=\"Heading",
    level,
    "\"/></w:pPr><w:r><w:t xml:space=\"preserve\">",
    x,
    "</w:t></w:r></w:p>"
  ))
}

# The findings of the rule function `fn` in `home` with the arguments
# `...`, with the checkit scope and the row names 1, 2, ...
text_rows <- function(fn, home, ...) {
  out <- fn(home, checkit::default_scope(home), ...)
  rownames(out) <- NULL
  return(out)
}

# The findings of the rule `rule` with the status `status`.
text_rows_of <- function(rule, status, path, detail) {
  return(data.frame(
    rule = rep(rule, length(path)),
    status = rep(status, length(path)),
    path = path,
    detail = detail
  ))
}

# The FAIL row of methods_no_results for the file `f`, the value `value`
# and the block `block`.
methods_fail <- function(f, value, block) {
  return(text_rows_of(
    "methods_no_results",
    "FAIL",
    f,
    paste0(
      f,
      ": the Methods section holds the value \"",
      value,
      "\" of the block \"",
      block,
      "\", and a result value belongs in the Results section"
    )
  ))
}

# The FAIL row of limitations_heading for the file `f`.
limitations_fail <- function(f) {
  return(text_rows_of(
    "limitations_heading",
    "FAIL",
    f,
    paste0(
      f,
      ": the Discussion section has no heading that holds the word ",
      "\"limitation\""
    )
  ))
}

no_rows <- function(rule) {
  return(text_rows_of(rule, "FAIL", character(0), character(0)))
}

# The findings of checkit::folder_findings() in `home` for the rule `name`
# with the function `fn` and its defaults.
text_checkit <- function(home, name, fn) {
  sets <- withr::local_tempdir()
  writeLines(
    c("packages: {stats: 0.0.1}", paste0(name, ": fail")),
    file.path(sets, "checkit_2026_01_01.yml")
  )
  writeLines("extends: checkit_2026_01_01", file.path(home, "checkit.yml"))
  rules <- list(checkit::rule(fn = fn, pass_detail = "passes", fix = "fix"))
  names(rules) <- name
  return(checkit::folder_findings(home, rules = rules, sets = sets))
}

formats <- c("md", "docx")

# heading levels -------------------------------------------------------------

test_that("md_lines() gives the level of each heading of levels 1 to 3, and NA for the other lines", {
  home <- withr::local_tempdir()
  write_lines(
    home,
    "a.md",
    c(
      "# One",
      "text",
      "## Two {#sec-two}",
      "### Three ###",
      "```",
      "# code",
      "```"
    )
  )
  lines <- md_lines(file.path(home, "a.md"))
  expect_identical(
    lines$level,
    c(1L, NA, 2L, 3L, NA, NA, NA)
  )
  expect_identical(
    lines$heading,
    c("One", NA, "Two", "Three", NA, NA, NA)
  )
})

test_that("docx_lines() gives the level of the styles Heading1 to Heading3 and Heading 2, and NA for the other paragraphs", {
  home <- withr::local_tempdir()
  write_docx_body(
    home,
    "a.docx",
    paste0(
      w_heading("One", 1),
      w_par("text"),
      "<w:p><w:pPr><w:pStyle w:val=\"Heading 2\"/></w:pPr><w:r><w:t>Two</w:t></w:r></w:p>",
      w_heading("Three", 3)
    )
  )
  lines <- docx_lines(file.path(home, "a.docx"))
  expect_identical(lines$level, c(1L, NA, 2L, 3L))
  expect_identical(lines$heading, c("One", NA, "Two", "Three"))
  expect_identical(lines$text, c("One", "text", "Two", "Three"))
})

# methods_no_results -----------------------------------------------------------

test_that("methods_no_results fails a block value in the Methods section, with the full detail", {
  for (format in formats) {
    home <- text_project()
    f <- write_manuscript(
      home,
      format,
      list(
        list(1, "Methods"),
        paste("The effect was", effect_text, "in the pilot."),
        list(1, "Results"),
        "See the tables."
      )
    )
    found <- text_rows(rule_methods_no_results, home)
    expect_identical(
      found,
      methods_fail(f, effect_text, "effect"),
      info = format
    )
    checkit::expect_rule_red(
      "methods_no_results",
      text_checkit(home, "methods_no_results", rule_methods_no_results)
    )
  }
})

test_that("methods_no_results finds a cell with markup of word_table() by its visible text", {
  cells <- c(
    "A|B, p = 0.03" = "A\\|B, p = 0.03",
    "93^a^, p = 0.04" = "93<sup>a</sup>, p = 0.04",
    "H~2~O, p = 0.05" = "H<sub>2</sub>O, p = 0.05"
  )
  for (cell in names(cells)) {
    home <- text_project()
    write_lines(
      home,
      "manuscript/formatters.R",
      paste0("pct <- function(x) return(\"", cell, "\")")
    )
    write_manuscript(home, "md", list(list(1, "Methods"), cells[[cell]]))
    found <- text_rows(rule_methods_no_results, home)
    expect_identical(found$status, "FAIL", info = cell)
    expect_match(found$detail, cell, fixed = TRUE, info = cell)
    write_manuscript(
      home,
      "md",
      list(list(1, "Methods"), "A B, 93, HO, p = 0.06")
    )
    expect_identical(
      nrow(text_rows(rule_methods_no_results, home)),
      0L,
      info = cell
    )
  }
})

test_that("methods_no_results passes the same value in the Results section", {
  for (format in formats) {
    home <- text_project()
    write_manuscript(
      home,
      format,
      list(
        list(1, "Methods"),
        "We fit a model.",
        list(1, "Results"),
        paste("The effect was", effect_text, ".")
      )
    )
    expect_identical(
      text_rows(rule_methods_no_results, home),
      no_rows("methods_no_results"),
      info = format
    )
    checkit::expect_rule_green(
      "methods_no_results",
      text_checkit(home, "methods_no_results", rule_methods_no_results)
    )
  }
})

test_that("methods_no_results fails a value in a subsection of Methods, and passes a value after the next heading of the same level", {
  for (format in formats) {
    home <- text_project()
    f <- write_manuscript(
      home,
      format,
      list(
        list(2, "Methods"),
        "We fit a model.",
        list(3, "Sample size"),
        paste("The pilot gave", effect_text, "."),
        list(2, "Results"),
        "None."
      )
    )
    expect_identical(
      text_rows(rule_methods_no_results, home),
      methods_fail(f, effect_text, "effect"),
      info = format
    )
    write_manuscript(
      home,
      format,
      list(
        list(2, "Methods"),
        "We fit a model.",
        list(3, "Sample size"),
        "We planned 100 persons.",
        list(2, "Discussion"),
        paste("The effect was", effect_text, ".")
      )
    )
    expect_identical(
      text_rows(rule_methods_no_results, home),
      no_rows("methods_no_results"),
      info = format
    )
  }
})

test_that("methods_no_results fails a value that only the project formatter gives, and passes the raw number", {
  for (format in formats) {
    home <- text_project()
    f <- write_manuscript(
      home,
      format,
      list(list(1, "methods"), "A share of 25.3% took part.")
    )
    expect_identical(
      text_rows(rule_methods_no_results, home),
      methods_fail(f, "25.3%", "share"),
      info = format
    )
    write_manuscript(
      home,
      format,
      list(list(1, "Methods"), "A share of 0.253 took part.")
    )
    expect_identical(
      text_rows(rule_methods_no_results, home),
      no_rows("methods_no_results"),
      info = format
    )
  }
})

test_that("methods_no_results skips a block with a figure and no format, and still fails a value of another block", {
  home <- text_project(values = FALSE)
  write_lines(
    home,
    "manuscript/blocks.R",
    sub(
      "format = \"pct\"",
      "figure = writeit::figure(\"fig_1_a\", function(x) x)",
      text_blocks,
      fixed = TRUE
    )
  )
  write_stamped(
    list(
      effect = data.frame(est = 0.8, lo = 0.46, hi = 1.16),
      share = data.frame(surv = 0.25)
    ),
    file.path(home, "results", "v001", "blocks.qs2"),
    file.path(home, "manuscript/blocks.R")
  )
  write_manuscript(home, "md", list(list(1, "Methods"), "We counted."))
  expect_identical(nrow(text_rows(rule_methods_no_results, home)), 0L)
  write_manuscript(home, "md", list(list(1, "Methods"), effect_text))
  expect_identical(text_rows(rule_methods_no_results, home)$status, "FAIL")
})

# The findings of methods_no_results, and the file, for a project whose one block
# `arms` gives the strings `all`, each of them in the Methods section. `kind` is the
# value of the formatter: a "table" with one column, or a "vector".
strings_found <- function(all, kind = "vector", env = parent.frame()) {
  home <- text_project(values = FALSE, env = env)
  shown <- paste(deparse(all), collapse = "")
  write_lines(
    home,
    "manuscript/formatters.R",
    paste0(
      "own <- function(x) return(",
      if (kind == "table") paste0("data.frame(a = ", shown, ")") else shown,
      ")"
    )
  )
  write_lines(
    home,
    "manuscript/blocks.R",
    "blocks <- list(arms = writeit::block(function(r) return(r$arms), \"own\"))"
  )
  write_stamped(
    list(arms = data.frame(i = seq_along(all))),
    file.path(home, "results", "v001", "blocks.qs2"),
    file.path(home, "manuscript/blocks.R")
  )
  f <- write_manuscript(
    home,
    "md",
    list(
      list(1, "Methods"),
      paste0(paste(all, collapse = "; "), ".")
    )
  )
  return(list(rows = text_rows(rule_methods_no_results, home), file = f))
}

# Each string of `all` in a project of its own: the strings that fail.
strings_failed <- function(all) {
  hit <- vapply(
    all,
    function(s) {
      got <- strings_found(s)
      if (nrow(got$rows) == 0) {
        return(FALSE)
      }
      expect_identical(got$rows, methods_fail(got$file, s, "arms"))
      return(TRUE)
    },
    logical(1)
  )
  return(all[hit])
}

test_that("methods_no_results passes each label and threshold of a design", {
  expect_identical(strings_failed("10th percentile"), character(0))
  expect_identical(strings_failed("0%"), character(0))
  expect_identical(strings_failed("5%"), character(0))
  expect_identical(strings_failed("0.02"), character(0))
  expect_identical(strings_failed("0.03"), character(0))
  expect_identical(strings_failed("0.04"), character(0))
  expect_identical(strings_failed("0.05"), character(0))
})

test_that("methods_no_results fails an interval, and passes a label with two numbers", {
  results <- c(
    c("0.80 (95% CI 0.46 to 1.16)", "95% CI 0.4 to 1.1", "CI 0.4 to 1.1"),
    c(
      "1.64 to 2.43",
      "1.5 - 3.5",
      "1.5\u20133.5",
      "0.4, 1.2",
      "0.4,1.2",
      "[1.5, 2]"
    ),
    c(
      "\u22120.5 to \u22120.1",
      "(1 to 3.5)",
      "0.8 (0.4 to 1.2)",
      "5% to 9.5%",
      "1 to 2.5"
    )
  )
  expect_identical(strings_failed(results), results)
  labels <- c(
    "Aged 18.5 to 24.9",
    "18.5 to 24.9 years",
    "Week 1-3",
    "Effect (95% CI)",
    "0,5",
    "2026-12-22"
  )
  expect_identical(strings_failed(labels), character(0))
})

test_that("methods_no_results reads no Word comment and no tracked deletion, and reads an insertion", {
  home <- text_project()
  rows <- function(class) {
    line <- paste0(
      "The rate <span class=\"",
      class,
      "\" id=\"1\">",
      effect_text,
      "</span>rose."
    )
    f <- write_manuscript(home, "md", list(list(1, "Methods"), line))
    return(list(found = text_rows(rule_methods_no_results, home), file = f))
  }
  expect_identical(rows("comment-start")$found, no_rows("methods_no_results"))
  expect_identical(rows("deletion")$found, no_rows("methods_no_results"))
  got <- rows("insertion")
  expect_identical(got$found, methods_fail(got$file, effect_text, "effect"))
})

test_that("methods_no_results passes a version with a hyphen, and fails an interval with a mark beside its hyphen", {
  expect_identical(strings_failed("1.1-35.5"), character(0))
  expect_identical(strings_failed("2.1-0"), character(0))
  expect_identical(strings_failed("1.1-3.5"), character(0))
  expect_identical(strings_failed("1.5 - 3"), character(0))
  expect_identical(strings_failed("(1.1-3.5)"), "(1.1-3.5)")
  expect_identical(strings_failed("1.1-3.5%"), "1.1-3.5%")
  expect_identical(strings_failed("95% CI 1.1-3.5"), "95% CI 1.1-3.5")
  expect_identical(strings_failed("CI 1.1-3.5"), "CI 1.1-3.5")
  expect_identical(strings_failed("2.2 (1.1-3.5)"), "2.2 (1.1-3.5)")
  # A sign tells an interval from a version.
  expect_identical(strings_failed("-1.5--0.5"), "-1.5--0.5")
  expect_identical(strings_failed("-1.5-0.5"), "-1.5-0.5")
  expect_identical(strings_failed("0.5-+1.5"), "0.5-+1.5")
  # An en dash, or spaces, tell an interval from a version.
  expect_identical(strings_failed("1.1\u20133.5"), "1.1\u20133.5")
  expect_identical(strings_failed("1.1 - 3.5"), "1.1 - 3.5")
  # The two numbers of the version stay two numbers with a mark.
  expect_identical(strings_failed("(2.1-0)"), character(0))
})

test_that("methods_no_results fails an interval with the label CI or CrI, with and without a percentage", {
  expect_identical(strings_failed("95% CI 0.4 to 1.2"), "95% CI 0.4 to 1.2")
  expect_identical(strings_failed("90% CI 0.4 to 1.2"), "90% CI 0.4 to 1.2")
  expect_identical(strings_failed("CI 0.4 to 1.2"), "CI 0.4 to 1.2")
  expect_identical(strings_failed("90% CrI 0.4 to 1.2"), "90% CrI 0.4 to 1.2")
  expect_identical(strings_failed("CrI 0.4 to 1.2"), "CrI 0.4 to 1.2")
  expect_identical(
    strings_failed("0.8 (95% CrI 0.4 to 1.2)"),
    "0.8 (95% CrI 0.4 to 1.2)"
  )
  expect_identical(strings_failed("95% PI 0.4 to 1.2"), character(0))
})

test_that("methods_no_results fails an interval with a comma, with and without a space", {
  expect_identical(strings_failed("0.1234,0.5678"), "0.1234,0.5678")
  expect_identical(strings_failed("1,2.5"), "1,2.5")
  expect_identical(strings_failed("0.1234, 0.5678"), "0.1234, 0.5678")
  # One number with a thousands separator is that number.
  expect_identical(is_interval(c("1,234.5", "1,2.5")), c(FALSE, TRUE))
})

test_that("methods_no_results passes a text that holds an interval and more", {
  expect_identical(strings_failed("Example CI 0.4 to 1.2 weeks"), character(0))
  expect_identical(strings_failed("Example CI 0.4 to 1.2"), character(0))
  expect_identical(strings_failed("CI 0.4 to 1.2 weeks"), character(0))
  expect_identical(strings_failed("12 weeks (0.4 to 1.2)"), character(0))
})

test_that("methods_no_results takes 1,950 for a count and 1950 for a year", {
  expect_identical(strings_failed("1,950"), "1,950")
  expect_identical(strings_failed("1950"), character(0))
})

test_that("methods_no_results passes two whole numbers with a dash or to between them", {
  expect_identical(strings_failed("18-64"), character(0))
  expect_identical(strings_failed("18 to 64"), character(0))
  expect_identical(strings_failed("2010-2015"), character(0))
  expect_identical(strings_failed("12 (95% CI 8 to 16)"), character(0))
})

test_that("methods_no_results fails a number with a number in brackets, and passes a label with one of them", {
  expect_identical(strings_failed("1,037 (68.7%)"), "1,037 (68.7%)")
  expect_identical(strings_failed("30.7 (4.8)"), "30.7 (4.8)")
  results <- c("12 (3)", "12 (3%)", "\u22121.2 (0.4)")
  expect_identical(strings_failed(results), results)
  labels <- c("Week 12 (3)", "12 (weeks)", "12 (3) weeks", "12 (n = 3)")
  expect_identical(strings_failed(labels), character(0))
})

test_that("methods_no_results fails a p-value in any case, and passes a word that ends with p", {
  results <- c(
    "p = 0.04",
    "P < 0.05",
    "p<0.001",
    "Trend, p = 0.2",
    "*p* = 0.03"
  )
  expect_identical(strings_failed(results), results)
  expect_identical(
    strings_failed(c("Group = 2", "p", "Step < 3")),
    character(0)
  )
})

test_that("methods_no_results fails a number with three or more significant digits, and passes a whole number below 1,000 and a year", {
  results <- c(
    c(
      "0.123",
      "0.100",
      "12.5",
      "12.5%",
      "12.5 %",
      "+1.25",
      "\u22121.25",
      "100.0"
    ),
    c("1000", "1,037", "1 037", "1\u202f037", "1,950", "1899", "2101", " 1.25 ")
  )
  expect_identical(strings_failed(results), results)
  passed <- c(
    c("Control", "0", "8", "999", "100%", "\u2212150", "1900", "2019", "2100"),
    c("0.8", "8.0", "12%", "0.012", "0.000", "\u22125", "Week 1000")
  )
  expect_identical(strings_failed(passed), character(0))
})

test_that("methods_no_results passes a software version, and a value that is only a part of a number of the text", {
  expect_identical(strings_failed(c("4.6.2", "0.7.3")), character(0))
  home <- text_project()
  # The value of the block share is 25.3%.
  f <- write_manuscript(
    home,
    "md",
    list(list(1, "Methods"), "We used 125.3% and 25.35%.")
  )
  expect_identical(
    text_rows(rule_methods_no_results, home),
    no_rows("methods_no_results")
  )
  write_manuscript(
    home,
    "md",
    list(list(1, "Methods"), "We used 125.3% and 25.3%.")
  )
  expect_identical(
    text_rows(rule_methods_no_results, home),
    methods_fail(f, "25.3%", "share")
  )
})

test_that("methods_no_results reads the strings of a formatter that gives a table or a vector", {
  all <- c("Control", "5%", "1.5 to 3", "p < 0.001", "1,037")
  for (kind in c("table", "vector")) {
    got <- strings_found(all, kind)
    expect_identical(
      got$rows,
      methods_fail(got$file, all[3:5], "arms"),
      info = kind
    )
  }
})

test_that("methods_no_results gives SKIP without the values file", {
  for (format in formats) {
    home <- text_project(values = FALSE)
    write_manuscript(
      home,
      format,
      list(list(1, "Methods"), paste("The effect was", effect_text, "."))
    )
    expect_identical(
      text_rows(rule_methods_no_results, home),
      text_rows_of(
        "methods_no_results",
        "SKIP",
        "results/v001/blocks.qs2",
        "there is no file results/v001/blocks.qs2"
      ),
      info = format
    )
  }
})

# The rows of the rule `rule` when the newest draft folder `draft` has no
# manuscript file, when there is no draft, and when the manuscript with the
# first file `f` has no section `heading`.
no_text_fail <- function(rule, draft) {
  return(text_rows_of(
    rule,
    "FAIL",
    draft,
    paste0(
      draft,
      ": the newest draft has no manuscript file, so there is no text to check"
    )
  ))
}
no_text_skip <- function(rule) {
  return(text_rows_of(
    rule,
    "SKIP",
    "",
    "there is no draft and no manuscript file, so there is no text to check"
  ))
}
no_section_fail <- function(rule, f, heading) {
  return(text_rows_of(
    rule,
    "FAIL",
    f,
    paste0(
      f,
      ": no manuscript file of this draft has the heading \"",
      heading,
      "\". Add it, or give the heading of that section in the parameter heading"
    )
  ))
}

test_that("methods_no_results gives a SKIP without a manuscript file, and fails a newest draft without one, also when an older draft has one", {
  home <- text_project()
  expect_identical(
    text_rows(rule_methods_no_results, home),
    no_text_skip("methods_no_results")
  )
  write_manuscript(home, "md", list(list(1, "Methods"), "We counted."))
  expect_identical(
    text_rows(rule_methods_no_results, home),
    no_rows("methods_no_results")
  )
  dir.create(file.path(home, "manuscript/built/v001_m02"))
  want <- no_text_fail("methods_no_results", "manuscript/built/v001_m02")
  expect_identical(text_rows(rule_methods_no_results, home), want)
  # The rule reads no text of the older draft, which has no Methods section.
  write_manuscript(home, "md", list(list(1, "Results"), "A gap."))
  expect_identical(text_rows(rule_methods_no_results, home), want)
  # The one FAIL stands also when blocks.R is absent.
  unlink(file.path(home, "manuscript/blocks.R"))
  expect_identical(text_rows(rule_methods_no_results, home), want)
  write_lines(home, "manuscript/blocks.R", text_blocks)
  # A coauthor file of the newest draft is its manuscript file.
  write_docx_body(
    home,
    "manuscript/manual/v001_m02_AB.docx",
    paste0(w_heading("Methods", 1), w_par("We counted."))
  )
  expect_identical(
    text_rows(rule_methods_no_results, home),
    no_rows("methods_no_results")
  )
})

test_that("methods_no_results fails a manuscript in which no file has a Methods section", {
  for (format in formats) {
    home <- text_project()
    f <- write_manuscript(home, format, list(list(1, "Results"), "A gap."))
    expect_identical(
      text_rows(rule_methods_no_results, home),
      no_section_fail("methods_no_results", f, "Methods"),
      info = format
    )
  }
})

test_that("methods_no_results fails a manuscript without a Methods section or that R cannot read, also without the values file", {
  skip <- text_rows_of(
    "methods_no_results",
    "SKIP",
    "results/v001/blocks.qs2",
    "there is no file results/v001/blocks.qs2"
  )
  for (format in formats) {
    home <- text_project(values = FALSE)
    f <- write_manuscript(home, format, list(list(1, "Results"), "A gap."))
    expect_identical(
      text_rows(rule_methods_no_results, home),
      rbind(no_section_fail("methods_no_results", f, "Methods"), skip),
      info = format
    )
  }
  write_lines(home, manual_docx, "not a docx")
  found <- text_rows(rule_methods_no_results, home)
  expect_identical(found$status, c("FAIL", "SKIP"))
  expect_identical(found$path, c(manual_docx, "results/v001/blocks.qs2"))
  # Without a results folder.
  unlink(file.path(home, "results"), recursive = TRUE)
  write_manuscript(home, "md", list(list(1, "Results"), "A gap."))
  unlink(file.path(home, manual_docx))
  expect_identical(
    text_rows(rule_methods_no_results, home)$status,
    c("FAIL", "SKIP")
  )
})

test_that("methods_no_results fails an absent blocks.R that a values file or a draft needs, and gives a SKIP when neither is there", {
  home <- text_project()
  unlink(file.path(home, "manuscript/blocks.R"))
  absent <- function(by) {
    return(text_rows_of(
      "methods_no_results",
      "FAIL",
      "manuscript/blocks.R",
      paste("manuscript/blocks.R is absent, and it is needed by", by)
    ))
  }
  expect_identical(
    text_rows(rule_methods_no_results, home),
    absent("results/v001/blocks.qs2")
  )
  unlink(file.path(home, "results/v001/blocks.qs2"))
  expect_identical(
    text_rows(rule_methods_no_results, home),
    text_rows_of(
      "methods_no_results",
      "SKIP",
      "manuscript/blocks.R",
      "there is no file manuscript/blocks.R"
    )
  )
  write_manuscript(home, "md", list(list(1, "Methods"), "We counted."))
  expect_identical(
    text_rows(rule_methods_no_results, home),
    absent("manuscript/built/v001_m01")
  )
  # Both the file and the section are absent.
  f <- write_manuscript(home, "md", list(list(1, "Results"), "A gap."))
  expect_identical(
    text_rows(rule_methods_no_results, home),
    rbind(
      absent("manuscript/built/v001_m01"),
      no_section_fail("methods_no_results", f, "Methods")
    )
  )
})

test_that("methods_no_results compares the manuscript with the values of its own version, also when a newer version has values", {
  home <- text_project()
  f <- write_manuscript(
    home,
    "md",
    list(list(1, "Methods"), paste("The effect was", effect_text, "."))
  )
  dir.create(file.path(home, "results/v002"))
  # An empty newer folder.
  expect_identical(
    text_rows(rule_methods_no_results, home),
    methods_fail(f, effect_text, "effect")
  )
  write_stamped(
    list(
      effect = data.frame(est = 2, lo = 1, hi = 3),
      share = data.frame(p = 0.5)
    ),
    file.path(home, "results/v002/blocks.qs2"),
    file.path(home, "manuscript/blocks.R")
  )
  expect_identical(
    text_rows(rule_methods_no_results, home),
    methods_fail(f, effect_text, "effect")
  )
  # Without the values of its own version, the rule cannot compare.
  unlink(file.path(home, "results/v001/blocks.qs2"))
  expect_identical(
    text_rows(rule_methods_no_results, home),
    text_rows_of(
      "methods_no_results",
      "SKIP",
      "results/v001/blocks.qs2",
      "there is no file results/v001/blocks.qs2"
    )
  )
})

test_that("methods_no_results fails values that do not belong to the results file, and with blocks_only it does not compare an absent one", {
  home <- text_project()
  write_manuscript(home, "md", list(list(1, "Methods"), "We counted."))
  bv <- "results/v001/blocks.qs2"
  expect_identical(
    text_rows(rule_methods_no_results, home),
    no_rows("methods_no_results")
  )
  results <- file.path(home, "results/v001/results.qs2")
  write_test_results(results, list(new = 1))
  found <- text_rows(rule_methods_no_results, home)
  expect_identical(found$status, "FAIL")
  expect_identical(
    found$detail,
    paste0(
      bv,
      ": the rule cannot format the block values, because of the error: ",
      bv,
      ": the values do not come from results/v001/results.qs2 as it is now, ",
      "because its md5 differs. Make the values again with ",
      "writeit::make_blocks()."
    )
  )
  unlink(results)
  expect_identical(text_rows(rule_methods_no_results, home)$status, "FAIL")
  expect_identical(
    rule_methods_no_results(
      home,
      checkit::default_scope(home),
      blocks_only = TRUE
    )$status,
    character(0)
  )
})

test_that("methods_no_results gives the message and the line of the parser for a blocks file that does not parse", {
  home <- text_project()
  write_manuscript(home, "md", list(list(1, "Methods"), "We counted."))
  write_lines(
    home,
    "manuscript/blocks.R",
    c("f <- function(x) x", "blocks <- list(]")
  )
  expect_identical(
    text_rows(rule_methods_no_results, home),
    text_rows_of(
      "methods_no_results",
      "SKIP",
      "manuscript/blocks.R",
      "manuscript/blocks.R:2: R cannot parse this file: 2:16: unexpected ']'"
    )
  )
})

# limitations_heading ----------------------------------------------------------

test_that("limitations_heading passes Strengths and limitations one level under Discussion", {
  for (format in formats) {
    home <- text_project()
    write_manuscript(
      home,
      format,
      list(
        list(1, "Discussion"),
        "We found a gap.",
        list(2, "Strengths and limitations"),
        "The sample was small."
      )
    )
    expect_identical(
      text_rows(rule_limitations_heading, home),
      no_rows("limitations_heading"),
      info = format
    )
    checkit::expect_rule_green(
      "limitations_heading",
      text_checkit(home, "limitations_heading", rule_limitations_heading)
    )
  }
})

test_that("limitations_heading fails a Discussion without a limitations heading", {
  for (format in formats) {
    home <- text_project()
    f <- write_manuscript(
      home,
      format,
      list(
        list(1, "Discussion"),
        "We found a gap.",
        list(2, "Strengths"),
        "The data were complete."
      )
    )
    expect_identical(
      text_rows(rule_limitations_heading, home),
      limitations_fail(f),
      info = format
    )
    checkit::expect_rule_red(
      "limitations_heading",
      text_checkit(home, "limitations_heading", rule_limitations_heading)
    )
  }
})

test_that("limitations_heading fails a Limitations heading at the level of Discussion, after it", {
  for (format in formats) {
    home <- text_project()
    f <- write_manuscript(
      home,
      format,
      list(
        list(2, "Discussion"),
        "We found a gap.",
        list(2, "Limitations"),
        "The sample was small."
      )
    )
    expect_identical(
      text_rows(rule_limitations_heading, home),
      limitations_fail(f),
      info = format
    )
  }
})

test_that("limitations_heading fails a draft without manuscript text, and gives a SKIP without a draft", {
  home <- text_project()
  # A note in resources/ without a .qmd, and a .docx file whose name is not
  # a manual file name, are no manuscript text.
  write_lines(
    home,
    "manuscript/built/v001_m01/resources/note.md",
    c("# Discussion", "", "No heading.")
  )
  write_docx_body(
    home,
    "manuscript/manual/notes.docx",
    paste0(w_heading("Discussion", 1), w_par("No heading."))
  )
  expect_identical(
    text_rows(rule_limitations_heading, home),
    no_text_fail("limitations_heading", "manuscript/built/v001_m01")
  )
  unlink(file.path(home, "manuscript", "built"), recursive = TRUE)
  expect_identical(
    text_rows(rule_limitations_heading, home),
    no_text_skip("limitations_heading")
  )
})

test_that("limitations_heading gives one FAIL for a newest draft without a manuscript file, and reads no text of an older draft", {
  home <- text_project()
  dir.create(file.path(home, "manuscript/built/v001_m02"), recursive = TRUE)
  want <- no_text_fail("limitations_heading", "manuscript/built/v001_m02")
  for (heading in c("Results", "Discussion")) {
    write_manuscript(home, "md", list(list(1, heading), "A gap."))
    expect_identical(
      text_rows(rule_limitations_heading, home),
      want,
      info = heading
    )
  }
})

test_that("limitations_heading fails a manuscript in which no file has a Discussion, and passes when one file has it", {
  for (format in formats) {
    home <- text_project()
    f <- write_manuscript(home, format, list(list(1, "Results"), "A gap."))
    expect_identical(
      text_rows(rule_limitations_heading, home),
      no_section_fail("limitations_heading", f, "Discussion"),
      info = format
    )
  }
  # The supplement has no Discussion, and the main file has it.
  write_manuscript(
    home,
    "docx",
    list(list(1, "Discussion"), list(2, "Limitations"), "Small.")
  )
  write_docx_body(
    home,
    "manuscript/manual/v001_m01_AB_si.docx",
    paste0(w_heading("Notes", 1), w_par("More."))
  )
  expect_identical(
    text_rows(rule_limitations_heading, home),
    no_rows("limitations_heading")
  )
})

# selection group M --------------------------------------------------------------

# The files of manuscript_files() in `home` with the defaults of the rule
# set and `rendered`.
group_m <- function(home, rendered) {
  return(manuscript_files(
    home,
    checkit::default_scope(home),
    manual = "manuscript/manual",
    manual_pattern = "^(v[0-9]{3}_m[0-9]{2})_[A-Z]{2,4}[0-9]?(_si)?\\.docx$",
    si_pattern = "_si\\.docx$",
    built_md = "^manuscript/built/(v[0-9]{3}_m[0-9]{2})/(resources/)?[^/]+\\.md$",
    rendered = rendered
  ))
}

test_that("group M selects the main and the SI manual file of the newest draft, main first", {
  home <- withr::local_tempdir()
  for (f in c(
    "v001_m01_AB.docx",
    "v001_m02_CD_si.docx",
    "v001_m02_CD.docx",
    "v001_m02_AB_x.docx"
  )) {
    write_lines(home, file.path("manuscript/manual", f), "")
  }
  expect_identical(
    group_m(home, TRUE),
    c(
      "manuscript/manual/v001_m02_CD.docx",
      "manuscript/manual/v001_m02_CD_si.docx"
    )
  )
})

test_that("group M with rendered leaves out a note, a checklist file and an output copy, and keeps a rendered resources/<stem>.md", {
  home <- withr::local_tempdir()
  draft <- "manuscript/built/v001_m01"
  write_lines(home, file.path(draft, "resources", "paper.qmd"), "")
  write_lines(home, file.path(draft, "resources", "paper.md"), "")
  write_lines(home, file.path(draft, "resources", "note.md"), "")
  write_lines(home, file.path(draft, "checklist_guide.md"), "")
  write_lines(home, file.path(draft, "nonum_notes.md"), "")
  write_lines(home, file.path(draft, "extra.md"), "")
  expect_identical(
    group_m(home, TRUE),
    c(file.path(draft, "extra.md"), file.path(draft, "resources", "paper.md"))
  )
})

test_that("group M without rendered leaves out the rendered resources/<stem>.md too", {
  home <- withr::local_tempdir()
  draft <- "manuscript/built/v001_m01"
  write_lines(home, file.path(draft, "resources", "paper.qmd"), "")
  write_lines(home, file.path(draft, "resources", "paper.md"), "")
  write_lines(home, file.path(draft, "extra.md"), "")
  expect_identical(group_m(home, FALSE), file.path(draft, "extra.md"))
})

test_that("group M takes the newest draft key over the manual and the built files", {
  home <- withr::local_tempdir()
  write_lines(home, "manuscript/manual/v001_m01_AB.docx", "")
  write_lines(home, "manuscript/built/v001_m02/paper.md", "")
  expect_identical(group_m(home, TRUE), "manuscript/built/v001_m02/paper.md")
  expect_identical(
    group_m(withr::local_tempdir(), TRUE),
    character(0)
  )
})

# Headings with a number --------------------------------------------------------------

numbers <- c("2. ", "2 ", "2.1 ", "2.1. ", "12.3.4 ")

test_that("methods_no_results finds a Methods heading with a number, in .md and .docx", {
  for (format in formats) {
    for (n in numbers) {
      home <- text_project()
      f <- write_manuscript(
        home,
        format,
        list(
          list(1, paste0(n, "Methods")),
          paste("The effect was", effect_text, "."),
          list(1, "3. Results"),
          "A share of 25.3% took part."
        )
      )
      expect_identical(
        text_rows(rule_methods_no_results, home),
        methods_fail(f, effect_text, "effect"),
        info = paste(format, n)
      )
    }
  }
})

test_that("limitations_heading finds a Discussion heading with a number, in .md and .docx", {
  for (format in formats) {
    for (n in numbers) {
      home <- text_project()
      f <- write_manuscript(
        home,
        format,
        list(
          list(1, paste0(n, "Discussion")),
          "We found a gap.",
          list(2, "4.1 Strengths")
        )
      )
      expect_identical(
        text_rows(rule_limitations_heading, home),
        limitations_fail(f),
        info = paste(format, n)
      )
    }
  }
})

test_that("a heading with a number and more words is not the section, in .md and .docx", {
  for (format in formats) {
    for (x in c("2. Methods and materials", "2 a Methods", "v2 Methods")) {
      home <- text_project()
      f <- write_manuscript(home, format, list(list(1, x), "We counted."))
      expect_identical(
        text_rows(rule_methods_no_results, home),
        no_section_fail("methods_no_results", f, "Methods"),
        info = paste(format, x)
      )
    }
  }
})

test_that("a .docx of Pandoc with numbered sections has its Methods section", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  folder <- withr::local_tempdir()
  writeLines(
    c("# Introduction", "", "x", "", "# Methods", "", "y"),
    file.path(folder, "a.md")
  )
  rmarkdown::pandoc_convert(
    "a.md",
    to = "docx",
    output = "a.docx",
    options = "--number-sections",
    wd = folder
  )
  expect_length(
    section_starts(docx_lines(file.path(folder, "a.docx")), "Methods"),
    1
  )
})

# A unit or a footnote mark in a result --------------------------------------------

# Expects is_result() to give `wanted` for each string of `x`, and names the string.
expect_results <- function(x, wanted) {
  for (one in x) {
    expect_identical(is_result(one), wanted, info = one)
  }
}

test_that("a string with a number, one to four words and an interval in brackets is a result", {
  minus <- chr(0x2212)
  results <- c(
    paste0(minus, "20.5 percentage points (95% CI ", minus, "31.8 to ", minus, "9.2)"),
    "12.3 years (95% CI 10.1 to 14.5)",
    "12 weeks (95% CI 10.1 to 14.5)",
    "12.3 years (10.1 to 14.5)",
    "1.5 a b c d (0.4 to 1.2)",
    "24.5 kg/m^2^ (95% CI 22.1 to 26.2)",
    # The words MAY be a verb: a block reports an estimate with them.
    "12.3 years were lost (95% CI 10.1 to 14.5)"
  )
  expect_results(results, TRUE)
  expect_identical(strings_failed(results[-6]), results[-6])
})

test_that("a string that begins with a word, has five words between or goes on after the interval is no result", {
  expect_results(
    c(
      "The loss was 12.3 years (95% CI 10.1 to 14.5)",
      "Aged 18.5 (0.4 to 1.2)",
      "12.3 years were lost in all (95% CI 10.1 to 14.5)",
      "1.5 a b c d e (0.4 to 1.2)",
      "12.3 years (95% CI 10.1 to 14.5) were lost",
      "1.5 per 10 years (0.4 to 1.2)",
      "12 weeks (0.4 to 1.2)"
    ),
    FALSE
  )
})

test_that("a label, a version, a percentile and whole numbers are no result", {
  expect_results(
    c(
      "Aged 18.5 to 24.9",
      "18.5 to 24.9 years",
      "12.3 years",
      "10th percentile",
      "18-64",
      "2.1-0",
      "1.1-35.5",
      "12 weeks (95% CI 8 to 16)",
      "12"
    ),
    FALSE
  )
})

test_that("what the house formatter effect writes is an interval, with a unit and without one", {
  x <- data.frame(est = -0.8, lo = -1.16, hi = -0.46, p = c(0.0001, 0.02))
  x$unit <- c("percentage points", NA)
  for (text in house_formatters()$effect(x)) {
    expect_true(is_interval(plain_signs(text)), info = text)
  }
  # The form without a p-value is an interval by itself.
  expect_results("(0.80 points, 95% CI 0.46 to 1.16)", TRUE)
  expect_results("(week 2, 95% CI)", FALSE)
})

test_that("a footnote mark after a number or at the end does not hide a result", {
  expect_results(
    c(
      "93.4^a^",
      "93.4*",
      paste0("93.4", chr(0x2020)),
      "1,037 (68.7%)^a,b^",
      "12.3^a^ (95% CI 10.1 to 14.5)",
      "12.3 years^a^ (95% CI 10.1 to 14.5)",
      "0.8 (0.4^a^ to 1.2)"
    ),
    TRUE
  )
  expect_results(
    c("5%^a^", "18-64^a^", "12^a^", "Women^a^", "3*4.5", "10th percentile^a^", "2020^a^"),
    FALSE
  )
})

test_that("methods_no_results fails a result with a footnote mark in the Methods", {
  home <- text_project()
  write_lines(home, "manuscript/formatters.R", "pct <- function(x) return(\"93.4^a^\")")
  write_manuscript(home, "md", list(list(1, "Methods"), "It was 93.4<sup>a</sup> then."))
  found <- text_rows(rule_methods_no_results, home)
  expect_identical(found$status, "FAIL")
  expect_match(found$detail, "93.4^a^", fixed = TRUE)
})
