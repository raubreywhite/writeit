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
  "pct <- function(x) return(paste0(round(100 * x$p), \" percent\"))"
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
        share = data.frame(p = 0.25)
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
      list(list(1, "methods"), "A share of 25 percent took part.")
    )
    expect_identical(
      text_rows(rule_methods_no_results, home),
      methods_fail(f, "25 percent", "share"),
      info = format
    )
    write_manuscript(
      home,
      format,
      list(list(1, "Methods"), "A share of 0.25 took part.")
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

test_that("methods_no_results ignores a value without a digit, a whole number below 1,000 and a year, and fails each other value", {
  pass <- c("Control", "Yes", "8", "0", "999", "1900", "2019", "2100")
  fail <- c(
    c("1000", "1,037", "1,950", "1899", "2101", "0.8", "12%", "8.0"),
    c("1 to 3", "\u22125", "Week 8", "p < 0.001", "12 (3)")
  )
  for (kind in c("table", "vector")) {
    home <- text_project(values = FALSE)
    all <- c(pass, fail)
    # The formatter gives the strings of the raw numbers, as a column or a vector.
    shown <- paste(deparse(all), collapse = "")
    write_lines(home, "manuscript/formatters.R", paste0(
      "own <- function(x) return(",
      if (kind == "table") paste0("data.frame(a = ", shown, ")") else shown,
      ")"
    ))
    write_lines(home, "manuscript/blocks.R", "blocks <- list(arms = writeit::block(function(r) return(r$arms), \"own\"))")
    write_stamped(
      list(arms = data.frame(i = seq_along(all))),
      file.path(home, "results", "v001", "blocks.qs2"),
      file.path(home, "manuscript/blocks.R")
    )
    f <- write_manuscript(home, "md", list(
      list(1, "Methods"),
      paste0(paste(all, collapse = "; "), ".")
    ))
    found <- text_rows(rule_methods_no_results, home)
    expect_identical(found, methods_fail(f, fail, "arms"), info = kind)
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
  write_lines(home, "manuscript/blocks.R", c("f <- function(x) x", "blocks <- list(]"))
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
