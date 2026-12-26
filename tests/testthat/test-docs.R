# The seven articles as one Markdown file in the installed package,
# inst/docs/writing-a-manuscript.md.

docs_lines <- function() {
  file <- system.file("docs", "writing-a-manuscript.md", package = "writeit")
  return(readLines(file, encoding = "UTF-8"))
}

# Each article with its level 2 headings. This list is written by hand, and does not come from
# dev/make_docs.R.
expected_articles <- list(
  "writing-a-manuscript" = c(
    "Introduction",
    "The fixed rules",
    "Stage 1: overview and display plan",
    "Stage 2: write",
    "Prompts for the two stages",
    "Audit mode",
    "The stack"
  ),
  "set-up-the-files" = c(
    "One whole manuscript file",
    "The layout of a project"
  ),
  "methods-results-and-displays" = c(
    "Methods and SAP",
    "Results",
    "The supplement",
    "Displays"
  ),
  "build-and-check-a-draft" = c("Build a draft", "Check the draft"),
  "design-notes" = "Design notes",
  "prose-patterns" = "Prose patterns",
  "working-with-coauthors" = c("Deliver the draft", "Working with coauthors")
)

# The level 2 headings of the installed file, in their order. pbn, the writing guides and the
# agent skills name them.
expected_headings <- c(
  "Introduction",
  "One whole manuscript file",
  "The layout of a project",
  "The fixed rules",
  "Stage 1: overview and display plan",
  "Stage 2: write",
  "Methods and SAP",
  "Results",
  "The supplement",
  "Displays",
  "Build a draft",
  "Check the draft",
  "Deliver the draft",
  "Working with coauthors",
  "Design notes",
  "Prose patterns",
  "Prompts for the two stages",
  "Audit mode",
  "The stack"
)

# The place in the installed file of each link to a whole article.
expected_first <- c(
  "writing-a-manuscript" = "introduction",
  "set-up-the-files" = "one-whole-manuscript-file",
  "methods-results-and-displays" = "methods-and-sap",
  "build-and-check-a-draft" = "build-a-draft",
  "design-notes" = "design-notes",
  "prose-patterns" = "prose-patterns",
  "working-with-coauthors" = "deliver-the-draft"
)

# The text of the article `name` as the installed file has it: `lead` is the text before the
# first heading, and `sections` holds the lines of each section. It does not use the generator.
article_reading <- function(name) {
  text <- paste(read_article(name), collapse = "\n")
  example <- readLines(
    system.file("example", "manuscript.qmd", package = "writeit")
  )
  shown <- paste(c("````markdown", example, "````"), collapse = "\n")
  chunk <- regmatches(text, regexpr("\n```[{]r example.*?\n```\n", text))
  if (length(chunk) == 1) {
    text <- sub(chunk, paste0("\n", shown, "\n"), text, fixed = TRUE)
  }
  text <- gsub(
    "../reference/",
    "https://www.rwhite.no/writeit/reference/",
    text,
    fixed = TRUE
  )
  text <- gsub("\\]\\([a-z-]+\\.html#", "](#", text)
  for (target in names(expected_first)) {
    text <- gsub(
      paste0("(", target, ".html)"),
      paste0("(#", expected_first[[target]], ")"),
      text,
      fixed = TRUE
    )
  }
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  headings <- expected_articles[[name]]
  at <- lapply(paste("##", headings), function(x) return(which(lines == x)))
  expect_identical(lengths(at), rep(1L, length(headings)), info = name)
  at <- unlist(at)
  expect_false(is.unsorted(at), info = name)
  ends <- c(at[-1] - 1L, length(lines))
  sections <- Map(function(from, to) return(lines[from:to]), at, ends)
  names(sections) <- headings
  lead <- lines[seq(which(lines == "---")[2] + 1, at[1] - 1)]
  return(list(lead = lead[nzchar(lead)], sections = sections))
}

test_that("the articles are the seven expected ones", {
  folder <- dirname(article_path("writing-a-manuscript"))
  expect_setequal(
    list.files(folder),
    paste0(names(expected_articles), ".Rmd")
  )
})

test_that("the installed file is what dev/make_docs.R makes from the articles", {
  folder <- dirname(article_path("writing-a-manuscript"))
  maker <- new.env()
  sys.source(test_path("../../dev/make_docs.R"), maker)
  # When this fails, run: Rscript dev/make_docs.R
  expect_identical(docs_lines(), maker$joined_markdown(folder))
})

test_that("the installed file holds each line of each section of the seven articles, in order", {
  sections <- lapply(names(expected_articles), function(name) {
    return(article_reading(name)$sections)
  })
  sections <- unlist(sections, recursive = FALSE)
  expect_setequal(names(sections), expected_headings)
  # One empty line stands between two sections.
  expected <- unlist(lapply(sections[expected_headings], function(x) {
    if (!nzchar(x[length(x)])) {
      x <- x[-length(x)]
    }
    return(c(x, ""))
  }))
  lines <- docs_lines()
  lines <- lines[-seq_len(match("## Introduction", lines) - 1)]
  expect_identical(lines, unname(expected[-length(expected)]))
})

test_that("the text that only the website has is one paragraph with a link and without a rule", {
  for (name in names(expected_articles)[-1]) {
    lead <- article_reading(name)$lead
    expect_length(lead, 1)
    expect_match(lead, "^This article is for ", info = name)
    expect_match(lead, "](#", fixed = TRUE, info = name)
    expect_no_match(
      lead,
      "MUST|SHOULD|MAY|[Nn]ever|[Dd]o not|only",
      info = name
    )
  }
  expect_length(article_reading("writing-a-manuscript")$lead, 0)
})

test_that("the first article links to each other article in a table", {
  lines <- read_article("writing-a-manuscript")
  table <- lines[startsWith(lines, "| [")]
  expect_identical(
    sub("^\\| \\[[^]]+\\]\\(([a-z-]+)\\.html\\) \\| .+ \\|$", "\\1", table),
    c(
      "set-up-the-files",
      "methods-results-and-displays",
      "build-and-check-a-draft",
      "design-notes",
      "prose-patterns",
      "working-with-coauthors"
    )
  )
})

test_that("each item of the list in Stage 2 has the whole condition of its row in the table", {
  states <- c(
    "Coauthor text exists, usually in the Introduction and the Discussion",
    paste(
      "No text exists, and the content is the lead author's, such as the literature",
      "or the clinical implications"
    ),
    "Methods and Results",
    "Abstract, title, keywords and lay summary"
  )
  lines <- article_reading("writing-a-manuscript")$sections[["Stage 2: write"]]
  rows <- lines[startsWith(lines, "| ")][-1]
  expect_identical(sub("^\\| (.*?) \\| .*$", "\\1", rows), states)
  items <- lines[startsWith(lines, "- ")]
  expect_identical(
    sub("^- \\*\\*(.*?)\\.\\*\\* .*$", "\\1", items),
    states[1:3]
  )
  # The last row holds its whole instruction, so it has no item.
  expect_match(rows[4], "Carry the checklist items that belong there.")
})

test_that("the installed file shows the example file, has no chunk and no link to a page that is not there", {
  lines <- docs_lines()
  example <- system.file("example", "manuscript.qmd", package = "writeit")
  start <- match("````markdown", lines)
  end <- start + match("````", lines[-seq_len(start)])
  expect_identical(lines[seq(start + 1, end - 1)], readLines(example))
  outside <- lines[-seq(start, end)]
  expect_identical(grep("^```\\{", outside, value = TRUE), character(0))
  # Each link is a whole address or a heading of the file. An image path of the example text
  # starts with "../".
  links <- unlist(regmatches(
    outside,
    gregexpr("(?<=\\]\\()[^)]+(?=\\))", outside, perl = TRUE)
  ))
  links <- setdiff(links, "../fig_1_curve.png")
  links <- links[!startsWith(links, "https://")]
  headings <- sub("^#+ ", "", grep("^#+ ", outside, value = TRUE))
  ids <- gsub(" ", "-", gsub("[:,]", "", tolower(headings)))
  expect_gt(length(links), 10)
  expect_identical(setdiff(links, paste0("#", ids)), character(0))
  expect_identical(anyDuplicated(ids), 0L)
})

test_that("the installed file has the level 2 headings that other documents name, in their order", {
  lines <- docs_lines()
  start <- match("````markdown", lines)
  end <- start + match("````", lines[-seq_len(start)])
  outside <- lines[-seq(start, end)]
  expect_identical(
    sub("^## ", "", grep("^## ", outside, value = TRUE)),
    expected_headings
  )
})

test_that("the table of tasks names headings of the file, in at most 12 lines", {
  lines <- docs_lines()
  table <- lines[seq_len(which(lines == "")[2])]
  table <- table[startsWith(table, "|")]
  expect_lte(length(table), 12)
  named <- unlist(regmatches(
    table,
    gregexpr("(?<=\")[^\",|]+(?=\")", table, perl = TRUE)
  ))
  named <- named[nzchar(trimws(named))]
  headings <- sub("^#+ ", "", grep("^#+ ", lines, value = TRUE))
  expect_gt(length(named), 10)
  expect_identical(setdiff(named, headings), character(0))
})
