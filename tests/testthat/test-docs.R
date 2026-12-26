# The articles of the website, below vignettes/. pbn downloads them into a project, and an AI
# agent reads them there. These tests read the source tree, because the built package has no
# article.

# Each article with its title and its level 2 headings, written by hand. pbn, the writing guides
# and the agent skills name them.
expected_articles <- list(
  "build-and-check-a-draft" = c(
    title = "Build and check a draft",
    "Build a draft",
    "Check the draft"
  ),
  "design-notes" = c(title = "Design notes", "Design notes"),
  "methods-results-and-displays" = c(
    title = "Methods, results and displays",
    "Methods and SAP",
    "Results",
    "The supplement",
    "Displays"
  ),
  "prose-patterns" = c(title = "Prose patterns", "Prose patterns"),
  "set-up-the-files" = c(
    title = "Set up the files of a manuscript",
    "One whole manuscript file",
    "The layout of a project"
  ),
  "working-with-coauthors" = c(
    title = "Working with coauthors",
    "Deliver the draft",
    "Working with coauthors"
  ),
  "writing-a-manuscript" = c(
    title = "Writing a manuscript",
    "Introduction",
    "The fixed rules",
    "Stage 1: overview and display plan",
    "Stage 2: write",
    "Prompts for the two stages",
    "Audit mode",
    "The stack"
  )
)

# The ten tasks of the table of writeit 2027.1.8 with their sections, written by hand. Each
# section has the article that holds it now.
expected_tasks <- list(
  "Start a new paper" = c(
    "writing-a-manuscript" = "Stage 1: overview and display plan"
  ),
  "Set up the files, the blocks and the figures" = c(
    "set-up-the-files" = "The layout of a project",
    "set-up-the-files" = "One whole manuscript file"
  ),
  "Write or edit any text" = c(
    "writing-a-manuscript" = "The fixed rules",
    "prose-patterns" = "Prose patterns"
  ),
  "Write the Methods or the SAP" = c(
    "methods-results-and-displays" = "Methods and SAP",
    "design-notes" = "Design notes"
  ),
  "Write the Results or the supplement" = c(
    "methods-results-and-displays" = "Results",
    "methods-results-and-displays" = "The supplement"
  ),
  "Make a table, a figure, a caption or a note" = c(
    "methods-results-and-displays" = "Displays",
    "set-up-the-files" = "Tables"
  ),
  "Render, check and freeze a draft" = c(
    "build-and-check-a-draft" = "Build a draft",
    "build-and-check-a-draft" = "Check the draft"
  ),
  "Send a draft, edit a coauthor's file, answer a comment" = c(
    "working-with-coauthors" = "Deliver the draft",
    "working-with-coauthors" = "Working with coauthors"
  ),
  "Check a paper that nobody built from a results file" = c(
    "writing-a-manuscript" = "Audit mode"
  ),
  "Give the work to an AI model" = c(
    "writing-a-manuscript" = "Prompts for the two stages"
  )
)

# The headings of the article `name`, with `level` as "##" or "##+".
article_headings <- function(name, level) {
  pattern <- paste0("^", level, " ")
  return(sub(pattern, "", grep(pattern, read_article(name), value = TRUE)))
}

# The table of tasks of the first article: one row for each section that a line names.
task_table <- function() {
  lines <- read_article("writing-a-manuscript")
  at <- which(lines == "| For this task | Article | Read this section |")
  expect_length(at, 1)
  rows <- lines[seq(at + 2, length(lines))]
  rows <- rows[seq_len(which(!startsWith(rows, "| "))[1] - 1)]
  cells <- strsplit(sub("^\\| (.*) \\|$", "\\1", rows), " | ", fixed = TRUE)
  expect_identical(unique(lengths(cells)), 3L)
  return(do.call(
    rbind,
    lapply(cells, function(x) {
      sections <- regmatches(
        x[3],
        gregexpr("(?<=\")[^\",][^\"]*(?=\")", x[3], perl = TRUE)
      )
      return(data.frame(
        task = x[1],
        title = sub("^\\[(.*)\\]\\(([a-z-]+)\\.html\\)$", "\\1", x[2]),
        article = sub("^\\[(.*)\\]\\(([a-z-]+)\\.html\\)$", "\\2", x[2]),
        section = sections[[1]]
      ))
    })
  ))
}

test_that("the articles are the seven expected ones, with their titles and level 2 headings", {
  folder <- dirname(dirname(article_path("writing-a-manuscript")))
  expect_setequal(
    list.files(folder, recursive = TRUE),
    paste0("articles/", names(expected_articles), ".Rmd")
  )
  for (name in names(expected_articles)) {
    expected <- expected_articles[[name]]
    expect_identical(
      read_article(name)[2],
      paste0("title: \"", expected[["title"]], "\"")
    )
    expect_identical(
      article_headings(name, "##"),
      unname(expected[-1]),
      info = name
    )
  }
})

test_that("the package has no copy of an article", {
  expect_identical(system.file("docs", package = "writeit"), "")
})

test_that("the table of the first article has each task with each of its articles and sections", {
  table <- task_table()
  lost <- unlist(lapply(names(expected_tasks), function(task) {
    rows <- table[startsWith(table$task, task), ]
    expected <- expected_tasks[[task]]
    expected <- paste0(names(expected), ": ", expected)
    lost <- setdiff(expected, paste0(rows$article, ": ", rows$section))
    return(paste0(task, " -> ", lost, recycle0 = TRUE))
  }))
  expect_identical(lost, character(0))
  # Each line of the table is one of the ten tasks.
  known <- lapply(names(expected_tasks), startsWith, x = table$task)
  expect_identical(table$task[!Reduce(`|`, known)], character(0))
})

test_that("the table of the first article names each article by its title, and sections that are there", {
  table <- task_table()
  expect_setequal(table$article, names(expected_articles))
  titles <- vapply(expected_articles, `[[`, character(1), "title")
  expect_identical(table$title, unname(titles[table$article]))
  for (name in names(expected_articles)) {
    named <- table$section[table$article == name]
    expect_identical(
      setdiff(named, article_headings(name, "##+")),
      character(0),
      info = name
    )
  }
})

test_that("each link of an article names a web address, a help page, or a heading that is there", {
  ids <- lapply(names(expected_articles), function(name) {
    headings <- tolower(article_headings(name, "##+"))
    return(gsub(" ", "-", gsub("[:,]", "", headings)))
  })
  names(ids) <- paste0(names(expected_articles), ".html")
  pages <- list.files(test_path("../../man"), "[.]Rd$")
  there <- c(
    names(ids),
    unlist(Map(paste0, names(ids), "#", ids), use.names = FALSE),
    paste0("../reference/", sub("[.]Rd$", ".html", pages))
  )
  between <- 0
  for (name in names(expected_articles)) {
    lines <- read_article(name)
    links <- unlist(regmatches(
      lines,
      gregexpr("(?<=\\]\\()[^)]+(?=\\))", lines, perl = TRUE)
    ))
    links <- links[!startsWith(links, "https://")]
    # The path of an image in the text that explains the example file.
    links <- setdiff(links, "../fig_1_curve.png")
    own <- startsWith(links, "#")
    links[own] <- paste0(name, ".html", links[own])
    expect_identical(setdiff(links, there), character(0), info = name)
    expect_identical(
      anyDuplicated(ids[[paste0(name, ".html")]]),
      0L,
      info = name
    )
    between <- between + sum(!own)
  }
  expect_gt(between, 20)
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
  lines <- read_article("writing-a-manuscript")
  lines <- lines[seq(
    match("## Stage 2: write", lines),
    match("## Prompts for the two stages", lines)
  )]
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
