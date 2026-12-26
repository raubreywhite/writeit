# Makes inst/docs/writing-a-manuscript.md, the seven articles as one Markdown file for the
# installed package. Run it in the top folder of the package after a change of an article or of
# inst/example/manuscript.qmd:
#
#   Rscript dev/make_docs.R

# The section to read for each task. Each name in quotation marks is a heading of the file.
docs_tasks <- c(
  "Start a new paper" = "\"Stage 1: overview and display plan\"",
  "Set up the files, the blocks and the figures" = "\"The layout of a project\", \"One whole manuscript file\"",
  "Write or edit any text" = "\"The fixed rules\", \"Prose patterns\"",
  "Write the Methods or the SAP" = "\"Methods and SAP\", and the design in \"Design notes\"",
  "Write the Results or the supplement" = "\"Results\", \"The supplement\"",
  "Make a table, a figure, a caption or a note" = "\"Displays\", \"Tables\"",
  "Render, check and freeze a draft" = "\"Build a draft\", \"Check the draft\"",
  "Send a draft, edit a coauthor's file, answer a comment" = "\"Deliver the draft\", \"Working with coauthors\"",
  "Check a paper that nobody built from a results file" = "\"Audit mode\"",
  "Give the work to an AI model" = "\"Prompts for the two stages\""
)

# Each level 2 heading of the articles, in the order of the file, with the article that holds it.
docs_sections <- c(
  "Introduction" = "writing-a-manuscript",
  "One whole manuscript file" = "set-up-the-files",
  "The layout of a project" = "set-up-the-files",
  "The fixed rules" = "writing-a-manuscript",
  "Stage 1: overview and display plan" = "writing-a-manuscript",
  "Stage 2: write" = "writing-a-manuscript",
  "Methods and SAP" = "methods-results-and-displays",
  "Results" = "methods-results-and-displays",
  "The supplement" = "methods-results-and-displays",
  "Displays" = "methods-results-and-displays",
  "Build a draft" = "build-and-check-a-draft",
  "Check the draft" = "build-and-check-a-draft",
  "Deliver the draft" = "working-with-coauthors",
  "Working with coauthors" = "working-with-coauthors",
  "Design notes" = "design-notes",
  "Prose patterns" = "prose-patterns",
  "Prompts for the two stages" = "writing-a-manuscript",
  "Audit mode" = "writing-a-manuscript",
  "The stack" = "writing-a-manuscript"
)

# The lines `x` with the output of each chunk in place of the chunk.
run_chunks <- function(x) {
  for (s in rev(grep("^```\\{r", x))) {
    if (!grepl("echo = FALSE, results = \"asis\"}$", x[s])) {
      stop(
        "A chunk of an article MUST have echo = FALSE, results = \"asis\".",
        call. = FALSE
      )
    }
    end <- s + match("```", x[-seq_len(s)])
    code <- parse(text = x[seq(s + 1, end - 1)])
    shown <- utils::capture.output(eval(code, new.env()))
    x <- c(x[seq_len(s - 1)], shown, x[-seq_len(end)])
  }
  return(x)
}

# TRUE for each line of `x` in a fenced block. A fence closes at a line with as many backticks.
in_fence <- function(x) {
  marks <- nchar(sub("^ *(`*).*$", "\\1", x))
  inside <- logical(length(x))
  open <- 0
  for (i in seq_along(x)) {
    inside[i] <- open > 0 || marks[i] >= 3
    if (open == 0 && marks[i] >= 3) {
      open <- marks[i]
    } else if (open > 0 && marks[i] >= open) {
      open <- 0
    }
  }
  return(inside)
}

# The level 2 sections of the article `name`, a list of lines named by the headings. The text
# before the first one is for the website only: who the article is for, and what comes next.
article_sections <- function(name, folder) {
  file <- file.path(folder, paste0(name, ".Rmd"))
  if (!file.exists(file)) {
    stop("The article ", file, " is absent.", call. = FALSE)
  }
  x <- readLines(file, encoding = "UTF-8")
  x <- run_chunks(x[-seq_len(which(x == "---")[2])])
  is_heading <- startsWith(x, "## ") & !in_fence(x)
  sections <- split(x, cumsum(is_heading))[-1]
  names(sections) <- sub("^## ", "", x[is_heading])
  wanted <- names(docs_sections)[docs_sections == name]
  if (!identical(names(sections), wanted)) {
    stop(
      "The level 2 headings of ",
      file,
      " MUST be those of docs_sections, in the same order.",
      call. = FALSE
    )
  }
  return(sections)
}

# The id that the website gives to a heading.
heading_id <- function(heading) {
  return(gsub(" ", "-", gsub("[^a-z0-9 _.-]", "", tolower(heading))))
}

# The lines `x` with whole web addresses for the help pages, and with links inside the file for
# the links between the articles.
file_links <- function(x) {
  x <- gsub(
    "](../reference/",
    "](https://www.rwhite.no/writeit/reference/",
    x,
    fixed = TRUE
  )
  for (name in unique(docs_sections)) {
    first <- names(docs_sections)[match(name, docs_sections)]
    page <- paste0("](", name, ".html")
    x <- gsub(paste0(page, "#"), "](#", x, fixed = TRUE)
    x <- gsub(
      paste0(page, ")"),
      paste0("](#", heading_id(first), ")"),
      x,
      fixed = TRUE
    )
  }
  return(x)
}

# The lines of the Markdown file from the articles in `folder`: the title, the table of
# docs_tasks, and the sections in the order of docs_sections.
joined_markdown <- function(folder) {
  articles <- unique(docs_sections)
  other <- setdiff(
    list.files(folder, "[.](Rmd|qmd)$"),
    paste0(articles, ".Rmd")
  )
  if (length(other) > 0) {
    stop("docs_sections does not name ", toString(other), ".", call. = FALSE)
  }
  sections <- lapply(articles, article_sections, folder = folder)
  sections <- unlist(sections, recursive = FALSE)[names(docs_sections)]
  # An article ends without an empty line, and a heading needs one before it.
  sections <- lapply(sections, function(x) {
    return(c(x[seq_len(max(which(nzchar(x))))], ""))
  })
  x <- unlist(sections, use.names = FALSE)
  return(c(
    "# Writing a manuscript",
    "",
    "| For this task | Read this section |",
    "|---|---|",
    paste0("| ", names(docs_tasks), " | ", docs_tasks, " |"),
    "",
    file_links(x[-length(x)])
  ))
}

# Only as a script, and not when a test reads the functions.
if (sys.nframe() == 0) {
  pkgload::load_all(".", quiet = TRUE)
  writeLines(
    joined_markdown("vignettes/articles"),
    "inst/docs/writing-a-manuscript.md",
    useBytes = TRUE
  )
}
