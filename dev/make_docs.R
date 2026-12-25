# Makes inst/docs/writing-a-manuscript.md, the article "Writing a manuscript" as Markdown for
# the installed package. Run it in the top folder of the package after a change of the article
# or of inst/example/manuscript.qmd:
#
#   Rscript dev/make_docs.R

# The section to read for each task. Each name in quotation marks is a heading of the article.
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

# The lines of the Markdown file from the lines `x` of the article: the title, the table of
# docs_tasks, and the text with the output of each chunk and whole web addresses.
article_markdown <- function(x) {
  header <- which(x == "---")[2]
  title <- sub("^title: \"(.*)\"$", "\\1", grep("^title:", x, value = TRUE)[1])
  x <- x[-seq_len(header)]
  start <- grep("^```\\{r", x)
  for (s in rev(start)) {
    if (!grepl("echo = FALSE, results = \"asis\"}$", x[s])) {
      stop(
        "A chunk of the article MUST have echo = FALSE, results = \"asis\".",
        call. = FALSE
      )
    }
    end <- s + match("```", x[-seq_len(s)])
    code <- parse(text = x[seq(s + 1, end - 1)])
    shown <- utils::capture.output(eval(code, new.env()))
    x <- c(x[seq_len(s - 1)], shown, x[-seq_len(end)])
  }
  x <- gsub(
    "](../reference/",
    "](https://www.rwhite.no/writeit/reference/",
    x,
    fixed = TRUE
  )
  return(c(
    paste("#", title),
    "",
    "| For this task | Read this section |",
    "|---|---|",
    paste0("| ", names(docs_tasks), " | ", docs_tasks, " |"),
    x
  ))
}

# Only as a script, and not when a test reads the functions.
if (sys.nframe() == 0) {
  pkgload::load_all(".", quiet = TRUE)
  article <- readLines(
    "vignettes/articles/writing-a-manuscript.Rmd",
    encoding = "UTF-8"
  )
  writeLines(
    article_markdown(article),
    "inst/docs/writing-a-manuscript.md",
    useBytes = TRUE
  )
}
