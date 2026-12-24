# make_checklists(): the filled-in checklist of each guideline, from the
# formatted strings of the blocks and the text of the manuscript. The 22
# cases of the tests of pbn 2026.12.20, with their inputs. pbn takes a
# version and reads its rule set; writeit takes the paths, `layout`,
# `rendered` and `keys`. The fixtures are in helper-checklists.R.

# A .docx file `file` with only word/document.xml, whose body is the XML
# `body`. Needs the program zip.
write_docx <- function(file, body) {
  dir <- tempfile("writeitdocx")
  dir.create(file.path(dir, "word"), recursive = TRUE)
  on.exit(unlink(dir, recursive = TRUE))
  writeLines(
    c(
      "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>",
      paste0(
        "<w:document xmlns:w=\"http://schemas.openxmlformats.org/",
        "wordprocessingml/2006/main\"><w:body>",
        body,
        "</w:body></w:document>"
      )
    ),
    file.path(dir, "word", "document.xml")
  )
  file <- normalizePath(file, winslash = "/", mustWork = FALSE)
  withr::with_dir(dir, utils::zip(file, "word/document.xml", flags = "-q"))
  return(invisible(file))
}

# A paragraph of WordprocessingML with the runs `runs` and the style
# `style`, or no style.
w_p <- function(runs, style = NULL) {
  props <- if (is.null(style)) {
    ""
  } else {
    paste0("<w:pPr><w:pStyle w:val=\"", style, "\"/></w:pPr>")
  }
  return(paste0(
    "<w:p>",
    props,
    paste0(
      "<w:r><w:t xml:space=\"preserve\">",
      runs,
      "</w:t></w:r>",
      collapse = ""
    ),
    "</w:p>"
  ))
}

# The body of the .docx manuscript. The count 1,037 is split across two
# runs, as Word often writes it. `sample` replaces that paragraph.
docx_body <- function(
  sample = w_p(c("Of the people, 1,0", "37 (68.7%) took part."))
) {
  return(paste0(
    w_p("Results", "Heading1"),
    w_p("The effect was (0.80, 95% CI 0.46 to 1.16, p &lt; 0.001) in all."),
    sample,
    w_p("Table 1", "Heading2"),
    "<w:tbl><w:tr><w:tc>",
    w_p("Maternal age"),
    "</w:tc><w:tc>",
    w_p(c("30.7 ", "(4.8)")),
    "</w:tc></w:tr><w:tr><w:tc>",
    w_p("Body mass index"),
    "</w:tc><w:tc>",
    w_p("24.1 (3.2)"),
    "</w:tc></w:tr></w:tbl>"
  ))
}

# The legend and the provenance line of checklist_mini.md for the
# manuscript `manuscript` and the values file `values`.
mini_head <- function(
  manuscript = "manuscript/built/v01/paper.md",
  values = "v01_results/real/blocks.qs2"
) {
  return(c(
    paste(
      "`numbers found` means that each formatted string of the blocks of",
      "the item occurs in the manuscript text. A reader confirms each item."
    ),
    "",
    paste0(
      "Checklist: guidelines/mini.yml. Manuscript: ",
      manuscript,
      ". Blocks: v01_functions/blocks.R and ",
      values,
      "."
    ),
    "",
    "| Section | Item | Recommendation | Reported in | Status |",
    "|---|---|---|---|---|"
  ))
}

# The table rows of checklist_mini.md when each string is found.
mini_rows <- c(
  "| Results | 1 | Give the adjusted estimate \\| with its 95% CI | Results | numbers found |",
  "| Results | 2 | Report the numbers of participants | Results; Table 1 | numbers found |",
  "| Discussion | 3 | Discuss limitations |  | to fill |"
)

test_that("norm_text() gives the normalised text on the self-tests of the search, and a<br>b gives a b", {
  expect_identical(norm_text("a<br>b"), "a b")
  expect_identical(norm_text("<td>x</td>"), "x")
  expect_identical(norm_text("p \\< 0.001 and x > y"), "p < 0.001 and x > y")
  expect_identical(norm_text("a<br/>b<br />c"), "a b c")
  expect_identical(norm_text("<td rowspan=\"2\">a</td>"), "a")
  expect_identical(norm_text("a &amp; b &lt;c&gt;&nbsp;d"), "a & b <c> d")
  expect_identical(norm_text("a &amp;lt; b"), "a &lt; b")
  expect_identical(
    norm_text("13\\* \\_x\\_ \\[y\\] p \\< 1, q \\> 2"),
    "13* _x_ [y] p < 1, q > 2"
  )
  expect_identical(norm_text("a \\<z\\> b"), "a <z> b")
  expect_identical(norm_text("a b c"), "a b c")
  expect_identical(norm_text("  a \t\n b  "), "a b")
  expect_identical(norm_text("−0.07"), "−0.07")
  expect_identical(norm_text("Ab"), "Ab")
})

test_that("a manuscript that prints every string gives numbers found with the headings, and to fill for a prose item", {
  home <- checklist_project()
  before <- list.files(home, recursive = TRUE, all.files = TRUE)
  out <- withVisible(make_mini(home))
  expect_false(out$visible)
  expect_identical(
    out$value,
    data.frame(
      Guideline = c("mini", "mini", "mini"),
      Section = c("Results", "Results", "Discussion"),
      Item = c("1", "2", "3"),
      Recommendation = c(
        "Give the adjusted estimate | with its 95% CI",
        "Report the numbers of participants",
        "Discuss limitations"
      ),
      `Reported in` = c("Results", "Results; Table 1", ""),
      Status = c("numbers found", "numbers found", "to fill"),
      check.names = FALSE
    )
  )
  # It writes checklist_mini.md and no other file.
  after <- list.files(home, recursive = TRUE, all.files = TRUE)
  expect_identical(
    setdiff(after, before),
    "manuscript/built/v01/checklist_mini.md"
  )
  expect_identical(
    readLines(file.path(home, "manuscript/built/v01/checklist_mini.md")),
    c(mini_head(), mini_rows)
  )
})

test_that("a manuscript without one number gives numbers missing with that string for its item only", {
  home <- checklist_project(
    md = sub("1,037 (68.7%)", "most", paper_md, fixed = TRUE)
  )
  out <- make_mini(home)
  expect_identical(
    statuses(out),
    c(
      "1" = "numbers found",
      "2" = "numbers missing: 1,037 (68.7%)",
      "3" = "to fill"
    )
  )
  # Reported in still names the headings of the strings that it found.
  expect_identical(out$`Reported in`, c("Results", "Table 1", ""))
})

test_that("each cell of each row of a formatter that returns a data.frame is a string to find, also a label", {
  home <- checklist_project(
    md = sub("| Body mass index |", "| BMI |", paper_md, fixed = TRUE)
  )
  expect_identical(
    statuses(make_mini(home)),
    c(
      "1" = "numbers found",
      "2" = "numbers missing: Body mass index",
      "3" = "to fill"
    )
  )
  # The last cell of the last row counts too.
  writeLines(
    sub("24.1 (3.2)", "24.1", paper_md, fixed = TRUE),
    file.path(home, "manuscript/built/v01/paper.md")
  )
  expect_identical(
    statuses(make_mini(home))[["2"]],
    "numbers missing: 24.1 (3.2)"
  )
})

test_that("the manuscript p \\< 0.001 matches the string p < 0.001 of the formatter", {
  home <- checklist_project(
    md = c(
      "## Results",
      "",
      "The effect was (0.80, 95% CI 0.46 to 1.16, p \\< 0.001).",
      "1,037 (68.7%), Maternal age 30.7 (4.8), Body mass index 24.1 (3.2)."
    )
  )
  expect_identical(statuses(make_mini(home))[["1"]], "numbers found")
})

test_that("a second run with one number absent still gives numbers missing: the checklist files are never part of the text", {
  home <- checklist_project(
    md = sub("1,037 (68.7%)", "most", paper_md, fixed = TRUE)
  )
  first <- make_mini(home)
  # The first run wrote the missing string into checklist_mini.md.
  expect_true(any(grepl(
    "1,037 (68.7%)",
    readLines(file.path(home, "manuscript/built/v01/checklist_mini.md")),
    fixed = TRUE
  )))
  second <- make_mini(home)
  expect_identical(statuses(second)[["2"]], "numbers missing: 1,037 (68.7%)")
  expect_identical(second, first)
})

test_that("a result item that no block names gives no block", {
  home <- checklist_project()
  writeLines(
    gsub(
      ",\n    items = c(\"mini:2\")",
      "",
      paste(mini_blocks, collapse = "\n"),
      fixed = TRUE
    ),
    file.path(home, "v01_functions/blocks.R")
  )
  out <- make_mini(home)
  expect_identical(
    statuses(out),
    c("1" = "numbers found", "2" = "no block", "3" = "to fill")
  )
  expect_identical(out$`Reported in`, c("Results", "", ""))
})

test_that("a change of a formatter changes the strings with no new blocks file", {
  home <- checklist_project()
  qs2 <- file.path(home, "v01_results", "real", "blocks.qs2")
  md5 <- unname(tools::md5sum(qs2))
  writeLines(
    sub("%.1f (%.1f)", "%.2f (%.2f)", mini_formatters, fixed = TRUE),
    file.path(home, "v01_functions/formatters.R")
  )
  expect_identical(
    statuses(make_mini(home))[["2"]],
    "numbers missing: 30.66 (4.81)"
  )
  expect_identical(unname(tools::md5sum(qs2)), md5)
})

test_that("a .docx manuscript gives numbers found when a number is split across two runs, and numbers missing without it", {
  skip_if(!nzchar(Sys.which("zip")))
  home <- checklist_project()
  docx <- write_docx(file.path(tempdir(), "writeit_paper.docx"), docx_body())
  withr::defer(unlink(docx))
  out <- make_mini(home, manuscript = docx)
  expect_identical(
    statuses(out),
    c("1" = "numbers found", "2" = "numbers found", "3" = "to fill")
  )
  expect_identical(out$`Reported in`, c("Results", "Results; Table 1", ""))
  write_docx(docx, docx_body(sample = w_p("Of the people, most took part.")))
  expect_identical(
    statuses(make_mini(home, manuscript = docx))[["2"]],
    "numbers missing: 1,037 (68.7%)"
  )
})

test_that("a pretty-printed .docx, with each paragraph, run and text on its own line, gives numbers found with the heading", {
  skip_if(!nzchar(Sys.which("zip")))
  home <- checklist_project()
  # Each <w:p>, <w:pPr>, <w:r> and <w:t> on its own line. The count 1,037
  # is split across two runs on different lines.
  pretty_p <- function(runs, style = NULL) {
    return(paste(
      c(
        "<w:p>",
        if (!is.null(style)) {
          c(
            "  <w:pPr>",
            paste0("    <w:pStyle w:val=\"", style, "\"/>"),
            "  </w:pPr>"
          )
        },
        unlist(lapply(runs, function(r) {
          return(c(
            "  <w:r>",
            paste0("    <w:t xml:space=\"preserve\">", r, "</w:t>"),
            "  </w:r>"
          ))
        })),
        "</w:p>"
      ),
      collapse = "\n"
    ))
  }
  body <- paste(
    c(
      "",
      pretty_p("Results", "Heading1"),
      pretty_p(c(
        "The effect was (0.80, 95% CI 0.46 to 1.16, p &lt; 0.001) in all. ",
        "Of the people, 1,0",
        "37 (68.7%) took part. Maternal age 30.7 (4.8), ",
        "Body mass index 24.1 (3.2)."
      )),
      ""
    ),
    collapse = "\n"
  )
  docx <- write_docx(file.path(tempdir(), "writeit_pretty.docx"), body)
  withr::defer(unlink(docx))
  out <- make_mini(home, manuscript = docx)
  expect_identical(
    statuses(out),
    c("1" = "numbers found", "2" = "numbers found", "3" = "to fill")
  )
  expect_identical(out$`Reported in`, c("Results", "Results", ""))
})

# checklist_project() with two values files: v01_results/fake/blocks.qs2
# holds the values of checklist_project(), and v01_results/real/blocks.qs2
# holds other values.
two_values_project <- function(env = parent.frame()) {
  home <- checklist_project(env = env)
  results <- file.path(home, "v01_results")
  file.rename(file.path(results, "real"), file.path(results, "fake"))
  dir.create(file.path(results, "real"))
  write_stamped(
    list(
      "Effect" = data.frame(est = 0.5, lo = 0.2, hi = 0.9, p = 0.04),
      "Sample" = data.frame(n = 1, total = 2),
      "Table 1" = data.frame(
        variable = c("Maternal age", "Body mass index"),
        mean = c(20, 20),
        sd = c(1, 1)
      )
    ),
    file.path(results, "real", "blocks.qs2"),
    file.path(home, "v01_functions", "blocks.R")
  )
  return(home)
}

test_that("txt() reads the values file that `path` names", {
  home <- two_values_project()
  blocks_file <- file.path(home, "v01_functions", "blocks.R")
  expect_identical(
    txt(
      "Sample",
      path = file.path(home, "v01_results", "real", "blocks.qs2"),
      blocks_file = blocks_file
    ),
    "1 (50.0%)"
  )
  expect_identical(
    txt(
      "Sample",
      path = file.path(home, "v01_results", "fake", "blocks.qs2"),
      blocks_file = blocks_file
    ),
    "1,037 (68.7%)"
  )
})

test_that("make_checklists() reads the values file of blocks_values, and names it in the checklist", {
  home <- two_values_project()
  out <- make_mini(home)
  expect_identical(
    statuses(out),
    c(
      "1" = "numbers missing: (0.50, 95% CI 0.20 to 0.90, p = 0.040)",
      "2" = "numbers missing: 1 (50.0%)",
      "3" = "to fill"
    )
  )
  lines <- readLines(file.path(home, "manuscript/built/v01/checklist_mini.md"))
  expect_identical(lines[3], mini_head()[3])
  out <- make_mini(home, blocks_values = "v01_results/fake/blocks.qs2")
  expect_identical(
    statuses(out),
    c("1" = "numbers found", "2" = "numbers found", "3" = "to fill")
  )
  lines <- readLines(file.path(home, "manuscript/built/v01/checklist_mini.md"))
  expect_identical(
    lines[3],
    mini_head(values = "v01_results/fake/blocks.qs2")[3]
  )
})

test_that("make_checklists() checks its arguments", {
  home <- checklist_project()
  expect_error_full(
    make_checklists(
      blocks_file = "v01_functions/blocks.R",
      blocks_values = "v01_results/real/blocks.qs2",
      home = home
    ),
    "argument \"folder\" is missing, with no default"
  )
  for (bad in list(NA_character_, "", c("a", "b"), 1)) {
    expect_error_full(
      make_checklists(bad, home = home),
      "`folder` must be one string, the draft folder relative to `home`."
    )
  }
  for (bad in list(NA_character_, "", c(home, home), 1)) {
    expect_error_full(
      make_mini(bad),
      "`home` must be the path of one existing folder."
    )
  }
  for (bad in list(NA_character_, "", c("a.md", "b.md"), 1, list("a.md"))) {
    expect_error_full(
      make_mini(home, manuscript = bad),
      "`manuscript` must be NULL or one path of a .md or a .docx file."
    )
  }
  expect_error_full(
    make_mini(home, results_file = NA_character_),
    "`results_file` must be one string, a results file."
  )
  for (bad in list("Resources", NA_character_, c("flat", "flat"))) {
    expect_error_full(
      make_mini(home, layout = bad),
      "`layout` must be \"resources\" or \"flat\"."
    )
  }
  expect_error_full(
    make_mini(home, rendered = NA),
    "`rendered` must be TRUE or FALSE."
  )
  checklist <- file.path(home, "manuscript/built/v01/checklist_mini.md")
  writeLines("x", checklist)
  expect_error_full(
    make_mini(home, manuscript = checklist),
    paste0(
      "`manuscript` is ",
      checklist,
      ", a file checklist_*.md that writeit::make_checklists() writes. ",
      "Give the manuscript itself."
    )
  )
  expect_error_full(
    make_mini(home, manuscript = file.path(home, "paper.txt")),
    "`manuscript` must be a .md or a .docx file."
  )
  expect_error_full(
    make_mini(home, manuscript = file.path(home, "none.md")),
    paste0("There is no file ", file.path(home, "none.md"), ".")
  )
  # Without a draft .md other than checklist_*.md, the default stops.
  unlink(file.path(home, "manuscript/built/v01/paper.md"))
  expect_error_full(
    make_mini(home),
    paste0(
      "There is no .md file in ",
      file.path(home, "manuscript/built/v01"),
      " other than checklist_*.md. Build the manuscript there, or give it ",
      "as `manuscript`."
    )
  )
})

test_that("make_checklists() stops on a missing values file, a missing block, and a block whose items it cannot read", {
  home <- checklist_project()
  qs2 <- file.path(home, "v01_results", "real", "blocks.qs2")
  saved <- qs2::qs_read(qs2)
  write_blocks(
    saved[c("Effect", "Sample")],
    qs2,
    attr(saved, "writeit_blocks")
  )
  expect_error_full(
    make_mini(home),
    paste0(
      qs2,
      ": the names of the values are \"Effect\", \"Sample\", and the names ",
      "of the blocks of ",
      file.path(home, "v01_functions/blocks.R"),
      " are \"Effect\", \"Sample\", \"Table 1\". Make the values again with ",
      "writeit::make_blocks()."
    )
  )
  unlink(qs2)
  expect_error_full(
    make_mini(home),
    paste0("There is no ", qs2, ". Write it with writeit::make_blocks().")
  )
  qs2::qs_save(saved, qs2)
  writeLines(
    sub("c(\"mini:1\")", "tags", mini_blocks, fixed = TRUE),
    file.path(home, "v01_functions/blocks.R")
  )
  expect_error_full(
    make_mini(home),
    paste0(
      file.path(home, "v01_functions/blocks.R"),
      ":1: the element \"Effect\" of blocks has items that are not one ",
      "literal string \"<id>:<item>\", or c() of one or more of them."
    )
  )
})

test_that("make_checklists() stops on a blocks.R of another shape, also when no item asks for a result", {
  home <- checklist_project()
  write_lines(
    home,
    "guidelines/mini.yml",
    sub(
      "kind: result",
      "kind: prose",
      readLines(file.path(home, "guidelines/mini.yml"))
    )
  )
  expect_identical(unique(make_mini(home)$Status), "to fill")
  file <- file.path(home, "v01_functions/blocks.R")
  writeLines(c("k <- Sys.time()", mini_blocks), file)
  expect_error(
    make_mini(home),
    paste0(file, ":1: the top level of blocks.R holds `k <- Sys.time()`"),
    fixed = TRUE
  )
})

test_that("make_checklists() gives no number for a result item whose only block has a figure and no format, and reads one string in items", {
  home <- checklist_project()
  lines <- paste(mini_blocks, collapse = "\n")
  lines <- sub("c(\"mini:1\")", "\"mini:1\"", lines, fixed = TRUE)
  lines <- sub(
    "format = \"effect\"",
    "figure = writeit::figure(\"fig_1_a\", function(x) x)",
    lines,
    fixed = TRUE
  )
  writeLines(lines, file.path(home, "v01_functions/blocks.R"))
  expect_identical(
    statuses(make_mini(home)),
    c("1" = "no number", "2" = "numbers found", "3" = "to fill")
  )
})

# checklist_project() whose item 1 has a block with a figure, and item 2 a block with a
# table whose labels are "a" and "b". `md` is the draft.
labels_project <- function(md, env = parent.frame()) {
  home <- checklist_project(md = md, env = env)
  blocks <- file.path(home, "v01_functions/blocks.R")
  writeLines(
    c(
      "blocks <- list(",
      "  curve = writeit::block(",
      "    function(results) results$curve,",
      "    figure = writeit::figure(\"fig_1_a\", function(x) x),",
      "    items = \"mini:1\"",
      "  ),",
      "  groups = writeit::block(",
      "    function(results) results$groups,",
      "    format = \"groups\",",
      "    table = writeit::table_sheet(\"tab_s2_x\"),",
      "    items = \"mini:2\"",
      "  )",
      ")"
    ),
    blocks
  )
  write_lines(
    home,
    "v01_functions/formatters.R",
    c(
      "groups <- function(x) {",
      "  mean <- sprintf(\"%.1f (%.1f)\", x$mean, x$sd)",
      "  return(data.frame(Group = x$group, n = as.character(x$n), Mean = mean))",
      "}"
    )
  )
  write_stamped(
    list(
      curve = data.frame(x = 1),
      groups = data.frame(
        group = c("a", "b"),
        n = c(12, 13),
        mean = c(30.7, 24.1),
        sd = c(4.8, 3.2)
      )
    ),
    file.path(home, "v01_results", "real", "blocks.qs2"),
    blocks
  )
  return(home)
}

labels_md <- c(
  "# Abstract",
  "",
  "The mean was 30.7 (4.8) in a group.",
  "",
  "# Methods",
  "",
  "We made a and b groups of 12 or 13. Figure 1 and Supplementary Table 2 show them.",
  "",
  "# Results",
  "",
  "![Figure 1. The curve of",
  "a group.](../fig_1_a.png)",
  "",
  "# Supplement",
  "",
  "**Supplementary Table 2.** The groups.",
  "",
  "| Group | n | Mean |",
  "|---|---|---|",
  "| a | 12 | 30.7 (4.8) |",
  "| b | 13 | 24.1 (3.2) |"
)

test_that("Reported in names the section of the caption and of each result, and none for a short label", {
  out <- make_mini(labels_project(labels_md))
  expect_identical(out$`Reported in`, c("Results", "Abstract; Supplement", ""))
  expect_identical(
    out$Status,
    c("no number", "numbers found", "to fill")
  )
})

test_that("Reported in names the section of a caption that is far from its numbers, and of an image with a width", {
  md <- sub(
    "^!.*$",
    "<img src=\"../fig_1_a.png\" style=\"width:50.0%\"",
    labels_md
  )
  md <- sub("^a group.*$", "alt=\"Figure 1. The curve of a group\" />", md)
  caption <- grep("^[*]{2}Supp", md)
  md <- c(md[-caption], "", "# Legends", "", md[caption])
  out <- make_mini(labels_project(md))
  expect_identical(
    out$`Reported in`,
    c("Results", "Abstract; Supplement; Legends", "")
  )
})

test_that("Reported in names the section of a Nature-style caption, and none for a bare label", {
  md <- sub("^!.*$", "**Fig. 1 | The curve of", labels_md)
  md <- sub("^a group.*$", "a group.**", md)
  md <- c(md, "", "# Notes", "", "Supplementary Table 2.")
  out <- make_mini(labels_project(md))
  expect_identical(out$`Reported in`, c("Results", "Abstract; Supplement", ""))
})

test_that("declared_key() gives the number of a figure, a table and an external item, and none for nonum_", {
  expect_identical(
    declared_key(quote(writeit::figure(fn = f, name = "fig_12_a")), figure),
    "fig_12"
  )
  expect_identical(
    declared_key(quote(writeit::table_sheet("tab_ed3_x")), table_sheet),
    "tab_ed3"
  )
  expect_identical(
    declared_key(
      quote(writeit::external("fig_s1_flow", "By hand.", file = "flow.png")),
      figure
    ),
    "fig_s1"
  )
  # The blocks file MAY hold c() of one string.
  expect_identical(
    declared_key(quote(writeit::table_sheet(c("tab_1_x"))), table_sheet),
    "tab_1"
  )
  expect_null(declared_key(quote(writeit::figure("nonum_a", f)), figure))
  expect_null(declared_key(NULL, figure))
})

test_that("the NAMESPACE file exports make_checklists", {
  ns <- readLines(system.file("NAMESPACE", package = "writeit"))
  expect_true("export(make_checklists)" %in% ns)
})

test_that("tagged_strings() stops on a blocks file that does not parse or that holds a plain block, and skips a block without a wanted item", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, "v01_functions"))
  file <- file.path(home, "v01_functions", "blocks.R")
  items <- data.frame(id = "s", item = "1", kind = "result")
  src <- checklist_sources(
    "v01_functions/blocks.R",
    "v01_results/real/blocks.qs2",
    NULL,
    "v01_results/real/results.qs2",
    FALSE
  )
  writeLines("blocks <- list(", file)
  expect_error_full(
    tagged_strings(home, items, src),
    paste0(
      file,
      ":2: R cannot parse this file: 2:0: unexpected end of input."
    )
  )
  writeLines(
    c(
      "blocks <- list(",
      "  \"A\" = function(results) 1,",
      "  \"B\" = writeit::block(function(results) data.frame(p = 0.5), format = \"p\", items = c(\"t:9\"))",
      ")"
    ),
    file
  )
  expect_error_full(
    tagged_strings(home, items, src),
    paste0(
      file,
      ":1: the element \"A\" of blocks is not a call ",
      "writeit::block(fn, format, items)."
    )
  )
  writeLines(readLines(file)[-2], file)
  expect_identical(tagged_strings(home, items, src), list())
})

# A reference.docx `file`: the default of Pandoc, with one more style whose
# name is `marker`. Needs Pandoc and the program zip.
write_reference_docx <- function(file, marker) {
  dir <- tempfile("writeitref")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  default <- file.path(dir, "default.docx")
  system2(
    rmarkdown::pandoc_exec(),
    c("-o", shQuote(default), "--print-default-data-file", "reference.docx")
  )
  utils::unzip(default, exdir = file.path(dir, "x"))
  styles <- file.path(dir, "x", "word", "styles.xml")
  xml <- paste(readLines(styles, warn = FALSE), collapse = "\n")
  xml <- sub(
    "</w:styles>",
    paste0(
      "<w:style w:type=\"paragraph\" w:customStyle=\"1\" w:styleId=\"wimark\">",
      "<w:name w:val=\"",
      marker,
      "\"/></w:style></w:styles>"
    ),
    xml,
    fixed = TRUE
  )
  writeLines(xml, styles)
  withr::with_dir(file.path(dir, "x"), {
    utils::zip(
      file,
      list.files(".", recursive = TRUE, all.files = TRUE),
      flags = "-q"
    )
  })
  return(invisible(file))
}

test_that("with layout resources, make_checklists() reads resources/*.md, writes the .md there and a .docx with the styles of resources/reference.docx at the top", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  skip_if_not(nzchar(Sys.which("zip")), "zip is not installed")
  home <- checklist_project()
  built <- file.path(home, "manuscript", "built", "v01")
  res <- file.path(built, "resources")
  dir.create(res)
  file.rename(file.path(built, "paper.md"), file.path(res, "paper.md"))
  # resources/paper.md counts only with its source resources/paper.qmd.
  write_lines(home, "manuscript/built/v01/resources/paper.qmd", "A paper.")
  write_reference_docx(
    file.path(res, "reference.docx"),
    "writeit reference marker"
  )
  before <- list.files(home, recursive = TRUE, all.files = TRUE)
  out <- make_mini(home, layout = "resources", rendered = TRUE)
  expect_identical(
    statuses(out),
    c(`1` = "numbers found", `2` = "numbers found", `3` = "to fill")
  )
  after <- list.files(home, recursive = TRUE, all.files = TRUE)
  expect_identical(
    sort(setdiff(after, before), method = "radix"),
    c(
      "manuscript/built/v01/checklist_mini.docx",
      "manuscript/built/v01/resources/checklist_mini.md"
    )
  )
  md <- readLines(file.path(res, "checklist_mini.md"))
  expect_identical(
    md,
    c(mini_head("manuscript/built/v01/resources/paper.md"), mini_rows)
  )
  docx <- file.path(built, "checklist_mini.docx")
  xml <- paste(
    readLines(unz(docx, "word/document.xml"), warn = FALSE),
    collapse = ""
  )
  expect_true(grepl("Report the numbers of participants", xml, fixed = TRUE))
  styles <- paste(
    readLines(unz(docx, "word/styles.xml"), warn = FALSE),
    collapse = ""
  )
  expect_true(grepl("writeit reference marker", styles, fixed = TRUE))
})

test_that("with layout flat, make_checklists() ignores resources/: it reads the top-level .md and writes the top-level checklist_*.md and no .docx", {
  home <- checklist_project()
  built <- file.path(home, "manuscript", "built", "v01")
  # resources/paper.md prints no number, so a read of it gives numbers
  # missing.
  write_lines(home, "manuscript/built/v01/resources/paper.md", "# Nothing")
  before <- list.files(home, recursive = TRUE, all.files = TRUE)
  out <- make_mini(home)
  expect_identical(
    statuses(out),
    c(`1` = "numbers found", `2` = "numbers found", `3` = "to fill")
  )
  after <- list.files(home, recursive = TRUE, all.files = TRUE)
  expect_identical(
    setdiff(after, before),
    "manuscript/built/v01/checklist_mini.md"
  )
  expect_identical(
    readLines(file.path(built, "checklist_mini.md"))[3],
    mini_head()[3]
  )
})

# Writes guidelines/mini.yml of checklist_project() in `home`, with the line
# `extra` in the entry of the prose item 3.
write_mini_reported <- function(home, extra) {
  file <- file.path(home, "guidelines", "mini.yml")
  lines <- readLines(file)
  writeLines(c(lines, paste0("    ", extra)), file)
  return(invisible(home))
}

test_that("make_checklists() prints reported_in of a prose item in Reported in, with the status reported", {
  home <- checklist_project()
  write_mini_reported(
    home,
    "reported_in: \"Discussion, Limitations; Figure S1\""
  )
  out <- make_mini(home)
  expect_identical(
    out$`Reported in`,
    c("Results", "Results; Table 1", "Discussion, Limitations; Figure S1")
  )
  expect_identical(
    statuses(out),
    c(`1` = "numbers found", `2` = "numbers found", `3` = "reported")
  )
  expect_identical(
    readLines(file.path(home, "manuscript/built/v01/checklist_mini.md"))[9],
    paste(
      "| Discussion | 3 | Discuss limitations |",
      "Discussion, Limitations; Figure S1 | reported |"
    )
  )
})

test_that("make_checklists() stops on an entry with reported_in when keys does not name it", {
  home <- checklist_project()
  write_mini_reported(home, "reported_in: \"Discussion\"")
  expect_error_full(
    make_mini(home, keys = "not_applicable"),
    paste0(
      "guidelines/mini.yml: item 3 has the key reported_in, and `keys` ",
      "does not name it. Add \"reported_in\" to `keys`, or remove the key."
    )
  )
})

test_that("with layout resources, make_checklists() reads only <stem>.md with a <stem>.qmd, so a heading of a note is never in Reported in", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- resources_checklist_project()
  out <- make_mini(home, layout = "resources", rendered = TRUE)
  expect_identical(
    out$`Reported in`,
    c("Results", "Results; Table 1", "")
  )
  md <- readLines(
    file.path(home, "manuscript/built/v01/resources/checklist_mini.md")
  )
  expect_false(any(grepl("Note to the author", md, fixed = TRUE)))
  expect_identical(
    md[3],
    mini_head("manuscript/built/v01/resources/paper.md")[3]
  )
})

test_that("with layout resources, and resources/ that holds notes only, make_checklists() stops and names render_built()", {
  home <- resources_checklist_project()
  unlink(file.path(home, "manuscript/built/v01/resources/paper.qmd"))
  expect_error_full(
    make_mini(home, layout = "resources", rendered = TRUE),
    paste0(
      "There is no rendered .md file in ",
      file.path(home, "manuscript/built/v01/resources"),
      ", a file <stem>.md with a file <stem>.qmd, other than ",
      "checklist_*.md. Render the manuscript with writeit::render_built(), ",
      "or give it as `manuscript`."
    )
  )
})

test_that("has_qmd() finds the .qmd file beside the .md file in each spelling of the folder, with dirname() as on Windows", {
  folders <- c(
    "C:\\Users\\RUNNER~1\\AppData\\file1/resources",
    "C:/Users/a/resources",
    "\\\\server\\share/resources",
    "~/p/resources",
    "p//resources/"
  )
  for (fn in list(has_qmd, as_on_windows(has_qmd))) {
    for (folder in folders) {
      md <- paste0(folder, c("/a.md", "/notes.md"))
      files <- c(md, paste0(folder, "/a.QMD"))
      expect_identical(fn(md, files), c(TRUE, FALSE), info = folder)
    }
  }
})

test_that("make_checklists() finds the rendered .md file in a home folder that starts with ~, and in a draft folder that ends with a slash", {
  home <- withr::local_tempdir()
  resources <- file.path(home, "p", "draft", "resources")
  dir.create(resources, recursive = TRUE)
  file.create(file.path(resources, c("a.md", "a.qmd", "notes.md")))
  found <- function(home, built) {
    return(checklist_manuscript_files(home, built, NULL, rendered = TRUE))
  }
  expect_identical(
    basename(found(file.path(home, "p"), "draft/resources/")),
    "a.md"
  )
  # On Windows, R reads its home folder once, when it starts.
  skip_on_os("windows")
  withr::local_envvar(HOME = home)
  expect_identical(found("~/p", "draft/resources"), "~/p/draft/resources/a.md")
})

test_that("a folder a.qmd does not make a.md a rendered file", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, "resources", "a.qmd"), recursive = TRUE)
  file.create(file.path(home, "resources", c("a.md", "b.md", "b.qmd")))
  found <- checklist_manuscript_files(home, "resources", NULL, rendered = TRUE)
  expect_identical(basename(found), "b.md")
})

test_that("string_found() finds a number only as a whole number of the text", {
  found <- function(x, text) return(string_found(x, norm_text(text)))
  passes <- list(
    c("5%", "at 5% and"),
    c("1.23", "It was 1.23."),
    c("1.23", "(1.23, 4)"),
    c("9%", "5\u20139%"),
    c("68.7", "68.7%"),
    c("1,037", "n = 1,037, of"),
    c("\u22121.2", "was \u22121.2 points"),
    c("a (b)", "the a (b) c"),
    c("Week 1", "Week 1 is"),
    c("p < 0.001", "p \\< 0.001"),
    c("2.5", "pre-2.5")
  )
  for (x in passes) {
    expect_true(found(x[1], x[2]), info = paste(x, collapse = " in "))
  }
  fails <- list(
    c("5%", "95%"),
    c("1.23", "11.23"),
    c("1.23", "1.234"),
    c("037", "1,037"),
    c("4.6", "R 4.6.2"),
    c("6.2", "R 4.6.2"),
    c("1,037", "1,037,000"),
    c("1.23", "was \u22121.23"),
    c("1.23", "(-1.23)"),
    c("\u22121.2", "0\u22121.2"),
    c("Week 1", "Week 12")
  )
  for (x in fails) {
    expect_false(found(x[1], x[2]), info = paste(x, collapse = " in "))
  }
  expect_false(string_found(NA_character_, "NA"))
})

test_that("string_found() does not take a decimal point or a thousands space for the start or the end of a number", {
  found <- function(x, text) return(string_found(x, norm_text(text)))
  expect_false(found("1234", "was .1234 of"))
  expect_false(found("123.4", "was 1 123.4 g"))
  expect_false(found("123.4", "was 1\u2009123.4 g"))
  expect_false(found("123.4", "was 1\u202f123.4 g"))
  expect_false(found("123.4", "was 12 345 123.4 g"))
  expect_false(found("12", "was 12 345 g"))
  # The space is no thousands separator here.
  expect_true(found("123.4", "in 2019 123.4 g"))
  expect_true(found("23.4", "in 1 23.4 g"))
  expect_true(found("0.12", "p = 0.12 345 persons"))
  expect_true(found("1 123.4", "was 1 123.4 g"))
})

test_that("string_found() takes a dash after a digit, a percent sign or a closing bracket for a range and no sign", {
  found <- function(x, text) return(string_found(x, norm_text(text)))
  expect_false(found("-12.5%", "from 5%-12.5% of"))
  expect_false(found("\u221212.5%", "from 5%\u221212.5% of"))
  expect_false(found("-12.5", "from (5)-12.5 of"))
  expect_false(found("-12.5", "from [5]-12.5 of"))
  expect_false(found("-12.5", "from 5-12.5 of"))
  expect_true(found("12.5%", "from 5%-12.5% of"))
  expect_true(found("12.5", "from (5)-12.5 of"))
  expect_true(found("-12.5%", "from 5% to -12.5% of"))
  expect_true(found("-12.5%", "a change (-12.5%)"))
})

# The visible text of a table --------------------------------------------------------

# The formatted strings with markup of word_table(), and as Pandoc writes them into an .md.
marked_cells <- c(
  "A|B, p = 0.03" = "A\\|B, p = 0.03",
  "93^a^, p = 0.04" = "93<sup>a</sup>, p = 0.04",
  "H~2~O, p = 0.05" = "H<sub>2</sub>O, p = 0.05",
  "**14.2*** (3.1)" = "**14.2\\*** (3.1)"
)

test_that("string_found() compares the visible text of a cell with that of the rendered Markdown", {
  shown <- c(
    "A|B" = "A\\|B",
    "93^a^" = "93<sup>a</sup>",
    "H~2~O" = "H<sub>2</sub>O",
    marked_cells
  )
  for (x in names(shown)) {
    line <- paste0("| x | ", shown[[x]], " | y |")
    expect_true(string_found(x, norm_text(line)), info = x)
    expect_false(string_found(x, norm_text("| x | 93 | HO | AB |")), info = x)
  }
  # A part of a cell can be bold in the text only.
  expect_true(string_found("14.2 (3.1)", norm_text("| **14.2** (3.1) |")))
  # In a cell, a tag is text.
  expect_true(string_found("x<b> 3", norm_text("| x\\<b\\> 3 |")))
  expect_false(string_found("x<b> 3", norm_text("| x 3 |")))
  # Pandoc before 3.9.0.2 writes the text "&amp;" without a backslash.
  codes <- c(
    "<i>x</i> &amp; a\\b" = "\\<i\\>x\\</i\\> &amp; a\\b",
    "&lt; 5 &gt;" = "&lt; 5 &gt;",
    "p &amp;lt; 1" = "p &amp;lt; 1"
  )
  for (x in names(codes)) {
    old <- norm_text(paste("|", codes[[x]], "|"))
    escaped <- gsub("&", "\\&", codes[[x]], fixed = TRUE)
    new <- norm_text(paste("|", escaped, "|"))
    expect_true(string_found(x, old), info = x)
    expect_true(string_found(x, new), info = x)
  }
  # "&nbsp;" stays text. As a space at an end, it would leave a part of a word.
  expect_false(string_found("&nbsp;positive", norm_text("nonpositive")))
  expect_false(string_found("positive&nbsp;", norm_text("positively")))
  expect_false(string_found("&nbsp;5&nbsp;", norm_text("| 5 |")))
  ends <- c("", "&lt;", "&gt;", "&amp;", "&nbsp;", "&amp;nbsp;", "&amp;lt;")
  decoded <- decode_signs(paste0(rep(ends, each = 7), "x", ends))
  expect_identical(squeeze_space(decoded), decoded)
  expect_true(all(nzchar(decode_signs(ends[-1]))))
  # A number stays whole, and a sign does not match a code.
  expect_false(string_found("5 &lt; 6", norm_text("| 95 &lt; 6 |")))
  expect_false(string_found("a & b", norm_text("| a \\&amp; b |")))
  expect_false(string_found("&nbsp;", norm_text("| x |")))
  # Pandoc writes a lone "^" or "~" beside a tag as it is.
  expect_true(string_found("^^x^^", norm_text("| ^<sup>x</sup>^ |")))
  expect_false(string_found("^^x^^", norm_text("| x |")))
  # A sign without a partner stays.
  expect_identical(norm_text("14.2* (8.5*) | 3 * 4"), "14.2* (8.5*) | 3 * 4")
})

test_that("make_checklists() finds each of the cells A|B, 93^a^, H~2~O and *A in the rendered Markdown, and names it when it is absent", {
  home <- checklist_project()
  status <- function(cell, shown) {
    write_lines(
      home,
      "v01_functions/formatters.R",
      paste0("cells <- function(x) return(data.frame(A = \"", cell, "\"))")
    )
    table <- c("| A   |", "|:----|", paste("|", shown, "|"))
    lines <- c("# Results", "", "1,037 (68.7%)", "", table)
    write_lines(home, file.path(mini_draft, "paper.md"), lines)
    return(statuses(make_mini(home))[["2"]])
  }
  # Each cell, and what Pandoc writes for it into the .md.
  cells <- c(
    "A|B" = "A\\|B",
    "93^a^" = "93<sup>a</sup>",
    "H~2~O" = "H<sub>2</sub>O",
    "*A" = "\\*A"
  )
  for (cell in names(cells)) {
    expect_identical(status(cell, cells[[cell]]), "numbers found", info = cell)
    expect_identical(
      status(cell, "A B, 93, HO"),
      paste("numbers missing:", cell),
      info = cell
    )
  }
})

test_that("the Word file shows each heading in Reported in as the text has it, and the marks of the key reported_in", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- resources_checklist_project()
  effect <- "The effect was (0.80, 95% CI 0.46 to 1.16, p \\< 0.001)."
  sample <- "Of the people, 1,037 (68.7%) took part."
  table <- c(
    "| Maternal age | 30.7 (4.8) |",
    "|---|---|",
    "| Body mass index | 24.1 (3.2) |"
  )
  write_lines(
    home,
    file.path(mini_draft, "resources/paper.md"),
    c(
      "# **Rates; counts**",
      "",
      effect,
      "",
      "# \\*Rate",
      "",
      effect,
      "",
      "# Mean\\*",
      "",
      effect,
      sample,
      "",
      table
    )
  )
  file <- file.path(home, "guidelines/mini.yml")
  write(c("    reported_in: \"**Ages; years** and 3*\""), file, append = TRUE)
  out <- make_mini(home, layout = "resources", rendered = TRUE)
  expect_identical(
    out$`Reported in`,
    c("Rates; counts; *Rate; Mean*", "Mean*", "**Ages; years** and 3*")
  )
  expect_identical(
    names(out),
    c("Guideline", "Section", "Item", "Recommendation", "Reported in", "Status")
  )
  got <- docx_document(file.path(home, mini_draft, "checklist_mini.docx"))
  cells <- word_cells(xml2::xml_find_first(got, "//w:tbl"))
  expect_identical(
    vapply(cells, function(row) return(row[4]), ""),
    c(
      "Reported in",
      "Rates; counts; *Rate; Mean*",
      "Mean*",
      "Ages; years and 3*"
    )
  )
  # The marks of the key are bold there.
  bold <- xml2::xml_text(xml2::xml_find_all(
    got,
    "//w:tr[4]/w:tc[4]//w:r[w:rPr/w:b]"
  ))
  expect_identical(bold, "Ages; years")
})

test_that("literal_cell() gives a cell that shows its text", {
  texts <- c("*a", "**a; b**", "a^b^ ~c~", "x<br>y", "a\\*b", "plain")
  expect_identical(
    vapply(literal_cell(texts), cell_plain, character(1), USE.NAMES = FALSE),
    texts
  )
})

test_that("norm_text() removes the stars of each cell of a table by itself", {
  expect_identical(
    norm_text("| 14.2* | *b* | **c** d* |"),
    "| 14.2* | b | c d* |"
  )
  expect_identical(norm_text("a *b*\nc* *d"), "a b c* *d")
  expect_identical(norm_text("| x*y | z*w |"), "| x*y | z*w |")
  # "<" and ">" of a tag count beside a star.
  expect_identical(norm_text("x<sup>c</sup>*'*"), "xc'")
})

test_that("make_checklists() finds A|B, 93^a^ and H~2~O of a table by word_table(), and gives no string for an NA cell", {
  home <- checklist_project()
  write_lines(
    home,
    "v01_functions/formatters.R",
    c(
      "cells <- function(x) {",
      "  return(data.frame(",
      "    variable = c(\"A|B\", \"H~2~O\"),",
      "    value = c(\"93^a^\", NA)",
      "  ))",
      "}"
    )
  )
  table <- data.frame(variable = c("A|B", "H~2~O"), value = c("93^a^", NA))
  md <- file.path(home, "in.md")
  writeLines(c("# Results", "", "1,037 (68.7%)", "", word_table(table)), md)
  skip_if_not(has_pandoc(), "Pandoc is not there")
  out <- file.path(home, mini_draft, "paper.md")
  rmarkdown::pandoc_convert(md, to = "gfm", from = "markdown", output = out)
  expect_true(any(grepl("<sup>a</sup>", readLines(out), fixed = TRUE)))
  expect_identical(statuses(make_mini(home))[["2"]], "numbers found")
  writeLines(sub("93", "94", readLines(out), fixed = TRUE), out)
  expect_identical(statuses(make_mini(home))[["2"]], "numbers missing: 93^a^")
})

test_that("a checklist .docx has the table of word_table() on the left, with a new line for <br>, on both ways to Pandoc", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- resources_checklist_project()
  change_file(
    home,
    "guidelines/mini.yml",
    "Discuss limitations",
    "Discuss<br>limitations | all"
  )
  change_file(
    home,
    "guidelines/mini.yml",
    "    section: Discussion",
    "    section: \"7\""
  )
  reference <- file.path(home, mini_draft, "resources/reference.docx")
  write_reference(
    reference,
    "<w:sectPr><w:pgSz w:w=\"12240\" w:h=\"15840\"/></w:sectPr>"
  )
  check <- function() {
    make_mini(home, layout = "resources", rendered = TRUE)
    got <- docx_document(file.path(home, mini_draft, "checklist_mini.docx"))
    table <- xml2::xml_find_first(got, "//w:tbl")
    expect_identical(
      word_attr(table, "w:tblPr/w:tblDescription"),
      "writeit::word_table"
    )
    expect_identical(sum(grid_widths(table)), 9360L)
    expect_identical(word_attr(got, "//w:sectPr/w:pgSz", "w"), "12240")
    # The reference document gives no margins.
    expect_identical(word_attr(got, "//w:sectPr/w:pgMar", "left"), "1440")
    expect_identical(unique(word_attr(table, ".//w:jc")), "left")
    expect_identical(
      word_cells(table)[[1]],
      c("Section", "Item", "Recommendation", "Reported in", "Status")
    )
    lines <- xml2::xml_find_all(table, "w:tr[4]/w:tc[3]/w:p")
    expect_identical(xml2::xml_text(lines), c("Discuss", "limitations | all"))
    md <- readLines(file.path(home, mini_draft, "resources/checklist_mini.md"))
    expect_true(
      "| 7 | 3 | Discuss<br>limitations \\| all |  | to fill |" %in% md
    )
    return(invisible(NULL))
  }
  check()
  skip_if_not(nzchar(Sys.which("quarto")), "quarto is not on the PATH")
  local_mocked_bindings(
    pandoc_available = function(...) return(FALSE),
    .package = "rmarkdown"
  )
  check()
})

test_that("the Word file of a checklist names no file and no folder, and the .md names its sources", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- resources_checklist_project()
  resources <- file.path(mini_draft, "resources")
  sample <- "Of the people, 1,037 (68.7%) took part."
  table <- c("| Maternal age | 30.7 (4.8) |", "|---|---|", "| Body mass index | 24.1 (3.2) |")
  effect <- "The effect was (0.80, 95% CI 0.46 to 1.16, p \\< 0.001)."
  write_lines(home, file.path(resources, "manuscript.qmd"), "x")
  write_lines(
    home,
    file.path(resources, "manuscript.md"),
    c(effect, "", "# Methods", "", effect, "", sample, "", table)
  )
  unlink(file.path(home, resources, c("paper.qmd", "paper.md")))
  # This name sorts before that of the manuscript.
  for (stem in c("appendix", "supplement")) {
    write_lines(home, file.path(resources, paste0(stem, ".qmd")), "x")
    write_lines(
      home,
      file.path(resources, paste0(stem, ".md")),
      c(effect, "", "# Methods", "", effect)
    )
  }
  out <- make_mini(home, layout = "resources", rendered = TRUE)
  docx <- docx_document(file.path(home, mini_draft, "checklist_mini.docx"))
  cells <- word_cells(xml2::xml_find_first(docx, "//w:tbl"))
  expect_identical(
    cells[[2]][4],
    paste0(
      "appendix; appendix: Methods; manuscript; Methods; ",
      "supplement; supplement: Methods"
    )
  )
  above <- xml2::xml_find_all(docx, "//w:body/w:p[following-sibling::w:tbl]")
  expect_identical(
    vapply(above, node_text, character(1)),
    paste(
      "numbers found means that each formatted string of the blocks of the item occurs",
      "in the manuscript text. A reader confirms each item."
    )
  )
  text <- xml2::xml_text(docx)
  expect_false(grepl("[.](md|qmd|R|qs2|yml|docx)\\b|manuscript/|guidelines/", text, perl = TRUE))
  # The table for the project does not change.
  expect_match(out$`Reported in`[1], "manuscript.md", fixed = TRUE)
  md <- readLines(file.path(home, resources, "checklist_mini.md"))
  expect_true(any(grepl(
    paste0(
      "Checklist: guidelines/mini.yml. Manuscript: ",
      resources,
      "/appendix.md, ",
      resources,
      "/manuscript.md, "
    ),
    md,
    fixed = TRUE
  )))
})

test_that("the fixtures of STROBE and AGReMA have each <br> as a new line in Word, on both ways to Pandoc", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- resources_checklist_project()
  unlink(file.path(home, "guidelines/mini.yml"))
  names <- c("strobe", "agrema")
  file.copy(
    test_path("fixtures/guidelines", paste0(names, ".yml")),
    file.path(home, "guidelines")
  )
  check <- function(way) {
    out <- make_mini(home, layout = "resources", rendered = TRUE)
    for (name in names) {
      docx <- file.path(home, mini_draft, paste0("checklist_", name, ".docx"))
      rows <- xml2::xml_find_all(docx_document(docx), "//w:tbl/w:tr")[-1]
      lines <- lapply(rows, function(row) {
        text <- xml2::xml_text(xml2::xml_find_all(row, "w:tc[3]/w:p"))
        return(squeeze_space(text))
      })
      wanted <- strsplit(out$Recommendation[out$Guideline == name], "<br>", fixed = TRUE)
      expect_identical(lines, lapply(wanted, squeeze_space), info = paste(way, name))
    }
    return(sum(lengths(wanted) > 1))
  }
  # AGReMA has items of more than one line, and STROBE has none.
  expect_gt(check("rmarkdown"), 0)
  skip_if_not(nzchar(Sys.which("quarto")), "quarto is not on the PATH")
  local_mocked_bindings(
    pandoc_available = function(...) return(FALSE),
    .package = "rmarkdown"
  )
  check("quarto")
})

test_that("a file whose name ends in _si is the supplement in the Word file of a checklist", {
  places <- function(...) {
    files <- c(...)
    sections <- data.frame(
      file = rep(files, each = 2),
      heading = as.vector(rbind(files, "Methods"))
    )
    return(section_places(sections, files))
  }
  main <- c("manuscript", "Methods")
  supplement <- c("supplement", "supplement: Methods")
  expect_identical(places("manuscript.md", "manuscript_si.md"), c(main, supplement))
  expect_identical(places("paper.docx", "paper_si.docx"), c(main, supplement))
  expect_identical(places("manuscript.md", "supplement.md"), c(main, supplement))
  # Each other name stays.
  for (stem in c("cover_letter", "pepsi", "manuscript_si2")) {
    expect_identical(
      places("manuscript.md", paste0(stem, ".md")),
      c(main, stem, paste0(stem, ": Methods"))
    )
  }
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- resources_checklist_project()
  resources <- file.path(mini_draft, "resources")
  unlink(file.path(home, resources, c("paper.qmd", "paper.md")))
  for (stem in c("manuscript", "manuscript_si")) {
    write_lines(home, file.path(resources, paste0(stem, ".qmd")), "x")
    write_lines(
      home,
      file.path(resources, paste0(stem, ".md")),
      c("# Methods", "", "The effect was (0.80, 95% CI 0.46 to 1.16, p \\< 0.001).")
    )
  }
  make_mini(home, layout = "resources", rendered = TRUE)
  docx <- docx_document(file.path(home, mini_draft, "checklist_mini.docx"))
  cells <- word_cells(xml2::xml_find_first(docx, "//w:tbl"))
  expect_identical(cells[[2]][4], "Methods; supplement: Methods")
})

test_that("make_checklists() stops on the name of a file of the draft in reported_in and in not_applicable, and writes no file", {
  home <- resources_checklist_project()
  resources <- file.path(mini_draft, "resources")
  for (stem in c("supplement", "cover letter", "a.b")) {
    write_lines(home, file.path(resources, paste0(stem, ".qmd")), "x")
    write_lines(home, file.path(resources, paste0(stem, ".md")), "# Methods")
  }
  write_lines(home, file.path(mini_draft, "letter.docx"), "x")
  # Each text, with the name that the message gives.
  stops <- c(
    "supplement.docx: Methods" = "supplement.docx",
    "supplement.md: Methods" = "supplement.md",
    "supplement.qmd: Methods" = "supplement.qmd",
    "SUPPLEMENT.DOCX" = "SUPPLEMENT.DOCX",
    "letter.docx, in full" = "letter.docx",
    "paper.md" = "paper.md",
    "checklist_mini.docx" = "checklist_mini.docx",
    "See supplement.docx." = "supplement.docx",
    "resources/supplement.docx" = "supplement.docx",
    "C:\\resources\\supplement.docx" = "supplement.docx",
    "Jane's/supplement.docx" = "supplement.docx",
    "my folder/supplement.docx" = "supplement.docx",
    "Methods<br>resources/supplement.docx" = "supplement.docx",
    "\"supplement.docx\"" = "supplement.docx",
    "https://example.org/supplement.docx" = "supplement.docx",
    "**supplement**.docx" = "supplement.docx",
    "See cover  letter.docx" = "cover letter.docx",
    "a.b.docx" = "a.b.docx"
  )
  passes <- c(
    "supplement: Methods",
    "protocol.docx, version 1.2",
    "my_supplement.docx",
    "my-supplement.docx",
    "supplement.docx.zip",
    "supplement.docxx",
    "axb.docx",
    "Methods, Setting"
  )
  file <- file.path(home, "guidelines/mini.yml")
  before <- readLines(file)
  items <- function(key, text) {
    writeLines(c(before, paste0("    ", key, ": '", gsub("'", "''", text), "'")), file)
    return(checklist_items(home, "guidelines", c("not_applicable", "reported_in")))
  }
  files <- file.path(home, resources, "paper.md")
  documents <- draft_documents(home, mini_draft, files, "mini")
  for (key in c("reported_in", "not_applicable")) {
    for (text in names(stops)) {
      expect_error(
        stop_on_typed_file(items(key, text), documents),
        paste0(
          "guidelines/mini.yml: item 3 has the file name \"",
          stops[[text]],
          "\" in ",
          key,
          ". A journal gets this text, so write the plain name, such as \""
        ),
        fixed = TRUE,
        info = paste(key, text)
      )
    }
    for (text in passes) {
      got <- or_message(stop_on_typed_file(items(key, text), documents))
      expect_null(got, info = paste(key, text))
    }
    items(key, "supplement.docx: Methods")
    there <- list.files(home, recursive = TRUE)
    expect_error(
      make_mini(home, layout = "resources", rendered = TRUE),
      "write the plain name, such as \"supplement: Methods\".",
      fixed = TRUE,
      info = key
    )
    expect_identical(list.files(home, recursive = TRUE), there, info = key)
  }
})

test_that("a typed text without a file of the draft goes into the Word checklist as it is", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- resources_checklist_project()
  text <- "supplement: Methods; protocol.docx, version 1.2"
  write(paste0("    reported_in: '", text, "'"), file.path(home, "guidelines/mini.yml"), append = TRUE)
  out <- make_mini(home, layout = "resources", rendered = TRUE)
  expect_identical(out$`Reported in`[3], text)
  docx <- docx_document(file.path(home, mini_draft, "checklist_mini.docx"))
  expect_identical(word_cells(xml2::xml_find_first(docx, "//w:tbl"))[[4]][4], text)
})
