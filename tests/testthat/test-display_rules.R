# The rule display_numbering. The cases of the tests of pbn 2026.12.20
# (test-rules_2026_11_27.R, test-rules_display_ed.R and the resources/
# tests of test-rules_2026_12_02.R) keep their inputs and call the rule with
# the parity values of pbn. `rendered` is FALSE for a case of a rule set
# before the layout resources/ and TRUE for a case after it. The details
# are the raw details of the rule function, without the fix that the runner
# adds.

# A project folder with the run script v01_run.R and the empty draft folder
# manuscript/built/v01/ of the layout of pbn.
display_project <- function(env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  write_lines(home, "v01_run.R", "x <- 1")
  dir.create(file.path(home, "manuscript", "built", "v01"), recursive = TRUE)
  return(home)
}

real_out <- "v01_results/real/output"

# The parity values of pbn, as the parameters of the rule.
pbn_display <- list(
  versions = "v*_run.R",
  version_pattern = "^(v[0-9]{2})_run\\.R$",
  outputs = c(
    "{version}_results/*/output",
    "{version}_results/*/output_fake_data"
  ),
  match_order = c(
    "{version}_results/real/output",
    "{version}_results/*/output_fake_data*"
  ),
  manual = "manuscript/manual",
  manual_pattern = "^v([0-9]{2})_[A-Z]{2,4}[0-9]?(_si)?\\.docx$",
  si_pattern = "_si\\.docx$",
  built_md = "^manuscript/built/v([0-9]{2})/(resources/)?[^/]+\\.md$"
)

# The findings of display_numbering in `home` with the parity values, with
# the row names 1, 2, ...
display_rows <- function(home, rendered = FALSE) {
  out <- do.call(
    rule_display_numbering,
    c(
      list(home, checkit::default_scope(home)),
      pbn_display,
      list(rendered = rendered)
    )
  )
  rownames(out) <- NULL
  return(out)
}

# The FAIL rows of display_numbering with the details `details`, each with
# the path before its first ": ".
fail_rows <- function(details) {
  return(data.frame(
    rule = rep("display_numbering", length(details)),
    status = rep("FAIL", length(details)),
    path = sub(": .*$", "", details),
    detail = details
  ))
}

# The PASS row of a project without a manuscript.
pass_names <- data.frame(
  rule = "display_numbering",
  status = "PASS",
  path = "",
  detail = paste(
    "every output name has a number or is a nonum_ file that is no workbook,",
    "every sheet name has a number, and there is no manuscript to match"
  )
)

# The SKIP row of a project without outputs and a manuscript.
skip_nothing <- data.frame(
  rule = "display_numbering",
  status = "SKIP",
  path = "",
  detail = "there is no output file and no manuscript file, so nothing to check"
)

# The PASS row of a project whose manuscript matches the output folder
# `folder`.
pass_match <- function(folder = paste0(real_out, "/")) {
  return(data.frame(
    rule = "display_numbering",
    status = "PASS",
    path = "",
    detail = paste0(
      "every output name has a number or is a nonum_ file that is no ",
      "workbook, every sheet name has a number, the manuscript cites each ",
      "series in the order 1, 2, 3, the captions of each file have that order, ",
      "and its items are the numbered items of ",
      folder
    )
  ))
}

# The real output of the items `figures` and `tables`, as keys such as
# fig_1 and tab_s1: one .png and one sheet of data_behind_figures.xlsx for
# each figure, and one sheet of tables.xlsx for each table.
write_real_items <- function(
  home,
  figures = character(0),
  tables = character(0)
) {
  for (f in figures) {
    write_lines(home, file.path(real_out, paste0(f, "_x.png")), "")
  }
  if (length(figures) > 0) {
    write_xlsx_sheets(
      home,
      file.path(real_out, "data_behind_figures.xlsx"),
      paste0(figures, "_x")
    )
  }
  if (length(tables) > 0) {
    write_xlsx_sheets(
      home,
      file.path(real_out, "tables.xlsx"),
      paste0(tables, "_x")
    )
  }
  return(invisible(home))
}

# The built manuscript v01 of `home` with the lines `lines`.
write_paper <- function(home, lines) {
  return(write_lines(home, "manuscript/built/v01/paper.md", lines))
}

# The findings of checkit::folder_findings() in `home` for display_numbering
# with the parity values.
display_checkit <- function(home, rendered = FALSE) {
  sets <- withr::local_tempdir()
  writeLines(
    c("packages: {stats: 0.0.1}", "display_numbering: fail"),
    file.path(sets, "checkit_2026_01_01.yml")
  )
  writeLines("extends: checkit_2026_01_01", file.path(home, "checkit.yml"))
  fn <- function(path, files) {
    return(do.call(
      rule_display_numbering,
      c(list(path, files), pbn_display, list(rendered = rendered))
    ))
  }
  rules <- list(
    display_numbering = checkit::rule(fn = fn, pass_detail = "", fix = "fix")
  )
  return(checkit::folder_findings(home, rules = rules, sets = sets))
}

# test-rules_2026_11_27.R -------------------------------------------------

# The key of the caption that starts the paragraph `p`, or NA.
caption_key <- function(p) {
  key <- read_caption(p)$key
  return(if (is.null(key)) NA_character_ else key)
}

test_that("a project without outputs and a manuscript gives a SKIP display_numbering", {
  home <- display_project()
  expect_identical(display_rows(home), skip_nothing)
})

test_that("display_numbering passes numbered and nonum_ output names, and fails other names and a tab_N_ file", {
  home <- display_project()
  fake <- "v01_results/known/output_fake_data"
  for (f in c(
    "fig_3_gap.png",
    "nonum_sana.csv",
    "fig_s1_flow_external.txt",
    "tab_s1_x_external.txt"
  )) {
    write_lines(home, file.path(real_out, f), "")
  }
  write_xlsx_sheets(
    home,
    file.path(real_out, "data_behind_figures.xlsx"),
    "fig_3_gap"
  )
  write_lines(home, file.path(fake, "fake_data_fig_1_x.png"), "")
  write_xlsx_sheets(
    home,
    file.path(fake, "fake_data_data_behind_figures.xlsx"),
    "fig_1_x"
  )
  expect_identical(display_rows(home), pass_names)
  checkit::expect_rule_green("display_numbering", display_checkit(home))

  for (f in c("figure3.png", "sana.xlsx", "tab_1_x.csv")) {
    write_lines(home, file.path(real_out, f), "")
  }
  expect_identical(
    display_rows(home),
    fail_rows(c(
      paste0(
        real_out,
        "/tab_1_x.csv: a numbered table MUST be a sheet tab_N_<name>, tab_sN_<name> or tab_edN_<name> of ",
        "tables.xlsx, or an item tab_N_<name>_external.txt"
      ),
      paste0(
        real_out,
        c("/figure3.png", "/sana.xlsx"),
        ": an output name MUST start with fig_N_, fig_sN_, fig_edN_ or ",
        "nonum_, end with _external.txt after tab_N_, tab_sN_ or tab_edN_, ",
        "or be tables.xlsx or data_behind_figures.xlsx"
      )
    ))
  )
  checkit::expect_rule_red("display_numbering", display_checkit(home))
})

test_that("display_numbering passes the sheets tab_N_<name> and tab_sN_<name> of tables.xlsx, and fails the sheet Table 1", {
  home <- display_project()
  write_xlsx_sheets(
    home,
    file.path(real_out, "tables.xlsx"),
    c("tab_1_x", "tab_s1_x")
  )
  expect_identical(display_rows(home), pass_names)

  write_xlsx_sheets(
    home,
    file.path(real_out, "tables.xlsx"),
    c("tab_1_x", "Table 1")
  )
  expect_identical(
    display_rows(home),
    fail_rows(paste0(
      real_out,
      "/tables.xlsx: the sheet \"Table 1\" MUST be named tab_N_<name>, tab_sN_<name> or tab_edN_<name>"
    ))
  )
})

test_that("display_numbering needs a sheet in data_behind_figures.xlsx for each figure file, and a figure file for each sheet, and an external figure needs none", {
  home <- display_project()
  write_lines(home, file.path(real_out, "fig_1_x.png"), "")
  write_lines(home, file.path(real_out, "fig_s1_flow_external.txt"), "")
  expect_identical(
    display_rows(home),
    fail_rows(paste0(
      real_out,
      "/fig_1_x.png: ",
      real_out,
      "/ has no data_behind_figures.xlsx with a sheet fig_1_<name> with the ",
      "data of the figure"
    ))
  )

  book <- file.path(real_out, "data_behind_figures.xlsx")
  write_xlsx_sheets(home, book, "fig_2_x")
  expect_identical(
    display_rows(home),
    fail_rows(c(
      paste0(
        real_out,
        "/fig_1_x.png: data_behind_figures.xlsx of ",
        real_out,
        "/ has no sheet fig_1_<name> with the data of the figure"
      ),
      paste0(
        book,
        ": the sheet fig_2_x has no figure file fig_2_<name> in ",
        real_out,
        "/"
      )
    ))
  )

  write_xlsx_sheets(home, book, c("fig_1_cutoffs", "fig_1_centiles"))
  expect_identical(display_rows(home), pass_names)

  write_xlsx_sheets(home, book, c("fig_1_cutoffs", "fig_4_x", "Figure 1"))
  expect_identical(
    display_rows(home),
    fail_rows(c(
      paste0(
        book,
        ": the sheet \"Figure 1\" MUST be named fig_N_<name>, fig_sN_<name> or ",
        "fig_edN_<name>"
      ),
      paste0(
        book,
        ": the sheet fig_4_x has no figure file fig_4_<name> in ",
        real_out,
        "/"
      )
    ))
  )
})

test_that("display_numbering passes first citations in the order 1, 2, 3 of each series, with lists and ranges", {
  home <- display_project()
  write_real_items(
    home,
    figures = c("fig_1", "fig_2", "fig_s1"),
    tables = c("tab_1", "tab_2", "tab_3")
  )
  write_paper(
    home,
    c(
      "Figure S1 shows the flow. Figure 1 and then",
      "Figure 2 show the gaps.",
      "",
      "Tables 1–3 hold the numbers."
    )
  )
  expect_identical(display_rows(home), pass_match())
  write_paper(home, c("Figures 1 and 2, Figure S1, Tables 1-3."))
  expect_identical(display_rows(home), pass_match())
  expect_identical(
    display_cited_keys("Tables 1–3, Figures S1, S2 and S4, Fig. 5"),
    c("tab_1", "tab_2", "tab_3", "fig_s1", "fig_s2", "fig_s4", "fig_5")
  )
})

test_that("display_numbering fails first citations out of order and a gap", {
  home <- display_project()
  write_real_items(home, figures = c("fig_1", "fig_2"))
  paper <- "manuscript/built/v01/paper.md"
  write_paper(home, "Figure 2 comes before Figure 1.")
  expect_identical(
    display_rows(home),
    fail_rows(paste0(
      paper,
      ": the first citations of the figures come in the order Figure 2, ",
      "Figure 1. They MUST come in the order 1, 2, 3, ... with no gap, so ",
      "Figure 2 MUST be Figure 1"
    ))
  )

  unlink(file.path(home, real_out), recursive = TRUE)
  write_real_items(home, figures = c("fig_1", "fig_3"))
  write_paper(home, "Figure 1, and then Figure 3.")
  expect_identical(
    display_rows(home),
    fail_rows(paste0(
      paper,
      ": the first citations of the figures come in the order Figure 1, ",
      "Figure 3. They MUST come in the order 1, 2, 3, ... with no gap, so ",
      "Figure 3 MUST be Figure 2"
    ))
  )
})

test_that("a citation in a tracked deletion does not count, a citation in a tracked insertion counts, and a caption needs a citation outside it", {
  home <- display_project()
  write_real_items(home, figures = c("fig_1", "fig_2"))
  main <- "manuscript/manual/v02_AB.docx"
  deleted <- paste0(
    "<w:p><w:r><w:t xml:space=\"preserve\">See </w:t></w:r>",
    "<w:del w:id=\"1\" w:author=\"A\"><w:r>",
    "<w:delText>Figure 2 and </w:delText></w:r></w:del>",
    "<w:ins w:id=\"2\" w:author=\"A\"><w:r>",
    "<w:t xml:space=\"preserve\">Figure 1, then Figure 2</w:t></w:r></w:ins>",
    "</w:p>"
  )
  write_docx_body(home, main, deleted)
  expect_identical(display_rows(home), pass_match())
  # The text of a deletion and of moved text in <w:t> does not count either.
  # A self-closing <w:del/> of a deleted paragraph mark holds no text, so the
  # text after it counts.
  in_t <- paste0(
    "<w:p><w:pPr><w:rPr><w:del w:id=\"3\" w:author=\"A\"/></w:rPr></w:pPr>",
    "<w:r><w:t xml:space=\"preserve\">See </w:t></w:r>",
    "<w:del w:id=\"1\" w:author=\"A\"><w:r>",
    "<w:t xml:space=\"preserve\">Figure 2 and </w:t></w:r></w:del>",
    "<w:moveFrom w:id=\"4\" w:author=\"A\"><w:r>",
    "<w:t xml:space=\"preserve\">Figure 2, </w:t></w:r></w:moveFrom>",
    "<w:r><w:t xml:space=\"preserve\">Figure 1, then Figure 2</w:t></w:r>",
    "</w:p>"
  )
  write_docx_body(home, main, in_t)
  expect_identical(
    docx_lines(file.path(home, main))$text,
    "See Figure 1, then Figure 2"
  )
  expect_identical(display_rows(home), pass_match())
  # Without the deletion, Figure 2 comes first.
  write_docx_body(home, main, w_par("See Figure 2 and Figure 1, then Figure 2"))
  expect_identical(
    display_rows(home)$detail,
    paste0(
      main,
      ": the first citations of the figures come in the order Figure 2, ",
      "Figure 1. They MUST come in the order 1, 2, 3, ... with no gap, so ",
      "Figure 2 MUST be Figure 1"
    )
  )

  write_docx_body(
    home,
    main,
    paste0(
      w_par("Figure 1 shows the gap."),
      w_par("Figure 1. The gap."),
      w_par("Figure 2. The centiles, as in Figure 2 and Figure 1.")
    )
  )
  expect_identical(
    display_rows(home),
    fail_rows(paste0(
      main,
      ": Figure 2 has a caption, but the text cites it nowhere outside its ",
      "caption"
    ))
  )
})

test_that("display_numbering matches the items of the manuscript with the numbered items of the real output", {
  home <- display_project()
  paper <- "manuscript/built/v01/paper.md"
  write_real_items(home, figures = c("fig_1", "fig_2", "fig_3"))
  write_paper(home, "Figure 1 and Figure 2.")
  expect_identical(
    display_rows(home),
    fail_rows(paste0(
      real_out,
      "/fig_3_x.png: Figure 3 of the output is not in the manuscript ",
      paper
    ))
  )

  unlink(file.path(home, real_out), recursive = TRUE)
  write_lines(home, file.path(real_out, "fig_s1_flow_external.txt"), "")
  write_paper(home, "Figure S1 shows the flow.")
  expect_identical(display_rows(home), pass_match())

  write_paper(home, "Figure S1 shows the flow. Table 1 holds the numbers.")
  expect_identical(
    display_rows(home),
    fail_rows(paste0(
      paper,
      ": Table 1 of the manuscript has no sheet tab_1_<name> of tables.xlsx or ",
      "file tab_1_<name>_external.txt in ",
      real_out,
      "/"
    ))
  )
})

test_that("a project without a manuscript checks the names only", {
  home <- display_project()
  write_real_items(home, figures = c("fig_3"))
  expect_identical(display_rows(home), pass_names)
  paper <- "manuscript/built/v01/paper.md"
  write_paper(home, "Figure 1 shows the gap.")
  expect_identical(
    display_rows(home),
    fail_rows(c(
      paste0(
        real_out,
        "/fig_3_x.png: Figure 3 of the output is not in the manuscript ",
        paper
      ),
      paste0(
        paper,
        ": Figure 1 of the manuscript has no figure file fig_1_<name> in ",
        real_out,
        "/"
      )
    ))
  )
})

test_that("Supplementary Figure N and Supplementary Table N count as Figure SN and Table SN", {
  expect_identical(
    display_cited_keys(
      "Supplementary Figures 1 and 2, supplementary Table 3, Figure S4"
    ),
    c("fig_s1", "fig_s2", "tab_s3", "fig_s4")
  )
  home <- display_project()
  write_real_items(home, figures = c("fig_1", "fig_s1", "fig_s2"))
  write_lines(home, file.path(real_out, "tab_s1_x_external.txt"), "")
  write_paper(
    home,
    c(
      "Supplementary Figure 1 shows the flow, and Figure 1 the gaps.",
      "Figure S2 and Supplementary Table 1 hold the rest.",
      "",
      "Supplementary Figure 2. The centiles."
    )
  )
  expect_identical(display_rows(home), pass_match())

  # "Supplementary Figure 2" is Figure S2, so it comes before Figure S1.
  write_paper(home, "Supplementary Figure 2, then Figure S1 and Figure 1.")
  expect_identical(
    display_rows(home),
    fail_rows(c(
      paste0(
        "manuscript/built/v01/paper.md: the first citations of the ",
        "supplementary figures come in the order Figure S2, Figure S1. They ",
        "MUST come in the order 1, 2, 3, ... with no gap, so Figure S2 MUST ",
        "be Figure S1"
      ),
      paste0(
        real_out,
        "/tab_s1_x_external.txt: Table S1 of the output is not in the ",
        "manuscript manuscript/built/v01/paper.md"
      )
    ))
  )
})

test_that("a list needs the plural word, and a number of a list with % or a decimal part is not a citation", {
  expect_identical(
    display_cited_keys("Figures 1 and 2, 95% of them. Table 1, 25 persons."),
    c("fig_1", "fig_2", "tab_1")
  )
  expect_identical(
    display_cited_keys("Figure 1-3, Figs. 4 & 5, Tables 1, 2.5 and 3"),
    c("fig_1", "fig_2", "fig_3", "fig_4", "fig_5", "tab_1")
  )
})

test_that("a list of citations follows the Oxford comma: two items with and, or three or more that end in , and", {
  expect_identical(
    display_cited_keys("Figures 1 and 2, 25 and 30 participants were enrolled"),
    c("fig_1", "fig_2")
  )
  expect_identical(
    display_cited_keys("Figures 1, 2, and 3. Figures S1, S2, and S4."),
    c("fig_1", "fig_2", "fig_3", "fig_s1", "fig_s2", "fig_s4")
  )
  expect_identical(
    display_cited_keys("Figures 1 and 2 show it. Tables 1-2, 4, & 6–7."),
    c("fig_1", "fig_2", "tab_1", "tab_2", "tab_4", "tab_6", "tab_7")
  )
  # Without the Oxford comma the items still count.
  expect_identical(
    display_cited_keys("Figures 1, 2 and 3, and Tables 1, 2, 3 & 4"),
    c("fig_1", "fig_2", "fig_3", "tab_1", "tab_2", "tab_3", "tab_4")
  )
})

test_that("a list without the Oxford comma gives one finding, and its items count as citations", {
  home <- display_project()
  paper <- "manuscript/built/v01/paper.md"
  write_real_items(home, figures = c("fig_1", "fig_2", "fig_3"))
  write_paper(home, "Figures 1, 2 and 3 show the gaps.")
  expect_identical(
    display_rows(home),
    fail_rows(paste0(
      paper,
      ": the list \"Figures 1, 2 and 3\" MUST use the Oxford comma: ",
      "\"Figures 1, 2, and 3\""
    ))
  )
  write_paper(home, "Figures 1, 2, and 3 show the gaps.")
  expect_identical(display_rows(home), pass_match())
})

test_that("a comma after one item that starts no Oxford list ends the citation, and is no finding", {
  expect_identical(
    display_cited_keys("Figures 1, 25 participants were seen."),
    "fig_1"
  )
  home <- display_project()
  write_real_items(home, figures = "fig_1")
  write_paper(home, "Figures 1, 25 participants were seen.")
  expect_identical(display_rows(home), pass_match())
})

test_that("a caption in Markdown emphasis or in the text of an image is a caption", {
  for (x in c(
    "**Figure 1.** The gap.",
    "*Figure 1.* The gap.",
    "__Figure 1__. The gap.",
    "![Figure 1. The gap](fig_1_gap.png)"
  )) {
    expect_identical(caption_key(x), "fig_1", info = x)
  }
  expect_identical(
    caption_key("Figure 1 shows the gap."),
    NA_character_
  )

  home <- display_project()
  write_real_items(home, figures = c("fig_1", "fig_2"))
  paper <- "manuscript/built/v01/paper.md"
  for (caption in c(
    "**Figure 2.** The centiles.",
    "![Figure 2. The centiles](fig_2_x.png)"
  )) {
    write_paper(home, c("Figure 1 shows the gap.", "", caption))
    expect_identical(
      display_rows(home),
      fail_rows(paste0(
        paper,
        ": Figure 2 has a caption, but the text cites it nowhere outside its ",
        "caption"
      )),
      info = caption
    )
    write_paper(home, c("Figures 1 and 2 show the gap.", "", caption))
    expect_identical(display_rows(home), pass_match(), info = caption)
  }
})

test_that("without vNN_results/real/output/ the manuscript matches the fake output, and the PASS line names its folder", {
  home <- display_project()
  fake <- "v01_results/known/output_fake_data"
  write_lines(home, file.path(fake, "fake_data_fig_1_x.png"), "")
  write_xlsx_sheets(
    home,
    file.path(fake, "fake_data_data_behind_figures.xlsx"),
    "fig_1_x"
  )
  write_xlsx_sheets(home, file.path(fake, "fake_data_tables.xlsx"), "tab_1_x")
  write_paper(home, "Figure 1 and Table 1.")
  expect_identical(display_rows(home), pass_match(paste0(fake, "/")))

  write_paper(home, "Figure 1, Figure 2 and Table 1.")
  expect_identical(
    display_rows(home),
    fail_rows(paste0(
      "manuscript/built/v01/paper.md: Figure 2 of the manuscript has no ",
      "figure file fig_2_<name> in ",
      fake,
      "/"
    ))
  )

  # A real output folder wins over the fake output.
  write_paper(home, "Figure 1 and Table 1.")
  write_real_items(home, figures = "fig_1")
  expect_identical(
    display_rows(home),
    fail_rows(paste0(
      "manuscript/built/v01/paper.md: Table 1 of the manuscript has no ",
      "sheet tab_1_<name> of tables.xlsx or file tab_1_<name>_external.txt in ",
      real_out,
      "/"
    ))
  )
})

test_that("in a one-file project the manuscript matches fake/output_fake_data/", {
  home <- display_project()
  fake <- "v01_results/fake/output_fake_data"
  write_lines(home, file.path(fake, "fake_data_fig_s1_flow_external.txt"), "")
  write_paper(home, "Figure S1 shows the flow.")
  expect_identical(display_rows(home), pass_match(paste0(fake, "/")))
})

test_that("an empty folder that matches the * element of match_order does not win: the manuscript matches the first such folder with an output file", {
  home <- display_project()
  # v01_results/a/ sorts before v01_results/known/, and holds no file.
  dir.create(
    file.path(home, "v01_results", "a", "output_fake_data"),
    recursive = TRUE
  )
  fake <- "v01_results/known/output_fake_data"
  write_lines(home, file.path(fake, "fake_data_fig_1_x.png"), "")
  write_xlsx_sheets(
    home,
    file.path(fake, "fake_data_data_behind_figures.xlsx"),
    "fig_1_x"
  )
  write_paper(home, "Figure 1 shows the gap.")
  expect_identical(display_rows(home), pass_match(paste0(fake, "/")))
})

test_that("without output files, a later element of match_order without * wins when its folder exists, and a missing first element does not", {
  home <- display_project()
  dir.create(
    file.path(home, "v01_results", "other", "output"),
    recursive = TRUE
  )
  write_paper(home, "The text cites no figure.")
  args <- pbn_display
  args$match_order <- c(
    "{version}_results/real/output",
    "{version}_results/other/output"
  )
  found <- do.call(
    rule_display_numbering,
    c(list(home, checkit::default_scope(home)), args, list(rendered = FALSE))
  )
  expect_identical(found, pass_match("v01_results/other/output/"))
})

# test-rules_display_ed.R ---------------------------------------------------

test_that("a project with fig_ed4_x.pdf, its sheet fig_ed4_x and the sheet tab_ed2_x passes display_numbering", {
  home <- display_project()
  write_lines(home, file.path(real_out, "fig_ed4_x.pdf"), "")
  write_xlsx_sheets(
    home,
    file.path(real_out, "data_behind_figures.xlsx"),
    "fig_ed4_x"
  )
  write_xlsx_sheets(home, file.path(real_out, "tables.xlsx"), "tab_ed2_x")
  write_lines(home, file.path(real_out, "fig_ed1_flow_external.txt"), "")
  write_lines(home, file.path(real_out, "tab_ed3_x_external.txt"), "")
  expect_identical(display_rows(home), pass_names)
})

test_that("display_numbering fails fig_ed_x.pdf without a number, a file tab_ed1_x.csv and the sheets ed4 and fig_ed_x, and its messages name the ed forms", {
  home <- display_project()
  for (f in c("fig_ed_x.pdf", "tab_ed1_x.csv")) {
    write_lines(home, file.path(real_out, f), "")
  }
  write_xlsx_sheets(home, file.path(real_out, "tables.xlsx"), "ed4")
  write_xlsx_sheets(
    home,
    file.path(real_out, "data_behind_figures.xlsx"),
    "fig_ed_x"
  )
  expect_identical(
    display_rows(home),
    fail_rows(c(
      paste0(
        real_out,
        "/tab_ed1_x.csv: a numbered table MUST be a sheet tab_N_<name>, tab_sN_<name> or ",
        "tab_edN_<name> of tables.xlsx, or an item tab_N_<name>_external.txt"
      ),
      paste0(
        real_out,
        "/fig_ed_x.pdf: an output name MUST start with fig_N_, fig_sN_, ",
        "fig_edN_ or nonum_, end with _external.txt after tab_N_, tab_sN_ or ",
        "tab_edN_, or be tables.xlsx or data_behind_figures.xlsx"
      ),
      paste0(
        real_out,
        "/data_behind_figures.xlsx: the sheet \"fig_ed_x\" MUST be named ",
        "fig_N_<name>, fig_sN_<name> or fig_edN_<name>"
      ),
      paste0(
        real_out,
        "/tables.xlsx: the sheet \"ed4\" MUST be named tab_N_<name>, tab_sN_<name> or ",
        "tab_edN_<name>"
      )
    ))
  )
})

test_that("the file fig_ed4_x.pdf matches its data sheet fig_ed4_x by the key fig_ed4", {
  expect_identical(
    display_key(c("fig_ed4_x.pdf", "fig_ed4_x", "tab_ed2", "fig_s1_x")),
    c("fig_ed4", "fig_ed4", "tab_ed2", "fig_s1")
  )
  home <- display_project()
  write_lines(home, file.path(real_out, "fig_ed4_x.pdf"), "")
  write_xlsx_sheets(
    home,
    file.path(real_out, "data_behind_figures.xlsx"),
    "fig_ed4_x"
  )
  outputs <- display_output_files(
    checkit::default_scope(home)$entries,
    "v01",
    pbn_display$outputs
  )
  expect_identical(
    display_figure_data_rows(home, outputs),
    display_row(character(0), character(0))
  )
  # The sheet fig_4_x is no data of fig_ed4_x.pdf.
  write_xlsx_sheets(
    home,
    file.path(real_out, "data_behind_figures.xlsx"),
    "fig_4_x"
  )
  expect_identical(
    display_rows(home),
    fail_rows(c(
      paste0(
        real_out,
        "/fig_ed4_x.pdf: data_behind_figures.xlsx of ",
        real_out,
        "/ has no sheet fig_ed4_<name> with the data of the figure"
      ),
      paste0(
        real_out,
        "/data_behind_figures.xlsx: the sheet fig_4_x has no figure file ",
        "fig_4_<name> in ",
        real_out,
        "/"
      )
    ))
  )
})

test_that("Extended Data Fig. 4 is keyed fig_ed4, not fig_4, in each citation form", {
  expect_identical(
    display_cited_keys(paste(
      "Extended Data Fig. 4, Figure 4, Extended Data Figs. 5 and 6,",
      "Extended Data Figure 7, Extended Data Figures 8-9,",
      "Extended Data Table 1, Extended Data Tables 2 and 3,",
      "extended data Table 4, Supplementary Table 5."
    )),
    c(
      "fig_ed4",
      "fig_4",
      "fig_ed5",
      "fig_ed6",
      "fig_ed7",
      "fig_ed8",
      "fig_ed9",
      "tab_ed1",
      "tab_ed2",
      "tab_ed3",
      "tab_ed4",
      "tab_s5"
    )
  )
})

test_that("display_numbering checks the order 1, 2, 3 of the Extended Data figures apart from the figures", {
  home <- display_project()
  paper <- "manuscript/built/v01/paper.md"
  write_real_items(home, figures = c("fig_1", "fig_ed2"))
  write_paper(home, "Figure 1 shows the gap. Extended Data Fig. 2 the flow.")
  # Extended Data Fig. 2 does not count as Figure 2 after Figure 1.
  expect_identical(
    display_rows(home),
    fail_rows(paste0(
      paper,
      ": the first citations of the Extended Data figures come in the ",
      "order Extended Data Figure 2. They MUST come in the order 1, 2, 3, ",
      "... with no gap, so Extended Data Figure 2 MUST be Extended Data ",
      "Figure 1"
    ))
  )

  unlink(file.path(home, real_out), recursive = TRUE)
  write_real_items(
    home,
    figures = c("fig_1", "fig_2", "fig_ed1", "fig_ed2"),
    tables = c("tab_ed1")
  )
  write_paper(
    home,
    paste(
      "Extended Data Fig. 1 and Extended Data Table 1 come first. Figure 1",
      "shows the gap, Extended Data Figs. 1 and 2 the details, and Figure 2",
      "the centiles."
    )
  )
  expect_identical(display_rows(home), pass_match())

  write_paper(
    home,
    "Figure 1 and Figure 2. Extended Data Figs. 2 and 1, Extended Data Table 1."
  )
  expect_identical(
    display_rows(home),
    fail_rows(paste0(
      paper,
      ": the first citations of the Extended Data figures come in the order ",
      "Extended Data Figure 2, Extended Data Figure 1. They MUST come in the ",
      "order 1, 2, 3, ... with no gap, so Extended Data Figure 2 MUST be ",
      "Extended Data Figure 1"
    ))
  )
})

test_that("display_numbering matches Extended Data citations against the Extended Data outputs", {
  home <- display_project()
  paper <- "manuscript/built/v01/paper.md"
  write_real_items(home, figures = c("fig_1", "fig_ed1"))
  write_paper(home, "Figure 1 and Extended Data Table 1.")
  expect_identical(
    display_rows(home),
    fail_rows(c(
      paste0(
        real_out,
        "/fig_ed1_x.png: Extended Data Figure 1 of the output is not in the ",
        "manuscript ",
        paper
      ),
      paste0(
        paper,
        ": Extended Data Table 1 of the manuscript has no sheet tab_ed1_<name> of ",
        "tables.xlsx or file tab_ed1_<name>_external.txt in ",
        real_out,
        "/"
      )
    ))
  )
})

test_that("an Extended Data caption takes Fig. and the delimiter |, and needs a citation outside it", {
  for (x in c(
    "**Extended Data Fig. 4 |** The gap.",
    "**Extended Data Fig. 4** | The gap.",
    "Extended Data Fig. 4 | The gap.",
    "Extended Data Fig. 4. The gap.",
    "Extended Data Figure 4: The gap.",
    "![Extended Data Fig. 4 | The gap](fig_ed4_x.png)"
  )) {
    expect_identical(caption_key(x), "fig_ed4", info = x)
  }
  expect_identical(caption_key("Extended Data Table 1: x"), "tab_ed1")
  expect_identical(
    caption_key("Extended Data Fig. 4 shows the gap."),
    NA_character_
  )
  # The delimiter | stays an Extended Data form.
  expect_identical(caption_key("Figure 1 | The gap."), NA_character_)

  home <- display_project()
  paper <- "manuscript/built/v01/paper.md"
  write_real_items(home, figures = c("fig_1", "fig_ed1"))
  caption <- "**Extended Data Fig. 1 |** The flow."
  write_paper(home, c("Figure 1 shows the gap.", "", caption))
  expect_identical(
    display_rows(home),
    fail_rows(paste0(
      paper,
      ": Extended Data Figure 1 has a caption, but the text cites it nowhere ",
      "outside its caption"
    ))
  )
  write_paper(
    home,
    c("Figure 1 and Extended Data Fig. 1 show the gap.", "", caption)
  )
  expect_identical(display_rows(home), pass_match())
})

test_that("a project with main, Extended Data and supplementary figures and tables, and a manuscript that matches, passes display_numbering", {
  home <- display_project()
  write_real_items(
    home,
    figures = c("fig_1", "fig_2", "fig_ed1", "fig_ed2", "fig_s1"),
    tables = c("tab_1", "tab_ed1", "tab_s1")
  )
  write_lines(home, file.path(real_out, "tab_ed2_x_external.txt"), "")
  write_paper(
    home,
    c(
      "Figure 1 shows the gap, and Extended Data Figs. 1 and 2 show the",
      "details. Table 1 and Extended Data Tables 1 and 2 hold the numbers.",
      "Figure 2, Supplementary Figure 1 and Table S1 add the rest.",
      "",
      "**Figure 1.** The gap.",
      "",
      "**Extended Data Fig. 1 |** The details.",
      "",
      "Extended Data Table 2: The external numbers."
    )
  )
  expect_identical(display_rows(home), pass_match())
})

# test-rules_2026_12_02.R, the resources/ tests -----------------------------

built_v01 <- "manuscript/built/v01"
resources_v01 <- "manuscript/built/v01/resources"

# The project of display_project() in the layout of render_built(): the
# real output and its copies, manuscript.docx at the top, and the sources
# in resources/. manuscript.md cites Figure 1 and Table 1 of the output.
resources_project <- function(env = parent.frame()) {
  home <- display_project(env)
  write_lines(home, file.path(real_out, "fig_1_flow_external.txt"), "flow")
  write_lines(home, file.path(real_out, "tab_1_cohort_external.txt"), "cohort")
  copy_outputs(real_out, built_v01, home = home)
  write_lines(home, file.path(built_v01, "manuscript.docx"), "")
  write_lines(
    home,
    file.path(resources_v01, "_setup.R"),
    "x <- 1"
  )
  write_lines(
    home,
    file.path(resources_v01, "manuscript.qmd"),
    c(
      "---",
      "title: A paper",
      "---",
      "",
      "```{r}",
      "source(\"_setup.R\")",
      "```",
      "",
      "Figure 1 shows the flow, and Table 1 the cohort."
    )
  )
  write_lines(
    home,
    file.path(resources_v01, "manuscript.md"),
    c("# A paper", "", "Figure 1 shows the flow, and Table 1 the cohort.")
  )
  write_lines(home, file.path(resources_v01, "references.bib"), "")
  write_lines(home, file.path(resources_v01, "reference.docx"), "")
  return(home)
}

test_that("a project with its sources in resources/ passes display_numbering, which reads resources/manuscript.md only with rendered", {
  home <- resources_project()
  expect_identical(display_rows(home, rendered = TRUE), pass_match())
  # Without `rendered`, resources/manuscript.md is no manuscript.
  expect_identical(display_rows(home, rendered = FALSE), pass_names)
})

test_that("in resources/, a citation of a missing figure fails display_numbering", {
  home <- resources_project()
  write_lines(
    home,
    file.path(resources_v01, "manuscript.md"),
    c("# A paper", "", "Figure 1, Figure 2 and Table 1.")
  )
  expect_identical(
    display_rows(home, rendered = TRUE),
    fail_rows(paste0(
      "manuscript/built/v01/resources/manuscript.md: Figure 2 of the ",
      "manuscript has no figure file fig_2_<name> in ",
      real_out,
      "/"
    ))
  )
})

test_that("in resources/, a note DISPLAY.md that cites Figure 1 does not make display_numbering pass when the manuscript does not cite it", {
  home <- resources_project()
  write_lines(
    home,
    file.path(resources_v01, "manuscript.md"),
    c("# A paper", "", "Table 1 shows the cohort.")
  )
  write_lines(
    home,
    file.path(resources_v01, "DISPLAY.md"),
    c("# Display", "", "Figure 1 shows the flow, and Table 1 the cohort.")
  )
  expect_identical(
    display_rows(home, rendered = TRUE),
    fail_rows(paste0(
      "v01_results/real/output/fig_1_flow_external.txt: Figure 1 of the ",
      "output is not in the manuscript ",
      "manuscript/built/v01/resources/manuscript.md"
    ))
  )
  checkit::expect_rule_red(
    "display_numbering",
    display_checkit(home, rendered = TRUE)
  )
})

test_that("in resources/, a note that cites a figure the output does not have leaves display_numbering green", {
  home <- resources_project()
  write_lines(
    home,
    file.path(resources_v01, "DISPLAY.md"),
    c("# Display", "", "Figure 3 and Table 5 come later.")
  )
  write_lines(
    home,
    file.path(resources_v01, "note.md"),
    c("# Note to the author", "", "Figure 2 is new.")
  )
  expect_identical(display_rows(home, rendered = TRUE), pass_match())
  checkit::expect_rule_green(
    "display_numbering",
    display_checkit(home, rendered = TRUE)
  )
})

# An absent folder or manuscript, with the defaults of writeit ---------------------

# The findings of display_numbering in `home` with the defaults of writeit.
default_rows <- function(home) {
  out <- rule_display_numbering(home, checkit::default_scope(home))
  rownames(out) <- NULL
  return(out)
}

# The FAIL row of the absent folder `folder` that `by` needs.
absent_row <- function(folder, by) {
  return(data.frame(
    rule = "display_numbering",
    status = "FAIL",
    path = folder,
    detail = paste0(folder, " is absent, and it is needed by ", by)
  ))
}

test_that("display_numbering fails an absent output folder that a values file, a draft or a manuscript file needs", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, "results/v013"), recursive = TRUE)
  expect_identical(default_rows(home), skip_nothing)
  write_blocks(
    list(effect = data.frame(est = 1)),
    file.path(home, "results/v013/blocks.qs2"),
    fake_stamp()
  )
  expect_identical(
    default_rows(home),
    absent_row("results/v013/output", "results/v013/blocks.qs2")
  )
  unlink(file.path(home, "results"), recursive = TRUE)
  # A draft without a results folder.
  paper <- "manuscript/built/v013_m01/paper.md"
  write_lines(home, paper, "No item.")
  expect_identical(
    default_rows(home),
    absent_row("results/v013/output", "manuscript/built/v013_m01")
  )
  # An empty folder of a newer label does not need an output folder.
  dir.create(file.path(home, "results/v013/output"), recursive = TRUE)
  dir.create(file.path(home, "results/v014"))
  expect_identical(default_rows(home)$status, "PASS")
  # A coauthor file without a draft folder.
  unlink(file.path(home, c("manuscript", "results")), recursive = TRUE)
  docx <- "manuscript/manual/v013_m01_AB.docx"
  write_docx_body(home, docx, w_par("No item."))
  expect_identical(default_rows(home), absent_row("results/v013/output", docx))
})

test_that("display_numbering needs the output folder of the newest version with a values file, also when a newer results folder is empty", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, "results/v013"), recursive = TRUE)
  dir.create(file.path(home, "results/v014"))
  write_blocks(
    list(effect = data.frame(est = 1)),
    file.path(home, "results/v013/blocks.qs2"),
    fake_stamp()
  )
  expect_identical(
    default_rows(home),
    absent_row("results/v013/output", "results/v013/blocks.qs2")
  )
})

test_that("display_numbering checks the outputs of the newest label and of the draft, and matches the manuscript with those of the draft", {
  home <- withr::local_tempdir()
  paper <- "manuscript/built/v013_m01/paper.md"
  write_lines(home, paper, "Table 1 shows it.")
  write_lines(home, "results/v013/output/figure3.png", "")
  write_lines(home, "results/v014/output/tab_1_x_external.txt", "")
  found <- default_rows(home)
  expect_identical(found$status, c("FAIL", "FAIL"))
  expect_identical(
    found$path,
    c("results/v013/output/figure3.png", paper)
  )
  expect_match(
    found$detail[2],
    "Table 1 of the manuscript has no .* in results/v013/output/$"
  )
})

test_that("display_numbering fails a newest draft without a manuscript file, also when an older draft has one", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, "results/v001/output"), recursive = TRUE)
  dir.create(file.path(home, "manuscript/built/v001_m02"), recursive = TRUE)
  want <- fail_rows(paste0(
    "manuscript/built/v001_m02: the newest draft has no manuscript file, so ",
    "there is no text to check"
  ))
  expect_identical(default_rows(home), want)
  write_lines(home, "manuscript/built/v001_m01/paper.md", "No item.")
  expect_identical(default_rows(home), want)
  # The rule reads no text of the older draft, which cites a lost figure and
  # not the table of the output.
  table <- "results/v001/output/tab_1_x_external.txt"
  write_lines(home, table, "")
  write_lines(
    home,
    "manuscript/built/v001_m01/paper.md",
    "Figure 2 shows it."
  )
  expect_identical(default_rows(home), want)
  # The check of the output names still runs.
  name <- "results/v001/output/figure3.png"
  write_lines(home, name, "")
  expect_identical(default_rows(home)$path, c(name, want$path))
  unlink(file.path(home, c(name, table)))
  write_lines(home, "manuscript/built/v001_m02/paper.md", "No item.")
  expect_identical(default_rows(home)$status, "PASS")
})

test_that("a count of a title page is no citation, and display_numbering passes a paper with one", {
  expect_null(display_cited_keys("Tables 2 (limit 3)"))
  expect_null(display_cited_keys("figures 4 (limit 4)"))
  expect_null(display_cited_keys("**Tables 2** (limit 3)"))
  expect_null(display_cited_keys("Figures 1 and 2 (limit 4)"))
  expect_null(display_cited_keys("tables 2; figures 4"))
  home <- display_project()
  write_real_items(home, figures = "fig_1")
  write_paper(
    home,
    c("Tables 2 (limit 3); figures 4 (limit 4)", "", "Figure 1 shows the gap.")
  )
  expect_identical(display_rows(home), pass_match())
})

test_that("each form of citation of a manuscript stays a citation", {
  forms <- list(
    "Figure 1" = "fig_1",
    "Figures 1 and 2" = c("fig_1", "fig_2"),
    "Fig. 3" = "fig_3",
    "Fig 3" = "fig_3",
    "Figs. 3 and 4" = c("fig_3", "fig_4"),
    "Supplementary Table S2" = "tab_s2",
    "supplementary Table 2" = "tab_s2",
    "Supplementary table 2" = "tab_s2",
    "Table 1\u20133" = c("tab_1", "tab_2", "tab_3"),
    "Extended Data Fig. 4" = "fig_ed4",
    "Figure 1 (limited to women)" = "fig_1",
    "Figure 1 (left)" = "fig_1"
  )
  for (x in names(forms)) {
    expect_identical(display_cited_keys(x), forms[[x]], info = x)
  }
})

test_that("a citation in small letters counts only inside a bracket", {
  expect_identical(display_cited_keys("It rose (figure 1)."), "fig_1")
  expect_identical(
    display_cited_keys("It rose [see tables 1 and 2]."),
    c("tab_1", "tab_2")
  )
  expect_identical(
    display_cited_keys("It rose (in women (all), figure 1)."),
    "fig_1"
  )
  expect_null(display_cited_keys("It rose (in women), figure 1."))
  expect_null(display_cited_keys("It has figure 1."))
  expect_null(display_cited_keys("a) figure 1"))
  # The closing bracket of "a)" has no open one, so the next bracket counts.
  expect_identical(display_cited_keys("a) It rose (figure 1)."), "fig_1")
})

test_that("only a round bracket with limit makes a count, with or without emphasis before it", {
  expect_null(display_cited_keys("Tables 2 *(limit 3)*"))
  expect_null(display_cited_keys("Tables 2 __(limit 3)__"))
  expect_identical(
    display_cited_keys(
      "Figure 2 [limit of detection shown by the dashed line]"
    ),
    "fig_2"
  )
  # The figure that is cited too early stays a finding.
  home <- display_project()
  write_real_items(home, figures = c("fig_1", "fig_2"))
  write_paper(home, "Figure 2 [limit of detection]. Figure 1. Figure 2.")
  expect_match(
    display_rows(home)$detail,
    "in the order Figure 2, Figure 1",
    fixed = TRUE
  )
})

test_that("a plural in small letters is a citation with a list or a range, and a count with one number", {
  expect_null(display_cited_keys("Supplementary tables 4"))
  expect_null(display_cited_keys("Extended Data figures 4"))
  expect_null(display_cited_keys("Supplementary figs. S4"))
  expect_null(display_cited_keys("(words 3,000; tables 4)"))
  expect_identical(display_cited_keys("Supplementary table 2"), "tab_s2")
  expect_identical(
    display_cited_keys("Supplementary tables 1 and 2"),
    c("tab_s1", "tab_s2")
  )
  expect_identical(
    display_cited_keys("Supplementary tables 1\u20133"),
    c("tab_s1", "tab_s2", "tab_s3")
  )
  expect_identical(
    display_cited_keys("Supplementary tables 1 - 3"),
    c("tab_s1", "tab_s2", "tab_s3")
  )
  # A capital letter in the word itself makes a citation of one number too.
  expect_identical(display_cited_keys("Supplementary Tables 4"), "tab_s4")
})

test_that("a caption can have Supplementary or Supplemental in front, also in bold", {
  captions <- c(
    "**Supplementary Table S1.** Illustrative risk." = "tab_s1",
    "**Supplementary Table 1.** Illustrative risk." = "tab_s1",
    "Supplementary Table S1. Illustrative risk." = "tab_s1",
    "**Supplemental Table S1.** Illustrative risk." = "tab_s1",
    "Supplemental Table 1: Illustrative risk." = "tab_s1",
    "***Supplementary Figure S2.*** The gap." = "fig_s2",
    "**Supplementary Fig. 2.** The gap." = "fig_s2"
  )
  for (x in names(captions)) {
    expect_identical(caption_key(x), captions[[x]], info = x)
  }
  expect_identical(caption_key("Supplemental Table 1 shows it."), NA_character_)
  expect_identical(display_cited_keys("See Supplemental Table 1."), "tab_s1")
})

test_that("display_numbering reads no Word comment and no tracked deletion, and reads an insertion", {
  home <- display_project()
  write_real_items(home, figures = c("fig_1", "fig_2"))
  comment <- "<span class=\"comment-start\" id=\"1\" data-author=\"A\">See Figure 7.</span>"
  end <- "<span class=\"comment-end\" id=\"1\"></span>"
  gone <- "<span class=\"deletion\" data-author=\"A\">Figure 8</span>"
  new <- "<span class=\"insertion\" data-author=\"B\">Figure 2</span>"
  write_paper(
    home,
    paste0("The ", comment, "Figure 1", end, " and ", gone, new, ".")
  )
  expect_identical(display_rows(home), pass_match())
  # A comment over lines does not split a paragraph, and so no citation.
  write_paper(
    home,
    c(
      "Figures 1 <span class=\"comment-start\" id=\"1\">One",
      "two, Figure 7.",
      "Three</span> and 2 show it."
    )
  )
  expect_identical(display_rows(home), pass_match())
})

test_that("Figures 1 and S2 cites a main figure and a supplementary one, and so do tables", {
  expect_identical(display_cited_keys("Figures 1 and S2"), c("fig_1", "fig_s2"))
  expect_identical(display_cited_keys("Tables S1 & 2"), c("tab_s1", "tab_2"))
  expect_identical(
    display_cited_keys("Supplementary Figures S1 and S2"),
    c("fig_s1", "fig_s2")
  )
  expect_identical(
    display_cited_keys("Extended Data Figs. 1 and 2"),
    c("fig_ed1", "fig_ed2")
  )
})

# The captions of the series, one paragraph each, and a text that cites them in order.
caption_paper <- function(captions) {
  cites <- "Tables S1-S6 hold the rest. Figures S1 and S2 show it."
  return(c(cites, "", rbind(paste0(captions, ". A title."), "")))
}

test_that("display_numbering fails the captions of a file in the order S1, S4, S3, S6, S2, S5, and passes S1 to S6", {
  home <- display_project()
  write_real_items(home, c("fig_s1", "fig_s2"), paste0("tab_s", 1:6))
  paper <- "manuscript/built/v01/paper.md"
  figures <- c("Figure S1", "Figure S2")
  write_paper(home, caption_paper(c(figures, paste0("Table S", 1:6))))
  expect_identical(display_rows(home), pass_match())
  write_paper(
    home,
    caption_paper(c(paste0("Table S", c(1, 4, 3, 6, 2, 5)), figures))
  )
  expect_identical(
    display_rows(home),
    fail_rows(paste0(
      paper,
      ": the captions of the supplementary tables come in the order Table S1, ",
      "Table S4, Table S3, Table S6, Table S2, Table S5. They MUST come in the ",
      "order 1, 2, 3, ..., and Table S4 stands in the place of ",
      "Table S2"
    ))
  )
})

test_that("the captions of a main file and of the figures have an order of their own, and a gap is no fault", {
  order <- function(keys, file = "a.md") {
    x <- data.frame(file = rep(file, length(keys)), key = keys)
    return(display_caption_order_rows(x)$detail)
  }
  ends <- function(text) return(sub("^.*2, 3, [.]{3}, and ", "", text))
  # The tables and the figures alternate.
  expect_identical(
    order(c("tab_s1", "fig_s1", "tab_s2", "fig_s2", "fig_1", "tab_ed1")),
    character(0)
  )
  expect_identical(
    ends(order(c("fig_2", "tab_1", "fig_1", "tab_2"))),
    "Figure 2 stands in the place of Figure 1"
  )
  # A figure of the main text needs no caption.
  expect_identical(order(c("fig_2", "fig_4")), character(0))
  # Each file has an order of its own.
  expect_identical(
    order(c("tab_2", "tab_1"), c("a.md", "b.md")),
    character(0)
  )
  expect_identical(order(character(0)), character(0))
})

test_that("a caption that comes again is no fault, and a list of captions before the displays hides no wrong order", {
  wrong <- function(n) {
    x <- data.frame(file = rep("a.md", length(n)), key = paste0("tab_s", n))
    return(nrow(display_caption_order_rows(x)))
  }
  # A continued display, once and twice.
  expect_identical(wrong(c(1, 1, 2, 3, 3, 3)), 0L)
  expect_identical(wrong(c(1, 2, 1, 3)), 0L)
  # The list, and then the displays.
  expect_identical(wrong(c(1, 2, 3, 1, 2, 3)), 0L)
  expect_identical(wrong(c(1, 2, 3, 1, 3, 2)), 1L)
  expect_identical(wrong(c(1, 3, 2, 1, 2, 3)), 1L)
  expect_identical(wrong(c(1, 3, 1, 2)), 1L)
})

test_that("display_numbering fails a nonum_ workbook and a nonum_ sheet, and passes a nonum_ text file and image", {
  home <- display_project()
  book <- file.path(real_out, "tables.xlsx")
  for (f in c("nonum_a.txt", "nonum_b.png", "nonum_c.csv", "nonum_d.md")) {
    write_lines(home, file.path(real_out, f), "")
  }
  write_xlsx_sheets(home, book, "tab_1_x")
  expect_identical(display_rows(home), pass_names)

  books <- file.path(real_out, c("nonum_e.xlsx", "nonum_f.XLS", "nonum_g.ods"))
  for (f in books) {
    write_lines(home, f, "")
  }
  expect_identical(
    display_rows(home),
    fail_rows(paste0(
      sort(books, method = "radix"),
      ": a workbook MUST be tables.xlsx or data_behind_figures.xlsx, and a ",
      "workbook nonum_ belongs to no figure and no table"
    ))
  )

  unlink(file.path(home, books))
  write_xlsx_sheets(home, book, c("tab_1_x", "nonum_notes"))
  data <- file.path(real_out, "data_behind_figures.xlsx")
  write_xlsx_sheets(home, data, "nonum_x")
  expect_identical(
    display_rows(home),
    fail_rows(c(
      paste0(
        data,
        ": the sheet \"nonum_x\" MUST be named fig_N_<name>, fig_sN_<name> or ",
        "fig_edN_<name>"
      ),
      paste0(
        book,
        ": the sheet \"nonum_notes\" MUST be named tab_N_<name>, tab_sN_<name> or tab_edN_<name>"
      )
    ))
  )
})

test_that("display_numbering fails a table sheet with a number alone, and passes one with a name", {
  home <- display_project()
  book <- file.path(real_out, "tables.xlsx")
  write_xlsx_sheets(home, book, c("tab_1_weekly", "tab_s1_codes_2"))
  expect_identical(display_rows(home), pass_names)
  write_xlsx_sheets(home, book, c("tab_1", "tab_s1_codes"))
  expect_identical(
    display_rows(home),
    fail_rows(paste0(
      book,
      ": the sheet \"tab_1\" MUST be named tab_N_<name>, tab_sN_<name> or ",
      "tab_edN_<name>"
    ))
  )
})
