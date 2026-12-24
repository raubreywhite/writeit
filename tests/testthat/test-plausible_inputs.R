# Plausible inputs of the rules on displays: for each rule, inputs that MUST pass and inputs
# that MUST fail. Each input is a named element, and its name says what it is.

test_that("the order of the captions passes each correct file, and fails each wrong one", {
  fails <- function(n) return(!is.null(wrong_captions(n)))
  good <- list(
    "no caption" = integer(0),
    "one" = 1L,
    "in order" = 1:6,
    "a gap" = c(1L, 3L, 4L),
    "each display continued" = c(1L, 1L, 2L, 2L, 3L, 3L),
    "the last one continued twice" = c(1L, 2L, 3L, 3L, 3L),
    "a list and the displays" = c(1:3, 1:3),
    "a list and continued displays" = c(1:3, 1L, 1L, 2L, 3L, 3L),
    "the displays and the legends after them" = c(1L, 1L, 2L, 3L, 1:3),
    "a list, the displays and the legends" = c(1:3, 1L, 2L, 2L, 3L, 1:3),
    "a list of some of them" = c(1L, 2L, 1L, 2L, 3L),
    "a list with a gap" = c(2L, 4L, 2L, 4L)
  )
  bad <- list(
    "two swapped" = c(1L, 3L, 2L),
    "the last one first" = c(3L, 1L, 2L),
    "all turned round" = 4:1,
    "six out of order" = c(1L, 4L, 3L, 6L, 2L, 5L),
    "a right list, and S3 S1 S2" = c(1:3, 3L, 1L, 2L),
    "a right list, and S1 S3 S2" = c(1:3, 1L, 3L, 2L),
    "a wrong list, and right displays" = c(1L, 3L, 2L, 1:3),
    "a right list, and S2 S1 S3" = c(1:3, 2L, 1L, 3L),
    "right displays, and wrong legends" = c(1:3, 2L, 1L, 3L),
    "a list, and swapped continued displays" = c(1:3, 2L, 2L, 1L, 1L, 3L),
    "a list of some of them, and wrong displays" = c(1L, 2L, 2L, 1L, 3L),
    "a gap and a swap" = c(1L, 5L, 3L)
  )
  expect_split(good, bad, fails)
})

test_that("the headers of a comparison pass in each correct table, and fail after each swap", {
  set <- c("Unexposed", "Exposed", "Exposed, early")
  fails <- function(x) {
    return(length(sheet_names(matrix(c("Item", x), 1), set)$wrong) > 0)
  }
  u <- "Unexposed"
  e <- "Exposed"
  good <- list(
    "two groups" = c(u, e),
    "sizes" = c("Unexposed (n = 1,204)", "Exposed (n = 88)"),
    "sizes with a share" = c(
      "Unexposed (N = 1204, 93.2%)",
      "Exposed (N = 88, 6.8%)"
    ),
    "measures with a colon" = c(
      "Unexposed: n",
      "Unexposed: %",
      "Exposed: n",
      "Exposed: %"
    ),
    "measures in brackets" = c(
      "Unexposed (n)",
      "Unexposed (%)",
      "Exposed (n)",
      "Exposed (%)"
    ),
    "each measure under two spanners" = rep(
      c("Unexposed: n", "Unexposed: %", "Exposed: n", "Exposed: %"),
      2
    ),
    "groups under two spanners" = c(u, e, u, e),
    "groups with other sizes under two spanners" = c(
      c("Unexposed (n = 10)", "Exposed (n = 12)"),
      c("Unexposed (n = 9)", "Exposed (n = 11)")
    ),
    "another column between" = c(u, "P", e, "Risk ratio"),
    "a line break and a mark" = c("**Unexposed**<br>n = 10", "Exposed^a^"),
    "one group only" = "Exposed, early",
    "no group" = c("n", "Mean")
  )
  bad <- list(
    "two groups" = c(e, u),
    "sizes" = c("Exposed (n = 88)", "Unexposed (n = 1,204)"),
    "the middle of the measures" = c(
      c("Unexposed: n", "Exposed: n"),
      c("Unexposed: %", "Exposed: %")
    ),
    "the middle of the measures in brackets" = c(
      c("Unexposed (n)", "Exposed (n)"),
      c("Unexposed (%)", "Exposed (%)")
    ),
    "the ends of the measures" = c(
      c("Exposed: %", "Unexposed: %"),
      c("Exposed: n", "Unexposed: n")
    ),
    "the first spanner" = c(e, u, u, e),
    "the second spanner" = c(u, e, e, u),
    "the longer name before the shorter" = c("Exposed, early", e),
    "around another column" = c(e, "P", u),
    "with a mark" = c("*Exposed*", "Unexposed^b^"),
    "three measures" = c(
      c("Unexposed: n", "Unexposed: %", "Exposed: n"),
      c("Unexposed: P", "Exposed: %", "Exposed: P")
    )
  )
  expect_split(good, bad, fails)
})

test_that("the rows of a comparison pass in each correct table, and fail after each swap", {
  set <- c("Low", "Middle", "High")
  fails <- function(x) {
    body <- do.call(cbind, x)
    cells <- rbind(rep("Item", ncol(body)), body)
    return(length(sheet_names(cells, set)$wrong) > 0)
  }
  l <- set
  good <- list(
    "three rows" = list(l),
    "a total" = list(c(l, "All")),
    "a reference before" = list(c("Crude", l)),
    "two outcomes as a column" = list(rep(c("A", "B"), each = 3), c(l, l)),
    "two outcomes as rows" = list(c("A", l, "B", l)),
    "an absent level in one group" = list(
      c("A", "A", "B", "B"),
      c("Low", "High", l[2:3])
    ),
    "two levels of groups" = list(
      rep(c("W", "M"), each = 6),
      rep(rep(c("A", "B"), each = 3), 2),
      rep(l, 4)
    ),
    "the level as the group" = list(rep(l, each = 2), rep(c("n", "%"), 3)),
    "a total outside the groups" = list(
      c("A", "A", NA),
      c("Low", "High", "Low")
    ),
    "the same text in a value column" = list(1:3, c("a", "b", "c"), l)
  )
  bad <- list(
    "the first two" = list(l[c(2, 1, 3)]),
    "the last two" = list(l[c(1, 3, 2)]),
    "turned round" = list(rev(l)),
    "with a total" = list(c("High", "Low", "All")),
    "the first outcome" = list(rep(c("A", "B"), each = 3), c(l[c(2, 1, 3)], l)),
    "the second outcome" = list(
      rep(c("A", "B"), each = 3),
      c(l, l[c(1, 3, 2)])
    ),
    "the second outcome as rows" = list(c("A", l, "B", l[c(2, 1, 3)])),
    "beside the end of a group" = list(c("Low", "High", "High", "Low")),
    "a deep group" = list(
      rep(c("W", "M"), each = 4),
      rep(rep(c("A", "B"), each = 2), 2),
      c("Low", "High", "Low", "High", "Low", "High", "High", "Low")
    ),
    "the group column" = list(
      rep(l[c(1, 3, 2)], each = 2),
      rep(c("n", "%"), 3)
    ),
    "a size after the name" = list(c("Middle (n = 3)", "Low (n = 9)"))
  )
  expect_split(good, bad, fails)
})

test_that("the counts of a category pass when they are complete, and fail when they are not", {
  x <- data.frame(
    v = rep(c("edu", "sex"), c(3, 2)),
    level = c("Low", "High", "Missing", "Men", "Women"),
    n = c(6, 4, 0, 3, 7),
    total = 10
  )
  parts <- list(
    n = "n",
    total = "total",
    by = "v",
    part = "level",
    levels = list(edu = c("Low", "High", "Missing"), sex = c("Men", "Women"))
  )
  with <- function(...) return(utils::modifyList(x, list(...)))
  sum_only <- parts[c("n", "total", "by")]
  case <- function(value, p = parts, digits = NULL) {
    return(list(value = value, parts = p, digits = digits))
  }
  fails <- function(k) {
    b <- block(
      function(results) return(results),
      "n_pct",
      digits = k$digits,
      parts = k$parts
    )
    return(!is.null(block_value(b, k$value, "")$error))
  }
  other <- with(n = c(6, 4, 0, 3, 7) * 100, total = 1000)
  good <- list(
    "complete" = case(x),
    "whole numbers as integers" = case(with(n = as.integer(x$n))),
    "rows in another order" = case(x[c(4, 2, 5, 3, 1), ]),
    "another column of text" = case(cbind(x, note = "a")),
    "a total for each group" = case(with(
      n = c(6, 4, 0, 30, 70),
      total = c(10, 10, 10, 100, 100)
    )),
    "a total of 0" = case(with(n = 0, total = 0)),
    "without levels" = case(x[-3, ], sum_only),
    "a level that is not named" = case(rbind(x, list("sex", "Other", 0, 10))),
    "one group" = case(x[1:3, ], parts[c("n", "total")]),
    "digits that keep each count" = case(other, digits = 2),
    "a data.frame with factors" = case(with(
      level = factor(x$level),
      v = factor(x$v)
    ))
  )
  bad <- list(
    "one count too many" = case(with(n = c(7, 4, 0, 3, 7))),
    "missing data left out" = case(x[-3, ]),
    "a level left out" = case(x[-1, ]),
    "a group left out" = case(x[1:3, ]),
    "NA" = case(with(n = c(6, 4, NA, 3, 7))),
    "a masked count" = case(with(n = c("6", "4", "<5", "3", "7"))),
    "a masked count as -1" = case(with(n = c(6, 4, -1, 3, 7))),
    "shares and no counts" = case(with(
      n = c(0.6, 0.4, 0, 0.3, 0.7),
      total = 1
    )),
    "fractions that digits make whole" = case(
      data.frame(n = c(1.2, 8.8), total = 10),
      list(n = "n", total = "total"),
      1
    ),
    "a total that digits make whole" = case(
      data.frame(n = c(1, 9), total = 10.2),
      list(n = "n", total = "total"),
      1
    ),
    "digits that change the sum" = case(
      data.frame(n = c(640, 240, 120), total = 1000),
      list(n = "n", total = "total"),
      1
    ),
    "two totals in a group" = case(with(total = c(10, 11, 10, 10, 10)))
  )
  expect_split(good, bad, fails)
})

# Two drafts with the texts `old` and `new`, whose tables S1, S2, ... have the titles `was`
# and `now`. `caption` gives the text of a caption from its number and its title.
pointer_case <- function(old, was, new = old, now = was, caption = s_table) {
  return(list(
    text = list(old, new),
    titles = list(was, now),
    caption = caption
  ))
}
s_table <- function(i, title) return(paste0("**Table S", i, ".** ", title, "."))
figure_caption <- function(i, title) {
  return(paste0("**Figure ", i, ".** ", title, "."))
}
figure_or_none <- function(i, title) {
  return(ifelse(is.na(title), "A text.", figure_caption(i, title)))
}
figure_bold <- function(i, title) {
  return(paste0("**Figure ", i, ". ", title, ".**"))
}
figure_nature <- function(i, title) {
  return(paste0("**Fig. ", i, " | ", title, ".**"))
}
figure_extended <- function(i, title) {
  return(paste0("**Extended Data Fig. ", i, " | ", title, ".**"))
}
# A list of figures with one text for each, and then the captions.
figure_list <- function(i, title) {
  return(c(figure_nature(i, "As below"), figure_caption(i, title)))
}
table_no_break <- function(i, title) {
  return(sub("Table ", "Table\u00a0", s_table(i, title), fixed = TRUE))
}
figure_s <- function(i, title) return(figure_caption(paste0("S", i), title))
methods_heading <- function(i, title) {
  return(paste0("# Supplementary Methods ", i, ": ", title))
}
figure_image <- function(i, title) {
  return(paste0("![Figure ", i, ". ", title, ".](../a.png)"))
}

pointer_row <- function(k) {
  home <- withr::local_tempdir()
  for (d in 1:2) {
    stem <- paste0("manuscript/built/v001_m0", d, "/resources/paper")
    captions <- k$caption(seq_along(k$titles[[d]]), k$titles[[d]])
    lines <- c(rbind(c(k$text[[d]], captions), ""))
    write_lines(home, paste0(stem, ".md"), lines)
    write_lines(home, paste0(stem, ".qmd"), "x")
  }
  return(rule_pointers_kept(home, checkit::default_scope(home)))
}
pointer_fails <- function(k) return("FAIL" %in% pointer_row(k)$status)
pointer_compared <- function(k) {
  return(!any(grepl("compared with v001_m01: 0 of ", pointer_row(k)$detail)))
}

test_that("a pointer passes in each correct draft, and fails when it stayed behind", {
  t2 <- c("Counts", "Rates")
  t4 <- c("Counts", "Rates", "Risks", "Odds")
  one <- "The counts are in Table S1."
  two <- c(one, "The rates are in Table S2.")
  good <- list(
    "the same draft" = pointer_case(two, t2),
    "a new table before, and new numbers" = pointer_case(
      two,
      t2,
      c("The counts are in Table S2.", "The rates are in Table S3."),
      c("Flow", t2)
    ),
    "two tables changed places, and so did the numbers" = pointer_case(
      two,
      t2,
      c("The counts are in Table S2.", "The rates are in Table S1."),
      rev(t2)
    ),
    "two paragraphs changed places" = pointer_case(
      c("In 2020, see Table S1.", "In 2021, see Table S2."),
      t2,
      c("In 2021, see Table S2.", "In 2020, see Table S1.")
    ),
    "two equal sentences changed places" = pointer_case(
      c("See Table S1.", "A.", "See Table S2."),
      t2,
      c("See Table S2.", "A.", "See Table S1.")
    ),
    "a repeated sentence with one target, after a new table" = pointer_case(
      c("See Table S1.", "A.", "See Table S1."),
      t2,
      c("See Table S2.", "A.", "See Table S2."),
      c("Flow", t2)
    ),
    "a second sentence like the first, with another target" = pointer_case(
      "See Table S1.",
      t2,
      c("See Table S2.", "A.", "See Table S1."),
      rev(t2)
    ),
    "a list in another order" = pointer_case(
      "Tables S1 and S2 show it.",
      t2,
      "Tables S2 and S1 show it."
    ),
    "a list in another order with respectively" = pointer_case(
      "Tables S1 and S2 show counts and rates, respectively.",
      t2,
      "Tables S2 and S1 show counts and rates, respectively."
    ),
    "a repeated list whose copies name other sets" = pointer_case(
      c("See Tables S1 and S2.", "See Tables S3 and S2."),
      t4,
      now = t4[c(1, 3, 2, 4)]
    ),
    "a new title" = pointer_case(two, t2, now = c("Counts by week", "Rates")),
    "a wrong pointer that the author corrected" = pointer_case(
      "The rates are in Table S1.",
      t2,
      "The rates are in Table S2."
    ),
    "a list after its two tables changed places" = pointer_case(
      "Tables S1 and S2 show it.",
      t2,
      now = rev(t2)
    ),
    "a longer list" = pointer_case(
      "Tables S1 and S2 show it.",
      t2,
      "Tables S1 to S3 show it.",
      c("Flow", t2)
    ),
    "a count after a pointer" = pointer_case(
      "In Table S1, 2 women had it.",
      t4,
      "In Table S3, 2 women had it.",
      c("Flow", "Risks", "Counts", "Odds")
    ),
    "a removed table that no text names" = pointer_case(
      one,
      t2,
      now = "Counts"
    ),
    "Fig. and Figure in the two drafts" = pointer_case(
      "See Fig. 1.",
      t2,
      "See Fig. 2.",
      c("Flow", "Counts"),
      figure_caption
    )
  )
  swap <- function(text, caption = s_table, was = t2, now = rev(t2)) {
    return(pointer_case(text, was, now = now, caption = caption))
  }
  last <- t4[c(1, 2, 4, 3)]
  bad <- list(
    "Table S1" = swap(one),
    "a repeated sentence with one target" = swap(c(
      "See Table S1.",
      "A.",
      "See Table S1."
    )),
    "a repeated list in another order" = pointer_case(
      c("See Tables S1 and S2.", "See Tables S2 and S1."),
      t4[1:3],
      now = t4[c(1, 3, 2)]
    ),
    "Fig. 1 with a caption Figure 1" = swap("See Fig. 1.", figure_caption),
    "Figure 1 with a caption Fig. 1" = swap("See Figure 1.", figure_nature),
    "a bold caption" = swap("See Figure 1.", figure_bold),
    "a caption in an image" = swap("The curve (Fig. 2) rose.", figure_image),
    "Figs. 1 and 2" = swap(
      "See Figs. 1 and 2.",
      figure_caption,
      t4,
      t4[c(1, 3, 2, 4)]
    ),
    "the last one of a list with a comma before and" = swap(
      "Tables S1, S2, and S3 show it.",
      s_table,
      t4,
      last
    ),
    "the last one of a list without that comma" = swap(
      "Tables S1, S2 and S3 show it.",
      s_table,
      t4,
      last
    ),
    "the last one of a range" = swap(
      "Tables S1–S3 show it.",
      s_table,
      t4,
      last
    ),
    "the last one of a range with to" = swap(
      "Tables S1 to S3 show it.",
      s_table,
      t4,
      last
    ),
    "a word for the supplement" = swap("See Supplementary Table 1."),
    "in bold" = swap("The counts are in **Table S1**."),
    "in brackets after a decimal" = swap("It rose by 1.2 (Table S1)."),
    "the number in bold" = swap("See Table **S1**."),
    "a no-break space" = swap("See Table\u00a0S1.", table_no_break),
    "a table and its number with and" = swap(
      "Table S1 and S2 show it.",
      was = t4,
      now = t4[c(1, 3, 2, 4)]
    ),
    "Fig. S1 and S2" = swap(
      "Fig. S1 and S2 show it.",
      figure_s,
      t4,
      t4[c(1, 3, 2, 4)]
    ),
    "Figs without a full stop" = swap(
      "Figs 1 and 2 show it.",
      figure_caption,
      t4,
      t4[c(1, 3, 2, 4)]
    ),
    "ED Fig." = swap("See ED Fig. 1.", figure_extended),
    "Supplementary Methods" = swap(
      "See Supplementary Methods 1.",
      methods_heading
    ),
    "a caption after a list of figures" = swap("See Fig. 1.", figure_list),
    "two panels of one figure" = swap(
      "Figs. 1a and 1b show it.",
      figure_caption
    ),
    "a panel" = swap("See Fig. 1a.", figure_caption),
    "a new table before, and an old number" = pointer_case(
      one,
      t2,
      now = c("Flow", t2)
    ),
    "a removed table" = pointer_case(one, t2, now = "Rates"),
    "a wrong new number" = pointer_case(
      one,
      t4,
      "The counts are in Table S3.",
      c("Flow", "Counts", "Rates", "Risks")
    )
  )
  expect_split(good, bad, pointer_fails)
  # What nothing can tell for sure is not compared.
  left_out <- list(
    "a list without captions, after a new figure" = pointer_case(
      "Figures 1 and 2 show it.",
      character(0),
      "Figures 2 and 3 show it."
    ),
    "a list with one title twice, in another order" = pointer_case(
      "Tables S1, S2, and S3 show it.",
      c("Counts", "Counts", "Rates"),
      now = c("Rates", "Counts", "Counts")
    ),
    "a heading that got its title, and a new one without" = pointer_case(
      "See Supplementary Methods 1.",
      "",
      now = c("Counts", ""),
      caption = methods_heading
    ),
    "a corrected pointer, and a new table with the old title" = pointer_case(
      "See Table S1.",
      t4[1:3],
      "See Table S2.",
      c(t4[1:3], "Counts")
    ),
    "a corrected pointer to a title that another table lost" = pointer_case(
      "See Table S1.",
      c("Counts", "Rates", "Rates"),
      "See Table S2.",
      c("Counts", "Rates", "Risks")
    ),
    "a figure that lost its caption" = pointer_case(
      "See Figure 1.",
      "Counts",
      now = c(NA, "Counts"),
      caption = figure_or_none
    ),
    "a sentence that starts with a number, after a new result" = pointer_case(
      "We enrolled 200 patients. 30-day mortality was higher (Table S1).",
      t2,
      "We enrolled 210 patients. 30-day mortality was higher (Table S1).",
      rev(t2)
    ),
    "a swap, and a new table with the old title" = pointer_case(
      "See Table S1.",
      t2,
      now = c("Rates", "Counts", "Counts")
    ),
    "one of a list, with one title twice" = pointer_case(
      "Tables S1 and S2 show it.",
      c("Counts", "Counts", "Rates"),
      now = c("Counts", "Rates", "Counts")
    ),
    "two titles moved, and one was there twice" = pointer_case(
      "See Tables S1 and S2.",
      c("Counts", "Counts", "Rates"),
      now = c("Risks", "Counts", "Counts")
    ),
    "a figure that got its caption" = pointer_case(
      "See Figure 1.",
      c(NA, "Counts"),
      now = "Counts",
      caption = figure_or_none
    ),
    "a list with a figure that lost its caption" = pointer_case(
      "See Figures 1 and 2.",
      t4[1:3],
      "See Figures 2 and 1.",
      c(NA, "Risks", "Rates"),
      figure_or_none
    ),
    "other words before an abbreviation and a number" = pointer_case(
      "Adults received a max. 5 mg daily (Table S1).",
      t2,
      "Children received a max. 5 mg daily (Table S1).",
      rev(t2)
    ),
    "one figure with two panels, and then two figures" = pointer_case(
      "Figs. 1a and 1b show it.",
      t2,
      "Figs. 1a and 2b show it.",
      caption = figure_caption
    )
  )
  expect_split(left_out, bad, pointer_compared)
})

test_that("the output folder passes each correct name, and fails a workbook or a sheet of no display", {
  fails <- function(k) {
    home <- withr::local_tempdir()
    out <- "results/v001/output"
    for (f in k$files) {
      write_lines(home, file.path(out, f), "")
    }
    for (book in names(k$books)) {
      write_xlsx_sheets(home, file.path(out, book), k$books[[book]])
    }
    found <- rule_display_numbering(home, checkit::default_scope(home))
    return("FAIL" %in% found$status)
  }
  files <- function(...) return(list(files = c(...)))
  tables <- function(..., book = "tables.xlsx") {
    return(list(books = stats::setNames(list(c(...)), book)))
  }
  data_book <- "data_behind_figures.xlsx"
  good <- list(
    "a table" = tables("tab_1_weekly"),
    "a table of the supplement" = tables(
      "tab_1_a",
      "tab_s1_codes",
      "tab_ed2_x"
    ),
    "a name with digits" = tables("tab_10_step_2"),
    "fake values" = tables("tab_1_weekly", book = "fake_data_tables.xlsx"),
    "a figure and its data" = c(
      files("fig_1_curve.png"),
      tables("fig_1_curve", book = data_book)
    ),
    "a figure of two sheets" = c(
      files("fig_1_curve.pdf"),
      tables("fig_1_curve.a", "fig_1_curve.b", book = data_book)
    ),
    "a table made by hand" = files("tab_2_codes_external.txt"),
    "a table made by hand, with its image" = files(
      "tab_2_codes_external.txt",
      "tab_2_codes.png"
    ),
    "a text file nonum_" = files("nonum_log.txt", "nonum_list.csv"),
    "an image nonum_" = files("nonum_check.png", "nonum_plot.pdf")
  )
  bad <- list(
    "a number alone" = tables("tab_1"),
    "a number alone beside a name" = tables("tab_1_weekly", "tab_s1"),
    "a capital letter" = tables("tab_1_Weekly"),
    "no number" = tables("tab_weekly"),
    "the default name of Excel" = tables("tab_1_weekly", "Sheet1"),
    "a sheet nonum_" = tables("tab_1_weekly", "nonum_check"),
    "a sheet nonum_ of the figure data" = c(
      files("fig_1_curve.png"),
      tables("fig_1_curve", "nonum_raw", book = data_book)
    ),
    "a workbook nonum_" = files("nonum_check.xlsx"),
    "a workbook nonum_ of fake values" = files("fake_data_nonum_check.xlsx"),
    "a workbook nonum_ of another program" = files("nonum_check.ods"),
    "another workbook" = files("extra.xlsx"),
    "a sheet of data without its figure" = tables(
      "fig_1_curve",
      book = data_book
    )
  )
  expect_split(good, bad, fails)
})

test_that("the values of the blocks stay current after each change that moves or numbers a block, and no other", {
  dir <- withr::local_tempdir()
  file <- file.path(dir, "blocks.R")
  path <- file.path(dir, "blocks.qs2")
  results <- file.path(dir, "results.qs2")
  one <- function(name, what, more = "") {
    return(paste0(
      name,
      " = writeit::block(function(results) twice(results$",
      what,
      "), \"ci\"",
      more,
      ")"
    ))
  }
  code <- function(..., helper = "twice <- function(d) return(rbind(d, d))") {
    return(c(
      helper,
      paste0("blocks <- list(", paste(c(...), collapse = ", "), ")")
    ))
  }
  a <- one("a", "x")
  b <- one("b", "y")
  d <- one("d", "z", ", digits = 2")
  writeLines(code(a, b, d), file)
  write_test_results(
    results,
    list(
      x = data.frame(est = 1),
      y = data.frame(est = 2),
      z = data.frame(est = 3)
    )
  )
  make_blocks(results, file, path, home = dir)
  # The values came from a server.
  unlink(results)
  fails <- function(lines) {
    writeLines(lines, file)
    return(tryCatch(
      {
        read_blocks(path, file, blocks_only = TRUE)
        FALSE
      },
      error = function(e) return(TRUE)
    ))
  }
  sheet <- function(name) {
    return(paste0(", table = writeit::table_sheet(\"", name, "\")"))
  }
  note <- "n = writeit::block(figure = writeit::external(\"fig_1_n\", \"A note.\"))"
  good <- list(
    "no change" = code(a, b, d),
    "the first two swapped" = code(b, a, d),
    "the last one first" = code(d, a, b),
    "turned round" = code(d, b, a),
    "a comment" = c("# The blocks.", code(b, a, d)),
    "a table" = code(one("a", "x", sheet("tab_1_a")), b, d),
    "two new table numbers and a move" = code(
      one("b", "y", sheet("tab_1_b")),
      one("a", "x", sheet("tab_2_a")),
      d
    ),
    "another format" = code(sub("\"ci\"", "\"p\"", a), b, d),
    "a new block without a value" = code(note, a, b, d),
    "a new block without a value, and a move" = code(d, note, b, a),
    "items" = code(d, one("a", "x", ", items = \"guide:1a\""), b)
  )
  bad <- list(
    "a new block" = code(a, b, d, one("e", "x")),
    "a removed block" = code(a, b),
    "a removed block and a move" = code(d, a),
    "a renamed block" = code(one("e", "x"), b, d),
    "two names swapped" = code(one("b", "x"), one("a", "y"), d),
    "two functions swapped" = code(one("a", "y"), one("b", "x"), d),
    "another value" = code(one("a", "z"), b, d),
    "another value and a move" = code(b, one("a", "z"), d),
    "other digits" = code(a, b, one("d", "z", ", digits = 3")),
    "no digits, and a move" = code(one("d", "z"), a, b),
    "another helper" = code(a, b, d, helper = "twice <- function(d) return(d)"),
    "new parts" = code(
      one("a", "x", ", parts = list(n = \"est\", total = \"est\")"),
      b,
      d
    )
  )
  expect_split(good, bad, fails)
})
