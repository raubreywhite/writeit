# The rules no_plot_title, no_plot_subtitle and no_plot_caption. The cases
# of test-rules_2026_11_25.R of pbn 2026.12.20 keep their inputs. The rules
# read the files of `files$code`; each case gives the files that pbn reads
# there. Two blocks of that file test the rule sets of pbn, and have no
# case here: the levels of the set, and a set without the rules.

plot_rules <- c("no_plot_title", "no_plot_subtitle", "no_plot_caption")

# A functions file with a figure that has a title, a subtitle and a
# caption, in each way that the rules know.
figure_lines <- c(
  "make_figure <- function(d, dir) {",
  "  q <- ggplot2::ggplot(d) + ggplot2::ggtitle(\"Risk\")",
  "  q <- q + ggtitle(\"Risk\", \"By group\")",
  "  q <- q + ggplot2::labs(title = \"Risk\", subtitle = \"By group\", caption = \"Fake\")",
  "  q <- q + labs(x = \"Group\", caption = \"Fake\")",
  "  q <- patchwork::wrap_plots(q, q) + patchwork::plot_annotation(\"Risk\", caption = \"Fake\")",
  "  q <- q + plot_annotation(subtitle = \"By group\", tag_levels = \"A\")",
  "  q$labels$title <- \"Risk\"",
  "  \"By group\" -> q$labels$subtitle",
  "  q$labels$caption = \"Fake\"",
  "  return(q)",
  "}"
)

# A functions file with figures that the rules pass.
figure_pass_lines <- c(
  "make_figure <- function(d, dir) {",
  "  q <- ggplot2::ggplot(d)",
  "  q <- q + ggplot2::labs(x = \"Group\", y = \"Risk\", colour = \"Sex\", tag = \"A\")",
  "  q <- q + ggplot2::labs(title = NULL, subtitle = NULL, caption = NULL)",
  "  q <- q + ggtitle(NULL)",
  "  q <- q + patchwork::plot_annotation(tag_levels = \"A\", title = NULL)",
  "  q <- q + ggplot2::theme(",
  "    plot.title = ggplot2::element_text(),",
  "    plot.subtitle = ggplot2::element_blank(),",
  "    plot.caption = ggplot2::element_blank()",
  "  )",
  "  q$labels$title <- NULL",
  "  q$labels$x <- \"Group\"",
  "  # labs(title = \"Risk\") in a comment does not count.",
  "  note <- \"ggtitle('Risk')\"",
  "  tab <- knitr::kable(d, caption = \"Table 1\")",
  "  other <- gt::tab_header(gt::gt(d), title = \"Risk\", subtitle = \"By group\")",
  "  mine <- mypkg::labs(title = \"Risk\", caption = \"Fake\")",
  "  return(list(q, note, tab, other, mine))",
  "}"
)

# The function of the rule `rule`.
plot_rule_fn <- function(rule) {
  return(get(paste0("rule_", rule)))
}

# The findings of the rule `rule` in `home` for the code files `code`, with
# the row names 1, 2, ...
plot_rows <- function(rule, home, code) {
  out <- plot_rule_fn(rule)(home, list(code = code))
  rownames(out) <- NULL
  return(out)
}

# The FAIL rows of the rule `rule` with the details `details`, each with
# the path before its first ":".
plot_fails <- function(rule, details) {
  return(data.frame(
    rule = rep(rule, length(details)),
    status = rep("FAIL", length(details)),
    path = sub(":.*$", "", details),
    detail = details
  ))
}

# The findings of checkit::folder_findings() in `home` for the three rules,
# each with the code files `code`, the config lines `config`, the PASS
# detail of pbn and the fix "fix".
plot_checkit <- function(home, code, config = "extends: checkit_2026_01_01") {
  sets <- withr::local_tempdir()
  writeLines(
    c("packages: {stats: 0.0.1}", paste0(plot_rules, ": fail")),
    file.path(sets, "checkit_2026_01_01.yml")
  )
  writeLines(config, file.path(home, "checkit.yml"))
  rules <- lapply(plot_rules, function(rule) {
    element <- sub("^no_plot_", "", rule)
    return(checkit::rule(
      fn = function(path, files) {
        return(plot_rule_fn(rule)(path, list(code = code)))
      },
      pass_detail = paste(
        "no .R file outside the older versions gives a figure a",
        element
      ),
      fix = "fix"
    ))
  })
  names(rules) <- plot_rules
  return(checkit::folder_findings(home, rules = rules, sets = sets))
}

test_that("a project without a figure text passes every rule", {
  home <- withr::local_tempdir()
  write_lines(home, "v01_functions/figure.R", figure_pass_lines)
  for (rule in plot_rules) {
    expect_identical(
      plot_rows(rule, home, "v01_functions/figure.R"),
      plot_fails(rule, character(0))
    )
  }
  found <- plot_checkit(home, "v01_functions/figure.R")
  expect_identical(
    found$detail[found$rule %in% plot_rules],
    c(
      "no .R file outside the older versions gives a figure a title",
      "no .R file outside the older versions gives a figure a subtitle",
      "no .R file outside the older versions gives a figure a caption"
    )
  )
})

test_that("the rules match the arguments of a call as R does: by name, by a part of a name and by position", {
  home <- withr::local_tempdir()
  write_lines(
    home,
    "adhoc/sketch.R",
    c(
      "a <- patchwork::plot_annotation(tit = \"Risk\")",
      "b <- ggplot2::ggtitle(sub = \"By group\", \"Risk\")",
      "c <- ggplot2::labs(tit = \"Risk\", \"Risk\")",
      "d <- plot_annotation(NULL, \"By group\", \"Fake\")",
      "e <- ggplot2::labs(..., caption = \"Fake\")",
      "f <- ggplot2::labs(title = \"Risk\", no_such = 1, title = 2)"
    )
  )
  expect_identical(
    plot_rows("no_plot_title", home, "adhoc/sketch.R"),
    plot_fails(
      "no_plot_title",
      c(
        "adhoc/sketch.R:1: patchwork::plot_annotation(title = ...)",
        "adhoc/sketch.R:2: ggplot2::ggtitle(label = ...)"
      )
    )
  )
  expect_identical(
    plot_rows("no_plot_subtitle", home, "adhoc/sketch.R"),
    plot_fails(
      "no_plot_subtitle",
      c(
        "adhoc/sketch.R:2: ggplot2::ggtitle(subtitle = ...)",
        "adhoc/sketch.R:4: plot_annotation(subtitle = ...)"
      )
    )
  )
  expect_identical(
    plot_rows("no_plot_caption", home, "adhoc/sketch.R"),
    plot_fails(
      "no_plot_caption",
      c(
        "adhoc/sketch.R:4: plot_annotation(caption = ...)",
        "adhoc/sketch.R:5: ggplot2::labs(caption = ...)"
      )
    )
  )
})

test_that("no_plot_title, no_plot_subtitle and no_plot_caption fail each place that sets their element, and pass NULL, other arguments, theme elements and other functions", {
  home <- withr::local_tempdir()
  code <- "v01_functions/figure.R"
  write_lines(home, code, figure_lines)
  expect_identical(
    plot_rows("no_plot_title", home, code),
    plot_fails(
      "no_plot_title",
      c(
        "v01_functions/figure.R:2: ggplot2::ggtitle(label = ...)",
        "v01_functions/figure.R:3: ggtitle(label = ...)",
        "v01_functions/figure.R:4: ggplot2::labs(title = ...)",
        "v01_functions/figure.R:6: patchwork::plot_annotation(title = ...)",
        "v01_functions/figure.R:8: q$labels$title <- ..."
      )
    )
  )
  expect_identical(
    plot_rows("no_plot_subtitle", home, code),
    plot_fails(
      "no_plot_subtitle",
      c(
        "v01_functions/figure.R:3: ggtitle(subtitle = ...)",
        "v01_functions/figure.R:4: ggplot2::labs(subtitle = ...)",
        "v01_functions/figure.R:7: plot_annotation(subtitle = ...)",
        "v01_functions/figure.R:9: ... -> q$labels$subtitle"
      )
    )
  )
  expect_identical(
    plot_rows("no_plot_caption", home, code),
    plot_fails(
      "no_plot_caption",
      c(
        "v01_functions/figure.R:4: ggplot2::labs(caption = ...)",
        "v01_functions/figure.R:5: labs(caption = ...)",
        "v01_functions/figure.R:6: patchwork::plot_annotation(caption = ...)",
        "v01_functions/figure.R:10: q$labels$caption = ..."
      )
    )
  )
  found <- plot_checkit(home, code)
  for (rule in plot_rules) {
    checkit::expect_rule_red(rule, found)
  }
  # The same figure without its texts passes each rule.
  write_lines(home, code, figure_pass_lines)
  found <- plot_checkit(home, code)
  expect_identical(found$status[found$rule %in% plot_rules], rep("PASS", 3))
  for (rule in plot_rules) {
    checkit::expect_rule_green(rule, found)
  }
})

test_that("each rule reads the files of files$code, and not a file that R cannot parse", {
  home <- withr::local_tempdir()
  write_lines(home, "v01_one_file.R", "q <- ggplot2::labs(title = \"Risk\")")
  write_lines(home, "adhoc/broken.R", c("labs(title = \"Risk\"", "x <- ("))
  write_lines(home, "manuscript/built/v01/figure.R", "q <- ggtitle(\"Risk\")")
  # The code files of pbn leave out the file of a one-file version.
  code <- c("manuscript/built/v01/figure.R", "adhoc/broken.R")
  expect_identical(
    plot_rows("no_plot_title", home, code),
    plot_fails(
      "no_plot_title",
      "manuscript/built/v01/figure.R:1: ggtitle(label = ...)"
    )
  )
})

test_that("the config turns each rule off on its own, and allows a path for each", {
  home <- withr::local_tempdir()
  code <- "v01_functions/figure.R"
  write_lines(home, code, figure_lines)
  found <- plot_checkit(
    home,
    code,
    c(
      "extends: checkit_2026_01_01",
      "rules:",
      "  no_plot_title: off",
      "  no_plot_subtitle: warn",
      "allow:",
      "  no_plot_caption: [v01_functions/figure.R]"
    )
  )
  expect_identical(
    found[found$rule == "no_plot_title", c("status", "detail")],
    data.frame(status = "OFF", detail = "off in checkit.yml"),
    ignore_attr = TRUE
  )
  expect_identical(
    unique(found$status[found$rule == "no_plot_subtitle"]),
    "WARN"
  )
  caption <- found$detail[found$rule == "no_plot_caption"]
  expect_identical(
    unique(found$status[found$rule == "no_plot_caption"]),
    "WARN"
  )
  expect_identical(
    caption[1],
    "v01_functions/figure.R:4: ggplot2::labs(caption = ...) (allowed). Fix: fix."
  )
  # An allowed path of a rule that is off matches no finding.
  found <- plot_checkit(
    home,
    code,
    c(
      "extends: checkit_2026_01_01",
      "rules:",
      "  no_plot_title: off",
      "  no_plot_subtitle: off",
      "  no_plot_caption: off",
      "allow:",
      "  no_plot_title: [v01_functions/figure.R]"
    )
  )
  expect_identical(found$status[found$rule %in% plot_rules], rep("OFF", 3))
  expect_identical(
    found$detail[found$rule == "allow"],
    paste0(
      "checkit.yml: the entry allow: no_plot_title: v01_functions/figure.R ",
      "matches no finding, because the rule is off. Fix: remove the entry ",
      "from checkit.yml."
    )
  )
})
