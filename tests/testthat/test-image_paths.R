# The rule image_paths: each image of a draft is a file at the top of the draft.

# The project of the article with the image line `image` in its .qmd file, built.
image_project <- function(
  image,
  setup = function(home) return(NULL),
  env = parent.frame()
) {
  home <- withr::local_tempdir(.local_envir = env)
  write_path_sources(home)
  qmd <- sub(
    "![Figure 1. The curve.](../fig_1_curve.png)",
    image,
    path_qmd,
    fixed = TRUE
  )
  write_lines(home, file.path(path_draft, "resources/manuscript.qmd"), qmd)
  write_path_results(home)
  make_path_blocks(home)
  draw_path_blocks(home)
  setup(home)
  build_path_draft(home, render = knitr_render)
  return(home)
}

image_source <- paste0(path_draft, "/resources/manuscript.qmd")

test_that("an old figure that the .qmd reads from resources/ or from another draft fails check_all() after a full rebuild with new results", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  figure <- "results/v001/output/fig_1_curve.png"
  copies <- c(
    "fig_1_curve.png" = paste0(path_draft, "/resources/fig_1_curve.png"),
    "../../v000_m09/fig_1_curve.png" = "manuscript/built/v000_m09/fig_1_curve.png"
  )
  for (image in names(copies)) {
    home <- image_project(
      paste0("![Figure 1. The curve.](", image, ")"),
      function(home) {
        to <- file.path(home, copies[[image]])
        dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
        return(file.copy(file.path(home, figure), to))
      }
    )
    old <- tools::md5sum(file.path(home, figure))[[1]]
    # New results, and each step of the article after them.
    results <- file.path(home, "results/v001/results.qs2")
    x <- qs2::qs_read(results)
    x$curve$surv[4] <- 0.1
    qs2::qs_save(x, results)
    make_path_blocks(home)
    draw_path_blocks(home)
    build_path_draft(home, render = knitr_render)
    expect_false(tools::md5sum(file.path(home, figure))[[1]] == old)
    pictures <- docx_pictures(file.path(home, path_draft, "manuscript.docx"))
    expect_identical(pictures$md5[[1]], old)
    found <- path_findings(home)
    checkit::expect_rule_red("image_paths", found)
    expect_identical(
      path_fails(found),
      paste("image_paths", image_source),
      info = image
    )
    expect_match(
      found$detail[found$rule == "image_paths"],
      paste0("the image \"", image, "\" is not a file at the top of the draft"),
      fixed = TRUE
    )
  }
})

test_that("image_paths passes the copy at the top of the draft, and fails an absent image, an image of a chunk and another file in its place", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  faults <- function(home) return(rule_image_paths(home, list())$detail)
  home <- image_project(
    "![Figure 1. A \\[95% CI\\] curve.](../fig_1_curve.png){width=50%}"
  )
  expect_identical(nrow(rule_image_paths(home, list())), 0L)
  checkit::expect_rule_green("image_paths", path_findings(home))
  # The file at the top is not the one in the Word file.
  write_image(home, file.path(path_draft, "fig_1_curve.png"))
  expect_identical(
    faults(home),
    paste0(
      image_source,
      ": manuscript.docx holds another image than ../fig_1_curve.png is now"
    )
  )
  # Pandoc leaves an absent image out of the Word file.
  home <- image_project("![Figure 1. The curve.](../fig_7_gone.png)")
  expect_match(
    faults(home),
    "the image \"../fig_7_gone.png\" is not",
    fixed = TRUE
  )
  # A chunk that draws gives an image that no block declares.
  home <- image_project("```{r}\nplot(1)\n```")
  expect_match(faults(home), "the image \"figure/unnamed-chunk", fixed = TRUE)
  # A path through a variable counts too, because the rule reads the render.
  home <- image_project(
    "```{r}\nknitr::include_graphics(file.path(\"figs\", \"a.png\"))\n```",
    function(home) {
      return(write_image(home, file.path(path_draft, "resources/figs/a.png")))
    }
  )
  expect_match(faults(home), "the image \"figs/a.png\" is not", fixed = TRUE)
  # A source without its render.
  unlink(file.path(home, path_draft, "manuscript.docx"))
  expect_match(faults(home), "there is no rendered manuscript.docx", fixed = TRUE)
  writeLines("x", file.path(home, path_draft, "manuscript.docx"))
  expect_match(
    faults(home),
    "R cannot read the pictures of manuscript.docx",
    fixed = TRUE
  )
})

test_that("with Quarto, image_paths finds each way to name an image", {
  skip_if_not(nzchar(Sys.which("quarto")), "quarto is not on the PATH")
  home <- withr::local_tempdir()
  resources <- file.path(path_draft, "resources")
  for (f in c(
    "fig_1_a.png",
    "resources/b.png",
    "resources/c.png",
    "resources/d.png",
    "resources/e.png"
  )) {
    write_image(home, file.path(path_draft, f))
  }
  write_lines(
    home,
    file.path(resources, "manuscript.qmd"),
    c(
      "---",
      "engine: knitr",
      "format: {docx: default, gfm: default}",
      "---",
      "",
      "![Figure 1. A [95% CI] x.](../fig_1_a.png){width=50%}",
      "",
      "![b][ref] and <img src=\"c.png\">.",
      "",
      "[ref]: b.png",
      "",
      "```{r}",
      "knitr::include_graphics(paste0(\"d\", \".png\"))",
      "```",
      "",
      "::: {.content-visible when-format=\"docx\"}",
      "![e](e.png)",
      ":::"
    )
  )
  folder <- file.path(home, resources)
  utils::capture.output(quarto_render("manuscript.qmd", folder), type = "message")
  file.rename(
    file.path(folder, "manuscript.docx"),
    file.path(home, path_draft, "manuscript.docx")
  )
  found <- rule_image_paths(home, list())
  shown <- sub("^.*the image \"([^\"]*)\".*$", "\\1", found$detail)
  expect_setequal(shown, c("b.png", "c.png", "d.png", "e.png"))
})

test_that("with Quarto, render_built() stops on an absent image, also in a part for Word only and when the header hides the messages", {
  skip_if_not(nzchar(Sys.which("quarto")), "quarto is not on the PATH")
  home <- withr::local_tempdir()
  write_path_sources(home)
  write_path_results(home)
  make_path_blocks(home)
  draw_path_blocks(home)
  headers <- c(
    "format: {docx: default, gfm: default}",
    "format: {docx: default, gfm: default}\nverbosity: ERROR",
    "format: {docx: {verbosity: ERROR}, gfm: default}",
    "format: {docx: {quiet: true}, gfm: default}"
  )
  build <- function(header, image) {
    write_lines(
      home,
      file.path(path_draft, "resources/manuscript.qmd"),
      c(
        "---",
        "engine: knitr",
        header,
        "---",
        "",
        "Text.",
        "",
        "::: {.content-visible when-format=\"docx\"}",
        paste0("![Figure 1. The curve.](../", image, ")"),
        ":::"
      )
    )
    return(utils::capture.output(
      render_path_draft(home, quarto_render),
      type = "message"
    ))
  }
  gone <- "a_long_name_of_an_image_that_nobody_drew_for_this_paper_and_that_is_absent.png"
  for (header in headers) {
    expect_error(
      build(header, gone),
      paste0("The render of manuscript.qmd found no image ../", gone, "."),
      fixed = TRUE
    )
    expect_false(file.exists(file.path(home, path_draft, "manuscript.docx")))
  }
  expect_error(
    build(headers[1], "fake_data_fig_1_curve.png"),
    "Correct the path in the .qmd file. The same folder has ../fig_1_curve.png.",
    fixed = TRUE
  )
  expect_no_error(build(headers[1], "fig_1_curve.png"))
  expect_identical(nrow(rule_image_paths(home, list())), 0L)
})

test_that("the message on an absent image names the file with or without the prefix of fake values", {
  home <- withr::local_tempdir()
  write_lines(home, "draft/fake_data_fig_1_curve.png", "x")
  write_lines(home, "draft/fig_2_flow.png", "x")
  write_lines(home, "draft/resources/a.qmd", "x")
  hint <- function(...) {
    return(other_values_hint(c(...), file.path(home, "draft/resources")))
  }
  end <- paste(
    ". The name of a file of fake values starts with fake_data_, and that of real",
    "values does not."
  )
  expect_identical(
    hint("../fig_1_curve.png"),
    paste0(" The same folder has ../fake_data_fig_1_curve.png", end)
  )
  expect_identical(
    hint("../fake_data_fig_2_flow.png"),
    paste0(" The same folder has ../fig_2_flow.png", end)
  )
  expect_identical(
    hint("../fig_1_curve.png", "../none.png", "../fake_data_fig_2_flow.png"),
    paste0(
      " The same folder has ../fake_data_fig_1_curve.png and ../fig_2_flow.png",
      end
    )
  )
  # A file of another folder does not count.
  expect_identical(hint("fig_1_curve.png"), "")
  expect_identical(hint("../none.png"), "")
})

test_that("absent_resources() gives the path of each message once, also with a line break in it", {
  expect_identical(
    absent_resources(c(
      "[INFO] Running filter a.lua",
      "[WARNING] Could not fetch resource ../a.png: replacing image with description",
      "[WARNING] Could not fetch resource",
      "  ../b.png: replacing image with",
      "  description",
      "[WARNING] Could not fetch resource ../a.png: replacing image with description"
    )),
    c("../a.png", "../b.png")
  )
  expect_identical(absent_resources("Output created: manuscript.docx"), character(0))
})

test_that("md_images() gives the path of each image, and no link and no code block", {
  file <- withr::local_tempfile(fileext = ".md")
  writeLines(
    c(
      "![A \\[95% CI\\] [link](x.html) b](../a.png) and ![](<b c.png>)",
      "![two",
      "lines](d.png \"title\")",
      "<img src=\"e.png\" width=\"5\"/> [no](f.png) \\![no](g.png)",
      "```",
      "![no](h.png)",
      "```"
    ),
    file
  )
  expect_setequal(md_images(file), c("../a.png", "b c.png", "d.png", "e.png"))
})

test_that("image_paths gives SKIP without a draft and without a .qmd file, and leaves out a folder a.qmd", {
  home <- withr::local_tempdir()
  expect_identical(rule_image_paths(home, list())$detail, "there is no draft")
  dir.create(file.path(home, path_draft, "resources/a.qmd"), recursive = TRUE)
  found <- rule_image_paths(home, list())
  expect_identical(found$status, "SKIP")
  expect_match(found$detail, "has no .qmd file in resources/", fixed = TRUE)
})

test_that("with Quarto, image_paths fails an old image whose bytes are those of another file of the draft, and an image of a wrong folder with the bytes of the right one", {
  skip_without_quarto()
  home <- withr::local_tempdir()
  resources <- file.path(path_draft, "resources")
  write_image(home, file.path(path_draft, "a.png"), "red")
  write_image(home, file.path(path_draft, "b.png"), "red")
  write_image(home, file.path(resources, "a.png"), "red")
  render <- function(body) {
    header <- c("---", "format: {docx: default, gfm: {wrap: none}}", "---", "")
    write_lines(home, file.path(resources, "manuscript.qmd"), c(header, body))
    folder <- file.path(home, resources)
    utils::capture.output(quarto_render("manuscript.qmd", folder), type = "message")
    file.rename(file.path(folder, "manuscript.docx"), file.path(home, path_draft, "manuscript.docx"))
    return(rule_image_paths(home, list())$detail)
  }
  expect_identical(render(c("![Figure 1. A.](../a.png)", "", "![Figure 2. B.](../b.png)")), character(0))
  # The Word file has the old bytes of a.png, which are those of b.png.
  write_image(home, file.path(path_draft, "a.png"), "blue")
  expect_identical(
    rule_image_paths(home, list())$detail,
    paste0(image_source, ": manuscript.docx holds another image than ../a.png is now")
  )
  # Only the Word file has this image, and its folder is wrong.
  write_image(home, file.path(path_draft, "a.png"), "red")
  only_word <- c("::: {.content-visible when-format=\"docx\"}", "![Figure 1. A.](a.png)", ":::")
  expect_match(render(only_word), "the image \"a.png\" is not a file at the top of the draft", fixed = TRUE)
})
