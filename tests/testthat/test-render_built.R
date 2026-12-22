# render_built(): the render of <folder>/resources/*.qmd and the move of the
# .docx files to the top of <folder>. The 6 cases of the tests of pbn
# 2026.12.20, with their inputs. pbn takes a version; writeit takes the
# draft folder.

# The draft folder of local_built_home(), relative to its home.
draft <- "manuscript/built/v01"

# A project folder with manuscript/built/v01/resources/, deleted when the
# calling test ends. Returns the project folder.
local_built_home <- function(env = parent.frame()) {
  home <- tempfile("writeitbuilt")
  dir.create(file.path(home, "manuscript", "built", "v01", "resources"), recursive = TRUE)
  withr::defer(unlink(home, recursive = TRUE), envir = env)
  home <- normalizePath(home, winslash = "/")
  dir.create(file.path(home, "output"))
  writeLines(
    "blocks <- list(a = writeit::block(function(results) results$a, \"ci\"))",
    file.path(home, "blocks.R")
  )
  write_stamped(
    list(a = data.frame(est = 1, lo = 0, hi = 2)),
    file.path(home, "blocks.qs2"),
    file.path(home, "blocks.R")
  )
  return(home)
}

# render_built_with() on the draft `folder` of `home` with the blocks of
# local_built_home() and no manifest.
render_test <- function(folder, home, render) {
  return(render_built_with(
    folder,
    "blocks.R",
    "blocks.qs2",
    "output",
    NULL,
    home,
    NULL,
    render
  ))
}

# A fake render as Quarto does it: it writes <stem>.docx and <stem>.md of
# the .qmd file `file` in `folder`, and returns `status`. It also writes
# stray.docx, and changes the lock file, which have no .qmd file and never
# move. `seen` records each call.
fake_render <- function(seen, status = 0L) {
  return(function(file, folder) {
    seen$calls <- c(seen$calls, paste(file, folder))
    stem <- sub("\\.qmd$", "", file)
    writeLines(paste("new", stem), file.path(folder, paste0(stem, ".docx")))
    writeLines(stem, file.path(folder, paste0(stem, ".md")))
    writeLines("stray", file.path(folder, "stray.docx"))
    writeLines("lock 2", file.path(folder, "~$a.docx"))
    return(status[min(length(seen$calls), length(status))])
  })
}

test_that("render_built moves <stem>.docx of each rendered <stem>.qmd to the top, overwrites, and leaves reference.docx, a lock file, a stray .docx and the sources", {
  home <- local_built_home()
  built <- file.path(home, "manuscript", "built", "v01")
  res <- file.path(built, "resources")
  writeLines("a", file.path(res, "a.qmd"))
  writeLines("b", file.path(res, "b.qmd"))
  writeLines("styles", file.path(res, "reference.docx"))
  writeLines("lock", file.path(res, "~$a.docx"))
  writeLines("older", file.path(res, "older.docx"))
  writeLines("old top", file.path(built, "a.docx"))
  seen <- new.env()
  seen$calls <- character(0)
  moved <- withVisible(render_test(draft, home, fake_render(seen)))
  expect_false(moved$visible)
  expect_identical(moved$value, file.path(built, c("a.docx", "b.docx")))
  expect_identical(seen$calls, paste(c("a.qmd", "b.qmd"), res))
  expect_identical(readLines(file.path(built, "a.docx")), "new a")
  expect_identical(readLines(file.path(built, "b.docx")), "new b")
  expect_identical(
    sort(list.files(built), method = "radix"),
    c("a.docx", "b.docx", "resources")
  )
  expect_identical(
    sort(list.files(res, all.files = TRUE, no.. = TRUE), method = "radix"),
    c(
      "a.md",
      "a.qmd",
      "b.md",
      "b.qmd",
      "older.docx",
      "reference.docx",
      "rendered.tsv",
      "stray.docx",
      "~$a.docx"
    )
  )
})

test_that("render_built moves a .docx that the render rewrote with the same bytes and the same time", {
  home <- local_built_home()
  built <- file.path(home, "manuscript", "built", "v01")
  res <- file.path(built, "resources")
  writeLines("a", file.path(res, "a.qmd"))
  writeLines("new a", file.path(res, "a.docx"))
  when <- as.POSIXct("2026-01-01", tz = "UTC")
  Sys.setFileTime(file.path(res, "a.docx"), when)
  render <- function(file, folder) {
    writeLines("new a", file.path(folder, "a.docx"))
    writeLines("a", file.path(folder, "a.md"))
    Sys.setFileTime(file.path(folder, "a.docx"), when)
    return(0L)
  }
  expect_identical(
    render_test(draft, home, render),
    file.path(built, "a.docx")
  )
  expect_identical(readLines(file.path(built, "a.docx")), "new a")
  expect_false(file.exists(file.path(res, "a.docx")))
})

test_that("render_built stops on a reference.qmd, which would write over reference.docx", {
  home <- local_built_home()
  res <- file.path(home, "manuscript", "built", "v01", "resources")
  writeLines("styles", file.path(res, "reference.docx"))
  writeLines("r", file.path(res, "Reference.qmd"))
  seen <- new.env()
  expect_error_full(
    render_test(draft, home, fake_render(seen)),
    paste0(
      "reference.qmd in ",
      res,
      " would write over reference.docx. Give it another name."
    )
  )
  expect_identical(readLines(file.path(res, "reference.docx")), "styles")
  expect_null(seen$calls)
})

# A render function that writes the files <stem><ends> only, and returns 0.
render_only <- function(ends) {
  return(function(file, folder) {
    stem <- sub("\\.qmd$", "", file)
    for (end in ends) {
      writeLines("new", file.path(folder, paste0(stem, end)))
    }
    return(0L)
  })
}

test_that("render_built stops when a render gives no .docx or no .md, and leaves no record and no old file", {
  cases <- list(
    list(".md", "a.docx"),
    list(".docx", "a.md"),
    list(character(0), "a.docx and no a.md")
  )
  for (case in cases) {
    home <- local_built_home()
    built <- file.path(home, "manuscript", "built", "v01")
    res <- file.path(built, "resources")
    writeLines("a", file.path(res, "a.qmd"))
    render_test(draft, home, render_only(c(".docx", ".md")))
    expect_true(file.exists(file.path(built, "a.docx")))
    writeLines("x", file.path(built, "checklist_x.docx"))
    writeLines("x", file.path(res, "checklist_x.md"))
    expect_error_full(
      render_test(draft, home, render_only(case[[1]])),
      paste0(
        "The render of a.qmd gave no ",
        case[[2]],
        " in ",
        res,
        ". Put this line in the YAML header of a.qmd: ",
        "format: {docx: default, gfm: default}."
      )
    )
    expect_identical(list.files(built), "resources")
    expect_false(file.exists(file.path(res, rendered_file)))
    expect_false(file.exists(file.path(res, "checklist_x.md")))
  }
})

test_that("render_built stops when a source gives no .md or no .docx of its own, also when an earlier source wrote a file of that name", {
  for (end in c(".md", ".docx")) {
    home <- local_built_home()
    built <- file.path(home, "manuscript", "built", "v01")
    res <- file.path(built, "resources")
    writeLines("a", file.path(res, "a.qmd"))
    writeLines("b", file.path(res, "b.qmd"))
    render <- function(file, folder) {
      if (file == "a.qmd") {
        writeLines("from a", file.path(folder, paste0("b", end)))
        return(render_only(c(".docx", ".md"))(file, folder))
      }
      return(render_only(setdiff(c(".docx", ".md"), end))(file, folder))
    }
    expect_error(
      render_test(draft, home, render),
      paste0("The render of b.qmd gave no b", end, " in "),
      fixed = TRUE
    )
    expect_false(file.exists(file.path(res, rendered_file)))
  }
})

test_that("render_built stops on a failed render, and does not move its .docx", {
  home <- local_built_home()
  built <- file.path(home, "manuscript", "built", "v01")
  res <- file.path(built, "resources")
  writeLines("a", file.path(res, "a.qmd"))
  writeLines("b", file.path(res, "b.qmd"))
  writeLines("c", file.path(res, "c.qmd"))
  seen <- new.env()
  seen$calls <- character(0)
  expect_error_full(
    render_test(draft, home, fake_render(seen, status = c(0L, 1L))),
    paste0(
      "quarto render b.qmd failed in ",
      res,
      ", with status 1. Its .docx did not move."
    )
  )
  expect_identical(seen$calls, paste(c("a.qmd", "b.qmd"), res))
  expect_identical(
    sort(list.files(built), method = "radix"),
    c("a.docx", "resources")
  )
  expect_true(file.exists(file.path(res, "b.docx")))
})

test_that("render_built stops without resources/, without a .qmd file, on a bad folder, and without quarto on the PATH", {
  home <- local_built_home()
  res <- file.path(home, "manuscript", "built", "v01", "resources")
  expect_error_full(
    render_built(draft, "blocks.R", "blocks.qs2", "output", home = home),
    paste0("There is no .qmd file in ", res, ".")
  )
  expect_error_full(
    render_built("manuscript/built/v02", "blocks.R", "blocks.qs2", "output", home = home),
    paste0(
      "There is no folder ",
      file.path(home, "manuscript", "built", "v02", "resources"),
      ". Put the .qmd files of the manuscript and their sources there."
    )
  )
  expect_error_full(
    render_built(NA_character_, "blocks.R", "blocks.qs2", "output", home = home),
    "`folder` must be one string, the draft folder relative to `home`."
  )
  writeLines("a", file.path(res, "a.qmd"))
  withr::local_envvar(PATH = tempfile("nopath"))
  expect_error_full(
    render_built(draft, "blocks.R", "blocks.qs2", "output", home = home),
    paste(
      "writeit::render_built() needs Quarto, and quarto is not on the PATH.",
      "Install Quarto from https://quarto.org."
    )
  )
})

test_that("render_built renders a .qmd with Quarto, and moves its .docx to the top", {
  skip_if_not(nzchar(Sys.which("quarto")), "quarto is not on the PATH")
  skip_on_cran()
  home <- local_built_home()
  built <- file.path(home, "manuscript", "built", "v01")
  res <- file.path(built, "resources")
  writeLines(
    c("---", "format: {docx: default, gfm: default}", "---", "", "A paper on the cohort."),
    file.path(res, "paper.qmd")
  )
  out <- utils::capture.output(
    moved <- render_built(draft, "blocks.R", "blocks.qs2", "output", home = home),
    type = "message"
  )
  expect_identical(moved, file.path(built, "paper.docx"))
  expect_true(file.exists(file.path(built, "paper.docx")))
  expect_false(file.exists(file.path(res, "paper.docx")))
  expect_true(file.exists(file.path(res, "paper.qmd")))
  xml <- readLines(
    unz(file.path(built, "paper.docx"), "word/document.xml"),
    warn = FALSE
  )
  expect_true(any(grepl("A paper on the cohort.", xml, fixed = TRUE)))
})

test_that("render_sources() leaves out a lock file, with basename() as on Windows, where it expands the ~", {
  expect_identical(windows_basename("~$a.docx"), "Documents$a.docx")
  home <- local_built_home()
  built <- file.path(home, draft)
  dir.create(file.path(built, "resources", "sub"))
  for (name in c("a.qmd", "~$a.docx", "sub/~$b.docx", "sub/a~$b.docx")) {
    writeLines("a", file.path(built, "resources", name))
  }
  want <- c("resources/a.qmd", "resources/sub/a~$b.docx")
  expect_identical(render_sources(built), want)
  expect_identical(as_on_windows(render_sources)(built), want)
})

test_that("render_built() does not copy a lock file of the output folder, and does not stop when it goes away during the render", {
  home <- local_built_home()
  built <- file.path(home, draft)
  writeLines("a", file.path(built, "resources", "a.qmd"))
  writeLines("t", file.path(home, "output", "tables.xlsx"))
  locks <- c(
    file.path(home, "output", "~$tables.xlsx"),
    file.path(built, "~$a.docx")
  )
  for (lock in locks) {
    writeLines("lock", lock)
  }
  render <- function(file, folder) {
    writeLines("a", file.path(folder, "a.docx"))
    writeLines("a", file.path(folder, "a.md"))
    unlink(file.path(built, c("~$tables.xlsx", "~$a.docx")))
    return(0L)
  }
  expect_no_error(render_test(draft, home, render))
  expect_identical(top_files(built), c("a.docx", "tables.xlsx"))
  record <- readLines(file.path(built, "resources", "rendered.tsv"))
  expect_false(any(grepl("~$", record, fixed = TRUE)))
})

test_that("render_built() takes no folder with the name of a .qmd file for a source", {
  home <- withr::local_tempdir()
  write_path_sources(home)
  write_path_results(home)
  make_path_blocks(home)
  draw_path_blocks(home)
  write_lines(home, file.path(path_draft, "resources/a.qmd/part.txt"), "x")
  rendered <- character(0)
  render_path_draft(home, function(file, folder) {
    rendered <<- c(rendered, file)
    if (dir.exists(file.path(folder, file))) {
      writeLines("x", file.path(folder, sub("qmd$", "md", file)))
      writeLines("x", file.path(folder, sub("qmd$", "docx", file)))
      return(0L)
    }
    return(knitr_render(file, folder))
  })
  expect_identical(rendered, "paper.qmd")
})

test_that("read_rendered() is exported, and gives NULL without a record and else the blocks file, its fake mark and the files of the draft", {
  expect_true("read_rendered" %in% getNamespaceExports("writeit"))
  home <- withr::local_tempdir()
  built <- file.path(home, path_draft)
  dir.create(built, recursive = TRUE)
  expect_null(read_rendered(built))
  write_path_sources(home)
  write_path_results(home)
  make_path_blocks(home)
  draw_path_blocks(home)
  build_path_draft(home)
  got <- read_rendered(built)
  expect_identical(names(got), c("blocks", "code", "values", "fake", "files"))
  expect_identical(got$values, "results/v001/blocks.qs2")
  expect_identical(got$fake, "FALSE")
  expect_identical(
    got$blocks,
    unname(tools::md5sum(file.path(home, "results/v001/blocks.qs2")))
  )
  expect_match(got$code, "^[0-9a-f]{32}$")
  expect_identical(
    got$files[["paper.docx"]],
    unname(tools::md5sum(file.path(built, "paper.docx")))
  )
  expect_identical(damaged_fields(got), character(0))
})

# One damage of each kind to a record with the lines `x`: the field that is then NA,
# and the lines.
damaged_records <- function(x) {
  at <- function(name, line) {
    return(replace(x, startsWith(x, paste0(name, "\t")), line))
  }
  md5 <- strrep("a", 31)
  return(list(
    "values without a tab" = list("values", at("values", "values")),
    "values empty" = list("values", at("values", "values\t")),
    "values absent" = list("values", x[!startsWith(x, "values\t")]),
    "values cut off" = list("values", at("values", "values\tresults/v001/blo")),
    "values with only an ending" = list("values", at("values", "values\t.qs2")),
    "values with a slash first" = list("values", at("values", "values\t/v001/blocks.qs2")),
    "values with a backslash first" = list("values", at("values", "values\t\\\\s\\b.qs2")),
    "values on a drive" = list("values", at("values", "values\tN:/v001/blocks.qs2")),
    "values in the home folder" = list("values", at("values", "values\t~/blocks.qs2")),
    "values of two paths" = list("values", at("values", "values\ta.qs2\tb.qs2")),
    "fake without a tab" = list("fake", at("fake", "fake")),
    "fake empty" = list("fake", at("fake", "fake\t")),
    "fake cut off" = list("fake", at("fake", "fake\tFALS")),
    "fake of another word" = list("fake", at("fake", "fake\tno")),
    "blocks cut off" = list("blocks", at("blocks", paste0("blocks\t", md5))),
    "code no hex" = list("code", at("code", paste0("code\t", md5, "g"))),
    "a file without a tab" = list("paper.docx", at("paper.docx", "paper.docx")),
    "a file cut off" = list(
      "paper.docx",
      at("paper.docx", paste0("paper.docx\t", md5))
    )
  ))
}

test_that("read_rendered() gives NA for a field that is absent, cut off, empty or of another form, and draft_current, real_values_used and draft_is_real find each one", {
  home <- withr::local_tempdir()
  write_path_sources(home)
  write_path_results(home)
  make_path_blocks(home)
  draw_path_blocks(home)
  build_path_draft(home)
  built <- file.path(home, path_draft)
  record <- file.path(built, "resources", rendered_file)
  lines <- readLines(record)
  rules <- list(
    draft_current = rule_draft_current,
    real_values_used = rule_real_values_used
  )
  for (rule in rules) {
    expect_identical(nrow(rule(home, list())), 0L)
  }
  cases <- damaged_records(lines)
  for (k in names(cases)) {
    field <- cases[[k]][[1]]
    writeLines(cases[[k]][[2]], record)
    got <- read_rendered(built)
    value <- c(got[names(rendered_forms)], got$files)[[field]]
    expect_identical(value, NA_character_, info = k)
    expect_identical(damaged_fields(got), field, info = k)
    for (rule in names(rules)) {
      found <- rules[[rule]](home, list())
      expect_true("FAIL" %in% found$status, info = paste(k, rule))
    }
    expect_identical(rule_draft_is_real(home, list())$status, "WARN", info = k)
  }
  writeLines(character(0), record)
  expect_identical(damaged_fields(read_rendered(built)), names(rendered_forms))
})

test_that("check_all() fails a draft with a damaged path of the values, and a fake mark cut off", {
  home <- withr::local_tempdir()
  write_path_sources(home)
  write_path_results(home)
  make_path_blocks(home)
  draw_path_blocks(home)
  build_path_draft(home)
  record <- file.path(home, path_draft, "resources", rendered_file)
  lines <- readLines(record)
  fails <- function(x) {
    writeLines(x, record)
    return(path_fails(path_findings(home)))
  }
  before <- fails(lines)
  want <- paste(c("draft_current", "real_values_used"), path_draft)
  expect_false(any(want %in% before))
  cases <- damaged_records(lines)
  damages <- c(
    "values without a tab",
    "values empty",
    "values with a slash first",
    "fake cut off"
  )
  for (k in damages) {
    expect_true(all(want %in% fails(cases[[k]][[2]])), info = k)
  }
})

test_that("render_built() stops on blocks_values that read_rendered() does not read back", {
  home <- withr::local_tempdir()
  write_path_sources(home)
  write_path_results(home)
  make_path_blocks(home)
  absolute <- file.path(normalizePath(home, "/"), "results/v001/blocks.qs2")
  for (path in c("results/v001/blocks", absolute)) {
    expect_error(
      rendered_record(home, "manuscript/blocks.R", path, NULL),
      "`blocks_values` must be the path of a blocks file relative to `home`",
      fixed = TRUE
    )
  }
})
