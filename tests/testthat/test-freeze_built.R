# freeze_built(): the manifest of a complete draft. A build is
# render_built(), then make_checklists(), then freeze_built(). After the
# freeze, each of the three stops on the draft.

# A fake render: it writes <stem>.docx and <stem>.md of the .qmd file
# `file` in `folder`, from the lines of <stem>.qmd.
copy_render <- function(file, folder) {
  stem <- sub("\\.qmd$", "", file)
  lines <- readLines(file.path(folder, file))
  writeLines(lines, file.path(folder, paste0(stem, ".docx")))
  writeLines(lines, file.path(folder, paste0(stem, ".md")))
  return(0L)
}

# render_built_with() on the draft of checklist_project() with copy_render().
render_mini <- function(home, manifest) {
  return(render_built_with(
    mini_draft,
    "v01_functions/blocks.R",
    "v01_results/real/blocks.qs2",
    "output",
    NULL,
    home,
    manifest,
    copy_render
  ))
}

# The project of resources_checklist_project() after a build with the fake
# render and make_checklists(), before the freeze. resources/paper.qmd
# holds the draft text, so the render writes resources/paper.md.
built_project <- function(env = parent.frame()) {
  home <- resources_checklist_project(env = env)
  res <- file.path(home, mini_draft, "resources")
  file.copy(file.path(res, "paper.md"), file.path(res, "paper.qmd"), overwrite = TRUE)
  unlink(file.path(res, "paper.md"))
  dir.create(file.path(home, "output"))
  render_mini(home, NULL)
  make_mini(home, layout = "resources", rendered = TRUE)
  return(home)
}

# The path of the manifest of the draft, relative to home.
mini_manifest <- file.path(mini_draft, "built.frozen.md5")

# The paths of the lines of the manifest `file`.
manifest_paths <- function(file) {
  return(sub("^[0-9a-f]{32}  ", "", readLines(file)))
}

test_that("freeze_built after a build writes a manifest that covers every file of the draft, the checklist files included", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- built_project()
  files <- file.path(
    mini_draft,
    list.files(
      file.path(home, mini_draft),
      recursive = TRUE,
      all.files = TRUE,
      no.. = TRUE
    )
  )
  expect_identical(
    sort(files, method = "radix"),
    c(
      "manuscript/built/v01/checklist_mini.docx",
      "manuscript/built/v01/paper.docx",
      "manuscript/built/v01/resources/checklist_mini.md",
      "manuscript/built/v01/resources/note.md",
      "manuscript/built/v01/resources/paper.md",
      "manuscript/built/v01/resources/paper.qmd",
      "manuscript/built/v01/resources/rendered.tsv"
    )
  )
  got <- withVisible(freeze_built(mini_draft, home = home))
  expect_false(got$visible)
  expect_identical(got$value, mini_manifest)
  manifest <- file.path(home, mini_manifest)
  expect_true(file.exists(manifest))
  expect_identical(manifest_paths(manifest), sort(files, method = "radix"))
  expect_identical(
    readLines(manifest),
    paste0(
      unname(tools::md5sum(file.path(home, sort(files, method = "radix")))),
      "  ",
      sort(files, method = "radix")
    )
  )
})

test_that("render_built, make_checklists and freeze_built each stop on a frozen draft", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- built_project()
  freeze_built(mini_draft, home = home)
  frozen <- paste0(
    "The draft manuscript/built/v01 is frozen, because ",
    file.path(home, mini_manifest),
    " exists. Build a changed draft in a new folder."
  )
  before <- tools::md5sum(file.path(
    home,
    mini_draft,
    list.files(file.path(home, mini_draft), recursive = TRUE)
  ))
  expect_error_full(
    render_built(
      mini_draft,
      "v01_functions/blocks.R",
      "v01_results/real/blocks.qs2",
      "output",
      home = home
    ),
    frozen
  )
  expect_error_full(
    render_mini(home, mini_manifest),
    frozen
  )
  expect_error_full(
    make_mini(home, layout = "resources", rendered = TRUE),
    frozen
  )
  expect_error_full(
    freeze_built(mini_draft, home = home),
    frozen
  )
  after <- tools::md5sum(file.path(
    home,
    mini_draft,
    list.files(file.path(home, mini_draft), recursive = TRUE)
  ))
  expect_identical(after, before)
  # manifest = NULL skips the check.
  expect_no_error(
    make_mini(home, layout = "resources", rendered = TRUE, manifest = NULL)
  )
})

test_that("freeze_built stops on a bad manifest name, a bad folder and an empty folder", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, "draft"))
  expect_error_full(
    freeze_built("draft", home = home, manifest = "draft/built.md5"),
    "`manifest` must be one string, a path that ends with .frozen.md5."
  )
  expect_error_full(
    freeze_built(NA_character_, home = home, manifest = "x.frozen.md5"),
    "`folder` must be one string, the draft folder relative to `home`."
  )
  expect_error_full(
    freeze_built("draft", home = home),
    paste0("There is no file in ", file.path(home, "draft"), ".")
  )
})

test_that("checkit::default_scope lists the manifest of freeze_built under frozen, with the files of the draft", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- built_project()
  freeze_built(mini_draft, home = home)
  scope <- checkit::default_scope(home)
  manifests <- vapply(
    scope$frozen,
    function(x) return(x$manifest),
    character(1)
  )
  expect_identical(manifests, mini_manifest)
  expect_identical(
    sort(scope$frozen[[1]]$covers, method = "radix"),
    sort(manifest_paths(file.path(home, mini_manifest)), method = "radix")
  )
})

test_that("make_checklists with layout flat on the resources draft writes the flat files", {
  home <- resources_checklist_project()
  before <- list.files(home, recursive = TRUE, all.files = TRUE)
  out <- make_mini(
    home,
    manuscript = file.path(home, mini_draft, "resources", "paper.md"),
    layout = "flat",
    rendered = TRUE
  )
  after <- list.files(home, recursive = TRUE, all.files = TRUE)
  expect_identical(
    setdiff(after, before),
    "manuscript/built/v01/checklist_mini.md"
  )
  expect_identical(
    readLines(file.path(home, mini_draft, "checklist_mini.md")),
    c(
      paste(
        "`numbers found` means that each formatted string of the blocks of",
        "the item occurs in the manuscript text. A reader confirms each item."
      ),
      "",
      paste0(
        "Checklist: guidelines/mini.yml. Manuscript: ",
        "manuscript/built/v01/resources/paper.md. Blocks: ",
        "v01_functions/blocks.R and v01_results/real/blocks.qs2."
      ),
      "",
      "| Section | Item | Recommendation | Reported in | Status |",
      "|---|---|---|---|---|",
      "| Results | 1 | Give the adjusted estimate \\| with its 95% CI | Results | numbers found |",
      "| Results | 2 | Report the numbers of participants | Results; Table 1 | numbers found |",
      "| Discussion | 3 | Discuss limitations |  | to fill |"
    )
  )
  expect_identical(statuses(out)[["1"]], "numbers found")
})

test_that("freeze_built() leaves out a lock file, which goes away when Word closes", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, "draft", "resources"), recursive = TRUE)
  for (name in c("paper.docx", "~$paper.docx", "resources/~$b.docx")) {
    writeLines("a", file.path(home, "draft", name))
  }
  freeze_built("draft", home = home)
  lines <- readLines(file.path(home, "draft", "built.frozen.md5"))
  expect_identical(sub("^[0-9a-f]+  ", "", lines), "draft/paper.docx")
})
