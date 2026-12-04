# render_built(): the render of the sources in <draft>/resources/ and the
# move of the .docx files to the top of the draft folder. freeze_built():
# the manifest of a complete draft.

# The folder of the sources in a draft folder.
built_resources <- "resources"

#' Render a draft
#'
#' `render_built()` renders each `.qmd` file of `<folder>/resources/` with
#' Quarto. It then moves each `.docx` file that the render wrote to the top
#' of `folder`. So the top of the draft holds only what a reader opens.
#'
#' @param folder The draft folder, relative to `home`, such as
#'   `"manuscript/built/v001_m01"`.
#' @param home The top folder of the project. The default `"."` is the
#'   working directory.
#' @param manifest The manifest of [freeze_built()], relative to `home`, or
#'   `NULL`. `render_built()` stops when this file exists, because the draft
#'   is then frozen. `NULL` skips this check.
#' @param messages As in [check_results()]. The element `render_built`
#'   names this function in the error when Quarto is absent.
#' @details
#' `render_built()` runs `quarto render <file>` for each `.qmd` file, in
#' radix order of the names, with `resources/` as the working directory. A
#' new R process runs Quarto, so the working directory of this R session
#' does not change. Quarto names the output after the input. So after the
#' render of `<stem>.qmd`, `render_built()` moves `resources/<stem>.docx` to
#' the top when it exists, over a file of the same name. A `.docx` file
#' without a `.qmd` file of the same stem never moves, such as the Word lock
#' files `~$*`. `reference.docx` never moves. The rendered `.md` files and
#' the other outputs stay in `resources/`.
#'
#' The order of a build is `render_built()`, then [make_checklists()], then
#' [freeze_built()].
#'
#' `render_built()` stops in each of these cases:
#' - `manifest` exists.
#' - `resources/` is missing or holds no `.qmd` file.
#' - `quarto` is not on the `PATH`.
#' - A render ends with a status other than 0. The `.docx` file of that
#'   render does not move, and the files after it do not render.
#' @returns The paths of the moved `.docx` files, as
#'   `file.path(home, folder, <name>)`, invisibly.
#' @examplesIf nzchar(Sys.which("quarto"))
#' home <- tempfile()
#' res <- file.path(home, "draft", "resources")
#' dir.create(res, recursive = TRUE)
#' writeLines(
#'   c("---", "format: docx", "---", "", "A paper."),
#'   file.path(res, "paper.qmd")
#' )
#' render_built("draft", home = home)
#' list.files(file.path(home, "draft"))
#' unlink(home, recursive = TRUE)
#' @family drafts
#' @export
render_built <- function(
  folder,
  home = ".",
  manifest = file.path(folder, "built.frozen.md5"),
  messages = writeit_messages()
) {
  render <- function(file, where) {
    return(quarto_render(file, where, messages))
  }
  return(render_built_with(folder, home, manifest, render, messages))
}

# render_built() with the function `render`, which renders one file. It
# gets the name of a .qmd file and the folder resources/, which it MUST use
# as its working directory, and returns the exit status of the render. The
# tests give a function that writes a .docx without Quarto. A failed render
# stops, and its .docx does not move. No other .docx of resources/ moves.
render_built_with <- function(folder, home, manifest, render, messages) {
  check_draft_folder(folder)
  stop_if_frozen(folder, home, manifest)
  built <- file.path(home, folder)
  resources <- file.path(built, built_resources)
  if (!dir.exists(resources)) {
    stop(
      "There is no folder ",
      resources,
      ". Put the .qmd files of the manuscript and their sources there.",
      call. = FALSE
    )
  }
  qmd <- sort(
    list.files(resources, pattern = "\\.qmd$", ignore.case = TRUE),
    method = "radix"
  )
  if (length(qmd) == 0) {
    stop("There is no .qmd file in ", resources, ".", call. = FALSE)
  }
  moved <- character(0)
  for (f in qmd) {
    status <- render(f, resources)
    if (!identical(as.integer(status), 0L)) {
      stop(
        "quarto render ",
        f,
        " failed in ",
        resources,
        ", with status ",
        status,
        ". Its .docx did not move.",
        call. = FALSE
      )
    }
    moved <- c(moved, move_rendered_docx(f, resources, built))
  }
  return(invisible(moved))
}

# Stops unless `folder` is one string, the path of a draft folder.
check_draft_folder <- function(folder) {
  if (!is_nonempty_string(folder)) {
    stop(
      "`folder` must be one string, the draft folder relative to `home`.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# Stops when the manifest `manifest` of freeze_built() exists in `home`.
# NULL is no manifest, and never stops.
stop_if_frozen <- function(folder, home, manifest) {
  if (is.null(manifest)) {
    return(invisible(NULL))
  }
  if (!is_nonempty_string(manifest)) {
    stop(
      "`manifest` must be NULL or one string, a path relative to `home`.",
      call. = FALSE
    )
  }
  path <- file.path(home, manifest)
  if (file.exists(path)) {
    stop(
      "The draft ",
      folder,
      " is frozen, because ",
      path,
      " exists. Build a changed draft in a new folder.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# Moves <stem>.docx of the rendered file `file` from `resources` to `built`,
# over a file of the same name. Returns the path of the moved file, or
# character(0) when there is no such file, or when it is reference.docx.
move_rendered_docx <- function(file, resources, built) {
  docx <- paste0(sub("\\.qmd$", "", file, ignore.case = TRUE), ".docx")
  if (docx == "reference.docx" || !file.exists(file.path(resources, docx))) {
    return(character(0))
  }
  to <- file.path(built, docx)
  if (!file.copy(file.path(resources, docx), to, overwrite = TRUE)) {
    stop("R could not copy ", to, ".", call. = FALSE)
  }
  unlink(file.path(resources, docx))
  return(to)
}

# Renders the file `file` of the folder `folder` with `quarto render`, with
# `folder` as the working directory, and returns its exit status. Stops when
# quarto is not on the PATH.
quarto_render <- function(file, folder, messages) {
  quarto <- Sys.which("quarto")
  if (!nzchar(quarto)) {
    stop(
      message_text(messages, "render_built"),
      " needs Quarto, and quarto is not on the PATH. ",
      "Install Quarto from https://quarto.org.",
      call. = FALSE
    )
  }
  # A new R process with `folder` as its working directory runs quarto, so
  # the working directory of this R session does not change.
  status <- callr::r(
    function(quarto, file) {
      return(system2(quarto, c("render", shQuote(file))))
    },
    args = list(unname(quarto), file),
    wd = folder,
    show = TRUE
  )
  return(as.integer(status))
}

#' Freeze a complete draft
#'
#' `freeze_built()` writes a manifest with the md5 of each file of a draft
#' folder. It is the last step of a build. After it, [render_built()],
#' [make_checklists()] and `freeze_built()` stop on that folder.
#'
#' @param folder The draft folder, relative to `home`.
#' @param home The top folder of the project. The default `"."` is the
#'   working directory.
#' @param manifest The manifest to write, relative to `home`. Its name MUST
#'   end with `.frozen.md5`.
#' @details
#' `freeze_built()` calls [checkit::freeze()] on each file of `folder`, at
#' any depth, hidden files included, as paths relative to `home`. The
#' manifest has no line for itself.
#'
#' A manifest whose name ends with `.frozen.md5` is a frozen manifest of
#' [checkit::default_scope()]. With the default `manifest`, it is in
#' `folder`, so the files that it covers are the files of `folder`. A rule
#' of checkit then finds each file that changed after the freeze.
#'
#' The order of a build is [render_built()], then [make_checklists()], then
#' `freeze_built()`. `freeze_built()` stops when `folder` is missing or
#' holds no file, when the name of `manifest` does not end with
#' `.frozen.md5`, and when `manifest` exists.
#' @returns The path `manifest`, invisibly.
#' @examples
#' home <- tempfile()
#' dir.create(file.path(home, "draft"), recursive = TRUE)
#' writeLines("A paper.", file.path(home, "draft", "paper.md"))
#' freeze_built("draft", home = home)
#' readLines(file.path(home, "draft", "built.frozen.md5"))
#' unlink(home, recursive = TRUE)
#' @family drafts
#' @export
freeze_built <- function(
  folder,
  home = ".",
  manifest = file.path(folder, "built.frozen.md5")
) {
  check_draft_folder(folder)
  if (!is_nonempty_string(manifest) || !grepl("\\.frozen\\.md5$", manifest)) {
    stop(
      "`manifest` must be one string, a path that ends with .frozen.md5.",
      call. = FALSE
    )
  }
  stop_if_frozen(folder, home, manifest)
  files <- list.files(
    file.path(home, folder),
    recursive = TRUE,
    all.files = TRUE,
    no.. = TRUE
  )
  if (length(files) == 0) {
    stop("There is no file in ", file.path(home, folder), ".", call. = FALSE)
  }
  return(checkit::freeze(file.path(folder, files), manifest, home))
}
