# render_built(): the copy of the output files, the render of the sources in
# <draft>/resources/ and the move of the .docx files to the top of the draft folder. freeze_built():
# the manifest of a complete draft.

# The folder of the sources in a draft folder.
built_resources <- "resources"

#' Render a draft
#'
#' `render_built()` copies the output files into the draft, and renders each
#' `.qmd` file of `<folder>/resources/` with Quarto. It then moves each `.docx`
#' file that the render wrote to the top of `folder`.
#'
#' @param folder The draft folder, relative to `home`, such as
#'   `"manuscript/built/v001_m01"`.
#' @param blocks_file,blocks_values,formatters_file The R file that assigns
#'   `blocks`, the blocks file that [make_blocks()] wrote and the file of the
#'   project formatters, as in [make_checklists()]. `render_built()` records
#'   what the draft shows of them.
#' @param output The output folder, relative to `home`, such as
#'   `"results/v001/output"`, where [draw_blocks()] writes.
#' @param home The top folder of the project. The default `"."` is the
#'   working directory.
#' @param manifest The manifest of [freeze_built()], relative to `home`, or
#'   `NULL`. `render_built()` stops when this file exists, because the draft
#'   is then frozen. `NULL` skips this check.
#' @details
#' `render_built()` copies each file at the top of `output` into `folder`,
#' over a file of the same name. It leaves out the lock files `~$*` of Word,
#' Excel and PowerPoint. So the Word file holds the figures as they are in
#' `output` now. After a new draw without a new render, the copies differ, and the
#' rule `built_outputs_current` of [check_all()] fails.
#'
#' It also deletes each file at the top of `folder` with an output name that
#' `output` does not hold. So do not put a file with such a name there by hand. An
#' output name is one of these names:
#' - `fig_N_<name>`, `fig_sN_<name>` and `fig_edN_<name>`: a figure.
#' - `tables.xlsx` and `data_behind_figures.xlsx`.
#' - `<key>_<name>_external.txt`, where `<key>` is `fig_N`, `tab_N`, or the
#'   same with `s` or `ed` before `N`: an external item, see [external()].
#' - `tab_N_<name>.<extension>` with the extension of an image: the image of an
#'   external table.
#' - `nonum_<name>`: a text file or an image with no number. The rule `display_numbering`
#'   fails a workbook with such a name.
#' - Each of these names after `fake_data_`: a file of fake values.
#'
#' `N` is a whole number of 1 or more.
#'
#' Then `render_built()` runs `quarto render <file> --no-cache --log-level info
#' --verbose` for each `.qmd` file, in radix order of the names. The working directory is
#' `resources/`. A new R process runs Quarto, so the working directory of this R session
#' does not change. Quarto names the output after the input. So after the
#' render of `<stem>.qmd`, `render_built()` moves `resources/<stem>.docx` to
#' the top. No other `.docx` file moves, such as the Word lock files `~$*`. The
#' rendered `.md` files and the other outputs stay in `resources/`. The option
#' `--no-cache` turns the cache of knitr off, which can give old numbers.
#'
#' After each render, `render_built()` reads the tables of the `.docx`. Each one MUST come from
#' [word_table()], because the widths and the rules of another table do not hold in Word. A
#' callout and a layout of figures of Quarto are tables in the file too, and they pass.
#' `render_built()` does not read a table in a footnote. It then completes the file:
#' - Each section without a page size or without margins gets those of
#'   `resources/reference.docx`, and else A4 with 2.54 cm. A landscape page of Quarto gets the
#'   same paper.
#' - An empty page of Quarto beside a landscape part goes.
#' - The caption of a table or a figure stays on its page, and so does the note. Images without a
#'   caption between them are one figure with the caption below them.
#' - A table or a figure that directly follows another one starts on a new page. Only the caption,
#'   the note and paragraphs with only white space stand between the two. These paragraphs go. A
#'   page break or a section break that is there already is enough.
#' - A caption can be a text such as "Figure 1. The curve." The caption of a figure is never that of
#'   a table, and the other way round. An image counts as a table when its file is one of a table,
#'   such as `tab_1_flow.png`. A table or a figure takes the caption directly above
#'   it, unless the one before took it, and else the caption directly below it. So a text between
#'   two tables without a caption is the caption of the first one. The argument `caption` of
#'   [word_table()] and the text of an image, `![Figure 1. ...](...)`, leave no doubt.
#'   A text below the note of a table is not joined to the table as its caption, so use `caption =`
#'   there.
#' - The style `Table Note` is there.
#' - Each section without a header and a footer gets those of `resources/reference.docx`.
#' - Each page gets its number in the middle of the footer, unless `reference.docx` has a page
#'   number in a header or a footer.
#'
#' A Word file also has texts that a reader does not see. `render_built()` leaves no word of a
#' comment or of a tracked deletion there, and no path that Quarto or Word wrote:
#' - A text that you write with `fig-alt` is in the file that a journal gets, which has no
#'   comment and no tracked change. It needs Quarto 1.11.7 or newer, because an older one
#'   leaves this text out of the Word file. A figure without such a text, and each figure of a draft
#'   with a comment or a tracked change, has its visible caption there. Without a caption, it
#'   is then empty.
#' - Beside each picture is the name of its file, without the folder.
#' - The title of a table for a screen reader is its caption.
#' - The properties of the file have the visible title and the author. The other keys of the
#'   header are gone.
#' - The bookmark of a heading with a comment or a tracked change has a neutral name, and
#'   each link to it follows.
#'
#' The file `manuscript.docx`, from `manuscript.qmd`, gets double line spacing and line
#' numbers through the whole document. Each other file, such as `supplement.docx`, gets single
#' spacing and no line numbers, whatever `reference.docx` has.
#'
#' `render_built()` gives `resources/reference.docx` to Quarto when that file is there, so the
#' header does not name it.
#'
#' Each render MUST give both `<stem>.docx` and `<stem>.md`. So the YAML header of
#' the `.qmd` file has the line `format: {docx: default, gfm: {wrap: none}}`.
#' `gfm: default` works too, and then Pandoc breaks each paragraph over lines, so
#' [cross_references()] can miss a pointer at a line break. Put a `.qmd` file that
#' another one includes in a folder of `resources/`.
#'
#' On a draft that is not frozen, `render_built()` first deletes the old render.
#' That is the record, the `.docx` and `.md` of each `.qmd` file, and the files of
#' [make_checklists()]. So a stop, for any reason, leaves no old Word file with a record.
#'
#' After the last render, it writes the record `resources/rendered.tsv`. The
#' record has the digest of each rendered `.md` and `.docx` file and of each output
#' copy. It also has that of each file that was in `resources/` before the render,
#' at any depth. It leaves out only the folders `.quarto/`, `_freeze/`, `*_files/`
#' and `*_cache/`, and the lock files `~$*` of Word, Excel
#' and PowerPoint.
#'
#' The record does not cover a file outside `resources/` that a `.qmd` reads. So put each such
#' file in `resources/`. `draft_current` fails a file that reads code from outside that folder.
#' It does not find data that the code reads there.
#' [make_checklists()] adds its files. The rule `draft_current` of [check_all()]
#' fails when one of them changes later. It also fails when the top of the draft
#' has another `.docx`.
#'
#' The record also has the path and the md5 of `blocks_values`, whether these values
#' are fake, and a digest of the code that
#' the draft shows. The digest covers each function and constant of `blocks_file`
#' and of the project formatters. It also covers the `format` of each block, the name of its
#' [table_sheet()], and each figure without its name and its `formats`. `draft_current` fails the draft
#' when that md5 or that digest differs later. So a new number of a figure alone
#' does not fail it. [draw_blocks()] tells what no digest covers.
#'
#' The order of a build is `render_built()`, then [make_checklists()], then
#' [freeze_built()].
#'
#' `render_built()` stops in each of these cases:
#' - `manifest` exists.
#' - `blocks_values` is missing, or `blocks_file` or `formatters_file` has
#'   another shape than [blocks_stamp()] and [txt()] tell.
#' - `output` is missing. An empty folder is a draft without figures and tables.
#' - `resources/` is missing or holds no `.qmd` file.
#' - `quarto` is not on the `PATH`.
#' - `resources/` holds a `reference.qmd`, which would write over
#'   `reference.docx`.
#' - The header of a `.qmd` file names a reference document other than
#'   `resources/reference.docx`, or names that file and it is absent.
#' - A header, a footer or another part of `reference.docx` has another XML prefix than `w` for
#'   the elements of Word. Word and LibreOffice write `w`.
#' - Pandoc does not find an image. It would leave the image out of the Word file, also
#'   in a part of the text that only one format shows. The message names the image.
#' - A table of the `.docx` does not come from [word_table()]. That is a Markdown table, also
#'   one without a header, or a table of [knitr::kable()] or of another package.
#' - A table of [word_table()] is in a list, a callout, a layout or a float.
#' - A table of [word_table()] is not as wide as the text of its page.
#' - A render ends with a status other than 0, or gives no `.docx` or no `.md`.
#'   The files after it do not render.
#' - A file that the record names changed or went away during the renders. An extra
#'   format in the header, such as `html`, does this in the second build.
#' @returns The paths of the moved `.docx` files, as
#'   `file.path(home, folder, <name>)`, invisibly.
#' @examplesIf nzchar(Sys.which("quarto"))
#' home <- tempfile()
#' res <- file.path(home, "draft", "resources")
#' dir.create(res, recursive = TRUE)
#' writeLines(
#'   c("---", "format: {docx: default, gfm: {wrap: none}}", "---", "", "A paper."),
#'   file.path(res, "manuscript.qmd")
#' )
#' writeLines(
#'   "blocks <- list(n = writeit::block(function(r) return(r$n), \"n_pct\"))",
#'   file.path(home, "blocks.R")
#' )
#' run <- file.path(home, "run.R")
#' writeLines("# The run script.", run)
#' write_results(
#'   list(n = data.frame(n = 12, total = 48)),
#'   file.path(home, "results.qs2"),
#'   version = "v001",
#'   source_md5 = c(run.R = unname(tools::md5sum(run)))
#' )
#' make_blocks(
#'   file.path(home, "results.qs2"),
#'   file.path(home, "blocks.R"),
#'   file.path(home, "blocks.qs2"),
#'   home = home
#' )
#' dir.create(file.path(home, "output"))
#' writeLines("A note.", file.path(home, "output", "nonum_note.txt"))
#' render_built("draft", "blocks.R", "blocks.qs2", "output", home = home)
#' list.files(file.path(home, "draft"), recursive = TRUE)
#' unlink(home, recursive = TRUE)
#' @family drafts
#' @export
render_built <- function(
  folder,
  blocks_file,
  blocks_values,
  output,
  formatters_file = NULL,
  home = ".",
  manifest = file.path(folder, "built.frozen.md5")
) {
  render <- function(file, where) {
    return(quarto_render(file, where))
  }
  return(render_built_with(
    folder,
    blocks_file,
    blocks_values,
    output,
    formatters_file,
    home,
    manifest,
    render
  ))
}

# render_built() with the function `render`, which renders one file. It
# gets the name of a .qmd file and the folder resources/, which it MUST use
# as its working directory, and returns the exit status of the render. It MUST
# write <stem>.docx and <stem>.md. The tests give a function that does this
# without Quarto. No other .docx of resources/ moves.
render_built_with <- function(
  folder,
  blocks_file,
  blocks_values,
  output,
  formatters_file,
  home,
  manifest,
  render
) {
  check_draft_folder(folder)
  stop_if_frozen(folder, home, manifest)
  built <- file.path(home, folder)
  resources <- file.path(built, built_resources)
  qmd <- qmd_files(resources)
  stems <- sub("\\.qmd$", "", qmd, ignore.case = TRUE)
  # This comes before each check that can stop, so no stop leaves an old Word
  # file with a record.
  remove_old_render(built, stems)
  if (!dir.exists(resources)) {
    stop(
      "There is no folder ",
      resources,
      ". Put the .qmd files of the manuscript and their sources there.",
      call. = FALSE
    )
  }
  if (length(qmd) == 0) {
    stop("There is no .qmd file in ", resources, ".", call. = FALSE)
  }
  if ("reference" %in% tolower(stems)) {
    stop(
      "reference.qmd in ",
      resources,
      " would write over reference.docx. Give it another name.",
      call. = FALSE
    )
  }
  check_output_folder(output, home)
  # The record comes before the render, and goes on the disk after it. So a
  # file that changes in between gives a record that the rule fails, and a
  # failed render leaves none.
  record <- rendered_record(home, blocks_file, blocks_values, formatters_file)
  copies <- basename(copy_outputs(output, folder, home))
  files <- draft_digests(built, c(copies, render_sources(built)))
  for (i in seq_along(qmd)) {
    render_one(qmd[i], stems[i], built, render)
    written <- c(
      paste0(stems[i], ".docx"),
      paste0(built_resources, "/", stems[i], ".md")
    )
    files <- c(files, draft_digests(built, written))
  }
  check_unchanged(built, files)
  record <- c(record, files)
  writeLines(
    c("name\tmd5", paste(names(record), record, sep = "\t")),
    file.path(resources, rendered_file)
  )
  return(invisible(file.path(built, paste0(stems, ".docx"))))
}

# The names of the .qmd files at the top of the folder `resources`, in radix order. A
# folder with such a name is no source.
qmd_files <- function(resources) {
  names <- top_files(resources)
  return(names[grepl("\\.qmd$", names, ignore.case = TRUE)])
}

# Stops unless each file of `digests`, the value of draft_digests() for the draft
# folder `built`, is there and still has its digest. It runs directly before the
# record goes on the disk. So the record names no file that is absent, and no
# file that is both a source and an output.
check_unchanged <- function(built, digests) {
  bad <- changed_files(built, names(digests), digests)
  if (length(bad) == 0) {
    return(invisible(NULL))
  }
  stop(
    file.path(built, bad[1]),
    " changed or went away during the render, so writeit::render_built() ",
    "wrote no record. The YAML header of a .qmd file MUST hold only ",
    "format: {docx: default, gfm: {wrap: none}}. Delete the file if an extra ",
    "format wrote it.",
    call. = FALSE
  )
}

# Removes from the draft folder `built` what an earlier build wrote: the record,
# the .docx and the .md of each stem of `stems`, and the files of
# make_checklists(), which read that .md. Stops when one of them stays. A
# reference.docx is no output, so the stem reference counts for nothing.
remove_old_render <- function(built, stems) {
  stems <- stems[tolower(stems) != "reference"]
  resources <- file.path(built, built_resources)
  checklists <- c(
    list.files(built, checklist_docx_pattern, full.names = TRUE),
    list.files(resources, checklist_file_pattern, full.names = TRUE)
  )
  return(remove_files(c(
    file.path(resources, rendered_file),
    file.path(built, paste0(stems, ".docx", recycle0 = TRUE)),
    file.path(resources, paste0(stems, ".docx", recycle0 = TRUE)),
    file.path(resources, paste0(stems, ".md", recycle0 = TRUE)),
    checklists
  )))
}

# The files in resources/ of the draft folder `built` that a render can read,
# at any depth and hidden files too, relative to `built`. It leaves out the
# folders of Quarto and the files of is_lock_file(), and nothing else.
# remove_old_render() ran before, so the record and the files that the render
# writes are not there. Quarto runs the code of a file that it renders by itself,
# so _freeze/ gives no old number.
render_sources <- function(built) {
  files <- list.files(
    file.path(built, built_resources),
    recursive = TRUE,
    all.files = TRUE,
    no.. = TRUE
  )
  written <- grepl("(^|/)(\\.quarto|_freeze|[^/]*_files|[^/]*_cache)/", files) |
    is_lock_file(files)
  files <- sort(files[!written], method = "radix")
  return(paste0(built_resources, "/", files, recycle0 = TRUE))
}

# Renders the file `file` with the stem `stem` of resources/ in the draft folder
# `built`, and moves its .docx to the top. It removes the .docx and the .md of
# `stem` directly before the render, because an earlier source can write a file of
# that name. So a file that is there after the render comes from it. Stops when
# the render fails or gives not both.
render_one <- function(file, stem, built, render) {
  resources <- file.path(built, built_resources)
  wanted <- paste0(stem, c(".docx", ".md"))
  remove_files(c(
    file.path(built, wanted[1]),
    file.path(resources, wanted)
  ))
  status <- render(file, resources)
  if (!identical(as.integer(status), 0L)) {
    stop(
      "quarto render ",
      file,
      " failed in ",
      resources,
      ", with status ",
      status,
      ". Its .docx did not move.",
      call. = FALSE
    )
  }
  absent <- wanted[!file.exists(file.path(resources, wanted))]
  if (length(absent) > 0) {
    stop(
      "The render of ",
      file,
      " gave no ",
      paste(absent, collapse = " and no "),
      " in ",
      resources,
      ". Put this line in the YAML header of ",
      file,
      ": format: {docx: default, gfm: {wrap: none}}.",
      call. = FALSE
    )
  }
  from <- file.path(resources, wanted[1])
  to <- file.path(built, wanted[1])
  if (!file.copy(from, to, overwrite = TRUE)) {
    stop("R could not copy ", to, ".", call. = FALSE)
  }
  return(remove_files(from))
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

# Renders the file `file` of the folder `folder` with `quarto render`, with
# `folder` as the working directory, and returns its exit status. With a cache, a
# chunk with a table of a block can give the old numbers, so --no-cache turns it
# off. Then finish_docx() completes the .docx and checks its tables. Stops when quarto is not
# on the PATH, and when a message of Pandoc says that an image is absent.
quarto_render <- function(file, folder) {
  quarto <- Sys.which("quarto")
  if (!nzchar(quarto)) {
    stop(
      "writeit::render_built()",
      " needs Quarto, and quarto is not on the PATH. ",
      "Install Quarto from https://quarto.org.",
      call. = FALSE
    )
  }
  # A new R process with `folder` as its working directory runs quarto, so
  # the working directory of this R session does not change.
  # The header of the .qmd file and an environment variable can hide the messages, so
  # the last two arguments ask for each of them.
  args <- c("render", shQuote(file), "--no-cache", "--log-level info --verbose")
  # On the command line, the reference document needs no line in the header, and wins over one.
  if (file.exists(file.path(folder, reference_name))) {
    args <- c(args, paste0("--reference-doc=", reference_name))
  }
  log <- tempfile("writeit_render")
  on.exit(unlink(log), add = TRUE)
  status <- callr::r(
    function(quarto, args) return(system2(quarto, args)),
    args = list(unname(quarto), args),
    wd = folder,
    show = TRUE,
    stdout = log,
    stderr = "2>&1"
  )
  messages <- readLines(log, warn = FALSE, encoding = "UTF-8")
  check_reference(messages, file, folder)
  absent <- absent_resources(messages)
  if (length(absent) > 0) {
    stop(
      "The render of ",
      file,
      " found no image ",
      paste(absent, collapse = " and no "),
      ". Pandoc would leave it out of the Word file. Correct the path in the ",
      ".qmd file.",
      other_values_hint(absent, folder),
      call. = FALSE
    )
  }
  docx <- file.path(folder, sub("\\.qmd$", ".docx", file, ignore.case = TRUE))
  if (identical(as.integer(status), 0L) && file.exists(docx)) {
    finish_docx(docx, file.path(folder, reference_name))
  }
  return(as.integer(status))
}

# The name of the reference document in resources/.
reference_name <- "reference.docx"

# Stops when the metadata in the messages `lines` of the render of `file` name a reference
# document that is not the file reference_name of `folder`. word_table() measures the page of
# that file, so another one gives wrong widths.
check_reference <- function(lines, file, folder) {
  pattern <- "^ *reference-doc: *[\"']?(.*?)[\"']? *$"
  named <- sub(
    pattern,
    "\\1",
    grep(pattern, lines, value = TRUE, perl = TRUE),
    perl = TRUE
  )
  bad <- named[
    !sub("^[.]/", "", named) == reference_name |
      !file.exists(file.path(folder, reference_name))
  ]
  if (length(bad) == 0) {
    return(invisible(NULL))
  }
  stop(
    "The header of ",
    file,
    " or _quarto.yml has reference-doc: ",
    bad[1],
    ", and writeit::render_built() takes only ",
    file.path(folder, reference_name),
    ". Put the reference document there. It then needs no line in the header.",
    call. = FALSE
  )
}

# The images that Pandoc did not find, from the messages `lines` of a render. The
# message is one for each format: "Could not fetch resource <path>: replacing image
# with description". A break of the line in it does not matter.
absent_resources <- function(lines) {
  text <- gsub("\\s+", " ", paste(lines, collapse = " "), useBytes = TRUE)
  start <- "Could not fetch resource "
  hits <- regmatches(
    text,
    gregexpr(paste0(start, ".*?(?=: |$)"), text, perl = TRUE, useBytes = TRUE)
  )[[1]]
  return(unique(substring(hits, nchar(start) + 1)))
}

# The end of the message on the absent images `absent`, paths relative to `folder`: the files
# of the same folders whose names differ only by fake_prefix. "" without one.
other_values_hint <- function(absent, folder) {
  name <- basename(absent)
  other <- ifelse(
    startsWith(name, fake_prefix),
    without_fake(name),
    paste0(fake_prefix, name)
  )
  other <- file.path(dirname(absent), other)
  other <- other[file.exists(file.path(folder, other))]
  if (length(other) == 0) {
    return("")
  }
  return(paste0(
    " The same folder has ",
    paste(other, collapse = " and "),
    ". The name of a file of fake values starts with ",
    fake_prefix,
    ", and that of real values does not."
  ))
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
#' manifest has no line for itself or for a lock file `~$*` of Word,
#' Excel or PowerPoint.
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
  files <- files[!is_lock_file(files)]
  if (length(files) == 0) {
    stop("There is no file in ", file.path(home, folder), ".", call. = FALSE)
  }
  return(checkit::freeze(file.path(folder, files), manifest, home))
}
