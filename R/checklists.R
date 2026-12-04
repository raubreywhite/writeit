#' Write the filled-in checklist of each reporting guideline
#'
#' `make_checklists()` writes one Markdown table for each checklist file
#' `<guidelines>/<x>.yml`, with the status of each item in the manuscript.
#' An item gets `numbers found` only when each formatted string of each block
#' that names it occurs in the manuscript text.
#'
#' @param folder The draft folder, relative to `home`, such as
#'   `"manuscript/built/v001_m01"`.
#' @param guidelines The folder of the checklist files, relative to `home`.
#' @param blocks_file The R file that assigns `blocks`, relative to `home`.
#'   `make_checklists()` parses it and does not run it.
#' @param blocks_values The blocks file that [make_blocks()] wrote, relative
#'   to `home`.
#' @param home The top folder of the project.
#' @param manuscript `NULL`, or the path of one `.md` or `.docx` file,
#'   relative to the working directory. `NULL` reads the `.md` files of the
#'   draft, see Details.
#' @param keys The item keys beyond the base schema that an entry MAY have,
#'   as in [read_guidelines()].
#' @param layout `"resources"` or `"flat"`, see Details.
#' @param rendered `TRUE` or `FALSE`. With `TRUE`, a `.md` file of the draft
#'   counts as manuscript text only when a `.qmd` file of the same stem is
#'   next to it.
#' @param formatters The project formatters: a named list or an environment
#'   of functions, as in [txt()].
#' @param envir An environment. A formatter that `formatters` does not hold
#'   is the function of that name in `envir`, when there is one, and else the
#'   house formatter.
#' @param block_call One string: the function that declares a block in
#'   `blocks_file`, such as `"writeit::block"`.
#' @param fake_attribute As in [read_blocks()].
#' @param manifest The manifest of [freeze_built()], relative to `home`, or
#'   `NULL`. `make_checklists()` stops when this file exists. `NULL` skips
#'   this check.
#' @param messages As in [check_results()]. The elements `make_checklists`,
#'   `render_built` and `make_blocks` name functions in the errors.
#' @details
#' The items come from [read_guidelines()]. A block names its items in the
#' argument `items` of its call of `block_call` in `blocks_file`.
#'
#' The formatted strings of a block are its formatted value, as [txt()]
#' gives it: the raw value of `blocks_values`, through the formatter of the
#' block. A formatter that returns a character vector gives each element. A
#' formatter that returns a data.frame gives each cell of each row, row by
#' row, with each cell as `as.character()` gives it. An `NA` string is never
#' found.
#'
#' With `layout = "resources"`, the manuscript `.md` files are in
#' `<folder>/resources/`, the layout of [render_built()]. With
#' `layout = "flat"`, they are at the top of `folder`. The files
#' `checklist_*.md` and the output copies of [copy_outputs()] are never
#' manuscript text.
#'
#' The text of a `.md` file is its lines. A heading is a line that starts
#' with 1 to 6 `#` and a space, outside a fenced code block. The text of a
#' `.docx` file is in `word/document.xml`. Each paragraph `<w:p>` is one
#' line, the contents of its `<w:t>` runs joined with no space. A heading is
#' a paragraph whose style `w:pStyle` starts with `Heading`. The text before
#' the first heading of a file is under the name of the file.
#'
#' The search normalises the text and each string in 7 steps, in this
#' order:
#' 1. It changes `<br>`, `<br/>` and `<br />` to a space.
#' 2. It removes each other HTML tag: `<`, a letter, then letters and
#'    digits, and optional attributes after a space, then `>` or `/>`.
#' 3. It decodes `&lt;`, `&gt;`, `&nbsp;` and `&amp;`.
#' 4. It removes the Markdown backslash before `*`, `<`, `>`, `_`, `[` and
#'    `]`.
#' 5. It changes U+00A0 and U+2009 to a space.
#' 6. It changes each run of white space to one space.
#' 7. It trims the ends.
#'
#' It keeps the minus sign U+2212 and the case of each letter. So the
#' Markdown `p \< 0.001` matches the string `p < 0.001`.
#'
#' A string is found when it occurs in the text of all files, joined line
#' by line. The column Reported in names each heading whose section holds
#' one of the strings of the item, joined by `; `.
#'
#' For each checklist, `make_checklists()` writes the table
#' `checklist_<id>.md`:
#' - With `layout = "flat"`, it writes `<folder>/checklist_<id>.md`, and no
#'   other file.
#' - With `layout = "resources"`, it writes `<folder>/resources/checklist_<id>.md`
#'   and `<folder>/checklist_<id>.docx`. Pandoc writes the `.docx` from the
#'   `.md`, with the styles of `<folder>/resources/reference.docx` when that
#'   file exists. Pandoc comes from [rmarkdown::pandoc_convert()] when
#'   rmarkdown finds it, and else from `quarto pandoc`.
#'
#' The table has the columns Section, Item, Recommendation, Reported in and
#' Status. The Status is one of:
#' - `numbers found`: a result item, and each string of each of its blocks
#'   occurs in the text. A reader still confirms that the text answers the
#'   item.
#' - `numbers missing: <string>`: a result item, and `<string>` is the first
#'   string that the text does not hold.
#' - `no block`: a result item that no block names.
#' - `reported`: a prose or an author item whose entry has the key
#'   `reported_in`. Its value goes in the column Reported in.
#' - `to fill`: a prose or an author item without the key `reported_in`.
#' - `not applicable: <reason>`: an item whose entry has the key
#'   `not_applicable`. `make_checklists()` reads no block of such an item.
#'
#' `make_checklists()` stops in each of these cases:
#' - `manifest` exists.
#' - a checklist file breaks the schema of [read_guidelines()].
#' - an entry has a key `not_applicable` or `reported_in` that `keys` does
#'   not name.
#' - a block of `block_call` that names a result item has no string
#'   `format` or no literal `items`.
#' - `blocks_values` is missing, or holds no block that names a result item.
#' - there is no manuscript file. With `rendered = TRUE`, that is a
#'   `<stem>.md` with a `<stem>.qmd`, other than `checklist_*.md`.
#' - `layout = "resources"`, and neither rmarkdown with Pandoc nor Quarto is
#'   there to write the `.docx`.
#' @return The table of all checklists, invisibly. It is a data.frame with
#'   one row per item and the columns Guideline (the key `id`), Section,
#'   Item, Recommendation, Reported in and Status. Its cells are the text
#'   without the Markdown escapes of the files.
#' @examples
#' home <- tempfile()
#' dir.create(file.path(home, "guidelines"), recursive = TRUE)
#' writeLines(
#'   c(
#'     "id: guide",
#'     "title: A guide",
#'     "items:",
#'     "  - item: \"1a\"",
#'     "    section: Results",
#'     "    topic: Effect",
#'     "    kind: result",
#'     "    text: Give the effect"
#'   ),
#'   file.path(home, "guidelines", "guide.yml")
#' )
#' writeLines(
#'   c(
#'     "blocks <- list(",
#'     "  effect = writeit::block(",
#'     "    function(results) return(results$effect),",
#'     "    format = \"ci\",",
#'     "    items = c(\"guide:1a\")",
#'     "  )",
#'     ")"
#'   ),
#'   file.path(home, "blocks.R")
#' )
#' write_blocks(
#'   list(effect = data.frame(est = 0.8, lo = 0.46, hi = 1.16)),
#'   file.path(home, "blocks.qs2")
#' )
#' dir.create(file.path(home, "draft"))
#' writeLines(
#'   c("# Results", "", "The effect was 0.80 (95% CI 0.46 to 1.16)."),
#'   file.path(home, "draft", "paper.md")
#' )
#' out <- make_checklists(
#'   "draft",
#'   blocks_file = "blocks.R",
#'   blocks_values = "blocks.qs2",
#'   home = home,
#'   layout = "flat",
#'   rendered = FALSE
#' )
#' out$Status
#' unlink(home, recursive = TRUE)
#' @family drafts
#' @export
make_checklists <- function(
  folder,
  guidelines = "guidelines",
  blocks_file,
  blocks_values,
  home = ".",
  manuscript = NULL,
  keys = c("not_applicable", "reported_in"),
  layout = "resources",
  rendered = TRUE,
  formatters = list(),
  envir = globalenv(),
  block_call = "writeit::block",
  fake_attribute = "writeit_fake",
  manifest = file.path(folder, "built.frozen.md5"),
  messages = writeit_messages()
) {
  check_draft_folder(folder)
  if (!is_nonempty_string(home) || !dir.exists(home)) {
    stop("`home` must be the path of one existing folder.", call. = FALSE)
  }
  src <- checklist_sources(
    blocks_file,
    blocks_values,
    formatters,
    envir,
    block_call,
    fake_attribute,
    messages
  )
  check_checklist_layout(layout, rendered)
  check_guideline_args(guidelines, keys)
  stop_if_frozen(folder, home, manifest)
  docx <- identical(layout, "resources")
  md_folder <- if (docx) file.path(folder, built_resources) else folder
  files <- checklist_manuscript_files(
    home,
    md_folder,
    manuscript,
    rendered,
    messages
  )
  text <- manuscript_text(files)
  items <- checklist_items(home, guidelines, keys)
  applies <- is.na(items[[guideline_na_key]])
  strings <- tagged_strings(home, items[applies, , drop = FALSE], src)
  out <- checklist_rows(items, strings, text)
  given <- !is.na(items[[guideline_reported_key]])
  out$`Reported in`[given] <- items[[guideline_reported_key]][given]
  out$Status[given] <- "reported"
  if (nrow(items) > 0) {
    dir.create(file.path(home, md_folder), recursive = TRUE, showWarnings = FALSE)
  }
  out$Status[!applies] <- paste0(
    "not applicable: ",
    items[[guideline_na_key]][!applies],
    recycle0 = TRUE
  )
  for (id in unique(items$id)) {
    rows <- out[out$Guideline == id, , drop = FALSE]
    first <- items[items$id == id, , drop = FALSE][1, ]
    md <- file.path(home, md_folder, paste0("checklist_", id, ".md"))
    writeLines(
      enc2utf8(checklist_lines(rows, first, files, home, src)),
      md,
      useBytes = TRUE
    )
    if (docx) {
      checklist_docx(
        md,
        file.path(home, folder, paste0("checklist_", id, ".docx")),
        file.path(home, md_folder, "reference.docx"),
        messages
      )
    }
  }
  return(invisible(out))
}

# The sources of the block values of make_checklists(), checked: a list
# with the arguments of the same names.
checklist_sources <- function(
  blocks_file,
  blocks_values,
  formatters,
  envir,
  block_call,
  fake_attribute,
  messages
) {
  if (!is_nonempty_string(blocks_file)) {
    stop("`blocks_file` must be one string, an R file.", call. = FALSE)
  }
  if (!is_nonempty_string(blocks_values)) {
    stop("`blocks_values` must be one string, a blocks file.", call. = FALSE)
  }
  if (!is.list(formatters) && !is.environment(formatters)) {
    stop(
      "`formatters` must be a named list or an environment of functions.",
      call. = FALSE
    )
  }
  if (!is.environment(envir)) {
    stop("`envir` must be an environment.", call. = FALSE)
  }
  if (!is_formatter_name(block_call)) {
    stop(
      "`block_call` must be one string, such as \"writeit::block\".",
      call. = FALSE
    )
  }
  if (!is_formatter_name(fake_attribute)) {
    stop("`fake_attribute` must be one string.", call. = FALSE)
  }
  return(list(
    blocks_file = blocks_file,
    blocks_values = blocks_values,
    formatters = formatters,
    envir = envir,
    block_call = block_call,
    fake_attribute = fake_attribute,
    messages = messages
  ))
}

# Stops unless `layout` is "resources" or "flat" and `rendered` is TRUE or
# FALSE.
check_checklist_layout <- function(layout, rendered) {
  if (!is_one_string(layout) || !layout %in% c("resources", "flat")) {
    stop("`layout` must be \"resources\" or \"flat\".", call. = FALSE)
  }
  if (!is.logical(rendered) || length(rendered) != 1 || is.na(rendered)) {
    stop("`rendered` must be TRUE or FALSE.", call. = FALSE)
  }
  return(invisible(NULL))
}

# Writes the .docx `docx` from the checklist .md `md` with Pandoc, with the
# styles of `reference` when that file exists. Pandoc comes from
# rmarkdown::pandoc_convert() when rmarkdown finds it, as in RStudio, and
# else from `quarto pandoc`. Stops when neither is there.
checklist_docx <- function(md, docx, reference, messages) {
  options <- if (file.exists(reference)) {
    paste0("--reference-doc=", normalizePath(reference, winslash = "/"))
  }
  md <- normalizePath(md, winslash = "/")
  out <- file.path(normalizePath(dirname(docx), winslash = "/"), basename(docx))
  if (
    requireNamespace("rmarkdown", quietly = TRUE) &&
      rmarkdown::pandoc_available()
  ) {
    rmarkdown::pandoc_convert(
      md,
      to = "docx",
      from = "markdown",
      output = out,
      options = options
    )
    return(invisible(out))
  }
  quarto <- Sys.which("quarto")
  if (!nzchar(quarto)) {
    stop(
      message_text(messages, "make_checklists"),
      " needs Pandoc to write ",
      docx,
      ". Install the package rmarkdown and Pandoc, or Quarto.",
      call. = FALSE
    )
  }
  args <- c("-f", "markdown", "-t", "docx", "-o", out, options, md)
  status <- system2(quarto, c("pandoc", shQuote(args)))
  if (!identical(as.integer(status), 0L)) {
    stop("quarto pandoc failed to write ", docx, ".", call. = FALSE)
  }
  return(invisible(out))
}

# The items of read_guidelines() for make_checklists(), with a column for
# each key beyond the base schema. Stops on an entry with such a key when
# `keys` does not name the key.
checklist_items <- function(home, guidelines, keys) {
  items <- read_guidelines(home, guidelines, guideline_extra_item_keys)
  for (key in guideline_extra_item_keys) {
    marked <- !is.na(items[[key]])
    if (!any(marked) || key %in% keys) {
      next
    }
    stop(
      items$file[marked][1],
      ": item ",
      items$item[marked][1],
      " has the key ",
      key,
      ", and `keys` does not name it. Add \"",
      key,
      "\" to `keys`, or remove the key.",
      call. = FALSE
    )
  }
  return(items)
}

# The formatted strings of the blocks that name the result items of
# `items`, the value of read_guidelines(), in `home`, with the sources `src`
# of checklist_sources(). A named list, one element per tag "<id>:<item>"
# that a block names, in the order of `blocks`: the strings of each block of
# the tag joined. A result item without an element has no block.
tagged_strings <- function(home, items, src) {
  tags <- paste0(items$id, ":", items$item, recycle0 = TRUE)
  wanted <- unique(tags[items$kind == "result"])
  file <- file.path(home, src$blocks_file)
  if (length(wanted) == 0 || !file.exists(file)) {
    return(list())
  }
  elements <- checklist_block_elements(file, src)
  out <- list()
  values <- NULL
  path <- file.path(home, src$blocks_values)
  for (name in names(elements)) {
    e <- elements[[name]]
    tags <- checklist_block_tags(name, e, wanted, file, src$messages)
    if (length(tags) == 0) {
      next
    }
    # The values are read once, at the first block that names a wanted
    # item.
    if (is.null(values)) {
      values <- txt_values(path, src$fake_attribute, src$messages)
    }
    value <- checklist_block_value(name, e, values, path, src)
    for (tag in tags) {
      out[[tag]] <- c(out[[tag]], formatted_strings(value))
    }
  }
  return(out)
}

# The elements of the list blocks of the file `file`, read without running
# it, see blocks_elements_of_file(). Stops when the file has no such list.
checklist_block_elements <- function(file, src) {
  elements <- blocks_elements_of_file(file, str2lang(src$block_call))
  if (is.null(elements)) {
    stop(
      message_text(src$messages, "make_checklists"),
      " cannot read the list blocks of ",
      file,
      ". It needs one assignment blocks <- list(...) in a file that parses.",
      call. = FALSE
    )
  }
  return(elements)
}

# The tags of `wanted` that the element `e` of the file `file`, the block
# `name`, names. Nothing for an element that is not a block call. Stops on
# a block call without a string format or a literal items.
checklist_block_tags <- function(name, e, wanted, file, messages) {
  if (!e$is_block) {
    return(character(0))
  }
  items <- block_items(e)
  if (is.null(items) || !is_formatter_name(e$format)) {
    stop(
      "The block \"",
      name,
      "\" of ",
      file,
      " needs a string format and a literal items = c(\"<id>:<item>\", ",
      "...), so that ",
      message_text(messages, "make_checklists"),
      " reads its items.",
      call. = FALSE
    )
  }
  return(intersect(items, wanted))
}

# The formatted value of the block `name`, the element `e`, from the raw
# values `values` of the blocks file `path`. Stops when `values` holds no
# such block.
checklist_block_value <- function(name, e, values, path, src) {
  if (!name %in% names(values)) {
    stop(
      path,
      " holds no block \"",
      name,
      "\". Write it again with ",
      message_text(src$messages, "make_blocks"),
      ".",
      call. = FALSE
    )
  }
  return(format_block(
    name,
    e$format,
    values[[name]],
    checklist_formatters(e$format, src),
    src$messages
  ))
}

# The project formatters of the format `format`: `src$formatters`, and
# else a list with the function `format` of `src$envir` when there is one.
checklist_formatters <- function(format, src) {
  if (!is.null(project_formatter(format, src$formatters))) {
    return(src$formatters)
  }
  own <- get0(format, envir = src$envir, mode = "function", inherits = FALSE)
  if (is.null(own)) {
    return(list())
  }
  return(stats::setNames(list(own), format))
}

# Each string of the formatted value `value`: each element of a character
# vector, or each cell of a data.frame, row by row.
formatted_strings <- function(value) {
  if (!is.data.frame(value)) {
    return(as.character(value))
  }
  if (nrow(value) == 0 || ncol(value) == 0) {
    return(character(0))
  }
  cells <- vapply(
    seq_len(ncol(value)),
    function(j) return(as.character(value[[j]])),
    character(nrow(value))
  )
  cells <- matrix(cells, nrow = nrow(value))
  return(as.vector(t(cells)))
}

# The rows of the table of make_checklists() for the items `items`, with the
# formatted strings `strings` of tagged_strings() and the text `text` of
# manuscript_text().
checklist_rows <- function(items, strings, text) {
  n <- nrow(items)
  reported <- rep("", n)
  status <- rep("to fill", n)
  for (i in seq_len(n)) {
    if (items$kind[i] != "result") {
      next
    }
    s <- strings[[paste0(items$id[i], ":", items$item[i])]]
    if (is.null(s)) {
      status[i] <- "no block"
      next
    }
    found <- vapply(s, string_found, logical(1), text = text$full)
    status[i] <- if (all(found)) {
      "numbers found"
    } else {
      paste0("numbers missing: ", s[!found][1])
    }
    hit <- rep(FALSE, nrow(text$sections))
    for (x in s[found]) {
      hit <- hit | vapply(text$sections$text, string_found, logical(1), x = x)
    }
    reported[i] <- paste(unique(text$sections$heading[hit]), collapse = "; ")
  }
  return(data.frame(
    Guideline = items$id,
    Section = items$section,
    Item = items$item,
    Recommendation = items$text,
    `Reported in` = reported,
    Status = status,
    check.names = FALSE
  ))
}

# TRUE when the string `x`, normalised, occurs in the normalised text
# `text`. An NA string is never found.
string_found <- function(x, text) {
  if (is.na(x)) {
    return(FALSE)
  }
  return(grepl(norm_text(x), text, fixed = TRUE))
}

# The lines of the file checklist_<id>.md: the meaning of the status, where
# the items and the text came from, and the table of the rows `rows`.
# `first` is the first item of the checklist, and `src` gives the blocks
# file and the values file as make_checklists() got them.
checklist_lines <- function(rows, first, files, home, src) {
  cell <- function(x) {
    x <- gsub("\r?\n", "<br>", x)
    return(gsub("|", "\\|", x, fixed = TRUE))
  }
  table <- paste0(
    "| ",
    cell(rows$Section),
    " | ",
    cell(rows$Item),
    " | ",
    cell(rows$Recommendation),
    " | ",
    cell(rows$`Reported in`),
    " | ",
    cell(rows$Status),
    " |"
  )
  return(c(
    paste(
      "`numbers found` means that each formatted string of the blocks of",
      "the item occurs in the manuscript text. A reader confirms each item."
    ),
    "",
    paste0(
      "Checklist: ",
      first$file,
      ". Manuscript: ",
      paste(manuscript_names(files, home), collapse = ", "),
      ". Blocks: ",
      src$blocks_file,
      " and ",
      src$blocks_values,
      "."
    ),
    "",
    "| Section | Item | Recommendation | Reported in | Status |",
    "|---|---|---|---|---|",
    table
  ))
}

# The paths `files` relative to `home` where they are under it.
manuscript_names <- function(files, home) {
  top <- paste0(normalizePath(home, winslash = "/"), "/")
  full <- normalizePath(files, winslash = "/", mustWork = FALSE)
  under <- startsWith(full, top)
  files[under] <- substring(full[under], nchar(top) + 1)
  return(files)
}
