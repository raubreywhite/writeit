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
#' @param formatters_file The R file of the project formatters, relative to
#'   `home`. `NULL` takes `formatters.R` beside `blocks_file` when it is
#'   there. [txt()] gives its shape.
#' @param manifest The manifest of [freeze_built()], relative to `home`, or
#'   `NULL`. `make_checklists()` stops when this file exists. `NULL` skips
#'   this check.
#' @param results_file The results file that the values come from, relative
#'   to `home`. `NULL` takes the file that the stamp names.
#' @param blocks_only As in [read_blocks()].
#' @details
#' The items come from [read_guidelines()]. A block names its items in the
#' argument `items` of its call `writeit::block()` in `blocks_file`.
#'
#' The formatted strings of a block are its formatted value, as [txt()]
#' gives it: the raw value of `blocks_values`, through the formatter of the
#' block. A formatter that returns a character vector gives each element. A
#' formatter that returns a data.frame gives each cell of each row, row by
#' row, with each cell as `as.character()` gives it. An `NA` cell gives no string, because
#' [word_table()] shows it as an empty cell. An `NA` in a character vector is never
#' found. A block without a `format` gives no string.
#'
#' With `layout = "resources"`, the manuscript `.md` files are in
#' `<folder>/resources/`, the layout of [render_built()]. With
#' `layout = "flat"`, they are at the top of `folder`. The files
#' `checklist_*.md` and the output copies of [render_built()] are never
#' manuscript text.
#'
#' The text of a `.md` file is its lines. A heading is a line that starts
#' with 1 to 6 `#` and a space, outside a fenced code block. The text of a
#' `.docx` file is in `word/document.xml`. Each paragraph `<w:p>` is one
#' line, the contents of its `<w:t>` runs joined with no space. A heading is
#' a paragraph whose style `w:pStyle` starts with `Heading`. The text before
#' the first heading of a file is under the name of the file.
#'
#' The search compares the visible text. It reads each string as a cell of [word_table()], so
#' HTML in a string is text, apart from `<br>`. It normalises the text of the manuscript in 7
#' steps, in this order:
#' 1. It reads a Markdown backslash before a punctuation mark as that mark. The next steps
#'    do not take the mark for a tag or for emphasis.
#' 2. It removes the stars of `**bold**` and `*italic*`, as CommonMark reads them.
#' 3. It changes `<br>`, `<br/>` and `<br />` to a space.
#' 4. It removes each other HTML tag: `<`, a letter, then letters and
#'    digits, and optional attributes after a space, then `>` or `/>`.
#' 5. It decodes `&lt;`, `&gt;`, `&nbsp;` and `&amp;`.
#' 6. It changes U+00A0 and U+2009 to a space, and each run of white space to one space.
#' 7. It trims the ends.
#'
#' Pandoc before 3.9.0.2 writes the text `&amp;` of a cell without a backslash. So the search
#' finds a string with one of the three codes `&lt;`, `&gt;` and `&amp;` also when the text
#' holds its sign. A cell with the text `&nbsp;` MAY then count as missing.
#'
#' It keeps the minus sign U+2212 and the case of each letter. So the
#' Markdown `p \< 0.001` matches the string `p < 0.001`, `A\|B` matches `A|B`, and
#' `H<sub>2</sub>O` matches `H~2~O`.
#'
#' A string is found when it occurs in the text of all files, joined line
#' by line. A Word comment and a tracked deletion are no text. A number at its start or its end MUST be the whole number of the text:
#' `5%` is not in `95%`, and `1.23` is not in `11.234` or in a negative number. A space
#' before a group of three digits is a thousands separator, so `123.4` is not in
#' `1 123.4`. A dash directly after a digit, `%` or a closing bracket is a range, so
#' `-12.5%` is not in `5%-12.5%`, and `12.5%` is.
#'
#' The column Reported in names headings, joined by `; `. It names a heading when its
#' section holds one of these:
#' - the caption of a numbered figure or table of a block of the item, such as
#'   "Table 1. Weekly rates." for `table_sheet("tab_1_weekly")`.
#' - a string of the item that is a result, as the rule `methods_no_results` of
#'   [writeit_rules()] tells it. Another string, such as the label "a" or the count
#'   "37", names no heading, because many sections can hold it.
#'
#' In the `.docx`, a heading of another file than the main one has the stem of its file in
#' front, such as `supplement: Methods`. A stem that ends in `_si`, such as `manuscript_si`,
#' gives `supplement:` too. The main file is `manuscript.md`, or else the first
#' file.
#'
#' For each checklist, `make_checklists()` writes the table
#' `checklist_<id>.md`:
#' - With `layout = "flat"`, it writes `<folder>/checklist_<id>.md`, and no
#'   other file.
#' - With `layout = "resources"`, it writes `<folder>/resources/checklist_<id>.md`
#'   and `<folder>/checklist_<id>.docx`. Pandoc writes the `.docx` with the same text.
#'   Its table is that of [word_table()], with each column on the left. Its styles and its page
#'   are those of `<folder>/resources/reference.docx` when that file exists. A journal gets
#'   this `.docx`: it names no file and no folder. Each page has its number, unless `reference.docx` has a page number in a header or a footer. The `.md` is for the project, and names its
#'   sources above the table. Pandoc comes from [rmarkdown::pandoc_convert()] when
#'   rmarkdown finds it, and else from `quarto pandoc`. It adds both files to
#'   the record of [render_built()].
#'
#' The table has the columns Section, Item, Recommendation, Reported in and
#' Status. The Status is one of:
#' - `numbers found`: a result item, and each string of each of its blocks
#'   occurs in the text. A reader still confirms that the text answers the
#'   item.
#' - `numbers missing: <string>`: a result item, and `<string>` is the first
#'   string that the text does not hold.
#' - `no number`: a result item whose blocks give no formatted string, such
#'   as a block with only a figure. A reader checks the item.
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
#' - one of these two keys holds the name of a file of the draft, such as `supplement.docx`.
#'   A journal gets the text, so write `supplement: Methods`.
#' - `blocks_file` does not have the shape of [blocks_stamp()]. The message
#'   gives the line.
#' - a block names a result item, and [read_blocks()] stops on
#'   `blocks_values`.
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
#' run <- file.path(home, "run.R")
#' writeLines("# The run script.", run)
#' write_results(
#'   list(effect = data.frame(est = 0.8, lo = 0.46, hi = 1.16)),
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
  formatters_file = NULL,
  manifest = file.path(folder, "built.frozen.md5"),
  results_file = NULL,
  blocks_only = FALSE
) {
  check_draft_folder(folder)
  if (!is_nonempty_string(home) || !dir.exists(home)) {
    stop("`home` must be the path of one existing folder.", call. = FALSE)
  }
  src <- checklist_sources(
    blocks_file,
    blocks_values,
    formatters_file,
    results_file,
    blocks_only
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
    rendered
  )
  text <- manuscript_text(files)
  items <- checklist_items(home, guidelines, keys)
  stop_on_typed_file(items, draft_documents(home, folder, files, items$id))
  applies <- is.na(items[[guideline_na_key]])
  strings <- tagged_strings(home, items[applies, , drop = FALSE], src)
  shown <- tagged_displays(file.path(home, src$blocks_file))
  out <- checklist_rows(items, strings, shown, text)
  given <- !is.na(items[[guideline_reported_key]])
  for (column in c("Reported in", reported_cell)) {
    out[[column]][given] <- items[[guideline_reported_key]][given]
  }
  out$Status[given] <- "reported"
  if (nrow(items) > 0) {
    dir.create(
      file.path(home, md_folder),
      recursive = TRUE,
      showWarnings = FALSE
    )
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
      reference <- file.path(home, md_folder, "reference.docx")
      checklist_docx(
        checklist_word_lines(rows, first, reference),
        file.path(home, folder, paste0("checklist_", id, ".docx")),
        reference
      )
    }
  }
  if (docx) {
    names <- paste0("checklist_", unique(items$id), recycle0 = TRUE)
    record_checklists(
      file.path(home, folder),
      c(
        paste0(names, ".docx", recycle0 = TRUE),
        paste0(built_resources, "/", names, ".md", recycle0 = TRUE)
      )
    )
  }
  out[[reported_cell]] <- NULL
  return(invisible(out))
}

# The column of checklist_rows() with Reported in as a cell text of word_table().
reported_cell <- "reported_cell"

# The stems of the documents of the draft `folder` of `home`: the manuscript files `files`,
# each .qmd file of its resources/, each .docx file at its top and the checklists `ids`.
draft_documents <- function(home, folder, files, ids) {
  names <- c(
    basename(files),
    qmd_files(file.path(home, folder, built_resources)),
    list.files(file.path(home, folder), "\\.docx$", ignore.case = TRUE)
  )
  stems <- sub("\\.(docx|md|qmd)$", "", names, ignore.case = TRUE)
  return(unique(c(stems, paste0("checklist_", ids, recycle0 = TRUE))))
}

# Stops when a typed text of `items`, the value of the key reported_in or not_applicable,
# holds the name of a file of the documents `stems` with its ending, in any case and in any
# place. A journal gets the text, and no pattern takes a path out of it safely. Another name
# is none of them, such as "my_supplement.docx" and "supplement.docx.zip".
stop_on_typed_file <- function(items, stems) {
  stem <- gsub(
    "([][{}()+*^$|\\\\?.-])",
    "\\\\\\1",
    squeeze_space(enc2utf8(stems)),
    perl = TRUE
  )
  name <- paste0(
    "(?i)(?<![\\p{L}\\p{N}_.-])(?:",
    paste(stem, collapse = "|"),
    ")[.](?:docx|md|qmd)(?![\\p{L}\\p{N}_-]|[.][\\p{L}\\p{N}])"
  )
  for (key in c(guideline_reported_key, guideline_na_key)) {
    text <- items[[key]]
    for (i in which(!is.na(text))) {
      # A mark can stand inside a name, such as "**supplement**.docx".
      shown <- squeeze_space(c(text[i], cell_plain(text[i])))
      found <- unlist(regmatches(shown, gregexpr(name, shown, perl = TRUE)))
      if (length(found) > 0) {
        stop_typed_file(items[i, ], key, found[1])
      }
    }
  }
  return(invisible(NULL))
}

# Stops on the file name `name` in the key `key` of the row `item` of the items.
stop_typed_file <- function(item, key, name) {
  stop(
    item$file,
    ": item ",
    item$item,
    " has the file name \"",
    name,
    "\" in ",
    key,
    ". A journal gets this text, so write the plain name, such as \"",
    sub("[.][A-Za-z]+$", "", name),
    ": Methods\".",
    call. = FALSE
  )
}

# The sources of the block values of make_checklists(), checked: a list
# with the arguments of the same names.
checklist_sources <- function(
  blocks_file,
  blocks_values,
  formatters_file,
  results_file,
  blocks_only
) {
  if (!is_nonempty_string(blocks_file)) {
    stop("`blocks_file` must be one string, an R file.", call. = FALSE)
  }
  if (!is_nonempty_string(blocks_values)) {
    stop("`blocks_values` must be one string, a blocks file.", call. = FALSE)
  }
  if (!is.null(results_file) && !is_nonempty_string(results_file)) {
    stop("`results_file` must be one string, a results file.", call. = FALSE)
  }
  return(list(
    blocks_file = blocks_file,
    blocks_values = blocks_values,
    formatters_file = formatters_file,
    results_file = results_file,
    blocks_only = blocks_only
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

# Writes the .docx `docx` from the lines `lines` of checklist_word_lines() with Pandoc, with
# the styles of `reference` when that file exists, and completes it with finish_docx(). Pandoc
# comes from rmarkdown::pandoc_convert() when rmarkdown finds it, as in RStudio, and
# else from `quarto pandoc`. Stops when neither is there.
checklist_docx <- function(lines, docx, reference) {
  md <- tempfile("checklist", fileext = ".md")
  on.exit(unlink(md), add = TRUE)
  writeLines(enc2utf8(lines), md, useBytes = TRUE)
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
    return(finish_docx(out, reference))
  }
  quarto <- Sys.which("quarto")
  if (!nzchar(quarto)) {
    stop(
      "writeit::make_checklists()",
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
  return(finish_docx(out, reference))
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
# the tag joined. A block without a format gives none. A result item without an
# element has no block. Stops on a blocks file of another shape, also when no
# item needs a block.
tagged_strings <- function(home, items, src) {
  tags <- paste0(items$id, ":", items$item, recycle0 = TRUE)
  wanted <- unique(tags[items$kind == "result"])
  file <- file.path(home, src$blocks_file)
  if (!file.exists(file)) {
    return(list())
  }
  elements <- checked_shape(file)$elements
  formatters <- read_formatters(
    formatters_path(src$formatters_file, src$blocks_file, home)
  )
  if (length(wanted) == 0) {
    return(list())
  }
  out <- list()
  values <- NULL
  path <- file.path(home, src$blocks_values)
  for (name in names(elements)) {
    e <- elements[[name]]
    tags <- intersect(block_items(e), wanted)
    if (length(tags) == 0) {
      next
    }
    # The values are read once, at the first block that names a wanted
    # item. A block without a fn has no value.
    if (is.null(values) && !is.null(e$args[["fn"]])) {
      values <- read_blocks(
        path,
        file,
        if (!is.null(src$results_file)) file.path(home, src$results_file),
        src$blocks_only
      )
    }
    strings <- strings_of_block(name, e$format, values[[name]], formatters)
    out[tags] <- lapply(out[tags], c, strings)
  }
  return(out)
}

# The keys of the numbered figures and tables, such as "fig_1", of the blocks of the
# file `file`, as a named list with one element per tag "<id>:<item>".
tagged_displays <- function(file) {
  if (!file.exists(file)) {
    return(list())
  }
  out <- list()
  for (e in checked_shape(file)$elements) {
    key <- c(
      declared_key(e$args[["figure"]], figure),
      declared_key(e$args[["table"]], table_sheet)
    )
    tags <- block_items(e)
    out[tags] <- lapply(out[tags], c, key)
  }
  return(out)
}

# The key of the name declared_name() of `x`. NULL without a call or for a name without a
# number.
declared_key <- function(x, fn) {
  name <- declared_name(x, fn)
  if (!is_one_string(name) || !grepl("^(fig|tab)_(s|ed)?[1-9]", name)) {
    return(NULL)
  }
  return(display_key(name))
}

# The name in the call `x` of the function `fn`, figure() or table_sheet(), or of external().
# NULL without a call.
declared_name <- function(x, fn) {
  if (is.null(x)) {
    return(NULL)
  }
  name <- match.call(if (is_external(x)) external else fn, x)[["name"]]
  if (is.call(name) && is_constant(name)) {
    # c() of constants, which the blocks file MAY hold.
    name <- eval(name, baseenv())
  }
  return(name)
}

# The names of the table_sheet() of the blocks `elements` of checked_shape(), such as
# "tab_1_weekly", named by block. An external() is no table_sheet().
declared_tables <- function(elements) {
  names <- lapply(elements, function(e) {
    x <- e$args[["table"]]
    return(if (!is.null(x) && !is_external(x)) declared_name(x, table_sheet))
  })
  return(unlist(names))
}

# The formatted strings of the block `name` with the format `format` and the raw value
# `value`. A block without a format has none.
strings_of_block <- function(name, format, value, formatters) {
  if (is.null(format)) {
    return(character(0))
  }
  return(formatted_strings(format_block(name, format, value, formatters)))
}

# Each string of the formatted value `value`: each element of a character
# vector, or each cell of a data.frame that is not NA, row by row.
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
  cells <- as.vector(t(matrix(cells, nrow = nrow(value))))
  # An NA cell is an empty cell of the table, so there is nothing to find.
  return(cells[!is.na(cells)])
}

# The rows of the table of make_checklists() for the items `items`, with the
# formatted strings `strings` of tagged_strings(), the figures and tables `shown` of
# tagged_displays() and the text `text` of manuscript_text(). Reported in names each
# section with a caption of `shown` or with a string that is a result. A label such as
# "a" is in every section, so it names none. The column reported_cell has the places of
# section_places() for Word: each one is visible text, so each sign in it is text.
checklist_rows <- function(items, strings, shown, text) {
  n <- nrow(items)
  reported <- rep("", n)
  cell <- rep("", n)
  status <- rep("to fill", n)
  for (i in seq_len(n)) {
    if (items$kind[i] != "result") {
      next
    }
    tag <- paste0(items$id[i], ":", items$item[i])
    s <- strings[[tag]]
    if (is.null(s)) {
      status[i] <- "no block"
      next
    }
    found <- vapply(s, string_found, logical(1), text = text$full)
    status[i] <- if (length(s) == 0) {
      "no number"
    } else if (all(found)) {
      "numbers found"
    } else {
      paste0("numbers missing: ", s[!found][1])
    }
    hit <- vapply(
      text$sections$captions,
      function(keys) return(any(keys %in% shown[[tag]])),
      logical(1)
    )
    for (x in s[found & is_result(s)]) {
      hit <- hit | vapply(text$sections$text, string_found, logical(1), x = x)
    }
    headings <- unique(text$sections$heading[hit])
    reported[i] <- paste(headings, collapse = "; ")
    places <- unique(text$sections$place[hit])
    cell[i] <- paste(literal_cell(places), collapse = "; ")
  }
  out <- data.frame(
    Guideline = items$id,
    Section = items$section,
    Item = items$item,
    Recommendation = items$text,
    `Reported in` = reported,
    Status = status,
    check.names = FALSE
  )
  out[[reported_cell]] <- cell
  return(out)
}

# TRUE when the visible text of the string `x` occurs in the text `text` of norm_text(). `x`
# is read as a cell of word_table(), where "<b>" is text. A number at the start or the end of `x` MUST be a whole number of the text, so
# "5%" is not in "95%". A percent sign after it is a unit that the text MAY add. An NA
# string is never found.
string_found <- function(x, text) {
  if (is.na(x)) {
    return(FALSE)
  }
  x <- squeeze_space(cell_plain(x))
  # Pandoc before 3.9.0.2 writes the text "&amp;" of a cell without a backslash, so norm_text()
  # decodes it. "&nbsp;" is not decoded here: as a space, it would be lost at the ends of `x`.
  return(occurs_whole(x, text) || occurs_whole(decode_signs(x), text))
}

# TRUE when the string `x` occurs in `text`, with a number at its start or its end as a whole
# number.
occurs_whole <- function(x, text) {
  pattern <- gsub("([][{}()+*^$|\\\\?.-])", "\\\\\\1", x, perl = TRUE)
  if (grepl("^[0-9.]", x)) {
    pattern <- paste0(number_before, pattern)
    if (grepl("^[0-9]{3}(?![0-9])", x, perl = TRUE)) {
      pattern <- paste0(group_before, pattern)
    }
  } else if (grepl("^[-+\u2010-\u2015\u2212]", x, perl = TRUE)) {
    # A dash after a digit, "%" or a closing bracket is a range, such as "5%-12.5%".
    pattern <- paste0("(?<![0-9%)\\]])", pattern)
  }
  if (grepl("[0-9]$", x)) {
    pattern <- paste0(pattern, "(?![0-9])(?![.,][0-9])")
    if (grepl("(^|[^0-9.,])[0-9]{1,3}([, ][0-9]{3})*$", x)) {
      pattern <- paste0(pattern, "(?![ \u202f][0-9]{3}(?![0-9]))")
    }
  }
  return(grepl(pattern, text, perl = TRUE))
}

# What does not stand before a number that starts a string: a digit, a decimal point, a
# digit with a comma, or a minus sign. A dash after a digit, a letter, "%" or a bracket is a
# range or a hyphen, and no minus sign.
number_before <- paste0(
  "(?<![0-9])(?<![.])(?<![0-9],)",
  "(?<!(?<![0-9A-Za-z%)\\]])[-\u2010-\u2015\u2212])"
)

# What does not stand before a number whose first group has three digits: a group of one
# to three digits and a space, because "1 123.4" is one number.
group_before <- paste0(
  "(?<!(?<![0-9.,])[0-9]{",
  1:3,
  "}[ \u202f])",
  collapse = ""
)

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
    checklist_head(first, files, home, src),
    "| Section | Item | Recommendation | Reported in | Status |",
    "|---|---|---|---|---|",
    table
  ))
}

# The meaning of the status, above the table of a checklist.
checklist_legend <- paste(
  "`numbers found` means that each formatted string of the blocks of",
  "the item occurs in the manuscript text. A reader confirms each item."
)

# The lines above the table of checklist_<id>.md, with the arguments of checklist_lines().
checklist_head <- function(first, files, home, src) {
  return(c(
    checklist_legend,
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
    ""
  ))
}

# The lines from which Pandoc writes checklist_<id>.docx: the table of `rows` as word_table()
# writes it, on the page of `reference`. Each column is on the left. A journal gets this
# file, so it does not have the paths of checklist_head().
# `rows` has the column reported_cell of checklist_rows().
checklist_word_lines <- function(rows, first, reference) {
  shown <- rows[c("Section", "Item", "Recommendation", "Reported in", "Status")]
  shown$`Reported in` <- rows[[reported_cell]]
  shown[] <- lapply(shown, function(x) {
    x <- gsub("\r?\n", "<br>", as.character(x))
    return(gsub(control_pattern, " ", enc2utf8(x), perl = TRUE))
  })
  tab <- table_parts(
    shown,
    NULL,
    NULL,
    NULL,
    NULL,
    NULL,
    paste("Checklist", first$id)
  )
  return(c(
    checklist_legend,
    "",
    word_lines(tab, page_room(reference_page(reference)), left = TRUE)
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
