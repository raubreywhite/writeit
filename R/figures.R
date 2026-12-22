# Block figures and block tables: figure(), table_sheet(), draw_blocks() and
# bin_counts().

#' Declare the figure of a block
#'
#' `figure()` declares a figure that [draw_blocks()] draws from the raw value
#' of one [block()]. Give it as the argument `figure` of [block()].
#'
#' @param name The name of the figure: `fig_N_<name>`, `fig_sN_<name>` or
#'   `fig_edN_<name>`, such as `fig_2_timing` or `fig_s1_flow`. It holds
#'   lower-case letters, digits and `_` only, and at most 31 characters. The
#'   file of the figure is `<name>.pdf`, and its sheet of
#'   `data_behind_figures.xlsx` is `<name>`.
#' @param fn A function of the raw value of the block, a data.frame or a named
#'   list of data.frames. It returns a ggplot or a patchwork.
#' @param width,height The size of the figure in inches.
#' @param formats The files of the figure: `"pdf"`, `"png"` or both. A PNG
#'   has 300 dots per inch.
#' @details
#' `fn` MUST draw from its argument only, not from the results or from a file.
#' It MUST name the package of each function that it calls, for example
#' `ggplot2::ggplot()`. In `blocks.R`, `fn` is `function(...)` or the name of a
#' function that starts with `draw_`, see [blocks_stamp()]. It MAY call the functions and the constants of
#' `formatters.R` and of the analysis files, see [make_blocks()].
#'
#' For a figure of more than one table, the block returns a named list of
#' data.frames. Each one is a sheet `<name>.<element>`. [make_blocks()] and
#' [draw_blocks()] stop when a sheet name has more than 31 characters or is there
#' twice. Excel reads capital and small letters as equal.
#'
#' Use `formats = "png"` for a figure in a Word file. Quarto puts a PDF into the
#' `.docx` as a PDF, and not as an image format of Word.
#'
#' For a figure of the data of each person, such as a histogram, the block
#' returns counts, for example from [bin_counts()].
#'
#' The device of a PDF is `grDevices::pdf()`. It embeds no font and draws the
#' characters of the encoding Latin-1 only. It draws a hyphen for the minus
#' sign U+2212, and it gives a warning for each character that it replaces.
#' Use `formats = "png"` for a figure with another character too.
#' @return An object of the class `writeit_figure`: a list with `name`, `fn`,
#'   `width`, `height` and `formats`.
#' @examples
#' block(
#'   function(results) return(results$estimates),
#'   figure = figure("fig_1_estimates", function(x) {
#'     return(
#'       ggplot2::ggplot(x, ggplot2::aes(x = term, y = est)) +
#'         ggplot2::geom_point()
#'     )
#'   })
#' )$figure$name
#' @family blocks
#' @export
figure <- function(name, fn, width = 7, height = 5, formats = "pdf") {
  check_figure_name(name)
  if (!is.function(fn)) {
    stop(
      "`fn` must be a function of the raw value of the block.",
      call. = FALSE
    )
  }
  check_figure_size(width, height)
  check_figure_formats(formats)
  return(structure(
    list(
      name = name,
      fn = fn,
      width = width,
      height = height,
      formats = formats
    ),
    class = "writeit_figure"
  ))
}

# The pattern of the name of figure(), its most characters, which is the
# limit of a sheet name of Excel, and the file formats of figure().
figure_name_pattern <- "^fig_(s|ed)?[1-9][0-9]*_[a-z0-9_]*[a-z0-9]$"
figure_name_chars <- 31L
figure_formats <- c("pdf", "png")

# Stops unless `name` is a name of figure().
check_figure_name <- function(name) {
  if (!is_one_string(name) || !grepl(figure_name_pattern, name)) {
    stop(
      "`name` must be one name fig_N_<name>, fig_sN_<name> or ",
      "fig_edN_<name>, with lower-case letters, digits and _ only.",
      call. = FALSE
    )
  }
  if (nchar(name) > figure_name_chars) {
    stop(
      "`name` has ",
      nchar(name),
      " characters. It is the name of a sheet of data_behind_figures.xlsx, ",
      "and Excel allows at most ",
      figure_name_chars,
      " characters.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# Stops unless `width` and `height` are numbers above 0.
check_figure_size <- function(width, height) {
  size_ok <- function(x) {
    return(is.numeric(x) && length(x) == 1 && !is.na(x) && x > 0)
  }
  if (!size_ok(width) || !size_ok(height)) {
    stop(
      "`width` and `height` must be numbers above 0, in inches.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# Stops unless `formats` is "pdf", "png" or both, each once.
check_figure_formats <- function(formats) {
  ok <- is.character(formats) &&
    length(formats) > 0 &&
    !anyNA(formats) &&
    all(formats %in% figure_formats) &&
    anyDuplicated(formats) == 0
  if (!ok) {
    stop("`formats` must be \"pdf\", \"png\" or both.", call. = FALSE)
  }
  return(invisible(NULL))
}

#' Declare the table of a block
#'
#' `table_sheet()` declares that the formatted value of one [block()] is a
#' table of the manuscript. Give it as the argument `table` of [block()].
#'
#' @param name The name of the sheet of `tables.xlsx`: `tab_N`, `tab_sN` or
#'   `tab_edN`, such as `tab_1`.
#' @details
#' [draw_blocks()] writes the sheet. The formatter of the block MUST return a
#' data.frame, and each house formatter returns a character vector. So the block
#' needs a project formatter, a function in `formatters.R` beside `blocks.R`:
#'
#' ```r
#' weekly <- function(x) {
#'   return(data.frame(
#'     Week = as.character(x$week),
#'     Mean = writeit::house_formatters()$ci(x)
#'   ))
#' }
#' ```
#'
#' The block then has `format = "weekly"`. [txt()] gives the shape of the file.
#' @return An object of the class `writeit_table`: a list with `name`.
#' @examples
#' table_sheet("tab_1")$name
#' @family blocks
#' @export
table_sheet <- function(name) {
  if (!is_one_string(name) || !grepl(display_table_sheet_pattern, name)) {
    stop(
      "`name` must be one sheet name tab_N, tab_sN or tab_edN.",
      call. = FALSE
    )
  }
  return(structure(list(name = name), class = "writeit_table"))
}

#' Draw the figures and write the tables of the blocks
#'
#' `draw_blocks()` draws each [figure()] and writes each [table_sheet()] of
#' `blocks_file` from the values of the blocks file. It reads the values with
#' [read_blocks()], so it stops when the results file or the value code changed
#' after [make_blocks()] wrote them. It also stops when an analysis file changed.
#'
#' @param path The path of the blocks file that [make_blocks()] wrote.
#' @param blocks_file The path of the R file that assigns `blocks`.
#'   `draw_blocks()` runs this file, because it needs the figure functions.
#' @param output The output folder, such as `"results/v001/output"`.
#'   `draw_blocks()` creates it when it is missing.
#' @param formatters_file The file of the project formatters, as in [txt()].
#'   They format the tables, and a figure can call them.
#' @param home As in [make_blocks()]. The stamp gives `source_md5`, so
#'   `draw_blocks()` needs no results file for them.
#' @param results_file,blocks_only As in [read_blocks()].
#' @details
#' A definition of `blocks.R` is drawing code when its name starts with `draw_`, in
#' any case, such as `draw_theme()` or `DRAW_COLOURS`. Each other definition is
#' value code.
#'
#' `draw_blocks()` writes these files into `output`:
#' - `<name>.pdf` or `<name>.png` for each figure, such as
#'   `fig_2_timing.pdf`.
#' - `data_behind_figures.xlsx`, with the raw value of each block with a
#'   figure, as the sheet `<name>`. A list gives one sheet `<name>.<element>` for
#'   each data.frame.
#' - `tables.xlsx`, with the formatted value of each block with a table, as
#'   the sheet `tab_N`.
#'
#' It writes a workbook only when a block needs a sheet of it. It draws
#' each new file first, so a stop on a figure or a table changes no file in
#' `output`.
#'
#' When the element `fake` of the stamp is `TRUE`, each figure has the label
#' "FAKE DATA". A sheet has no label.
#'
#' **How it knows its own files.** `draw_blocks()` writes a record beside the
#' output folder, `<output>.drawn.tsv`, such as `results/v001/output.drawn.tsv`.
#' The record has one line for each figure file, and for each figure or table of a
#' workbook.
#' A line gives the file, its md5, the figure or the sheet, and a digest. The
#' next call writes over or removes a file only when the file still
#' has the md5 of the record. It removes each file that no block names any
#' more, so a new number of a figure leaves no file with the old number.
#'
#' **When it writes a file again.** The digest of a figure or a table covers:
#' - the raw value of the block.
#' - the code of `figure`, or the code of `table` and the name of the formatter.
#' - each function and constant of `blocks_file` and of the project formatters.
#' - `source_md5`, `run_all` and `fake` of the stamp.
#'
#' `draw_blocks()` writes a file only when a digest changed or the file is
#' absent. So a second call without a change leaves each file as it is. The rule
#' `draft_current` of [check_all()] fails a file with an old digest.
#'
#' The digest does not cover a house formatter or a package. After a change of one, delete the files and call `draw_blocks()`
#' again.
#'
#' `draw_blocks()` stops before it changes a file, and names the file, in these
#' cases:
#' - A file of the record has another md5, because something else changed or
#'   replaced it.
#' - A file with a name that it needs is there, and the record does not name
#'   it.
#'
#' Then move or delete that file. So the analysis MUST NOT write a
#' `tables.xlsx` or a `data_behind_figures.xlsx` into `output` when a block
#' needs the same workbook. A file that is open in Excel and saved there has
#' another md5 too.
#'
#' Run [render_built()] after `draw_blocks()` to give a draft the new files.
#' @return The paths of the files of the figures and the tables, also of those
#'   that it did not write again, in radix order, invisibly.
#'   `character(0)` when no block has a figure or a table.
#' @examples
#' folder <- tempfile()
#' dir.create(folder)
#' blocks_file <- file.path(folder, "blocks.R")
#' writeLines(
#'   c(
#'     "blocks <- list(",
#'     "  timing = writeit::block(",
#'     "    function(results) return(results$timing),",
#'     "    figure = writeit::figure(\"fig_2_timing\", function(x) {",
#'     "      return(ggplot2::ggplot(x, ggplot2::aes(week, est)) +",
#'     "        ggplot2::geom_point())",
#'     "    })",
#'     "  )",
#'     ")"
#'   ),
#'   blocks_file
#' )
#' results_file <- file.path(folder, "results.qs2")
#' run <- file.path(folder, "run.R")
#' writeLines("# The run script.", run)
#' write_results(
#'   list(timing = data.frame(week = 1:3, est = c(0.2, 0.5, 0.4))),
#'   results_file,
#'   version = "v001",
#'   source_md5 = c(run.R = unname(tools::md5sum(run)))
#' )
#' path <- file.path(folder, "blocks.qs2")
#' make_blocks(results_file, blocks_file, path, home = folder)
#' output <- file.path(folder, "output")
#' basename(draw_blocks(path, blocks_file, output, home = folder))
#' unlink(folder, recursive = TRUE)
#' @family blocks
#' @export
draw_blocks <- function(
  path,
  blocks_file,
  output,
  formatters_file = NULL,
  results_file = NULL,
  blocks_only = FALSE,
  home = "."
) {
  if (!is_nonempty_string(output)) {
    stop("`output` must be one string, a folder.", call. = FALSE)
  }
  output <- sub("/+$", "", output)
  values <- read_blocks(path, blocks_file, results_file, blocks_only)
  stamp <- attr(values, stamp_attribute)
  analysis <- analysis_env(stamp[["source_md5"]], home, stamp[["run_all"]])
  formatters_file <- formatters_path(formatters_file, blocks_file)
  # A figure also finds what formatters.R assigns.
  shared <- list2env(formatters_objects(formatters_file), parent = analysis$env)
  blocks <- sourced_blocks(blocks_file, shared)
  figures <- blocks_with(blocks, "figure")
  tables <- blocks_with(blocks, "table")
  wanted <- drawn_items(values, blocks_file, formatters_file)
  record <- read_drawn(output)
  files <- unique(wanted$name)
  check_own_files(union(files, record$name), record, output)
  if (length(files) + nrow(record) == 0) {
    return(invisible(character(0)))
  }
  old <- files[!are_drawn(files, wanted, record, output)]
  drawn <- tempfile("drawn")
  dir.create(drawn)
  on.exit(unlink(drawn, recursive = TRUE), add = TRUE)
  draw_figures(figures, values, drawn, stamp[["fake"]], old, analysis$skipped)
  if (display_figure_data_file %in% old) {
    write_book(figure_sheets(figures, values), display_figure_data_file, drawn)
  }
  if (display_tables_file %in% old) {
    write_book(
      table_sheets(tables, values, read_formatters(formatters_file)),
      display_tables_file,
      drawn
    )
  }
  md5 <- record$md5[match(files, record$name)]
  md5[match(old, files)] <- unname(tools::md5sum(file.path(drawn, old)))
  now <- wanted
  now$md5 <- md5[match(now$name, files)]
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  # While the files change, the record holds the old and the new md5 of each.
  # After a stop in between, the next call then knows each file.
  write_drawn(output, rbind(record, now))
  written <- file.path(output, old)
  copied <- file.copy(file.path(drawn, old), written, overwrite = TRUE)
  if (!all(copied)) {
    stop("R could not write ", written[!copied][1], ".", call. = FALSE)
  }
  remove_files(file.path(output, setdiff(record$name, files)))
  write_drawn(output, now)
  return(invisible(file.path(output, files)))
}

# The blocks of `blocks` with the element `what`, "figure" or "table". Stops
# when two of them have one name.
blocks_with <- function(blocks, what) {
  found <- Filter(function(b) return(!is.null(b[[what]])), blocks)
  names <- vapply(found, function(b) return(b[[what]]$name), character(1))
  twice <- unique(names[duplicated(names)])
  if (length(twice) > 0) {
    stop(
      "More than one block has the ",
      what,
      " ",
      twice[1],
      ". Give each ",
      what,
      " a name of its own.",
      call. = FALSE
    )
  }
  return(found)
}

# Draws the figures of the blocks `figures` from the raw values `values` into
# the folder `dir`: the files of `files`, and no other. `fake` TRUE puts the
# label "FAKE DATA" on each figure. An error names the figure and the block, also
# one that comes only when ggplot2 draws. `skipped` as in analysis_env().
draw_figures <- function(figures, values, dir, fake, files, skipped) {
  for (k in names(figures)) {
    f <- figures[[k]]$figure
    formats <- f$formats[paste0(f$name, ".", f$formats) %in% files]
    if (length(formats) == 0) {
      next
    }
    q <- or_figure_error(f$fn(values[[k]]), f, k, skipped)
    check_drawn_object(q, f, k)
    if (fake) {
      q <- fake_label_plot(q)
    }
    for (ext in formats) {
      or_figure_error(
        ggplot2::ggsave(
          file.path(dir, paste0(f$name, ".", ext)),
          q,
          width = f$width,
          height = f$height,
          units = "in",
          device = ext,
          dpi = 300
        ),
        f,
        k,
        skipped
      )
    }
  }
  return(invisible(NULL))
}

# The value of `code`, which draws the figure `f` of the block `k`. An error of it
# names both.
or_figure_error <- function(code, f, k, skipped) {
  return(tryCatch(code, error = function(e) {
    stop(
      "The figure ",
      f$name,
      " of the block \"",
      k,
      "\" failed: ",
      block_error(e, skipped),
      call. = FALSE
    )
  }))
}

# Stops when the figure function of the figure `f` of the block `k` returned `q`,
# and it is no ggplot.
check_drawn_object <- function(q, f, k) {
  if (!inherits(q, "ggplot")) {
    stop(
      "The figure ",
      f$name,
      " of the block \"",
      k,
      "\" returned an object of the class ",
      class(q)[1],
      ". It MUST return a ggplot or a patchwork.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# The ggplot or patchwork `q` with the label "FAKE DATA" over the whole
# figure, as a grid object. A label added with + to a ggplot is on each panel,
# and each panel clips it. So the object draws the figure, and then the label
# on the whole page.
fake_label_plot <- function(q) {
  return(grid::grob(plot = q, cl = "writeit_fake_figure"))
}

#' @exportS3Method grid::drawDetails
drawDetails.writeit_fake_figure <- function(x, recording) {
  print(x$plot, newpage = FALSE)
  grid::grid.text(
    "FAKE DATA",
    rot = 30,
    gp = grid::gpar(col = "red", alpha = 0.45, fontsize = 40, fontface = "bold")
  )
  return(invisible(NULL))
}

# The sheets of data_behind_figures.xlsx: the value_sheets() of each block of
# `figures`. Stops on a sheet name that Excel does not take: the figure can have
# another name than when make_blocks() checked it.
figure_sheets <- function(figures, values) {
  out <- lapply(names(figures), function(k) {
    sheets <- value_sheets(figures[[k]]$figure$name, values[[k]])
    problem <- sheets_problem(sheets)
    if (!is.null(problem)) {
      stop("The block \"", k, "\" ", problem, ".", call. = FALSE)
    }
    return(sheets)
  })
  return(do.call(c, out))
}

# The sheets of the raw value `value` of a block with the figure `name`, a named
# list of data.frames: one sheet `name`, or one sheet <name>.<element> for each
# element of a list.
value_sheets <- function(name, value) {
  if (is.data.frame(value)) {
    return(stats::setNames(list(as.data.frame(value)), name))
  }
  return(stats::setNames(
    lapply(value, as.data.frame),
    paste0(name, ".", names(value))
  ))
}

# What is wrong with the names of the sheets `sheets` of one block, as the end of a
# sentence that starts with the block, or NULL. Excel does not tell capital letters
# from small ones. No figure name holds a dot, so two blocks share no sheet.
sheets_problem <- function(sheets) {
  sheet <- names(sheets)
  twice <- duplicated(tolower(sheet))
  why <- ifelse(
    nchar(sheet) > figure_name_chars,
    paste0(
      "has ",
      nchar(sheet),
      " characters, and Excel allows at most ",
      figure_name_chars
    ),
    ifelse(
      twice,
      "is used twice, because Excel reads capital and small letters as equal",
      ifelse(
        grepl("[][*?:/\\\\]|'$", sheet),
        "has a character that Excel does not allow",
        NA_character_
      )
    )
  )
  bad <- which(!is.na(why))
  if (length(bad) == 0) {
    return(NULL)
  }
  return(paste(
    "gives the sheet",
    encodeString(sheet[bad[1]], quote = "\""),
    "of data_behind_figures.xlsx, whose name",
    why[bad[1]]
  ))
}

# The sheets of tables.xlsx: the formatted value of each block of `tables`,
# named by sheet. Stops on a formatter that returns no data.frame.
table_sheets <- function(tables, values, formatters) {
  out <- lapply(names(tables), function(k) {
    b <- tables[[k]]
    value <- format_block(k, b$format, values[[k]], formatters)
    if (!is.data.frame(value)) {
      stop(
        "The table ",
        b$table$name,
        " of the block \"",
        k,
        "\" needs a formatter that returns a data.frame.",
        call. = FALSE
      )
    }
    return(as.data.frame(value))
  })
  names(out) <- vapply(tables, function(b) return(b$table$name), character(1))
  return(out)
}

# Writes the workbook `book` with the sheets `sheets` into the folder `dir`.
write_book <- function(sheets, book, dir) {
  wb <- openxlsx::createWorkbook()
  for (sheet in names(sheets)) {
    openxlsx::addWorksheet(wb, sheet)
    openxlsx::writeData(wb, sheet, sheets[[sheet]])
  }
  openxlsx::saveWorkbook(wb, file.path(dir, book))
  return(invisible(NULL))
}

# Stops unless each file of `files` that is in `output` has a md5 that the
# record `record` gives for its name. draw_blocks() calls it on each file that
# it writes or removes, before it changes one.
check_own_files <- function(files, record, output) {
  files <- files[file.exists(file.path(output, files))]
  md5 <- unname(tools::md5sum(file.path(output, files)))
  bad <- !paste(files, md5) %in% paste(record$name, record$md5)
  if (!any(bad)) {
    return(invisible(NULL))
  }
  first <- files[bad][1]
  stop(
    file.path(output, first),
    if (first %in% record$name) {
      " changed after writeit::draw_blocks() wrote it: its md5 is not that of "
    } else {
      " does not come from writeit::draw_blocks(): it is not in "
    },
    drawn_file(output),
    ". writeit::draw_blocks() changed no file. Move or delete that file, and ",
    "call it again.",
    call. = FALSE
  )
}

# Removes the files `files`, which check_own_files() passed. Stops when one is
# still there. A wildcard in the name of the folder MUST NOT match another
# folder.
remove_files <- function(files) {
  unlink(files, expand = FALSE)
  left <- files[file.exists(files)]
  if (length(left) > 0) {
    stop("R could not remove ", left[1], ".", call. = FALSE)
  }
  return(invisible(NULL))
}

# The path of the record of draw_blocks() for the folder `output`. It is
# beside the folder, because render_built() copies each file in it.
drawn_file <- function(output) {
  return(paste0(output, ".drawn.tsv"))
}

# The columns of the record, and its first line. Each other line is the name of
# a file, its md5, a figure or a sheet that it holds, and the digest of
# drawn_items().
drawn_columns <- c("name", "md5", "item", "digest")
drawn_header <- paste(drawn_columns, collapse = "\t")

# Reads the record of `output`: a data.frame with the columns drawn_columns, with
# no row when there is no record. Stops on a file that is no record, so write_drawn()
# writes over a record only.
read_drawn <- function(output) {
  file <- drawn_file(output)
  lines <- if (file.exists(file)) {
    readLines(file, warn = FALSE)
  } else {
    drawn_header
  }
  # A name holds no folder.
  line <- paste0(
    "^([a-z0-9_]+\\.[a-z]+)\t([0-9a-f]{32})\t([a-z0-9_]+)\t([0-9a-f]{32})$"
  )
  if (!identical(lines[1], drawn_header) || !all(grepl(line, lines[-1]))) {
    stop(
      file,
      " is not a record of writeit::draw_blocks(). Move or delete it, and the ",
      "files that writeit::draw_blocks() wrote into ",
      output,
      ".",
      call. = FALSE
    )
  }
  parts <- lapply(seq_along(drawn_columns), function(i) {
    return(sub(line, paste0("\\", i), lines[-1]))
  })
  names(parts) <- drawn_columns
  return(as.data.frame(parts))
}

# Writes the record `record` of `output`, or removes it when it has no row.
write_drawn <- function(output, record) {
  if (nrow(record) == 0) {
    return(remove_files(drawn_file(output)))
  }
  writeLines(
    c(drawn_header, do.call(paste, c(record[drawn_columns], sep = "\t"))),
    drawn_file(output)
  )
  return(invisible(NULL))
}

#' Count the values of each bin, for a block figure of the data of each person
#'
#' `bin_counts()` turns a numeric vector, such as the values of each person,
#' into counts by bin. A block returns the counts, and its [figure()] draws
#' them as a histogram or a density. So the blocks file holds aggregate numbers
#' only.
#'
#' @param x A numeric vector. `NA` values are dropped.
#' @param breaks The limits of the bins, a sorted numeric vector of 2 or more
#'   distinct numbers.
#' @details
#' Each bin holds the values from its lower limit, and below its upper
#' limit. The last bin holds its upper limit too. `density` is the count
#' over the count of all values times the width of the bin, so the area of
#' the bins is 1. It stops when a value is outside the breaks.
#'
#' `bin_counts()` does not hide or merge a small count. The person who shares
#' the counts decides whether a small count can be shared.
#' @return A data.frame with one row for each bin, and the columns `lo`,
#'   `hi`, `n` (integer) and `density`.
#' @examples
#' bin_counts(c(1.2, 2.5, 2.7, 3.9), breaks = 1:4)
#' @family blocks
#' @export
bin_counts <- function(x, breaks) {
  if (!is.numeric(x)) {
    stop("`x` must be numeric.", call. = FALSE)
  }
  ok_breaks <- is.numeric(breaks) &&
    length(breaks) >= 2 &&
    !anyNA(breaks) &&
    all(diff(breaks) > 0)
  if (!ok_breaks) {
    stop(
      "`breaks` must be a sorted numeric vector of 2 or more distinct ",
      "numbers.",
      call. = FALSE
    )
  }
  x <- x[!is.na(x)]
  outside <- sum(x < breaks[1] | x > breaks[length(breaks)])
  if (outside > 0) {
    stop(
      outside,
      if (outside == 1) " value is" else " values are",
      " outside the breaks ",
      breaks[1],
      " to ",
      breaks[length(breaks)],
      ".",
      call. = FALSE
    )
  }
  bins <- length(breaks) - 1L
  i <- findInterval(x, breaks, rightmost.closed = TRUE)
  n <- tabulate(i, nbins = bins)
  lo <- breaks[-length(breaks)]
  hi <- breaks[-1]
  return(data.frame(
    lo = lo,
    hi = hi,
    n = n,
    density = n / (length(x) * (hi - lo))
  ))
}
