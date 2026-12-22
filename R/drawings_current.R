# The rule drawings_current: the figures and the tables in the output folder are those
# that the blocks draw now. It needs no draft, so a project with only Word files gets
# it too. draft_current checks the draft.

# For newest_label(), newest_blocks_label() and the version of the newest draft:
# - Each file of `output` that drawn_items() names has the digests of now, and
#   draw_blocks() wrote it. An image of an external() counts with its bytes.
# - Each other file of `output` with a name of numbered_files() fails. Without a file `blocks_values`, that is each such file,
#   because draw_blocks() needs that file.
#
# One FAIL row for each file. One SKIP row when there is no `blocks_values` and no
# such file.
rule_drawings_current <- function(
  path,
  files,
  versions = "results/*",
  version_pattern = "^(v[0-9]{3})$",
  blocks_file = "manuscript/blocks.R",
  blocks_values = "results/{version}/blocks.qs2",
  formatters_file = "manuscript/formatters.R",
  output = "results/{version}/output",
  drafts = "manuscript/built/*",
  draft_pattern = "^(v[0-9]{3})_m[0-9]{2}$"
) {
  labels <- c(
    newest_label(path, versions, version_pattern),
    newest_blocks_label(path, versions, version_pattern, blocks_values),
    newest_draft(path, drafts, draft_pattern)$analysis
  )
  rows <- lapply(unique(labels[!is.na(labels)]), function(l) {
    at <- list(
      blocks = fill_template(blocks_file, l),
      values = fill_template(blocks_values, l),
      formatters = fill_template(formatters_file, l),
      output = fill_template(output, l)
    )
    if (!utils::file_test("-f", file.path(path, at$values))) {
      return(no_values_rows(path, at))
    }
    if (is.null(file_or_null(file.path(path, at$formatters)))) {
      at$formatters <- NULL
    }
    return(rows_or_error(
      "drawings_current",
      path,
      at$values,
      old_drawn_rows(path, at)
    ))
  })
  rows <- Filter(Negate(is.null), rows)
  if (length(rows) == 0) {
    return(drawings_row(
      "",
      "there are no block values, and no figure or table in an output folder",
      "SKIP"
    ))
  }
  return(do.call(rbind, rows))
}

# The rows of drawings_current with the status `status`.
drawings_row <- function(path, detail, status = "FAIL") {
  return(handover_row("drawings_current", status, path, detail))
}

# The names in the folder `output` that only draw_blocks() MAY write, with or without
# fake_prefix: those that start with fig_ or tab_, and the two workbooks.
numbered_files <- function(output) {
  names <- top_files(output)
  plain <- without_fake(names)
  books <- c(display_tables_file, display_figure_data_file)
  return(names[grepl("^(fig|tab)_", plain) | plain %in% books])
}

# The rows of drawings_current for a version without the values file `at$values`, or
# NULL when its output folder has no figure and no table.
no_values_rows <- function(path, at) {
  names <- numbered_files(file.path(path, at$output))
  if (length(names) == 0) {
    return(NULL)
  }
  file <- paste0(at$output, "/", names)
  return(drawings_row(
    file,
    paste0(file, ": there is no file ", at$values, ", so no block drew it")
  ))
}

# The rows of drawings_current on the folder `at$output`, for the values file
# `at$values`.
old_drawn_rows <- function(path, at) {
  output <- file.path(path, at$output)
  wanted <- drawn_items(
    qs2::qs_read(file.path(path, at$values)),
    file.path(path, at$blocks),
    formatters_path(at$formatters, at$blocks, path),
    path
  )
  record <- read_drawn(output)
  files <- sort(
    unique(c(wanted$name, record$name, numbered_files(output))),
    method = "radix"
  )
  there <- file.exists(file.path(output, files))
  md5 <- unname(tools::md5sum(file.path(output, files)))
  problem <- rep(NA_character_, length(files))
  problem[!are_drawn(files, wanted, record, output)] <-
    "it is older than the values, the code or the image of its blocks"
  problem[!paste(files, md5) %in% paste(record$name, record$md5)] <-
    "writeit::draw_blocks() did not write the file that is there"
  problem[!there] <- "there is no such file, and a block has it"
  problem[!files %in% wanted$name] <- "no block has it"
  bad <- !is.na(problem)
  file <- paste0(at$output, "/", files[bad], recycle0 = TRUE)
  return(drawings_row(file, paste0(file, ": ", problem[bad], recycle0 = TRUE)))
}
