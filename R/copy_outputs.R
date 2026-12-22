# The copies of the output files in a draft folder, and the names of the output
# files.

# Copies each file at the top of the output folder `output` into the draft folder
# `folder`, over a file of the same name. Hidden files go too, but no lock file.
# It also deletes each file of `folder` with an output name that `output` no longer
# holds, so a removed figure does not stay. Only render_built_with() calls it,
# right before the render, so the Word file holds the figures that are in
# `output`. Both paths are relative to `home`. An empty `output` is a draft without
# figures and tables.
copy_outputs <- function(output, folder, home = ".") {
  from <- file.path(home, output)
  built <- file.path(home, folder)
  files <- top_files(from)
  dir.create(built, recursive = TRUE, showWarnings = FALSE)
  old <- top_files(built)
  stale <- old[is_output_name(old) & !old %in% files]
  # A wildcard in the name of the folder MUST NOT match another folder.
  unlink(file.path(built, stale), expand = FALSE)
  copies <- file.path(built, files)
  copied <- file.copy(file.path(from, files), copies, overwrite = TRUE)
  if (!all(copied)) {
    stop("R could not copy ", copies[!copied][1], ".", call. = FALSE)
  }
  return(invisible(copies))
}

# Stops unless `output` is the path of an output folder of `home`.
check_output_folder <- function(output, home) {
  if (!is_nonempty_string(output)) {
    stop("`output` must be one string, a folder.", call. = FALSE)
  }
  if (!dir.exists(file.path(home, output))) {
    stop(
      "There is no output folder ",
      file.path(home, output),
      ". writeit::draw_blocks() writes it. For a draft without figures and ",
      "tables, create an empty folder.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# The extensions of the files of Word, Excel and PowerPoint.
office_extensions <- paste0(
  "\\.(doc[xm]?|dot[xm]?|xls[xmb]?|xlt[xm]?|xlam?|",
  "ppt[xm]?|pps[xm]?|pot[xm]?|ppam?)$"
)

# TRUE for each path of `files` that is a lock file of Office, which is there while
# a document is open: a name ~$* with one of office_extensions. "~$50.png" is none.
# basename() cannot tell: on Windows it expands the ~ of "~$a.docx" to the home
# folder. A backslash is a separator on Windows only.
is_lock_file <- function(files, windows = .Platform$OS.type == "windows") {
  start <- if (windows) "(^|[/\\\\])~\\$[^/\\\\]*$" else "(^|/)~\\$[^/]*$"
  return(
    grepl(start, files) & grepl(office_extensions, files, ignore.case = TRUE)
  )
}

# The names of the files in the folder `folder`, without its folders and the lock
# files of Office, in radix order. character(0) when the folder does not exist.
top_files <- function(folder) {
  names <- list.files(folder, all.files = TRUE, no.. = TRUE)
  names <- names[!is_lock_file(names) & !dir.exists(file.path(folder, names))]
  return(sort(names, method = "radix"))
}

# The start of the name of each file of draw_blocks() that shows fake values.
fake_prefix <- "fake_data_"

# The output names `name` without fake_prefix. Each pattern below is for such a name.
without_fake <- function(name) {
  return(sub(paste0("^", fake_prefix), "", name))
}

# The extensions of an image of external().
image_extensions <- c("png", "jpg", "jpeg", "tif", "tiff", "svg", "emf", "pdf")

# The patterns and the names of the output files.
display_external_pattern <- "^(fig|tab)_(s|ed)?[1-9][0-9]*_.*_external\\.txt$"
display_figure_pattern <- "^fig_(s|ed)?[1-9][0-9]*_"
display_table_file_pattern <- "^tab_(s|ed)?[1-9][0-9]*_"
display_table_image_pattern <- paste0(
  display_table_file_pattern,
  ".*\\.(",
  paste(image_extensions, collapse = "|"),
  ")$"
)
display_nonum_pattern <- "^nonum_"
display_tables_file <- "tables.xlsx"
display_figure_data_file <- "data_behind_figures.xlsx"

# The kind of each output name `name`, with or without fake_prefix: external, figure,
# tables, figure_data, nonum, table_image, table_file or unknown. A table_image is
# the image of an external() table.
display_kind <- function(name) {
  name <- without_fake(name)
  kind <- rep("unknown", length(name))
  kind[grepl(display_nonum_pattern, name)] <- "nonum"
  kind[grepl(display_table_file_pattern, name)] <- "table_file"
  kind[grepl(display_table_image_pattern, name)] <- "table_image"
  kind[name == display_figure_data_file] <- "figure_data"
  kind[name == display_tables_file] <- "tables"
  kind[grepl(display_figure_pattern, name)] <- "figure"
  kind[grepl(display_external_pattern, name)] <- "external"
  return(kind)
}

# TRUE for each name `name` that is an output name: a figure,
# tables.xlsx, data_behind_figures.xlsx, an external item, its image or nonum_.
is_output_name <- function(name) {
  allowed <- c(
    c("figure", "tables", "figure_data"),
    c("external", "table_image", "nonum")
  )
  return(display_kind(name) %in% allowed)
}
