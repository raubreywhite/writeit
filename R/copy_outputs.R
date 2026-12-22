# copy_outputs(): the copies of the output files in a draft folder, and the
# names of the output files.

#' Copy the output files into a draft folder
#'
#' `copy_outputs()` copies each file of the folder `from` into the folder
#' `to`, so a draft is next to its figures and tables. It also deletes each
#' file of `to` with an output name that `from` no longer holds, so a
#' removed figure does not stay.
#'
#' @param from The folder of the output files, relative to `home`.
#' @param to The draft folder, relative to `home`. `copy_outputs()` creates
#'   it when it is missing.
#' @param home The top folder of the project. The default `"."` is the
#'   working directory.
#' @details
#' `copy_outputs()` copies the files at the top of `from` only, hidden files
#' too. A copy writes over a file of the same name in `to`.
#'
#' An output name is one of these names:
#' - `fig_N_<name>`, `fig_sN_<name>` and `fig_edN_<name>`: a figure.
#' - `tables.xlsx` and `data_behind_figures.xlsx`.
#' - `<key>_<name>_external.txt`, where `<key>` is `fig_N`, `tab_N`, or the
#'   same with `s` or `ed` before `N`: an external item.
#' - `nonum_<name>`: an item with no number.
#'
#' `N` is a whole number of 1 or more. `copy_outputs()` deletes no file of
#' `to` with another name, such as `manuscript.qmd`. So do not put a file
#' with an output name in `to` by hand.
#'
#' `copy_outputs()` stops when `from` is missing or holds no file.
#' @returns The paths of the copies in `to`, as `file.path(home, to, <name>)`,
#'   in radix order of the names, invisibly.
#' @examples
#' home <- tempfile()
#' dir.create(file.path(home, "output"), recursive = TRUE)
#' writeLines("x", file.path(home, "output", "nonum_n.txt"))
#' copy_outputs("output", "draft", home = home)
#' list.files(file.path(home, "draft"))
#' unlink(home, recursive = TRUE)
#' @family drafts
#' @export
copy_outputs <- function(from, to, home = ".") {
  for (arg in list(list("from", from), list("to", to), list("home", home))) {
    if (!is_nonempty_string(arg[[2]])) {
      stop("`", arg[[1]], "` must be one string, a folder.", call. = FALSE)
    }
  }
  output <- file.path(home, from)
  built <- file.path(home, to)
  files <- top_files(output)
  if (length(files) == 0) {
    stop("There is no file in ", output, ".", call. = FALSE)
  }
  dir.create(built, recursive = TRUE, showWarnings = FALSE)
  old <- top_files(built)
  stale <- old[is_output_name(old) & !old %in% files]
  # A wildcard in the name of the folder MUST NOT match another folder.
  unlink(file.path(built, stale), expand = FALSE)
  copies <- file.path(built, files)
  copied <- file.copy(file.path(output, files), copies, overwrite = TRUE)
  if (!all(copied)) {
    stop("R could not copy ", copies[!copied][1], ".", call. = FALSE)
  }
  return(invisible(copies))
}

# The names of the files in the folder `folder`, without its folders, in
# radix order. character(0) when the folder does not exist.
top_files <- function(folder) {
  names <- list.files(folder, all.files = TRUE, no.. = TRUE)
  names <- names[!dir.exists(file.path(folder, names))]
  return(sort(names, method = "radix"))
}

# The patterns and the names of the output files.
display_external_pattern <- "^(fig|tab)_(s|ed)?[1-9][0-9]*_.*_external\\.txt$"
display_figure_pattern <- "^fig_(s|ed)?[1-9][0-9]*_"
display_table_file_pattern <- "^tab_(s|ed)?[1-9][0-9]*_"
display_nonum_pattern <- "^nonum_"
display_tables_file <- "tables.xlsx"
display_figure_data_file <- "data_behind_figures.xlsx"

# The kind of each output name `name`: external, figure, tables,
# figure_data, nonum, table_file or unknown.
display_kind <- function(name) {
  kind <- rep("unknown", length(name))
  kind[grepl(display_nonum_pattern, name)] <- "nonum"
  kind[grepl(display_table_file_pattern, name)] <- "table_file"
  kind[name == display_figure_data_file] <- "figure_data"
  kind[name == display_tables_file] <- "tables"
  kind[grepl(display_figure_pattern, name)] <- "figure"
  kind[grepl(display_external_pattern, name)] <- "external"
  return(kind)
}

# TRUE for each name `name` that is an output name: a figure,
# tables.xlsx, data_behind_figures.xlsx, an external item or nonum_.
is_output_name <- function(name) {
  allowed <- c("figure", "tables", "figure_data", "external", "nonum")
  return(display_kind(name) %in% allowed)
}
