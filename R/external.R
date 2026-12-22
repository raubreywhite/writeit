#' Declare a figure or a table that a person made
#'
#' `external()` declares a figure or a table that no code draws, such as a flow
#' chart from a drawing program. Give it as the argument `figure` or `table` of
#' [block()].
#'
#' @param name The name of the item. A figure has the name `fig_N_<name>`,
#'   `fig_sN_<name>` or `fig_edN_<name>`, and a table has `tab` in place of `fig`.
#'   It holds lower-case letters, digits and `_` only, such as `fig_1_flow`.
#' @param note One string that tells what the item is and who made it.
#' @param file `NULL`, or the path of the image, relative to the folder of the
#'   project. It MUST start with `manuscript/`, such as
#'   `"manuscript/images/flow.png"`, and MUST NOT hold `..` or a backslash. The
#'   extension MUST be `png`, `jpg`, `jpeg`, `tif`, `tiff`, `svg`, `emf` or `pdf`.
#' @details
#' [draw_blocks()] writes `<name>_external.txt` with `note` into the output folder.
#' With `file`, it also copies the image there as `<name>.<extension>`, with the
#' extension in lower case. The two files get no prefix `fake_data_`, because they
#' hold no value of a block. The image needs no sheet in `data_behind_figures.xlsx`.
#'
#' An external item is old when its name, `note` or `file` changed, or when the image
#' has other bytes. Then run [draw_blocks()] again.
#'
#' A block MAY have an `external()` and no `fn`. It then has no value, and it MUST
#' have no `format`, no `digits`, no [figure()] and no [table_sheet()].
#' [make_blocks()] leaves it out, and each reader accepts a blocks file without it.
#' So a new block of this kind needs no new values.
#' @return An object of the class `writeit_external`: a list with `name`, `note`
#'   and `file`.
#' @examples
#' block(figure = external("fig_1_flow", "The flow chart, drawn by hand."))$figure$name
#' @family blocks
#' @export
external <- function(name, note, file = NULL) {
  if (!is_one_string(name) || !grepl(external_name_pattern, name)) {
    stop(
      "`name` must be one name such as fig_1_<name> or tab_s1_<name>, with ",
      "lower-case letters, digits and _ only.",
      call. = FALSE
    )
  }
  if (!is_nonempty_string(note)) {
    stop("`note` must be one string that is not empty.", call. = FALSE)
  }
  if (!is.null(file) && !is_manuscript_image(file)) {
    stop(
      "`file` must be NULL or the path of one image that starts with ",
      "manuscript/, without .. and with one of the extensions ",
      paste(image_extensions, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  return(structure(
    list(name = name, note = note, file = file),
    class = "writeit_external"
  ))
}

external_name_pattern <- "^(fig|tab)_(s|ed)?[1-9][0-9]*_[a-z0-9_]*[a-z0-9]$"

# TRUE when `x` is a path that external() takes.
is_manuscript_image <- function(x) {
  return(
    is_one_string(x) &&
      grepl("^manuscript/", x) &&
      !grepl("\\", x, fixed = TRUE) &&
      !".." %in% strsplit(x, "/", fixed = TRUE)[[1]] &&
      tolower(tools::file_ext(x)) %in% image_extensions
  )
}

# TRUE when `x` is the value or the code of an external().
is_external <- function(x) {
  return(
    inherits(x, "writeit_external") ||
      (is.call(x) && identical(x[[1]], quote(writeit::external)))
  )
}

# `x`, the value of the argument `what` of block(), "figure" or "table". Stops
# unless it is NULL, a figure() or a table_sheet(), or an external() with a name of
# that kind.
check_shown <- function(x, what) {
  own <- c(figure = "writeit_figure", table = "writeit_table")[[what]]
  start <- c(figure = "fig_", table = "tab_")[[what]]
  if (is.null(x) || inherits(x, own)) {
    return(x)
  }
  if (!is_external(x)) {
    stop(
      "`",
      what,
      "` must be a writeit::",
      c(figure = "figure", table = "table_sheet")[[what]],
      "(), a writeit::external() or NULL.",
      call. = FALSE
    )
  }
  if (!startsWith(x$name, start)) {
    stop(
      "The writeit::external() of `",
      what,
      "` has the name ",
      x$name,
      ". It MUST start with ",
      start,
      ".",
      call. = FALSE
    )
  }
  return(x)
}

# The names of the files of the external() `x` in the output folder: the note, and
# the image when there is one.
external_files <- function(x) {
  image <- if (!is.null(x$file)) {
    paste0(x$name, ".", tolower(tools::file_ext(x$file)))
  }
  return(c(paste0(x$name, "_external.txt"), image))
}

# The path of the image of the external() `x` in the project `home`, or NULL. Stops
# when it is absent.
external_image <- function(x, home) {
  if (is.null(x$file)) {
    return(NULL)
  }
  image <- file.path(home, x$file)
  if (!utils::file_test("-f", image)) {
    stop(
      "There is no image ",
      image,
      ", which the writeit::external() ",
      x$name,
      " names.",
      call. = FALSE
    )
  }
  return(image)
}

# The digest of the external() `x` in the project `home`: its name, its note, its
# path and the bytes of its image.
external_digest <- function(x, home) {
  image <- external_image(x, home)
  return(tokens_md5(c(
    "external",
    value_tokens(unclass(x)),
    if (!is.null(image)) unname(tools::md5sum(image))
  )))
}

# Writes the files of `files` that belong to the external() `x` into the folder
# `dir`. The note has the line end LF on each platform.
write_external <- function(x, dir, files, home) {
  names <- external_files(x)
  if (names[1] %in% files) {
    writeBin(
      charToRaw(paste0(enc2utf8(x$note), "\n")),
      file.path(dir, names[1])
    )
  }
  if (length(names) == 2 && names[2] %in% files) {
    to <- file.path(dir, names[2])
    # The copy MUST NOT take a write protection from the image.
    if (!file.copy(external_image(x, home), to, copy.mode = FALSE)) {
      stop("R could not copy ", x$file, ".", call. = FALSE)
    }
  }
  return(invisible(NULL))
}
