# get_guideline(): the checklist files of the site, downloaded into
# guidelines/ of a project. No other function of writeit uses the network.

# The folder of the checklist files on the site. It holds index.yml and the
# files that index.yml names.
guideline_site <- "https://www.rwhite.no/guidelines"

# The keys of an entry of index.yml, each one string.
guideline_index_keys <- c(
  "id",
  "title",
  "about",
  "version",
  "licence",
  "file",
  "md5"
)

#' Get a reporting checklist from rwhite.no
#'
#' `get_guideline()` lists the checklists of
#' <https://www.rwhite.no/guidelines.html>. `get_guideline("strobe")`
#' downloads one of them to `guidelines/strobe.yml` in `home`.
#'
#' Each file is checked as [read_guidelines()] checks it before it is written,
#' and its md5 must be that of the list of the site. An unknown name, a failed
#' download, a file that breaks the schema or another md5 stops the call, and no
#' file is written.
#'
#' A file that is there already with the same bytes stays. When its bytes
#' differ, the call stops unless `overwrite` is `TRUE`. A key that the project
#' added, such as `design` or `not_applicable`, makes the bytes differ, and
#' `overwrite = TRUE` removes it.
#'
#' No other function of writeit downloads a file. To use your own checklist,
#' write it to `guidelines/<id>.yml` with the keys of [read_guidelines()].
#'
#' @param name The ids of one or more checklists, such as `"strobe"`. `NULL`
#'   lists the checklists and writes no file.
#' @param home The top folder of the project.
#' @param overwrite `TRUE` replaces a file that is there with other bytes.
#' @return Without `name`, invisibly a data.frame with one row for each
#'   checklist and the character columns `id`, `title`, `about` (the kind of
#'   study), `version`, `licence`, `file` and `md5`. With `name`, invisibly the paths
#'   of the files, one for each distinct name.
#' @examples
#' \dontrun{
#' get_guideline()
#' get_guideline("strobe")
#' }
#' @family guidelines
#' @export
get_guideline <- function(name = NULL, home = ".", overwrite = FALSE) {
  return(invisible(
    get_guideline_from(guideline_site, name, home, overwrite)
  ))
}

# get_guideline() with the address `site` of the folder of index.yml.
get_guideline_from <- function(site, name, home, overwrite) {
  check_get_guideline_args(name, home, overwrite)
  tmp <- tempfile("get_guideline_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  index <- read_guideline_index(site, tmp)
  if (is.null(name)) {
    cat(guideline_index_lines(index), sep = "\n")
    return(invisible(index))
  }
  name <- unique(name)
  unknown <- setdiff(name, index$id)
  if (length(unknown) > 0) {
    stop(
      "There is no checklist ",
      paste0("\"", unknown, "\"", collapse = ", "),
      ". These are available:\n",
      paste(guideline_index_lines(index), collapse = "\n"),
      call. = FALSE
    )
  }
  index <- index[match(name, index$id), ]
  # Every file is downloaded and checked before the first one is written.
  new <- vapply(
    seq_along(name),
    function(i) return(fetch_guideline(site, index[i, ], tmp)),
    character(1)
  )
  to <- file.path(home, "guidelines", paste0(name, ".yml"))
  there <- file.exists(to) & !dir.exists(to)
  same <- there
  same[there] <- tools::md5sum(to[there]) == tools::md5sum(new[there])
  stop_if_guideline_differs(to[file.exists(to) & !same], overwrite)
  for (i in seq_along(to)) {
    if (!same[i]) {
      write_guideline(new[i], to[i], overwrite)
    }
    message(
      if (same[i]) "This file is there already: " else "Wrote ",
      to[i],
      " (",
      index$title[i],
      ", version ",
      index$version[i],
      ", licence ",
      index$licence[i],
      ")"
    )
  }
  return(invisible(to))
}

# Stops on a bad argument of get_guideline().
check_get_guideline_args <- function(name, home, overwrite) {
  if (
    !is.null(name) &&
      !(is.character(name) && length(name) > 0 && !anyNA(name))
  ) {
    stop(
      "`name` must be NULL or the ids of one or more checklists.",
      call. = FALSE
    )
  }
  if (!is_nonempty_string(home) || !dir.exists(home)) {
    stop("`home` must be the path of one existing folder.", call. = FALSE)
  }
  if (!isTRUE(overwrite) && !isFALSE(overwrite)) {
    stop("`overwrite` must be TRUE or FALSE.", call. = FALSE)
  }
  return(invisible(NULL))
}

# Stops when `files`, the files with other bytes than those of the site, has
# an element and `overwrite` is FALSE.
stop_if_guideline_differs <- function(files, overwrite) {
  if (length(files) > 0 && !overwrite) {
    stop(
      "These files are there already and differ from those of the site: ",
      paste(files, collapse = ", "),
      ". To replace them, and lose each change in them, give ",
      "`overwrite = TRUE`.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# Downloads the address `url` to the file `to`. A warning of download.file(),
# such as that of a file that is cut off, stops too. For a status 404,
# download.file() gives two warnings and an error, and the last warning has the
# status.
download_guideline <- function(url, to) {
  warned <- NULL
  status <- tryCatch(
    withCallingHandlers(
      utils::download.file(url, to, mode = "wb", quiet = TRUE),
      warning = function(w) {
        warned <<- conditionMessage(w)
        invokeRestart("muffleWarning")
      }
    ),
    error = conditionMessage
  )
  if (is.null(warned) && identical(status, 0L)) {
    return(invisible(to))
  }
  reason <- if (!is.null(warned)) {
    warned
  } else if (is.character(status)) {
    status
  } else {
    paste("the download gave the status", status)
  }
  stop(
    "Cannot download ",
    url,
    ": ",
    trimws(gsub("\\s+", " ", reason)),
    ". No file was written.",
    call. = FALSE
  )
}

# index.yml of `site` as a data.frame with the columns guideline_index_keys.
# `tmp` is a folder for the download.
read_guideline_index <- function(site, tmp) {
  url <- paste0(site, "/index.yml")
  file <- download_guideline(url, file.path(tmp, "index.yml"))
  y <- tryCatch(
    yaml::yaml.load(
      paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "\n"),
      eval.expr = FALSE,
      handlers = list(seq = function(x) return(x))
    ),
    error = function(e) return(NULL)
  )
  if (!is_guideline_index(y)) {
    stop(
      url,
      " is not a list of checklists. No file was written.",
      call. = FALSE
    )
  }
  rows <- lapply(y, function(e) {
    return(as.data.frame(e[guideline_index_keys]))
  })
  return(do.call(rbind, rows))
}

# TRUE when `y`, the parsed index.yml, is a sequence of entries that
# is_guideline_index_entry() accepts.
is_guideline_index <- function(y) {
  return(
    is.list(y) &&
      is.null(names(y)) &&
      length(y) > 0 &&
      all(vapply(y, is_guideline_index_entry, logical(1)))
  )
}

# TRUE when the entry `e` of index.yml has the keys guideline_index_keys. The
# id and the file become parts of a path, so they hold only a-z, 0-9 and -.
# The md5 has 32 hexadecimal digits.
is_guideline_index_entry <- function(e) {
  if (!is.list(e)) {
    return(FALSE)
  }
  one_string <- vapply(
    guideline_index_keys,
    function(key) return(is_nonempty_string(e[[key]])),
    logical(1)
  )
  return(
    all(one_string) &&
      grepl("^[a-z0-9-]+$", e[["id"]]) &&
      grepl("^[a-z0-9-]+\\.yml$", e[["file"]]) &&
      grepl("^[0-9a-f]{32}$", e[["md5"]])
  )
}

# One line for each checklist of `index`: its id, title and kind of study.
guideline_index_lines <- function(index) {
  return(paste0(format(index$id), "  ", index$title, ": ", index$about))
}

# Downloads the checklist of `entry`, one row of the index, from `site` into
# the folder `tmp`, and checks it. A file that is cut off can be a valid
# checklist with fewer items, so its md5 must be that of the index. Returns the
# path of the download.
fetch_guideline <- function(site, entry, tmp) {
  url <- paste0(site, "/", entry$file)
  file <- paste0(entry$id, ".download")
  download_guideline(url, file.path(tmp, file))
  checked <- read_guideline_file(tmp, file, guideline_extra_item_keys)
  problems <- checked[["problems"]]
  if (length(problems) == 0 && !identical(checked[["id"]], entry$id)) {
    problems <- paste0("its id is ", checked[["id"]], " and not ", entry$id)
  }
  if (length(problems) > 0) {
    stop(
      url,
      " is not a valid checklist file: ",
      problems[1],
      ". No file was written.",
      call. = FALSE
    )
  }
  if (unname(tools::md5sum(file.path(tmp, file))) != entry$md5) {
    stop(
      url,
      " is not the file that index.yml names: its md5 differs. No file was ",
      "written. Try again in some minutes.",
      call. = FALSE
    )
  }
  return(file.path(tmp, file))
}

# Copies the checked file `from` to `to`. The copy gets its name only when it
# is complete, so a failed copy leaves no half file. Another process can write
# `to` after get_guideline_from() looked, so this looks again right before the
# copy gets its name, unless `overwrite` is TRUE.
write_guideline <- function(from, to, overwrite) {
  dir.create(dirname(to), showWarnings = FALSE, recursive = TRUE)
  part <- tempfile(".get_guideline_", tmpdir = dirname(to))
  on.exit(unlink(part), add = TRUE)
  done <- file.copy(from, part)
  if (!overwrite && file.exists(to)) {
    stop(
      to,
      " came to be during this call, and it stays. To replace it, give ",
      "`overwrite = TRUE`.",
      call. = FALSE
    )
  }
  if (!done || !suppressWarnings(file.rename(part, to))) {
    stop("Cannot write ", to, ".", call. = FALSE)
  }
  return(invisible(to))
}
