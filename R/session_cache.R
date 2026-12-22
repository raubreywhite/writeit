# The files that txt() reads for each number of a draft: blocks.R, formatters.R
# and the blocks file. A parse of a long blocks.R takes more than a second, so the
# session keeps the last value of each file, with the md5 of its bytes.

session_cache <- new.env(parent = emptyenv())

# The value of read() for the file `file`. The session keeps it under `kind` and
# `file`, and gives it again while the bytes of the file have the same md5. The md5
# is the same before and after read(), or the value is not kept: a file that changes
# in between MUST NOT leave a value under the md5 of another content. `keep` tells
# whether a value can be kept.
cached_read <- function(
  kind,
  file,
  read,
  keep = function(x) return(TRUE)
) {
  key <- paste(kind, file)
  state <- file_state(file)
  had <- session_cache[[key]]
  if (!is.null(had) && identical(had$state, state)) {
    return(had$value)
  }
  value <- read()
  if (!anyNA(state) && identical(file_state(file), state) && keep(value)) {
    session_cache[[key]] <- list(state = state, value = value)
  }
  return(value)
}

# The md5 of the bytes of the file `file`, and the locale, which decides how R reads
# a character.
file_state <- function(file) {
  return(c(unname(tools::md5sum(file)), Sys.getlocale("LC_CTYPE")))
}

# TRUE when R copies `x` before each change of it: vectors and lists of them, with
# their attributes. A data.table changes in place, and an environment too, so the
# session never keeps a value that holds one.
is_copied_value <- function(x) {
  if (is.null(x)) {
    return(TRUE)
  }
  if (inherits(x, "data.table") || !(is.atomic(x) || is.list(x))) {
    return(FALSE)
  }
  parts <- c(attributes(x), if (is.list(x)) unclass(x))
  return(all(vapply(parts, is_copied_value, logical(1))))
}
