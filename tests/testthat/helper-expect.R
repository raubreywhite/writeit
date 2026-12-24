# expect_error_full(): an error assertion on the whole message. The
# argument `regexp` of expect_error() matches a part of the message, also
# with fixed = TRUE, so it cannot assert a message in full.

# Expects `expr` to stop with the message `message`, character for
# character.
expect_error_full <- function(expr, message) {
  err <- expect_error(expr)
  expect_identical(conditionMessage(err), message)
  return(invisible(err))
}

# basename() and dirname() as R has them on Windows (src/main/util.c and
# src/gnuwin32/sys-win32.c): a ~ without a letter after it gives the home folder,
# a backslash is a separator, and dirname() gives slashes.
windows_expand <- function(path) {
  return(sub(
    "^~(?![A-Za-z])",
    "C:\\\\Users\\\\a\\\\Documents",
    path,
    perl = TRUE
  ))
}

windows_basename <- function(path) {
  return(sub("^.*[/\\\\]", "", sub("[/\\\\]+$", "", windows_expand(path))))
}

windows_dirname <- function(path) {
  path <- sub("/+$", "", chartr("\\", "/", windows_expand(path)))
  return(ifelse(grepl("/", path), sub("/+[^/]*$", "", path), "."))
}

# The function `fn` of writeit with windows_basename() and windows_dirname().
as_on_windows <- function(fn) {
  environment(fn) <- list2env(
    list(basename = windows_basename, dirname = windows_dirname),
    parent = environment(fn)
  )
  return(fn)
}

# Expects that `fails` gives FALSE for each element of `good` and TRUE for each of `bad`.
expect_split <- function(good, bad, fails) {
  got <- function(x) return(vapply(x, fails, logical(1)))
  expect_identical(names(good)[got(good)], character(0))
  expect_identical(names(bad)[!got(bad)], character(0))
  return(invisible(NULL))
}
